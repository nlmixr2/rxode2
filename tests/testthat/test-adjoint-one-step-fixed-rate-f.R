# One-step adjoint with .rxOneStepCtl() on: a modeled bioavailability on a fixed-rate infusion, companion-only text
# against the dense text.
test_that("one-step adjoint: a modeled bioavailability on a fixed-rate infusion, companion-only text against the dense text (option on)", {
  skip_on_cran()
  skip_if_not(exists(".rxOneStepCtl"))
  .old <- options(rxode2.useLinCmt = FALSE)
  .ctl0 <- .rxOneStepCtl(1L)
  on.exit({
    .rxOneStepCtl(.ctl0)
    options(.old)
  })
  .sn <- function(s, e) sprintf("rx_as_%s_%s", s, e)
  .st <- c("depot", "central", "eff")
  .et <- c("etaka", "etacl")
  .rhs <- c(
    "-exp(tka+etaka)*depot",
    "exp(tka+etaka)*depot - exp(tcl+etacl-tv)*central",
    "exp(tke)*(central/exp(tv) - eff)"
  )
  .ex <- lapply(.rhs, function(r) parse(text = r)[[1]])
  .lines <- c(
    "param(tka, tcl, tv, tke, fd, etaka, etacl)",
    sprintf("d/dt(%s) = %s", .st, .rhs),
    "f(depot) <- fd"
  )
  for (.l in seq_along(.et)) {
    for (.c in seq_along(.st)) {
      .t <- deparse(D(.ex[[.c]], .et[.l]), width.cutoff = 500L)
      for (.j in seq_along(.st)) {
        .dj <- deparse(D(.ex[[.c]], .st[.j]), width.cutoff = 500L)
        if (.dj != "0") .t <- c(.t, sprintf("(%s)*%s", .dj, .sn(.st[.j], .et[.l])))
      }
      .lines <- c(.lines, sprintf("d/dt(%s) = %s", .sn(.st[.c], .et[.l]), paste(.t, collapse = " + ")))
    }
  }
  .txt <- paste(.lines, collapse = "\n")
  .cs <- c("fd", .et) # (the etas of the tangents last)
  .p <- c(tka = 0.1, tcl = 1, tv = 3, tke = -0.9, fd = 0.8, etaka = 0.1, etacl = -0.05)
  .obs <- c(0.5, 1, 2, 4, 8, 12, 24)
  .ev <- do.call(
    rbind,
    lapply(1:2, function(i) {
      .d <- as.data.frame(et(amt = 200 * (1 + 0.1 * i), rate = 40, cmt = "depot", ii = 12, addl = 1) |> et(.obs))
      .d$id <- i
      .d
    })
  )
  .nz <- length(.st) * (1 + length(.et))
  set.seed(5)
  .sets <- lapply(1:3, function(k) {
    lapply(1:2, function(i) {
      .m <- matrix(rnorm(length(.obs) * .nz), length(.obs), .nz)
      if (k == 3) {
        .m[, -seq_along(.st)] <- 0
      }
      .m
    })
  })
  for (.m in c("dop853s", "ros4s", "radauiia5s")) {
    .stf <- .rxAdjointMethodStiff(.m)
    .xd <- .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE)
    .xs <- .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE, jac = FALSE, stiffSp = .stf)
    .ms <- rxode2(.xs$text)
    .jl <- list(
      model = .rxAdjointVjpModel(.ms, .xs$jacComp$text),
      row = .xs$jacComp$row,
      col = .xs$jacComp$col,
      val = .xs$jacComp$val,
      h2 = .xs$jacComp$h2
    )
    .rd <- suppressWarnings(.rxAdjointSeeded(
      rxode2(.xd$text),
      .p,
      .ev,
      NULL,
      .xd$np,
      passes = list(.sets),
      method = .m,
      atol = 1e-8,
      rtol = 1e-8
    ))
    .rs <- suppressWarnings(.rxAdjointSeeded(
      .ms,
      .p,
      .ev,
      NULL,
      .xs$np,
      passes = list(.sets),
      method = .m,
      atol = 1e-8,
      rtol = 1e-8,
      jac = .jl
    ))
    expect_equal(.rs$ok, c(1L, 1L), label = paste(.m, "ok"))
    for (.k in 1:3) {
      expect_lt(
        max(abs(.rs$grad[[1]][[.k]] - .rd$grad[[1]][[.k]])) / max(abs(.rd$grad[[1]][[.k]])),
        1e-10,
        label = paste(.m, "set", .k, "companion-only vs dense text")
      )
    }
  }
})
