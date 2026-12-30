# One-step adjoint: several cover sets reversed in one pass per stage.
test_that("one-step adjoint: several cover sets share one pass per stage (n = 2 and n = 3)", {
  skip_on_cran()
  .old <- options(rxode2.useLinCmt = FALSE)
  on.exit(options(.old))
  .sn <- function(s, e) sprintf("rx_as_%s_%s", s, e)
  .zModel <- function(st, rhs, et, pars) {
    .ex <- lapply(rhs, function(r) parse(text = r)[[1]])
    .lines <- c(sprintf("param(%s)", paste(c(pars, et), collapse = ", ")), sprintf("d/dt(%s) = %s", st, rhs))
    for (.l in seq_along(et)) {
      for (.c in seq_along(st)) {
        .t <- deparse(D(.ex[[.c]], et[.l]), width.cutoff = 500L)
        for (.j in seq_along(st)) {
          .dj <- deparse(D(.ex[[.c]], st[.j]), width.cutoff = 500L)
          if (.dj != "0") .t <- c(.t, sprintf("(%s)*%s", .dj, .sn(st[.j], et[.l])))
        }
        .lines <- c(.lines, sprintf("d/dt(%s) = %s", .sn(st[.c], et[.l]), paste(.t, collapse = " + ")))
      }
    }
    paste(.lines, collapse = "\n")
  }
  .cells <- list(
    n2 = list(
      st = c("depot", "central"),
      rhs = c("-exp(tka+etaka)*depot", "exp(tka+etaka)*depot - exp(tcl+etacl-tv)*central"),
      et = c("etaka", "etacl"),
      pars = c("tka", "tcl", "tv"),
      p = c(tka = 0.2, tcl = 1, tv = 3, etaka = 0.1, etacl = -0.05)
    ),
    n3 = list(
      st = c("depot", "central", "eff"),
      rhs = c(
        "-exp(tka+etaka)*depot",
        "exp(tka+etaka)*depot - exp(tcl+etacl-tv)*central",
        "exp(tke)*(central/exp(tv) - eff)"
      ),
      et = c("etaka", "etacl"),
      pars = c("tka", "tcl", "tv", "tke"),
      p = c(tka = 0.1, tcl = 1, tv = 3, tke = -0.9, etaka = 0.1, etacl = -0.05)
    )
  )
  .obs <- c(0.5, 1, 2, 4, 8, 12, 24)
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  for (.cn in names(.cells)) {
    .c <- .cells[[.cn]]
    .txt <- .zModel(.c$st, .c$rhs, .c$et, .c$pars)
    .cs <- c(.c$et, .c$pars[1])
    .ev <- do.call(
      rbind,
      lapply(1:2, function(i) {
        .d <- as.data.frame(et(amt = 200 * (1 + 0.1 * i), cmt = "depot", ii = 12, addl = 1) |> et(.obs))
        .d$id <- i
        .d
      })
    )
    .nz <- length(.c$st) * (1 + length(.c$et))
    .nx <- length(.c$st)
    set.seed(11)
    # three cover sets: two on every state of z, one on the plain states only (the sensitivity blocks carry no costate)
    .sets <- lapply(1:3, function(k) {
      lapply(1:2, function(i) {
        .m <- matrix(rnorm(length(.obs) * .nz), length(.obs), .nz)
        if (k == 3) {
          .m[, -seq_len(.nx)] <- 0
        }
        .m
      })
    })
    .fz <- rxode2(.txt, calcSens = .cs)
    .zs <- rxModelVars(rxode2(.txt))$state
    .refSet <- function(k) {
      t(vapply(
        1:2,
        function(i) {
          .f <- as.data.frame(rxSolve(
            .fz,
            .c$p,
            .ev[.ev$id == i, ],
            method = "dop853",
            atol = 1e-13,
            rtol = 1e-13,
            atolSens = 1e-13,
            rtolSens = 1e-13
          ))
          .f <- .f[match(.obs, .f$time), ]
          vapply(
            .cs,
            function(p) {
              sum(vapply(
                seq_along(.zs),
                function(j) sum(.sets[[k]][[i]][, j] * .f[[sprintf("rx__sens_%s_BY_%s__", .zs[j], p)]]),
                0
              ))
            },
            0
          )
        },
        numeric(length(.cs))
      ))
    }
    .ref <- lapply(1:3, .refSet)
    for (.m in c("dop853s", "ros4s", "radauiia5s")) {
      .stf <- .rxAdjointMethodStiff(.m)
      .x <- .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE, jac = FALSE, stiffSp = .stf)
      .mod <- rxode2(.x$text)
      .jl <- list(
        model = .rxAdjointVjpModel(.mod, .x$jacComp$text),
        row = .x$jacComp$row,
        col = .x$jacComp$col,
        val = .x$jacComp$val,
        h2 = .x$jacComp$h2
      )
      .run <- function(sets, cores = 1L) {
        suppressWarnings(.rxAdjointSeeded(
          .mod,
          .c$p,
          .ev,
          NULL,
          .x$np,
          passes = list(sets),
          method = .m,
          atol = 1e-8,
          rtol = 1e-8,
          cores = cores,
          jac = .jl
        ))
      }
      .r <- .run(.sets)
      expect_equal(.r$ok, c(1L, 1L), label = paste(.cn, .m, "ok"))
      for (.k in 1:3) {
        expect_lt(.rel(.r$grad[[1]][[.k]], .ref[[.k]]), 1e-5, label = paste(.cn, .m, "set", .k, "vs forward"))
      }
      # a set alone gives the same gradient as inside the batch (round-off): the sets are independent
      for (.k in 1:3) {
        .one <- .run(list(.sets[[.k]]))
        expect_lt(.rel(.r$grad[[1]][[.k]], .one$grad[[1]][[1]]), 1e-12, label = paste(.cn, .m, "set", .k, "alone"))
      }
      expect_identical(.run(.sets, cores = 2L)$grad, .r$grad)
    }
  }
})

test_that("one-step adjoint: a seed set that differs from another in a small component is swept on its own", {
  skip_on_cran()
  .old <- options(rxode2.useLinCmt = FALSE)
  on.exit(options(.old))
  .txt <- paste0(
    "param(p, eta1)\nd/dt(x) = eta1\nd/dt(y) = eta1*p\n",
    "d/dt(rx_as_x_eta1) = 1\nd/dt(rx_as_y_eta1) = p"
  )
  .cs <- c("eta1", "p")
  .ev <- as.data.frame(et(1))
  .ev$id <- 1L
  # 1e15 beside 0 and beside 1: proportional to rounding relative to the larger component only
  .sets <- lapply(c(0, 1), function(s) list(matrix(c(0, 0, 1e15, s), 1)))
  for (.m in c("dop853s", "ros4s", "radauiia5s")) {
    .stf <- .rxAdjointMethodStiff(.m)
    .x <- .rxAdjointExpand(.txt, .cs, stiff = .stf, slots = FALSE, jac = FALSE, stiffSp = .stf)
    .mod <- rxode2(.x$text)
    .jl <- list(
      model = .rxAdjointVjpModel(.mod, .x$jacComp$text),
      row = .x$jacComp$row,
      col = .x$jacComp$col,
      val = .x$jacComp$val,
      h2 = .x$jacComp$h2
    )
    .r <- suppressWarnings(.rxAdjointSeeded(
      .mod,
      c(p = 0, eta1 = 0),
      .ev,
      NULL,
      .x$np,
      passes = list(.sets),
      method = .m,
      atol = 1e-8,
      rtol = 1e-8,
      jac = .jl
    ))
    expect_equal(.r$grad[[1]][[1]][1, 2], 0, label = .m)
    expect_equal(.r$grad[[1]][[2]][1, 2], 1, label = .m)
  }
})
