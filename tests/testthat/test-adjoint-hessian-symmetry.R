rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The second-order quadrature of the liblsodaadj reversal on a stiff model (ke0 = 2000): row a of H is the
  # gradient along the etas of sum_o w_o S_a(t_o), S_a = d x/d eta_a a state of the model.  H is symmetric in
  # exact arithmetic; the computed one is symmetric up to the corrector tolerance of the solve.  The check pins
  # the size of that asymmetry (a regression of the reversal's step transpose shows up as a tail of subjects
  # whose asymmetry is many times the tolerance) and the first derivatives on the same solve.
  # Measured: 40 subjects, rtol 6e-6 / 1e-5 / 3e-5, the subjects that pass the reversal check: largest asymmetry
  # 0.7 rtol (median 0.01 rtol); the whole nlmixr2est path over 512 subject-solves: 99 % below 8 rtol.
  # The limits are three times what this test's subjects give (seeds 1 and 2: largest 0.61 rtol, median 0.009 rtol,
  # 15 and 14 of 16 subjects pass the reversal check).
  .asymTol <- 2 # asymmetry (relative to max |H|) allowed per subject, in units of rtol
  .eta <- c("ecl", "ev")
  .f <- c(
    depot = "-exp(tka)*depot",
    center = "exp(tka)*depot - exp(tcl+ecl-tv-ev)*center",
    ce = "2000*(center/exp(tv+ev) - ce)"
  )
  .zText <- function() {
    .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
    .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
    .l <- sprintf("param(%s)", paste(c("tka", "tcl", "tv", .eta), collapse = ", "))
    for (.c in names(.f)) {
      .l <- c(.l, sprintf("d/dt(%s) = %s", .c, .f[[.c]]))
    }
    for (.e in .eta) {
      for (.c in names(.f)) {
        .t <- .dp(D(.ex[[.c]], .e))
        for (.j in names(.f)) {
          .t <- sprintf("%s + (%s)*rx_as_%s_%s", .t, .dp(D(.ex[[.c]], .j)), .j, .e)
        }
        .l <- c(.l, sprintf("d/dt(rx_as_%s_%s) = %s", .c, .e, .t))
      }
    }
    paste(.l, collapse = "\n")
  }
  .x <- .rxAdjointExpand(.zText(), .eta, slots = FALSE, jac = FALSE, stiff = TRUE)
  .m <- rxode2(.x$text)
  .jac <- c(list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
  .ns <- length(.x$st)
  .nsub <- 16L
  .ts <- c(0.25, 0.5, 1, 2, 4, 6, 8, 12.5, 14, 16, 20, 24)
  set.seed(1)
  .ev <- do.call(
    rbind,
    lapply(seq_len(.nsub), function(i) {
      rbind(
        data.frame(id = i, time = c(0, 12), amt = 320 * (1 + 0.02 * i), evid = 1L, cmt = "depot"),
        data.frame(id = i, time = .ts, amt = 0, evid = 0L, cmt = "ce")
      )
    })
  )
  .ev <- .ev[order(.ev$id, .ev$time, -.ev$evid), ]
  .p <- data.frame(
    id = seq_len(.nsub),
    tka = log(1.5),
    tcl = log(2.7),
    tv = log(31.5),
    ecl = 0.4 * rnorm(.nsub),
    ev = 0.3 * rnorm(.nsub)
  )
  .w <- 1 + 0.1 * seq_along(.ts)
  .col <- function(.s) match(.s, .x$st)
  # cover sets: the tangent of ce along each eta (the rows of H), then ce itself (the first derivatives)
  .cv <- function(.s) {
    lapply(seq_len(.nsub), function(i) {
      .c <- matrix(0, length(.ts), .ns)
      .c[, .col(.s)] <- .w
      .c
    })
  }
  .cover <- list(.cv(sprintf("rx_as_ce_%s", .eta[1])), .cv(sprintf("rx_as_ce_%s", .eta[2])), .cv("ce"))
  .tn <- t(vapply(
    .eta,
    function(.e) c(.col(sprintf("rx_as_%s_%s", names(.f), .e)) - 1L, rep(-1L, .ns - length(.f))),
    integer(.ns)
  ))
  .run <- function(.tol) {
    suppressWarnings(.rxAdjointSeeded(
      .m,
      .p[, -1],
      .ev,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = .tol,
      rtol = .tol,
      jac = .jac,
      passes = list(.cover),
      cores = 1L,
      check = list(tan = .tn, par = 0:1)
    ))
  }
  .fw <- as.data.frame(rxSolve(.m, .p[, -1], .ev, method = "liblsoda", atol = 1e-12, rtol = 1e-12))
  for (.tol in c(6e-6, 1e-5)) {
    test_that(paste("the second-order quadrature is symmetric up to the tolerance, rtol", .tol), {
      .r <- .run(.tol)
      .g <- .r$grad[[1]]
      .h <- lapply(seq_len(.nsub), function(i) rbind(.g[[1]][i, 1:2], .g[[2]][i, 1:2]))
      .asym <- vapply(.h, function(.a) max(abs(.a - t(.a))) / max(abs(.a)), 0)
      .ok <- !is.na(.asym)
      # the reversal check keeps back the subjects whose reversal it cannot verify: enough must remain
      expect_gte(sum(.ok), .nsub - 2L)
      expect_lte(max(.asym[.ok]) / .tol, .asymTol)
      expect_lte(median(.asym[.ok]) / .tol, 0.03)
      # first derivatives of the same solve: sum_o w_o S_ce,eta(t_o) from a tight forward solve of the same model
      .ref <- t(vapply(
        seq_len(.nsub),
        function(i) {
          .s <- .fw[.fw$id == i & .fw$time %in% .ts, ]
          vapply(.eta, function(.e) sum(.w * .s[[sprintf("rx_as_ce_%s", .e)]]), 0)
        },
        numeric(length(.eta))
      ))
      expect_equal(unname(.g[[3]][.ok, 1:2]), unname(.ref[.ok, ]), tolerance = 2e-3)
    })
  }
})
