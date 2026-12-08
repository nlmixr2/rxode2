rxTest({
  .base <- "
  ka <- exp(tka + etaKa); cl <- exp(tcl + etaCl); v <- exp(tv)
  d/dt(depot) <- -ka*depot
  d/dt(center) <- ka*depot - cl/v*center
  cp <- center/v\n"
  .pp <- c(
    tka = 0.4,
    tcl = -2,
    tv = 2,
    tf = 0.3,
    talag = -1,
    tdr = 0.2,
    trt = 3,
    etaKa = 0.05,
    etaCl = 0.05,
    etaF = 0.05,
    etaAl = 0.05,
    etaD = 0.05,
    etaR = 0.05
  )
  .obs <- seq(0.7, 30, length.out = 14)
  .ev <- function(rate, ss = FALSE) {
    .e <- if (rate == 0) {
      et(amt = 100, cmt = "depot", ii = if (ss) 12 else 0, ss = as.integer(ss))
    } else {
      et(amt = 100, cmt = "depot", rate = rate, ii = if (ss) 12 else 0, ss = as.integer(ss))
    }
    .e |> et(.obs)
  }
  ## model text with only the second-order lines in `keep`
  .thin <- function(.full, keep) {
    .txt <- strsplit(rxNorm(.full), "\n")[[1]]
    .isS2 <- grepl("^d/dt\\(rx__sens_.*_BY_.*_BY_.*__\\)", .txt)
    .txt <- .txt[!.isS2 | vapply(.txt, function(x) any(startsWith(x, paste0(keep, "="))), TRUE)]
    rxode2(paste(.txt, collapse = "\n"))
  }
  .layout <- function(.m, .e, .e2) {
    .s <- .rxLoadPrune(rxModelVars(rxode2(.m)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, .e)
    .rxSens(.s, .e)
    .s2 <- .rxSens(.s, .e, .e2, symmetric = TRUE)
    .thin(rxode2(.m, calcSens = .e, calcSens2 = .e2), vapply(strsplit(unname(.s2), "=", fixed = TRUE), `[`, "", 1L))
  }
  .solve <- function(.m, .ev, .p = .pp) {
    rxSolve(.m, .p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
  }
  .cases <- list(
    list("f(depot) <- 1/(1+exp(-(tf+etaF)))", "etaF", 0),
    list("f(depot) <- 1/(1+exp(-(tf+etaF)))", "etaF", 30),
    list("alag(depot) <- exp(talag+etaAl)", "etaAl", 0),
    list("alag(depot) <- exp(talag+etaAl)", "etaAl", 30),
    list("dur(depot) <- exp(tdr+etaD)", "etaD", -2),
    list("rate(depot) <- exp(trt+etaR)", "etaR", -1)
  )

  test_that("symmetric and subset second order dose jumps equal the full grid and finite differences", {
    skip_if_not_installed("symengine")
    for (.c in .cases) {
      .m <- paste0(.base, .c[[1]], "\n")
      .d <- .ev(.c[[3]])
      ## vars2 = vars; dose eta outside vars2; dose eta inside vars2
      for (.l in list(
        list(c("etaKa", "etaCl", .c[[2]]), c("etaKa", "etaCl", .c[[2]])),
        list(c("etaKa", "etaCl", .c[[2]]), c("etaKa", "etaCl")),
        list(c(.c[[2]], "etaKa", "etaCl"), c(.c[[2]], "etaKa"))
      )) {
        .full <- rxode2(.m, calcSens = .l[[1]], calcSens2 = .l[[2]])
        .sym <- .layout(.m, .l[[1]], .l[[2]])
        .nf <- length(grep("_BY_.*_BY_", rxModelVars(.full)$state))
        .ns <- length(grep("_BY_.*_BY_", rxModelVars(.sym)$state))
        expect_lt(.ns, .nf)
        .a <- .solve(.full, .d)
        .b <- .solve(.sym, .d)
        .s2 <- grep("_BY_.*_BY_", names(.b), value = TRUE)
        for (.n in .s2) {
          expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-8, info = paste(.c[[1]], .c[[3]], .n))
        }
        ## central difference of the first-order sensitivity in the second parameter
        .n <- .s2[length(.s2)]
        .pr <- regmatches(.n, regexec("^rx__sens_(.*)_BY_(.*)_BY_(.*)__$", .n))[[1]]
        .h <- 1e-4
        .pa <- .pp
        .pm <- .pp
        .pa[.pr[4]] <- .pa[.pr[4]] + .h
        .pm[.pr[4]] <- .pm[.pr[4]] - .h
        .col <- paste0("rx__sens_", .pr[2], "_BY_", .pr[3], "__")
        .fd <- (.solve(.full, .d, .pa)[[.col]] - .solve(.full, .d, .pm)[[.col]]) / (2 * .h)
        expect_lt(max(abs(.b[[.n]] - .fd)) / max(abs(.fd), 1e-6), 1e-5)
      }
    }
  })

  test_that("symmetric second order steady-state doses equal the full grid to the solver tolerance", {
    skip_if_not_installed("symengine")
    for (.c in .cases[c(2, 4, 5, 6)]) {
      .m <- paste0(.base, .c[[1]], "\n")
      .e <- c("etaKa", "etaCl", .c[[2]])
      .full <- rxode2(.m, calcSens = .e, calcSens2 = .e)
      .sym <- .layout(.m, .e, .e)
      .d <- .ev(.c[[3]], ss = TRUE)
      .a <- .solve(.full, .d)
      .b <- .solve(.sym, .d)
      for (.n in grep("_BY_.*_BY_", names(.b), value = TRUE)) {
        expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-3, info = paste(.c[[1]], .n))
      }
    }
  })

  ## second-order columns of the symmetric/subset layout equal the full grid
  .expectSymFull <- function(.m, .e, .e2, .d, .p = .pp, tol = 1e-8) {
    .full <- rxode2(.m, calcSens = .e, calcSens2 = .e2)
    .sym <- .layout(.m, .e, .e2)
    expect_lt(
      length(grep("_BY_.*_BY_", rxModelVars(.sym)$state)),
      length(grep("_BY_.*_BY_", rxModelVars(.full)$state))
    )
    .a <- .solve(.full, .d, .p)
    .b <- .solve(.sym, .d, .p)
    for (.n in grep("_BY_.*_BY_", names(.b), value = TRUE)) {
      expect_equal(.b[[.n]], .a[[.n]], tolerance = tol, info = .n)
    }
  }

  test_that("symmetric and subset second order mtime() jumps in the right-hand side equal the full grid", {
    skip_if_not_installed("symengine")
    .m <- sub(
      "d/dt(depot) <- -ka*depot",
      "mtime(tsw) <- exp(ttsw + etaSw)\n  d/dt(depot) <- -ka*depot*(1 + (t >= tsw))",
      .base,
      fixed = TRUE
    )
    .p <- c(.pp, ttsw = log(4), etaSw = 0.05)
    .e <- c("etaKa", "etaCl", "etaSw")
    .expectSymFull(.m, .e, .e, .ev(0), .p)
    .expectSymFull(.m, .e, c("etaKa", "etaSw"), .ev(0), .p)
  })

  test_that("symmetric and subset second order replace/multiply with a modeled f() equal the full grid", {
    skip_if_not_installed("symengine")
    .m <- paste0(.base, .cases[[1]][[1]], "\n")
    .d <- et(amt = 100, cmt = "depot") |>
      et(amt = 30, cmt = "center", time = 5, evid = 5) |>
      et(amt = 0.5, cmt = "center", time = 9, evid = 6) |>
      et(.obs)
    .e <- c("etaKa", "etaCl", "etaF")
    .expectSymFull(.m, .e, .e, .d)
    .expectSymFull(.m, .e, c("etaCl", "etaF"), .d)
  })

  test_that("subset second order steady-state doses equal the full grid", {
    skip_if_not_installed("symengine")
    .m <- paste0(.base, .cases[[1]][[1]], "\n")
    .expectSymFull(.m, c("etaKa", "etaCl", "etaF"), c("etaKa", "etaF"), .ev(0, ss = TRUE), tol = 1e-6)
  })

  test_that("a second-order layout the dose jumps cannot address is refused", {
    skip_if_not_installed("symengine")
    .e <- c("etaKa", "etaCl", "etaR")
    for (.dose in c(
      "f(depot) <- 1/(1+exp(-(tf+etaR)))",
      "rate(depot) <- exp(trt+etaR)",
      "mtime(tsw) <- exp(trt + etaR)\n  cp2 <- center*(t >= tsw)"
    )) {
      .m <- paste0(.base, .dose, "\n")
      .full <- rxode2(.m, calcSens = .e, calcSens2 = .e)
      ## drop the (etaKa, etaR) pair and its mirror: not a symmetric layout
      .txt <- strsplit(rxNorm(.full), "\n")[[1]]
      .bad <- grepl("^d/dt\\(rx__sens_.*_BY_(etaKa_BY_etaR|etaR_BY_etaKa)__\\)", .txt)
      expect_true(any(.bad))
      .odd <- rxode2(paste(.txt[!.bad], collapse = "\n"))
      expect_error(
        rxSolve(.odd, .pp, .ev(if (grepl("^rate", .dose)) -1 else 0), returnType = "data.frame"),
        "second-order sensitivity layout"
      )
    }
  })
})
