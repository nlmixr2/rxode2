rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An eta in a modeled f() / alag() of a bolus moves the contracted second-order
  # states sigma_j = sum_kl W_kl d2x_j/deta_k deta_l at the dose (#2219).
  # .rxAdjointDoseTangents(contracted =, weight =) writes that jump as a dose copy
  # into sigma with its own f(), as it does for the tangents.

  .tan <- function(j, k) paste0("rx_as_", j, "_", k)
  .sg <- function(j) paste0("rx_sg_", j)
  .wn <- function(dirs) function(k, l) sprintf("rx_lw_%d_%d_", match(k, dirs), match(l, dirs))
  .s1 <- function(j, k) sprintf("rx__sens_%s_BY_%s__", j, k)
  .s2 <- function(j, k, l) sprintf("rx__sens_%s_BY_%s_BY_%s__", j, k, l)
  .sub <- function(x, from, to) {
    for (.i in seq_along(from)) {
      x <- gsub(from[.i], to[.i], x, fixed = TRUE)
    }
    x
  }

  # x, its tangents and sigma, from rxode2's own first- and second-order sensitivity equations
  .zText <- function(base, dirs) {
    .m2 <- rxode2(base, calcSens = dirs, calcSens2 = dirs)
    .st <- rxModelVars(rxode2(base))$state
    .l <- strsplit(rxNorm(.m2), "\n", fixed = TRUE)[[1]]
    .rhs <- function(nm) {
      .x <- .l[startsWith(.l, paste0("d/dt(", nm, ")="))]
      sub(";$", "", sub("^[^=]*=", "", .x))
    }
    .grid <- expand.grid(k = dirs, l = dirs, j = .st, stringsAsFactors = FALSE)
    .all2 <- .s2(.grid$j, .grid$k, .grid$l)
    .t1 <- unlist(lapply(.st, function(j) vapply(dirs, function(k) .s1(j, k), "")))
    .ren1 <- function(x) .sub(x, .t1, unlist(lapply(.st, function(j) .tan(j, dirs))))
    .w <- .wn(dirs)
    .sig <- vapply(
      .st,
      function(j) {
        # sum_kl W_kl g_jkl, plus J sigma read off the (1, 1) equation
        .g <- vapply(
          seq_len(nrow(.grid)),
          function(i) {
            if (.grid$j[i] != j) {
              return(NA_character_)
            }
            .k <- .grid$k[i]
            .lb <- .grid$l[i]
            .a <- min(match(c(.k, .lb), dirs))
            .b <- max(match(c(.k, .lb), dirs))
            sprintf("%s*(%s)", .w(dirs[.a], dirs[.b]), .sub(.rhs(.s2(j, .k, .lb)), .all2, rep("0", length(.all2))))
          },
          ""
        )
        .r11 <- .rhs(.s2(j, dirs[1], dirs[1]))
        .own <- .s2(.st, dirs[1], dirs[1])
        .jSig <- sprintf(
          "(%s)-(%s)",
          .sub(.sub(.r11, .own, .sg(.st)), .all2, rep("0", length(.all2))),
          .sub(.r11, .all2, rep("0", length(.all2)))
        )
        sprintf("d/dt(%s)=%s+%s", .sg(j), paste(.g[!is.na(.g)], collapse = "+"), .jSig)
      },
      ""
    )
    .one <- .ren1(.l[startsWith(.l, "d/dt(rx__sens_") & !grepl("^[^=]*_BY_[^=]*_BY_", .l)])
    .h <- .rxAdjointDoseTangents(base, dirs, .tan, "bolus", contracted = .sg, weight = .w)
    expect_null(.h$why)
    list(txt = paste(c(.h$lines, base, .one, .ren1(.sig)), collapse = "\n"), st = .st, h = .h)
  }

  .solve <- function(m, p, ev) {
    as.data.frame(rxSolve(m, p, ev, atol = 1e-13, rtol = 1e-13, ssAtol = 1e-13, ssRtol = 1e-13, maxSS = 100000L))
  }

  .check <- function(base, dirs, ev, p, cs, tobs, method = "liblsodaadj") {
    .q <- length(dirs)
    .w <- .wn(dirs)
    set.seed(7)
    for (.b in seq_len(.q)) {
      for (.a in seq_len(.b)) {
        p[.w(dirs[.a], dirs[.b])] <- round(stats::runif(1, 0.2, 1), 3)
      }
    }
    .W <- function(k, l) p[[.w(dirs[min(match(c(k, l), dirs))], dirs[max(match(c(k, l), dirs))])]]
    .z <- .zText(base, dirs)
    expect_true(any(grepl("^f\\(rx_sg_", .z$h$lines)))
    .m <- rxode2(.z$txt)
    .sz <- .solve(.m, p, ev)
    # forward: sigma == sum_kl W_kl dT_k/deta_l, from central differences of the tangents
    .hh <- 1e-4
    .dT <- lapply(dirs, function(.l) {
      .pp <- p
      .pm <- p
      .pp[.l] <- .pp[.l] + .hh
      .pm[.l] <- .pm[.l] - .hh
      list(up = .solve(.m, .pp, ev), dn = .solve(.m, .pm, ev))
    })
    names(.dT) <- dirs
    for (.j in .z$st) {
      .ref <- 0
      for (.k in dirs) {
        for (.l in dirs) {
          .ref <- .ref + .W(.k, .l) * (.dT[[.l]]$up[[.tan(.j, .k)]] - .dT[[.l]]$dn[[.tan(.j, .k)]]) / (2 * .hh)
        }
      }
      expect_equal(.sz[[.sg(.j)]], .ref, tolerance = 1e-6, info = .j)
    }
    # backward: the seeded gradient == 4th order central differences of the weighted states (sigma included)
    .st <- rxModelVars(.m)$state
    .ev <- ev
    .ev$id <- 1L
    .no <- length(tobs)
    .cov <- list(list(matrix(stats::rnorm(.no * length(.st)), .no, length(.st))))
    .r <- rxSolveAdjointSeeded(
      .z$txt,
      .ev,
      p,
      cs,
      .cov,
      method = method,
      atol = 1e-11,
      rtol = 1e-11,
      ssAtol = 1e-11,
      ssRtol = 1e-11,
      maxSS = 100000L
    )
    expect_equal(.r$ok, 1L)
    .x <- .rxAdjointExpand(.z$txt, cs, slots = FALSE)
    .mx <- rxode2(.x$text)
    .stx <- rxModelVars(.mx)$state[seq_along(.st)]
    .Y <- function(q) {
      .s <- .solve(.mx, q, ev)
      as.matrix(.s[.s$time %in% tobs, .stx])
    }
    .fd <- vapply(
      cs,
      function(.n) {
        .h <- 1e-3
        .f <- function(d) {
          .p <- p
          .p[.n] <- .p[.n] + d
          sum(.cov[[1]][[1]] * .Y(.p))
        }
        (-.f(2 * .h) + 8 * .f(.h) - 8 * .f(-.h) + .f(-2 * .h)) / (12 * .h)
      },
      numeric(1)
    )
    expect_equal(unname(.r$grad[[1]][1, ]), unname(.fd), tolerance = 1e-7)
    invisible(.r)
  }

  .oral <- "
    ka <- exp(tka + eta.ka); cl <- exp(tcl); v <- exp(tv)
    d/dt(depot) <- -ka * depot
    d/dt(cent) <- ka * depot - cl / v * cent
  "
  .p <- c(tka = 0.1, tcl = -1, tv = 1, tF = 0.3, tlag = -1, eta.F = 0.2, eta.lag = 0.1, eta.ka = -0.1)
  .tobs <- c(0.25, 0.5, 1, 2, 4, 8, 12)

  test_that("an eta in the bioavailability of a bolus moves sigma by the contracted F_kl", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)")
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 60, time = 4, cmt = "depot") |> et(.tobs)
    .check(.base, "eta.F", .ev, .p, c("tka", "tcl", "tF", "eta.F"), .tobs)
    # with a lag that has no eta, and the eta of ka (no second-order jump in its direction)
    .base <- paste0(.base, "\nalag(depot) <- exp(tlag)")
    .check(.base, c("eta.F", "eta.ka"), .ev, .p, c("tka", "tF", "tlag", "eta.F", "eta.ka"), .tobs)
  })

  test_that("an eta in the lag of a bolus, repeated doses", {
    .base <- paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag)")
    .ev <- et(amt = 100, cmt = "depot", ii = 6, addl = 1) |> et(.tobs)
    .check(.base, "eta.lag", .ev, .p, c("tka", "tcl", "tlag", "eta.lag"), .tobs)
  })

  test_that("etas in the bioavailability, the lag and the Jacobian column of the dosed compartment", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(.tobs, 6)
    .ev <- et(amt = 100, cmt = "depot") |> et(amt = 40, time = 6, cmt = "depot") |> et(.t)
    .check(
      .base,
      c("eta.F", "eta.lag", "eta.ka"),
      .ev,
      .p,
      c("tka", "tF", "tlag", "eta.F", "eta.lag", "eta.ka"),
      .t
    )
  })

  test_that("a steady-state bolus with etas in the bioavailability and the lag", {
    .base <- paste0(.oral, "\nf(depot) <- expit(tF + eta.F)\nalag(depot) <- exp(tlag + eta.lag)")
    .t <- c(0.35, 0.7, 1.4, 2.2, 4.3, 6.1, 8.3, 11.9, 15.2, 23.2)
    .ev <- et(amt = 100, cmt = "depot", ii = 24, ss = 1) |> et(.t)
    .check(.base, c("eta.F", "eta.lag"), .ev, .p, c("tka", "tF", "tlag", "eta.F", "eta.lag"), .t)
  })

  test_that("a theta lag on a bolus into a Michaelis-Menten compartment, with an eta in f()", {
    .base <- "
      d/dt(cent) <- -exp(tvm) * cent / (exp(tkm) + cent)
      f(cent) <- expit(tF + eta.F)
      alag(cent) <- exp(tlag)
    "
    .pm <- c(tvm = 1.5, tkm = 2, tF = 0.3, tlag = -0.5, eta.F = 0.2)
    .ev <- et(amt = 100, cmt = "cent") |> et(amt = 60, time = 4, cmt = "cent") |> et(.tobs)
    .check(.base, "eta.F", .ev, .pm, c("tvm", "tkm", "tF", "tlag", "eta.F"), .tobs)
  })

  test_that("the uncovered second-order cases say why", {
    .w <- .wn(c("eta.F", "eta.lag"))
    .why <- function(base, dirs = c("eta.F", "eta.lag"), kind = "bolus", covs = character(0)) {
      .rxAdjointDoseTangents(base, dirs, .tan, kind, contracted = .sg, weight = .w, covs = covs)$why
    }
    # no eta in f() or alag(): nothing to add
    expect_null(.why(paste0(.oral, "\nf(depot) <- expit(tF)")))
    expect_identical(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nf(depot) <- expit(tF)"),
        "eta.F",
        .tan,
        contracted = .sg,
        weight = .w
      )$lines,
      character(0)
    )
    # an infusion
    .inf <- "
      d/dt(cent) <- -exp(tcl - tv) * cent
      f(cent) <- exp(tF + eta.F)
    "
    expect_match(.why(.inf, "eta.F", "infusion"), "infusion \\(second order\\)")
    # the first-order jump of the same infusion is still formed
    expect_null(.rxAdjointDoseTangents(.inf, "eta.F", .tan, "infusion")$why)
    # an eta in the lag of a bolus whose Jacobian column times the Jacobian reads a state
    .mm <- "
      d/dt(depot) <- -exp(tka) * depot
      d/dt(cent) <- exp(tka) * depot - exp(tvm) * cent / (exp(tkm) + cent)
      alag(depot) <- exp(tlag + eta.lag)
    "
    expect_match(.why(.mm, "eta.lag"), "moves with the states \\(second order\\)")
    # without a contracted state the first-order jump is formed
    expect_null(.rxAdjointDoseTangents(.mm, "eta.lag", .tan)$why)
    # a bioavailability that reads the time under an eta in the lag
    .tm <- paste0(.oral, "\nf(depot) <- expit(tF + 0.01 * t)\nalag(depot) <- exp(tlag + eta.lag)")
    expect_match(.why(.tm, "eta.lag"), "reads the time")
    # a lag that reads the time (read at the dose record, the copy at arrival)
    expect_match(.why(paste0(.oral, "\nalag(depot) <- exp(tlag + eta.lag + 0.01 * t)"), "eta.lag"), "reads the time")
    # a lag that reads newind (the dose record's, the copy reads the arrival's)
    expect_match(.why(paste0(.oral, "\nalag(depot) <- newind * exp(tlag + eta.lag)"), "eta.lag"), "reads the time")
    # a covariate in the Jacobian column under an eta in the lag; without the lag eta it is taken
    .cv <- sub("ka * depot", "ka * WT * depot", .oral, fixed = TRUE)
    .cv <- paste0(.cv, "\nalag(depot) <- exp(tlag + eta.lag)\nf(depot) <- expit(tF + eta.F)")
    expect_match(.why(.cv, covs = "WT"), "covariate")
    expect_null(.why(.cv, "eta.F", covs = "WT"))
    # a weight named like a symengine constant stays a parameter
    .ew <- .rxAdjointDoseTangents(
      paste0(.oral, "\nf(depot) <- expit(tF + eta.F)"),
      "eta.F",
      .tan,
      contracted = .sg,
      weight = function(k, l) "e"
    )$lines
    expect_match(grep("^f\\(rx_sg_", .ew, value = TRUE), "\\*e$|\\be\\*")
    # a contracted state the caller does not have
    expect_match(
      .rxAdjointDoseTangents(
        paste0(.oral, "\nf(depot) <- expit(tF + eta.F)"),
        "eta.F",
        .tan,
        contracted = function(j) NA_character_,
        weight = .w
      )$why,
      "contracted state"
    )
  })
})
