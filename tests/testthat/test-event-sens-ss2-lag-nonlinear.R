rxTest({
  # A classic EVID 120 (ss = 2) record lands at its lagged time as a whole: on a nonlinear model the forward event
  # sensitivities of a lag that reads an eta take the exact jump f(x-) - f(x+), not the added regimen's -f(x_ss) (#2428)
  .txt <- function(nl, lagCmt = "depot") {
    paste0(
      "param(tka, tcl, tv, eka, ecl)\n",
      "d/dt(depot) = -exp(tka+eka)*depot\n",
      "d/dt(central) = exp(tka+eka)*depot - exp(tcl+ecl-tv)*central",
      if (nl) "*(1 + central/(50 + central))" else "",
      "\nalag(",
      lagCmt,
      ") = exp(-0.3 + eka)\n"
    )
  }
  .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
  .tl <- list(atol = 1e-12, rtol = 1e-12, ssAtol = 1e-12, ssRtol = 1e-12, maxSS = 100000L)
  .ev <- function(rec) {
    .obs <- c(1, 4, 7, 8, 12, 20)
    .d <- rbind(
      data.frame(time = 0, amt = 100, ii = 0, evid = 101),
      rec,
      data.frame(time = .obs, amt = NA, ii = NA, evid = 0)
    )
    .d[order(.d$time, .d$evid == 0), ]
  }
  .bolus <- function(evid) data.frame(time = 6, amt = 50, ii = 12, evid = evid)
  # a classic ss = 2 infusion into central: its start and stop records
  .inf <- data.frame(time = c(5, 7), amt = c(30, -30), ii = c(12, 0), evid = 10220)
  .check <- function(nl, rec, lagCmt = "depot") {
    .fw <- rxode2(.txt(nl, lagCmt), calcSens = c("eka", "ecl"))
    .pl <- rxode2(.txt(nl, lagCmt))
    .d <- .ev(rec)
    .s <- as.data.frame(do.call(
      rxSolve,
      c(list(.fw, .p, .d, atolSens = 1e-12, rtolSens = 1e-12, ssAtolSens = 1e-12, ssRtolSens = 1e-12), .tl)
    ))
    .f <- function(q) as.matrix(as.data.frame(do.call(rxSolve, c(list(.pl, q, .d), .tl)))[, c("depot", "central")])
    for (.e in c("eka", "ecl")) {
      .a <- .p
      .b <- .p
      .a[.e] <- .a[.e] + 1e-4
      .b[.e] <- .b[.e] - 1e-4
      .fd <- (.f(.a) - .f(.b)) / 2e-4
      .fs <- as.matrix(.s[, paste0("rx__sens_", c("depot", "central"), "_BY_", .e, "__")])
      expect_lt(max(abs(.fs - .fd)) / max(abs(.fd)), 1e-6)
    }
  }

  test_that("forward event sensitivities after a lagged classic ss = 2 bolus on a nonlinear model (#2428)", {
    .check(TRUE, .bolus(120))
    .check(FALSE, .bolus(120))
    .check(TRUE, .bolus(110))
  })

  test_that("forward event sensitivities after a lagged classic ss = 2 infusion on a nonlinear model (#2428)", {
    .check(TRUE, .inf, "central")
    .check(FALSE, .inf, "central")
  })

  test_that("a lagged classic ss = 2 record that ends a running infusion (#2428)", {
    # the record cancels the infusion at its lagged time: that rate change takes the lag term too
    .run <- data.frame(time = c(0, 10, 6), amt = c(10, -10, 50), ii = c(0, 0, 12), evid = c(10201, 10201, 120))
    .check(TRUE, .run)
    .check(FALSE, .run)
    # and a lagged ss = 2 infusion that ends one in the same compartment
    .run2 <- rbind(.run[1:2, ], .inf)
    .check(TRUE, .run2, "central")
  })

  # second order: the record's lag term differentiated again, including its moving-time part
  .check2 <- function(nl, rec, lagCmt = "depot") {
    .fw <- rxode2(.txt(nl, lagCmt), calcSens = c("eka", "ecl"), calcSens2 = c("eka", "ecl"))
    .pl <- rxode2(.txt(nl, lagCmt))
    .d <- .ev(rec)
    .s <- as.data.frame(do.call(
      rxSolve,
      c(list(.fw, .p, .d, atolSens = 1e-12, rtolSens = 1e-12, ssAtolSens = 1e-12, ssRtolSens = 1e-12), .tl)
    ))
    .f <- function(q) as.matrix(as.data.frame(do.call(rxSolve, c(list(.pl, q, .d), .tl)))[, c("depot", "central")])
    .sh <- function(a, da, b, db) {
      .q <- .p
      .q[a] <- .q[a] + da
      .q[b] <- .q[b] + db
      .q
    }
    for (.ab in list(c("eka", "eka"), c("eka", "ecl"), c("ecl", "ecl"))) {
      .a <- .ab[1]
      .b <- .ab[2]
      .d2 <- function(h) {
        (.f(.sh(.a, h, .b, h)) - .f(.sh(.a, h, .b, -h)) - .f(.sh(.a, -h, .b, h)) + .f(.sh(.a, -h, .b, -h))) / (4 * h^2)
      }
      .fd <- (4 * .d2(5e-4) - .d2(1e-3)) / 3
      .nm <- paste0("rx__sens_", c("depot", "central"), "_BY_", .a, "_BY_", .b, "__")
      if (!all(.nm %in% names(.s))) {
        .nm <- paste0("rx__sens_", c("depot", "central"), "_BY_", .b, "_BY_", .a, "__")
      }
      .fs <- as.matrix(.s[, .nm])
      expect_lt(max(abs(.fs - .fd)) / max(abs(.fd)), 1e-5)
    }
  }

  test_that("second-order forward event sensitivities after a lagged classic ss = 2 record (#2428)", {
    .check2(TRUE, .bolus(120))
    .check2(TRUE, .inf, "central")
    .check2(FALSE, .bolus(120))
  })

  # third order: central differences of the second-order sensitivities (#2444)
  .check3 <- function(nl, rec, lagCmt = "depot") {
    .cs <- c("eka", "ecl")
    .m3 <- rxode2(.txt(nl, lagCmt), calcSens = .cs, calcSens2 = .cs, calcSens3 = .cs)
    .m2 <- rxode2(.txt(nl, lagCmt), calcSens = .cs, calcSens2 = .cs)
    .d <- .ev(rec)
    .tl3 <- c(.tl, list(atolSens = 1e-12, rtolSens = 1e-12, ssAtolSens = 1e-12, ssRtolSens = 1e-12))
    .s3 <- as.data.frame(do.call(rxSolve, c(list(.m3, .p, .d), .tl3)))
    .s2 <- function(q) as.data.frame(do.call(rxSolve, c(list(.m2, q, .d), .tl3)))
    .nm3 <- grep("^rx__sens_.*_BY_.*_BY_.*_BY_", names(.s3), value = TRUE)
    .fd <- vapply(
      .nm3,
      function(.n) {
        .v <- strsplit(sub("__$", "", sub("^rx__sens_", "", .n)), "_BY_")[[1]]
        .n2 <- paste0("rx__sens_", .v[1], "_BY_", .v[3], "_BY_", .v[4], "__")
        if (!.n2 %in% names(.s3)) {
          .n2 <- paste0("rx__sens_", .v[1], "_BY_", .v[4], "_BY_", .v[3], "__")
        }
        .a <- .p
        .b <- .p
        .a[.v[2]] <- .a[.v[2]] + 1e-4
        .b[.v[2]] <- .b[.v[2]] - 1e-4
        (.s2(.a)[[.n2]] - .s2(.b)[[.n2]]) / 2e-4
      },
      numeric(nrow(.s3))
    )
    expect_lt(max(abs(as.matrix(.s3[, .nm3]) - .fd)) / max(abs(.fd)), 1e-5)
  }

  test_that("third-order forward event sensitivities after a lagged classic ss = 2 record (#2444)", {
    .check3(TRUE, .bolus(120))
    .check3(TRUE, .inf, "central")
    .check3(TRUE, data.frame(time = c(0, 10, 6), amt = c(10, -10, 50), ii = c(0, 0, 12), evid = c(10201, 10201, 120)))
    .check3(FALSE, .bolus(120))
  })
})
