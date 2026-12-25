rxTest({
  # linCmtB(which1 = -16): d (output) / d (f(), alag(), rate(), dur()) of a linCmt() compartment, against central
  # differences; which2 = (4 * compartment + kind) * 8 + output, kind in that order, output 7: the concentration
  .capable <- function() {
    .f <- get0(".linCmtCapabilities", envir = asNamespace("rxode2lincmt"), inherits = FALSE)
    is.function(.f) && "doseSens" %in% .f()
  }
  .par <- c(
    ka = 1.2,
    cl = 0.37,
    v = 2.7,
    q = 0.4,
    vp = 3,
    q2 = 0.15,
    vp2 = 5,
    tf = -0.3,
    tlag = -0.7,
    trate = log(40),
    tdur = 0.6
  )
  .kinds <- c(f = 0, lag = 1, rate = 2, dur = 3)
  .model <- function(ncmt, cmt, kinds, by = "") {
    .q <- if (cmt == "depot") 0 else 1
    .call <- function(w1, w2) {
      sprintf(
        "linCmtB(rx__PTR__, t, 0, %d, 1, %d, %d, 1, cl, v, %s, ka)",
        ncmt,
        w1,
        w2,
        c("0, 0, 0, 0", "q, vp, 0, 0", "q, vp, q2, vp2")[ncmt]
      )
    }
    .fun <- c(f = "f", lag = "alag", rate = "rate", dur = "dur")
    rxode2(paste(
      c(
        paste0("cp <- ", .call(-1, -1)),
        sprintf("%s(%s) <- exp(t%s)%s", .fun[kinds], cmt, kinds, ifelse(kinds == "lag", "", by)),
        vapply(
          kinds,
          function(k) {
            # the parameters are exp(t), so d / dt is the derivative in the logarithm; that of the lag needs its value
            .by <- if (k == "lag") "exp(tlag) * " else ""
            paste0("s_", k, " <- ", .by, .call(-16, (4 * .q + .kinds[[k]]) * 8 + 7))
          },
          ""
        )
      ),
      collapse = "\n"
    ))
  }
  .obs <- c(0.25, 0.9, 1.3, 2.45, 3.1, 4.7, 6.3, 7.6, 9.1, 12.3)
  # the largest difference to a five-point difference, relative to the largest derivative or 1 % of the concentration
  .err <- function(m, ev, kinds) {
    .run <- function(p) {
      as.data.frame(rxSolve(
        m,
        p,
        if (inherits(ev, "rxEt")) et(ev, .obs) else ev,
        returnType = "data.frame",
        cores = 1L,
        ssAtol = 1e-12,
        ssRtol = 1e-12,
        maxSS = 100000L
      ))
    }
    .z <- .run(.par)
    max(vapply(
      kinds,
      function(k) {
        .n <- paste0("t", k)
        .at <- function(d) {
          .p <- .par
          .p[.n] <- .p[.n] + d
          .run(.p)$cp
        }
        .h <- 1e-3
        .fd <- (-.at(2 * .h) + 8 * .at(.h) - 8 * .at(-.h) + .at(-2 * .h)) / (12 * .h)
        max(abs(.z[[paste0("s_", k)]] - .fd)) / max(abs(.fd), 0.01 * abs(.z$cp))
      },
      0
    ))
  }
  .fl <- c("f", "lag")
  .cases <- function(cmt) {
    .d <- function(...) et(..., cmt = cmt)
    list(
      "bolus" = list(.fl, .d(amt = 100) |> et(amt = 60, time = 5, cmt = cmt)),
      "infusion by rate" = list(.fl, .d(amt = 100, rate = 40) |> et(amt = 60, time = 5, rate = 35, cmt = cmt)),
      "infusion by duration" = list(.fl, .d(amt = 100, dur = 2) |> et(amt = 60, time = 5, dur = 1.5, cmt = cmt)),
      "overlapping infusions" = list(.fl, .d(amt = 100, rate = 40) |> et(amt = 60, time = 1, rate = 35, cmt = cmt)),
      "rate()" = list(c(.fl, "rate"), .d(amt = 100, rate = -1) |> et(amt = 60, time = 5, rate = -1, cmt = cmt)),
      "dur()" = list(c(.fl, "dur"), .d(amt = 100, rate = -2) |> et(amt = 60, time = 5, rate = -2, cmt = cmt)),
      "replace" = list(.fl, .d(amt = 100) |> et(amt = 30, time = 3.5, evid = 5, cmt = cmt)),
      "multiply" = list(.fl, .d(amt = 100) |> et(amt = 0.5, time = 3.5, evid = 6, cmt = cmt)),
      "reset in an infusion" = list(
        .fl,
        .d(amt = 100, rate = 20) |> et(time = 3.5, evid = 3) |> et(amt = 60, time = 5, cmt = cmt)
      ),
      "ss = 1 bolus" = list(.fl, .d(amt = 100, ii = 6, ss = 1)),
      "ss = 1 infusion, then a dose" = list(
        .fl,
        .d(amt = 100, rate = 40, ii = 6, ss = 1) |> et(amt = 60, time = 5, cmt = cmt)
      ),
      "ss = 1 infusion longer than ii" = list(.fl, .d(amt = 100, rate = 12, ii = 6, ss = 1)),
      "ss = 1 infusion as long as ii" = list(.fl, .d(amt = 100, dur = 6, ii = 6, ss = 1)),
      "ss = 1 dur() longer than ii" = list(c(.fl, "dur"), .d(amt = 100, rate = -2, ii = 1.2, ss = 1)),
      "ss = 2 bolus" = list(.fl, .d(amt = 50) |> et(amt = 100, ii = 6, ss = 2, time = 3, cmt = cmt)),
      "ss = 2 infusion" = list(.fl, .d(amt = 50) |> et(amt = 100, rate = 40, ii = 6, ss = 2, time = 3, cmt = cmt)),
      "constant infusion" = list(.fl, .d(amt = 0, rate = 20, ss = 1))
    )
  }

  test_that("linCmtB(-16) is the derivative in f(), alag(), rate() and dur() at every kind of dosing record", {
    skip_if_not(.capable())
    for (.shape in list(list(1, "central"), list(2, "depot"), list(3, "central"))) {
      .cs <- .cases(.shape[[2]])
      .mod <- list()
      for (.n in names(.cs)) {
        .k <- .cs[[.n]][[1]]
        .key <- paste(.k, collapse = "")
        if (is.null(.mod[[.key]])) {
          .mod[[.key]] <- .model(.shape[[1]], .shape[[2]], .k)
        }
        expect_lt(.err(.mod[[.key]], .cs[[.n]][[2]], .k), 1e-8, label = paste(.shape[[1]], .shape[[2]], .n))
      }
    }
  })

  test_that("linCmtB(-16) follows an f(), rate() or dur() that a covariate changes between the doses by a factor", {
    skip_if_not(.capable())
    .cs <- list(
      "f() of a bolus" = list("f", 0),
      "f() of overlapping infusions by rate" = list("f", 20),
      "rate()" = list(c("f", "rate"), -1),
      "dur()" = list(c("f", "dur"), -2)
    )
    for (.n in names(.cs)) {
      .k <- .cs[[.n]][[1]]
      .m <- .model(2, "central", .k, " * w")
      .ev <- data.frame(
        id = 1,
        time = c(0, 2, 6),
        amt = c(100, 60, 80),
        rate = .cs[[.n]][[2]],
        evid = 1,
        cmt = "central"
      )
      .ob <- data.frame(id = 1, time = .obs, amt = 0, rate = 0, evid = 0, cmt = "central")
      .ev <- rbind(.ev, .ob)
      .ev <- .ev[order(.ev$time), ]
      .ev$w <- ifelse(.ev$time < 2, 1, ifelse(.ev$time < 6, 1.6, 0.7))
      expect_lt(.err(.m, .ev, .k), 1e-8, label = .n)
    }
  })

  test_that("linCmtB(-16) of a parameter that is not modeled is NA", {
    skip_if_not(.capable())
    m <- rxode2(paste0(
      "cp <- linCmtB(rx__PTR__, t, 0, 1, 1, -1, -1, 1, cl, v, 0, 0, 0, 0, ka)\nf(central) <- exp(tf)\n",
      "s <- linCmtB(rx__PTR__, t, 0, 1, 1, -16, 47, 1, cl, v, 0, 0, 0, 0, ka)"
    ))
    s <- rxSolve(m, .par, et(amt = 100, cmt = "central") |> et(.obs), returnType = "data.frame", cores = 1L)
    expect_true(all(is.na(s$s)))
  })
})
