rxTest({
  test_that("lag()/lead()/first()/last() count data records, not records rxode2 adds", {
    obs <- c(0.5, 1.3, 2.5, 6, 6.3, 7.7, 9)
    body <- "
      l1 <- lag(wt, 1)
      l2 <- lag(wt, 2)
      n1 <- lead(wt, 1)
      n2 <- lead(wt, 2)
      fi <- first(wt)
      la <- last(wt)
      tl <- lag(t, 1)
      s <- diff(wt) / diff(t)
      d/dt(central) <- -0.1 * central
    "
    run <- function(extra = "", rate = 0, addl = 0, turnOn = FALSE, ...) {
      d <- data.frame(
        id = 1,
        time = c(obs[1], 1, obs[-1]),
        evid = c(0, 1, rep(0, 6)),
        amt = c(0, 10, rep(0, 6)),
        rate = c(0, rate, rep(0, 6)),
        addl = c(0, addl, rep(0, 6)),
        ii = c(0, 3.2 * (addl > 0), rep(0, 6)),
        cmt = "central"
      )
      if (turnOn) {
        d$evid[2] <- 2
        d$amt[2] <- 0
      }
      d$wt <- 100 + d$time
      d2 <- d
      d2$id <- 2
      d2$wt <- d2$wt + 100
      m <- rxode2(paste(extra, body))
      r <- as.data.frame(rxSolve(m, NULL, rbind(d, d2), returnType = "data.frame", ...))
      r <- r[r$time %in% obs, c("l1", "l2", "n1", "n2", "fi", "la", "tl", "s")] # mtime() adds a row
      rownames(r) <- NULL
      r
    }
    one <- data.frame(
      l1 = c(NA, 101, 101.3, 102.5, 106, 106.3, 107.7),
      l2 = c(NA, 100.5, 101, 101.3, 102.5, 106, 106.3),
      n1 = c(101, 102.5, 106, 106.3, 107.7, 109, NA),
      n2 = c(101.3, 106, 106.3, 107.7, 109, NA, NA),
      fi = 100.5,
      la = 109,
      tl = c(NA, 1, 1.3, 2.5, 6, 6.3, 7.7),
      s = c(NA, 1, 1, 1, 1, 1, 1)
    )
    two <- one
    for (v in c("l1", "l2", "n1", "n2", "fi", "la")) {
      two[[v]] <- two[[v]] + 100
    }
    ref <- rbind(one, two)
    expect_equal(run(), ref) # bolus: no added record
    expect_equal(run(rate = 10 / 3.212), ref) # infusion stop at 4.212
    expect_equal(run("rate(central) <- 10 / 3.212", rate = -1), ref)
    expect_equal(run("dur(central) <- 3.212", rate = -2), ref)
    expect_equal(run(addl = 1), ref) # addl repeat at 4.2
    expect_equal(run(addl = 1, addlKeepsCov = TRUE), ref)
    expect_equal(run("mtime(mt) <- 4.5"), ref)
    expect_equal(run("alag(central) <- 0.8"), ref)
    expect_equal(run(turnOn = TRUE), ref)
  })

  test_that("a translated table solves to the same values when it is translated again", {
    # nlmixr2est keeps such a table and translates it for every solve
    d <- data.frame(
      id = rep(1:3, each = 6),
      time = c(0.5, 1, 2.5, 6, 7.7, 9),
      evid = c(0, 1, 0, 0, 2, 0),
      amt = c(0, 10, 0, 0, 0, 0),
      addl = c(0, 1, 0, 0, 0, 0),
      ii = c(0, 4, 0, 0, 0, 0)
    )
    d$wt <- 100 * d$id + d$time
    d$wt[c(4, 9)] <- NA
    vars <- c("l1", "l2", "n1", "fi", "la", "tl", "s")
    for (extra in c("", "mtime(mt) <- 4.5", "alag(central) <- 0.8", "dur(central) <- 1.2")) {
      m <- rxode2(paste(
        extra,
        "
        l1 <- lag(wt, 1)
        l2 <- lag(wt, 2)
        n1 <- lead(wt, 1)
        fi <- first(wt)
        la <- last(wt)
        tl <- lag(t, 1)
        s <- diff(wt)
        d/dt(central) <- -0.1 * central
        "
      ))
      for (rate in if (grepl("dur", extra)) -2 else c(0, 10 / 1.2)) {
        d$rate <- ifelse(d$evid == 1, rate, 0)
        for (keep in c(FALSE, TRUE)) {
          tab <- as.data.frame(etTrans(d, m, addlKeepsCov = keep))
          expect_true(".rxAdded" %in% names(tab))
          tab <- tab[tab$EVID < 10 | tab$EVID > 99, ] # mtime() is added again
          one <- rxSolve(m, NULL, d, addlKeepsCov = keep, returnType = "data.frame")
          two <- rxSolve(m, NULL, tab, addlKeepsCov = keep, returnType = "data.frame")
          expect_equal(two[two$time %in% d$time, vars], one[one$time %in% d$time, vars], ignore_attr = TRUE)
        }
      }
    }
  })

  test_that("the row of an evid = 2 record with a compartment reads the record before it", {
    d <- data.frame(time = c(0, 1, 2, 3), evid = c(1, 0, 2, 0), amt = c(1, 0, 0, 0), cmt = 1, wt = 1:4)
    m <- rxode2("l1 <- lag(wt)\nn1 <- lead(wt)\nd/dt(central) <- -0.1 * central")
    tab <- as.data.frame(etTrans(d, m))
    for (x in list(d, tab)) {
      r <- rxSolve(m, NULL, x, returnType = "data.frame")
      expect_equal(r$l1, 1:3)
      expect_equal(r$n1, c(3, 4, NA))
    }
  })

  test_that("the evid = 9 record of a table without marks is not a data record", {
    # translated for a model without lag(), or stored by an older version
    d <- data.frame(time = c(0.5, 1, 2.5), evid = c(0, 1, 0), amt = c(0, 10, 0), wt = c(100.5, 101, 102.5))
    et <- etTrans(d, rxode2("d/dt(central) <- -wt * central"))
    tab <- as.data.frame(et)
    expect_true(9 %in% tab$EVID)
    expect_false(".rxAdded" %in% names(tab))
    m <- rxode2("f <- first(wt)\nl1 <- lag(wt)\ntl <- lag(t)\nd/dt(central) <- -0.1 * central")
    for (x in list(d, et, tab)) {
      r <- rxSolve(m, NULL, x, returnType = "data.frame")
      expect_equal(r$f, c(100.5, 100.5))
      expect_equal(r$l1, c(NA, 101))
      expect_equal(r$tl, c(NA, 1))
    }
  })

  test_that("a data column named rxAdded is an ordinary column", {
    d <- data.frame(time = 1:3, evid = 0, wt = c(10, 20, 30), rxAdded = 1)
    m <- rxode2("l1 <- lag(wt)\nr1 <- lag(rxAdded)\nd/dt(central) <- -0.1 * central")
    r <- rxSolve(m, NULL, d, returnType = "data.frame")
    expect_equal(r$l1, c(NA, 10, 20))
    expect_equal(r$r1, c(NA, 1, 1))
  })

  test_that("lag() of a calculated variable on an evid = 2 row with a compartment", {
    m <- rxode2("
      kw <- wt / 70
      l1 <- lag(kw)
      l0 <- lag0(kw)
      d1 <- diff(kw)
      n <- lag0(n) + 1
      ll <- lag(l1)
      d/dt(central) <- -0.1 * central
    ")
    vars <- c("kw", "l1", "l0", "d1", "n", "ll")
    d <- data.frame(
      time = 0:5,
      evid = c(1, 0, 2, 0, 2, 0),
      amt = c(10, 0, 0, 0, 0, 0),
      wt = 70 * c(1, 3, 6, 10, 15, 21)
    )
    withCmt <- d
    withCmt$cmt <- 1
    kw <- d$wt / 70
    ref <- data.frame(kw, l1 = c(NA, kw[-6]), l0 = c(0, kw[-6]), d1 = c(NA, diff(kw)), n = 1:6, ll = c(NA, NA, kw[1:4]))
    for (x in list(d, withCmt, as.data.frame(etTrans(withCmt, m)))) {
      all <- rxSolve(m, NULL, x, addDosing = TRUE, returnType = "data.frame")
      expect_equal(all[, vars], ref, ignore_attr = TRUE)
      obs <- rxSolve(m, NULL, x, returnType = "data.frame")
      expect_equal(obs[, vars], ref[-1, ], ignore_attr = TRUE)
    }
    many <- do.call(rbind, lapply(1:20, function(i) transform(withCmt, id = i, wt = wt * i)))
    one <- rxSolve(m, NULL, many, cores = 1, returnType = "data.frame")
    expect_equal(one$l1, rep(ref$l1[-1], 20) * rep(1:20, each = 5))
    expect_equal(rxSolve(m, NULL, many, cores = 2, returnType = "data.frame"), one)
  })

  test_that("d/dt() reads the lag of a lagged variable once per evid = 2 row", {
    m <- rxode2("
      kw <- wt / 70
      l <- lag0(kw)
      n <- lag0(n) + 1
      d/dt(a) <- lag0(l)
      d/dt(b) <- lag0(n)
    ")
    d <- data.frame(
      time = 0:5,
      evid = c(1, 0, 2, 0, 2, 0),
      amt = c(10, 0, 0, 0, 0, 0),
      wt = 70 * (1:6)
    )
    withCmt <- d
    withCmt$cmt <- 1
    # one-step methods: a multistep solver steps past the jump of lag() at a record
    for (method in c("dop853", "rk4")) {
      one <- rxSolve(m, NULL, d, method = method, returnType = "data.frame")
      two <- rxSolve(m, NULL, withCmt, method = method, returnType = "data.frame")
      expect_equal(two, one, tolerance = 1e-5)
      expect_equal(two$a, c(10, 11, 13, 16, 20), tolerance = 1e-5)
      expect_equal(two$b, c(1, 3, 6, 10, 15), tolerance = 1e-5)
    }
  })

  test_that("a table translated with allTimeVar = TRUE keeps the marks", {
    m <- rxode2("l <- lag0(wt, 1)\nd/dt(central) <- -0.1 * central")
    d <- data.frame(
      id = 1,
      time = c(0.5, 1, 1.3, 2.5, 6, 6.3),
      evid = c(0, 1, 0, 0, 0, 0),
      amt = c(0, 10, 0, 0, 0, 0),
      rate = c(0, 10 / 3.212, 0, 0, 0, 0)
    )
    d$wt <- 100 + d$time
    for (x in list(d, etTrans(d, m), etTrans(d, m, allTimeVar = TRUE))) {
      expect_equal(rxSolve(m, NULL, x)$l, c(0, 101, 101.3, 102.5, 106))
    }
  })

  test_that("a row bound to a translated table is not a data record", {
    m <- rxode2("l1 <- lag(wt, 1)\nd/dt(central) <- -0.1 * central")
    d <- data.frame(id = 1, time = c(1, 2, 4), evid = 0, amt = 0, wt = c(10, 20, 40))
    tab <- as.data.frame(etTrans(d, m))
    more <- tab[2, ]
    more$TIME <- 3
    more$EVID <- 2
    more$.rxAdded <- NA
    tab <- rbind(tab, more)
    r <- rxSolve(m, NULL, tab[order(tab$TIME), ], returnType = "data.frame")
    expect_equal(r$l1[r$time != 3], c(NA, 10, 20))
  })

  test_that("only a model that reads another data record marks the records", {
    d <- data.frame(time = c(0, 1, 6), evid = c(0, 1, 0), amt = c(0, 10, 0), rate = c(0, 5, 0), wt = 1:3)
    marks <- function(txt) attr(etTrans(d, rxode2(txt)), "rxNotData", exact = TRUE)
    expect_null(marks("d/dt(central) <- -wt * central"))
    expect_null(marks("a <- wt\nb <- lag(a)\nd/dt(central) <- -wt * central"))
    expect_false(".rxAdded" %in% names(as.data.frame(etTrans(d, rxode2("d/dt(central) <- -wt * central")))))
    for (txt in c("lag(wt)", "lead(wt, 2)", "diff(wt)", "first(wt)", "last(wt)", "lag(t)", "lag0(wt)")) {
      expect_length(marks(paste0("a <- ", txt, "\nd/dt(central) <- -central")), 1L)
    }
  })

  test_that("a constant covariate counts data records too", {
    d <- data.frame(time = c(1, 2, 3), evid = 0, wt = 70)
    m <- rxode2("mtime(mt) <- 0.5\nl <- lag(wt)\nd/dt(central) <- -0.1 * central")
    r <- rxSolve(m, NULL, d, returnType = "data.frame")
    expect_equal(r$l[r$time %in% d$time], c(NA, 70, 70))
  })

  test_that("a data record with a missing covariate still counts", {
    d <- data.frame(time = 0:5, evid = 0, wt = c(70, 71, NA, 73, 74, 75))
    m <- rxode2("
      l2 <- lag(wt, 2)
      l3 <- lag(wt, 3)
      n2 <- lead(wt, 2)
      d/dt(central) <- -0.1 * central
    ")
    r <- as.data.frame(rxSolve(m, NULL, d))
    expect_equal(r$l2, c(NA, NA, 70, 71, NA, 73))
    expect_equal(r$l3, c(NA, NA, NA, 70, 71, NA))
    expect_equal(r$n2, c(NA, 73, 74, 75, NA, NA))
  })

  test_that("lead() in d/dt() reads the record that ends the interval", {
    m <- rxode2("
      n1 <- lead(wt, 1)
      d/dt(central) <- -0.1 * central
      d/dt(auc) <- lead0(wt, 1)
    ")
    d <- data.frame(time = c(0, 1, 2.5, 6, 7), evid = c(0, 1, 0, 0, 0), amt = c(0, 10, 0, 0, 0))
    d$wt <- 100 + d$time
    bolus <- rxSolve(m, NULL, d, method = "dop853", returnType = "data.frame")
    d$rate <- c(0, 10 / 3.212, 0, 0, 0)
    inf <- rxSolve(m, NULL, d, method = "dop853", returnType = "data.frame")
    expect_equal(inf$auc, bolus$auc, tolerance = 1e-6)
  })
})

rxTest({
  test_that("a lagged dose stays at its data time when a translated table is translated again", {
    m <- rxode2("
      alag(central) <- 0.8
      tl <- lag(t)
      d/dt(central) <- -0.1 * central
    ")
    mw <- rxode2("
      alag(central) <- 0.8
      tl <- lag(t)
      wl <- lag(wt)
      d/dt(central) <- -0.1 * central
    ")
    d <- data.frame(id = 1, time = c(0.5, 1, 1.3, 2.5), evid = c(0, 1, 0, 0), amt = c(0, 10, 0, 0))
    # no covariate, a covariate on every row, none on the dose row
    for (wt in list(NULL, c(10, 20, 30, 40), c(10, NA, 30, 40))) {
      d$wt <- wt
      mod <- if (is.null(wt)) m else mw
      tab <- as.data.frame(etTrans(d, mod))
      # also with the evid 8 record ahead of its dose
      i <- which(tab$EVID == 8)
      swap <- tab
      swap[c(i - 1L, i), ] <- tab[c(i, i - 1L), ]
      for (x in list(d, tab, swap)) {
        r <- rxSolve(mod, NULL, x, returnType = "data.frame")
        expect_equal(r$tl, c(NA, 1, 1.3))
        if (!is.null(wt)) expect_equal(r$wl, c(NA, wt[2], wt[3]))
      }
    }
  })

  test_that("a model with lag() cannot use .rxAdded as a covariate", {
    m <- rxode2("
      l1 <- lag(wt)
      d/dt(a) <- -.rxAdded * a
    ")
    d <- data.frame(id = 1, time = 1:3, evid = 0, wt = c(10, 20, 30), .rxAdded = c(0.1, 0.2, 0.3))
    expect_error(etTrans(d, m), "rxAdded")
  })
})
