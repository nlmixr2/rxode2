rxTest({
  test_that("lag()/diff() of an lhs variable return the previous record value", {
    f <- function() {
      ini({tcl <- 1})
      model({
        cl <- exp(tcl)
        myr <- cl * time
        plag <- lag(myr, 1)
        plag1 <- lag(myr)
        pdiff <- diff(myr, 1)
        y <- plag
      })
    }
    ui <- rxode2(f)
    r <- rxSolve(ui, et(c(0, 2, 5, 9)), returnType = "data.frame")
    # previous record's myr, NA on the first record
    expect_equal(r$plag, c(NA, r$myr[1:3]))
    expect_equal(r$plag1, c(NA, r$myr[1:3]))
    # diff = current - previous
    expect_equal(r$pdiff, c(NA, diff(r$myr)))
  })

  test_that("lag()/diff() reset per individual", {
    f <- function() {
      ini({tcl <- 1})
      model({
        cl <- exp(tcl)
        myr <- cl * time
        plag <- lag(myr, 1)
        y <- plag
      })
    }
    ui <- rxode2(f)
    ev <- et(c(0, 2, 5)) %>% et(id = 1:2)
    r <- rxSolve(ui, ev, returnType = "data.frame")
    # each individual starts with NA (no carry-over across subjects)
    expect_true(all(is.na(r$plag[r$time == 0])))
    for (.id in unique(r$id)) {
      .s <- r[r$id == .id, ]
      expect_equal(.s$plag, c(NA, .s$myr[1:2]))
    }
  })

  test_that("lag() of a computed lhs survives the estimation (symengine) path", {
    f <- function() {
      ini({tcl <- 1; add.sd <- 0.5})
      model({
        cl <- exp(tcl)
        myr <- cl * time
        p <- lag(myr, 1)
        cp <- cl + p
        cp ~ add(add.sd)
      })
    }
    ui <- rxode2(f)
    # the pruned/symengine estimation model must still contain the lag
    expect_error(ui$symengineModelPrune, NA)
  })

  test_that("lag(x, k)/diff(x, k) with k > 1 of an lhs variable (#2775)", {
    m <- rxode2(paste(
      "v=t^2",
      "a=lag(v,3)",
      "b=lag(v,1)",
      "c=diff(v,2)",
      "d=lag0(v,2)",
      "e=diff0(v,3)",
      "f=lag(v,0)",
      "g=lead(v,-2)",
      sep = "\n"
    ))
    # the helper slots come after every variable of the model
    expect_equal(rxLhs(m), c("v", "a", "b", "c", "d", "e", "f", "g", "rx_hist1_v", "rx_hist2_v"))
    expect_false(grepl("rx_hist", rxNorm(m), fixed = TRUE))
    r <- rxSolve(m, et(1:6) |> et(id = 1:3), returnType = "data.frame")
    .v <- (1:6)^2
    for (.id in 1:3) {
      .s <- r[r$id == .id, ]
      expect_equal(.s$a, c(NA, NA, NA, .v[1:3]))
      expect_equal(.s$b, c(NA, .v[1:5]))
      expect_equal(.s$c, c(NA, NA, diff(.v, 2)))
      expect_equal(.s$d, c(0, 0, .v[1:4]))
      expect_equal(.s$e, c(.v[1:3], diff(.v, 3)))
      expect_equal(.s$f, .v)
      expect_equal(.s$g, c(NA, NA, .v[1:4]))
    }
  })

  test_that("lag(x, k) of an lhs is k nested lag(x, 1), with doses too (#2775)", {
    m <- rxode2(paste(
      "d/dt(central) = -0.1*central",
      "cp = central/10",
      "a = lag(cp, 3)",
      "l1 = lag(cp)",
      "l2 = lag(l1)",
      "l3 = lag(l2)",
      "b = 0.5*lag0(b, 2) + 1",
      sep = "\n"
    ))
    e <- et(amt = 100, ii = 3, addl = 2) |> et(0:8)
    for (.dosing in c(FALSE, TRUE)) {
      r <- rxSolve(m, e, returnType = "data.frame", addDosing = .dosing)
      expect_equal(r$a, r$l3)
      expect_true(any(!is.na(r$a)))
    }
    r <- rxSolve(m, et(1:6), returnType = "data.frame")
    expect_equal(r$b, c(1, 1, 1.5, 1.5, 1.75, 1.75))
  })

  test_that("the lag helper columns are not in a ui model's output (#2775)", {
    f <- function() {
      ini({
        k <- 2
      })
      model({
        v <- k * t^2
        a <- diff(v, 3)
      })
    }
    r <- rxSolve(f, et(1:5), returnType = "data.frame")
    expect_equal(names(r), c("time", "v", "a"))
    expect_equal(r$a, c(NA, NA, NA, 30, 42))
  })

  test_that("unsupported lags of an lhs variable are syntax errors (#2775)", {
    expect_error(rxode2("v=t;a=lag(v,1001)"), "syntax errors")
    expect_error(rxode2("rx_hist1_v=3;v=t;a=lag(v,2)"), "syntax errors")
    expect_error(rxode2("v=t;a=lead(v,2)"), "syntax errors")
  })

  test_that("a variable may lag itself (first-order recurrence)", {
    # b = phi*lag0(b, 1) + 1 is a legal recurrence: lag0() reads the PREVIOUS
    # record's stored value, not the current uninitialized one.
    f <- function() {
      ini({phi <- 0.5})
      model({
        b <- phi * lag0(b, 1) + 1
        y <- b
      })
    }
    ui <- rxode2(f)
    r <- rxSolve(ui, et(1:6), returnType = "data.frame")
    # b_1 = 1 (lag0 = 0 on first record); b_i = 0.5*b_{i-1} + 1
    .expect <- Reduce(function(prev, .) 0.5 * prev + 1, seq_len(5), accumulate = TRUE, 1)
    expect_equal(r$y, .expect)
  })

  test_that("self-lag resets per individual", {
    f <- function() {
      ini({phi <- 0.5})
      model({b <- phi * lag0(b, 1) + 1; y <- b})
    }
    ui <- rxode2(f)
    r <- rxSolve(ui, et(1:3) %>% et(id = 1:2), returnType = "data.frame")
    for (.id in unique(r$id)) {
      expect_equal(r$y[r$id == .id], c(1, 1.5, 1.75))
    }
  })

  test_that("a non-lag self-reference is still treated as a parameter", {
    # b = b*2 (no lag) reads the current value -> b is a required input param,
    # NOT a recurrence; must not be silently turned into a self-lag.
    f <- function() {
      ini({tcl <- 1})
      model({cl <- exp(tcl); b <- b * 2; y <- b})
    }
    ui <- rxode2(f)
    expect_true("b" %in% ui$mv0$params)
  })

  test_that("lag()/diff() of a time-varying covariate return the previous value", {
    f <- function() {
      ini({tcl <- 1})
      model({
        cl <- exp(tcl)
        pw <- lag(WT, 1)
        dw <- diff(WT, 1)
        y <- cl + WT
      })
    }
    ui <- rxode2(f)
    ev <- et(c(0, 2, 5, 9))
    ev$WT <- c(70, 72, 75, 80)
    r <- rxSolve(ui, ev, returnType = "data.frame")
    expect_equal(r$pw, c(NA, 70, 72, 75))
    expect_equal(r$dw, c(NA, 2, 3, 5))
  })

  test_that("lag()/diff()/lead() of time use the record times (#1434)", {
    m <- rxode2({
      d/dt(a) <- -0.1 * a
      l1 <- lag(time)
      l2 <- lag(t)
      l3 <- lag(time, 2)
      l0 <- lag0(time)
      d1 <- diff(time)
      ld <- lead(time)
      f1 <- first(time)
      la <- last(time)
      lz <- lag(time, 0)
      d2 <- diff(time, 2)
      d0 <- diff0(time)
      ld2 <- lead(time, 2)
      ld0 <- lead0(time)
      l02 <- lag0(time, 2)
    })
    ev <- et(c(0, 1, 3, 7)) |> et(id = 1:2)
    r <- rxSolve(m, ev, returnType = "data.frame")
    for (.id in 1:2) {
      .s <- r[r$id == .id, ]
      expect_equal(.s$l1, c(NA, 0, 1, 3))
      expect_equal(.s$l2, c(NA, 0, 1, 3))
      expect_equal(.s$l3, c(NA, NA, 0, 1))
      expect_equal(.s$l0, c(0, 0, 1, 3))
      expect_equal(.s$d1, c(NA, 1, 2, 4))
      expect_equal(.s$ld, c(1, 3, 7, NA))
      expect_equal(.s$f1, rep(0, 4))
      expect_equal(.s$la, rep(7, 4))
      expect_equal(.s$lz, c(0, 1, 3, 7))
      expect_equal(.s$d2, c(NA, NA, 3, 6))
      expect_equal(.s$d0, c(0, 1, 2, 4))
      expect_equal(.s$ld2, c(3, 7, NA, NA))
      expect_equal(.s$ld0, c(1, 3, 7, 0))
      expect_equal(.s$l02, c(0, 0, 0, 1))
    }
    expect_true(grepl("l1=lag(t);", rxNorm(m), fixed = TRUE))
    expect_true(grepl("lz=t;", rxNorm(m), fixed = TRUE))
  })

  test_that("lag(x, 0) normalizes to x", {
    expect_true(grepl("l=cv;", rxNorm(rxode2("cv=x;l=lag(cv,0)")), fixed = TRUE))
  })

  test_that("lag() of a reserved name is a syntax error, not a crash (#1434)", {
    expect_error(rxode2("y = lag(amt)"), "syntax errors")
    expect_error(rxode2("y = lag(tlast)"), "syntax errors")
    expect_error(rxode2("y = diff(M_PI)"), "syntax errors")
  })
})
