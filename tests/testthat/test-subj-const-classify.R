rxTest({
  .units <- function(model) {
    .i <- .rxSubjConstInfo(model)
    .i$names <- vapply(.i$out, paste, character(1), collapse = ",")
    .i
  }
  .cand <- function(model, var) {
    .i <- .units(model)
    .w <- which(vapply(.i$out, function(o) var %in% o, logical(1)))
    all(.i$cand[.w])
  }
  .leaf <- function(model, var) {
    .i <- .units(model)
    .w <- which(vapply(.i$out, function(o) var %in% o, logical(1)))
    sort(unique(unlist(.i$leaf[.w])))
  }

  test_that("parameter-only lines are subject-level, with their leaf parameters (#1726)", {
    .m <- "cl <- exp(lcl + eta.cl)
v <- exp(lv + eta.v)
k <- cl / v
d/dt(central) <- -k * central
cp <- central / v"
    expect_true(.cand(.m, "cl"))
    expect_true(.cand(.m, "v"))
    expect_true(.cand(.m, "k"))
    expect_equal(.leaf(.m, "k"), sort(c("lcl", "eta.cl", "lv", "eta.v")))
    expect_false(.cand(.m, "cp")) # reads a state
  })

  test_that("time, time functions and states make a line time-varying (#1726)", {
    expect_false(.cand("a <- exp(t)\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- time + 1\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- tad()\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- dosenum()\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- lag(b)\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- x + 1\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- rxnorm()\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- amt\nd/dt(x) <- -a*x", "a"))
    # ... and so does anything computed from such a line
    expect_false(.cand("a <- exp(t)\nb <- a * 2\nd/dt(x) <- -b*x", "b"))
    # M_ constants are not time
    expect_true(.cand("a <- M_PI * ka\nd/dt(x) <- -a*x", "a"))
  })

  test_that("lhs read before its assignment or reassigned later are handled (#1726)", {
    # read before it is assigned: the previous record's value
    expect_false(.cand("b <- a + 1\na <- exp(ka)\nd/dt(x) <- -b*x", "b"))
    # each assignment is its own unit
    .i <- .units("a <- exp(ka)\na <- a * 2\nd/dt(x) <- -a*x")
    expect_equal(sum(.i$cand & .i$names == "a"), 2L)
    # once a value is time-varying, later reads are too
    expect_false(.cand("a <- exp(ka)\na <- a * t\nb <- a + 1\nd/dt(x) <- -b*x", "b"))
  })

  test_that("if/else blocks are subject-level when their condition and lines are (#1726)", {
    .m <- "if (wt > 70) {
  cl <- exp(lcl) * 1.2
} else {
  cl <- exp(lcl)
}
d/dt(x) <- -cl*x"
    expect_true(.cand(.m, "cl"))
    expect_equal(.leaf(.m, "cl"), sort(c("wt", "lcl")))
    # a time-varying condition
    expect_false(.cand(sub("wt > 70", "t > 70", .m), "cl"))
    # without an else the previous value leaks through
    expect_false(.cand("cl <- exp(lcl)\nif (wt > 70) {\n  cl <- cl * 1.2\n}\nd/dt(x) <- -cl*x", "cl"))
    # assigned on only one path
    expect_false(.cand("if (wt > 70) {\n  cl <- 1\n  v <- 2\n} else {\n  cl <- 3\n}\nd/dt(x) <- -cl/v*x", "cl"))
    # nested if/else in the else branch
    .m2 <- "if (wt > 70) {
  cl <- 1
} else if (wt > 50) {
  cl <- 2
} else {
  cl <- 3
}
d/dt(x) <- -cl*x"
    expect_true(.cand(.m2, "cl"))
    # ifelse() is the same block
    expect_true(.cand("cl <- ifelse(wt > 70, 1, 2)\nd/dt(x) <- -cl*x", "cl"))
    # while loops never are
    expect_false(.cand("i <- 0\nwhile (i < 3) {\n  i <- i + 1\n}\nd/dt(x) <- -i*x", "i"))
  })

  test_that("names and functions that read the record are time-varying (#1726)", {
    # any spelling of CMT reads the record's compartment
    expect_false(.cand("a <- cmt + 1\nd/dt(x) <- -a*x", "a"))
    expect_false(.cand("a <- CMT + 1\nd/dt(x) <- -a*x", "a"))
    # a dotted lhs reassigned by linCmt() is time-varying afterwards
    expect_false(.cand(
      "cl <- exp(lcl)\nv <- exp(lv)\ncp.1 <- ka\ncp.1 <- linCmt()\nb <- cp.1 * 2",
      "b"
    ))
    # pure registered functions are not time
    expect_true(.cand("a <- phi(ka)\nd/dt(x) <- -a*x", "a"))
    expect_true(.cand("a <- logit(ka)\nd/dt(x) <- -a*x", "a"))
  })

  test_that("THETA[]/ETA[] and string comparisons are leaf parameters (#1726)", {
    .m <- "cl <- THETA[1] * exp(ETA[1])\nd/dt(x) <- -cl*x"
    expect_true(.cand(.m, "cl"))
    expect_equal(.leaf(.m, "cl"), sort(c("_THETA_1_", "_ETA_1_")))
    .m2 <- "if (sex == \"F\") {\n  cl <- exp(lcl) * 0.8\n} else {\n  cl <- exp(lcl)\n}\nd/dt(x) <- -cl*x"
    expect_true(.cand(.m2, "cl"))
    expect_true("sex" %in% .leaf(.m2, "cl"))
  })

  test_that("simeta()/simeps() models keep every line per call (#1726)", {
    .i <- .units("cl <- exp(lcl + eta.cl)\nsimeta()\nd/dt(x) <- -cl*x")
    expect_false(any(.i$cand))
  })
  test_that("user functions are pure unless registered with rxImpureFun() (#1726)", {
    suppressMessages(rxFun("scUsr1726", "a", "double scUsr1726(double a) {\n  return a * 2;\n}\n"))
    withr::defer(suppressWarnings(rxRmFun("scUsr1726")))
    .m <- "cl <- scUsr1726(exp(lcl + eta.cl))\nd/dt(x) <- -cl*x"
    expect_true(.cand(.m, "cl"))
    # time or a state as an argument still make the line time-varying
    expect_false(.cand("cl <- scUsr1726(t)\nd/dt(x) <- -cl*x", "cl"))
    expect_false(.cand("cl <- scUsr1726(x)\nd/dt(x) <- -cl*x", "cl"))
    rxImpureFun("scUsr1726")
    withr::defer(rxRmImpureFun("scUsr1726"))
    expect_false(.cand(.m, "cl"))
    # an R user function
    assign("scUdfR1726", function(a) a * 2, envir = globalenv())
    withr::defer(rm("scUdfR1726", envir = globalenv()))
    .r <- "v <- scUdfR1726(exp(lv + eta.v))\nd/dt(x) <- -v*x"
    expect_true(.cand(.r, "v"))
    rxImpureFun("scUdfR1726")
    withr::defer(rxRmImpureFun("scUdfR1726"))
    expect_false(.cand(.r, "v"))
  })
})
