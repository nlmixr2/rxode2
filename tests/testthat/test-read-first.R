rxTest({
  d <- data.frame(time = 0:3, amt = c(100, 0, 0, 0), evid = c(1, 0, 0, 0), WT = c(60, 60, 80, 80))
  mod <- function(x) rxode2(paste0(x, "\nd/dt(center) <- -0.1 * center\nout <- WT"))
  readFirst <- function(x) rxModelVars(x)$readFirst
  notUsed <- "supplied values not used, since the model also assigns the variable: 'WT'"
  ifNotUsed <- "assigned constant not used, since the variable is supplied: 'WT'"

  test_that("variables the model may read before it assigns them are listed (#3212)", {
    expect_equal(readFirst("if (WT > 70) {WT <- 70}\nout <- WT"), "WT")
    expect_equal(readFirst("if (HT > 1) {WT <- 3}\nout <- WT"), "WT")
    expect_equal(readFirst("if (WT > 70) {WT <- WT/2} else {WT <- WT*2}"), "WT")
    expect_equal(readFirst("WT <- WT/2\nWT <- WT*3"), "WT")
    expect_equal(readFirst("WT <- WT/2\nWT <- 5"), "WT")
    expect_equal(readFirst("WT ~ WT/2\nWT ~ WT*3\nout <- WT"), "WT")
    expect_equal(readFirst("d/dt(d) <- -d\nif (is.na(pk)) pk <- 0\nif (d > pk) pk <- d"), "pk")
    expect_equal(readFirst("if (a > 1) {if (b > 1) {x <- a} else {x <- b}}\nout <- x"), "x")
    # read only through lag(), or only by the output at the end
    expect_equal(readFirst("if (lag0(fl) == 0) fl <- 1 else fl <- 0"), "fl")
    expect_equal(readFirst("if (a > 1) {x <- 1}"), "x")
    expect_equal(readFirst("if (a > 1) {x <- a}"), "x")
    # a constant between two reads, or changed later, is no default
    expect_equal(readFirst("out <- ka\nka <- 1\nout2 <- ka"), "ka")
    expect_equal(readFirst("ka <- 1\nka <- ka*WT\nout <- ka"), "ka")
    # wt ~ wt/70 leaves a parameter
    expect_equal(readFirst("WT ~ WT/70\nout <- WT"), "WT")
  })

  test_that("a variable read only by the equations or the dosing properties is listed", {
    for (x in c(
      "d/dt(a) <- -WT*a",
      "d/dt(a) <- -a\nf(a) <- WT",
      "d/dt(a) <- -a\nalag(a) <- WT",
      "d/dt(a) <- -a\nrate(a) <- WT",
      "d/dt(a) <- -a\ndur(a) <- WT",
      "d/dt(a) <- -a\na(0) <- WT",
      "d/dt(a) <- -a\nmtime(m) <- WT"
    )) {
      expect_equal(readFirst(paste0("if (HT > 0) {WT <- 1}\n", x)), "WT")
      expect_equal(readFirst(paste0("if (HT > 0) {WT <- HT}\n", x)), "WT")
      expect_equal(readFirst(paste0("WT <- WT/70\n", x)), character(0))
    }
    lin <- rxode2("if (HT > 0) {CL <- 1}\nV <- 10\ncp <- linCmt()")
    expect_equal(rxModelVars(lin)$readFirst, "CL")
  })

  test_that("inputs, defaults and calculated variables are not listed", {
    expect_equal(readFirst("WT <- WT/70\nout <- WT"), character(0))
    expect_equal(readFirst("if (WT > 70) {WT <- WT*0.9}\nout <- WT"), character(0))
    expect_equal(readFirst("ka <- 1\nout <- ka"), character(0))
    expect_equal(readFirst("out <- ka\nka <- 1"), character(0))
    expect_equal(readFirst("if (a > 1) {x <- 1} else {x <- 2}\nout <- x"), character(0))
    expect_equal(readFirst("if (a > 1) {x <- a} else if (a > 0) {x <- 2} else {x <- 3}\nout <- x"), character(0))
    expect_equal(readFirst("x <- 0\nif (a > 1) {x <- 2}\nout <- x"), character(0))
    expect_equal(readFirst("mtime(t1) <- 2\nif (t > t1) {x <- 1} else {x <- 2}\nout <- x"), character(0))
    expect_equal(readFirst("y <- lag(y, 1) + a\nout <- y"), "y")
  })

  solveWarn <- function(...) {
    w <- character(0)
    withCallingHandlers(rxSolve(...), warning = function(e) {
      w <<- c(w, conditionMessage(e))
      invokeRestart("muffleWarning")
    })
    w
  }

  test_that("a supplied value that is not used gives one warning (#3212)", {
    twice <- mod("WT <- WT/2\nWT <- WT*3")
    cap <- mod("if (WT > 70) {WT <- 70}")
    for (x in list(d, setNames(d, c("time", "amt", "evid", "wt")))) {
      w <- solveWarn(twice, x)
      expect_length(w, 1)
      expect_match(w, notUsed, fixed = TRUE)
      expect_match(w, "assign the result to a new variable", fixed = TRUE)
    }
    w <- solveWarn(cap, d)
    expect_length(w, 1)
    expect_match(w, ifNotUsed, fixed = TRUE)

    d0 <- cbind(id = 1, d[, 1:3])
    expect_match(solveWarn(twice, d0, iCov = data.frame(id = 1, WT = 60)), notUsed, fixed = TRUE)
    expect_match(solveWarn(twice, c(WT = 60), d0), notUsed, fixed = TRUE)
    expect_match(solveWarn(twice, data.frame(WT = 60), d0), notUsed, fixed = TRUE)
    # again for the next solve of the same table
    expect_length(solveWarn(cap, d), 1)
    # not supplied
    expect_length(solveWarn(twice, d0), 0)
    expect_length(solveWarn(cap, d0), 0)
  })

  test_that("the column that supplies the variable decides", {
    d0 <- d[, 1:3]
    peak <- rxode2(paste0(
      "if (is.na(peak)) peak <- 0\nif (center > peak) peak <- center\n",
      "raw <- PEAK\nd/dt(center) <- -0.1 * center"
    ))
    expect_length(solveWarn(peak, cbind(d0, PEAK = 1)), 0)
    expect_match(solveWarn(peak, c(peak = 0), cbind(d0, PEAK = 1)), "'peak'", fixed = TRUE)
    expect_match(solveWarn(peak, cbind(d0, PEAK = 1, peak = 3)), "'peak'", fixed = TRUE)
    # names that etTrans() can also read as a dose or a compartment
    value <- function(v, x) rxode2(gsub("WT", v, paste0(x, "\nd/dt(center) <- -0.1 * center\nout <- WT")))
    d0$cmt <- 1
    for (v in c("VALUE", "dose", "YTYPE", "STATE", "var")) {
      dv <- cbind(d0, setNames(d["WT"], v))
      expect_length(solveWarn(value(v, "if (WT > 70) {WT <- 70}"), dv), 1)
      expect_length(solveWarn(value(v, "WT <- WT/2\nWT <- WT*3"), dv), 1)
    }
    # here it is the dose
    dv <- setNames(d[, 1:3], c("time", "value", "evid"))
    expect_length(solveWarn(value("value", "WT <- WT/2\nWT <- WT*3"), dv), 0)
  })

  test_that("a simulated effect that is assigned gives the warning", {
    mod <- rxode2("if (e.w > 0.1) {e.w <- 0.1}\nd/dt(center) <- -0.1 * exp(e.w) * center")
    expect_match(solveWarn(mod, d[, 1:3], omega = lotri::lotri(e.w ~ 0.1)), "'e.w'", fixed = TRUE)
    expect_match(solveWarn(mod, d[, 1:3], sigma = lotri::lotri(e.w ~ 0.1)), "'e.w'", fixed = TRUE)
  })

  test_that("a sensitivity, Jacobian or adjoint model gives one warning (#3210)", {
    both <- "supplied values and what the model assigns to the variable may not both be used: 'WT'"
    txt <- "%s\nk <- exp(tk)*WT/70\nd/dt(center) <- -k*center\ncp <- center*WT"
    d$cmt <- 1
    p <- c(tk = -2)
    adjWarn <- function(f, ...) {
      w <- character(0)
      withCallingHandlers(f(...), warning = function(e) {
        w <<- c(w, conditionMessage(e))
        invokeRestart("muffleWarning")
      })
      w
    }
    for (x in c("if (WT > 70) {WT <- 70}", "WT <- WT/2")) {
      m <- sprintf(txt, x)
      for (w in list(
        solveWarn(rxode2(m, calcSens = "tk"), p, d),
        solveWarn(rxode2(m, calcJac = TRUE), p, d),
        adjWarn(rxSolveAdjointRk4, rxode2(m), d, p, "tk")
      )) {
        expect_length(w, 1)
        expect_match(w, both, fixed = TRUE)
      }
    }
    m <- sprintf(txt, "WT <- WT/2\nWT <- 50")
    expect_length(adjWarn(rxSolveAdjoint, m, p, d, "tk"), 1)
    # a new name
    m <- sub("WT/70", "w/70", sprintf(txt, "w <- WT/2"))
    expect_no_warning(rxSolve(rxode2(m, calcSens = "tk"), p, d))
    expect_no_warning(rxSolveAdjointRk4(rxode2(m), d, p, "tk"))
    # retained, not supplied
    m <- "d/dt(center) <- -exp(tk)*center\nif (is.na(pk)) pk <- 0\nif (center > pk) pk <- center"
    expect_no_warning(rxSolve(rxode2(m, calcSens = "tk"), p, d))
  })

  test_that("a covariate changed once, a default and a new name give no warning", {
    for (x in c("WT <- WT/70", "WT <- 5", "w <- WT\nif (WT > 70) {w <- 70}")) {
      expect_no_warning(rxSolve(mod(x), d))
    }
  })
})
