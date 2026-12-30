rxTest({
  d <- data.frame(time = 0:3, amt = c(100, 0, 0, 0), evid = c(1, 0, 0, 0), WT = c(60, 60, 80, 80))
  mod <- function(x) rxode2(paste0(x, "\nd/dt(center) <- -0.1 * center\nout <- WT"))
  readFirst <- function(x) rxModelVars(x)$readFirst
  notUsed <- "supplied values not used, since the model also assigns the variable: 'WT'"
  ifNotUsed <- "assignment inside 'if' not used, since the variable is supplied: 'WT'"

  test_that("variables the model may read before it assigns them are listed (#3212)", {
    expect_equal(readFirst("if (WT > 70) {WT <- 70}\nout <- WT"), "WT")
    expect_equal(readFirst("if (HT > 1) {WT <- 3}\nout <- WT"), "WT")
    expect_equal(readFirst("if (WT > 70) {WT <- WT/2} else {WT <- WT*2}"), "WT")
    expect_equal(readFirst("WT <- WT/2\nWT <- WT*3"), "WT")
    expect_equal(readFirst("WT <- WT/2\nWT <- 5"), "WT")
    expect_equal(readFirst("WT ~ WT/2\nWT ~ WT*3\nout <- WT"), "WT")
    expect_equal(readFirst("d/dt(d) <- -d\nif (is.na(pk)) pk <- 0\nif (d > pk) pk <- d"), "pk")
    expect_equal(readFirst("if (a > 1) {if (b > 1) {x <- a} else {x <- b}}\nout <- x"), "x")
    expect_equal(readFirst("if (lag0(fl) == 0) fl <- 1 else fl <- 0\nif (fl > 2) fl <- a"), character(0))
  })

  test_that("inputs, defaults and calculated variables are not listed", {
    expect_equal(readFirst("WT <- WT/70\nout <- WT"), character(0))
    expect_equal(readFirst("if (WT > 70) {WT <- WT*0.9}\nout <- WT"), character(0))
    expect_equal(readFirst("ka <- 1\nout <- ka"), character(0))
    expect_equal(readFirst("out <- ka\nka <- 1"), character(0))
    expect_equal(readFirst("ka <- 1\nka <- ka*WT\nout <- ka"), character(0))
    expect_equal(readFirst("if (a > 1) {x <- 1} else {x <- 2}\nout <- x"), character(0))
    expect_equal(readFirst("if (a > 1) {x <- a} else if (a > 0) {x <- 2} else {x <- 3}\nout <- x"), character(0))
    expect_equal(readFirst("x <- 0\nif (a > 1) {x <- 2}\nout <- x"), character(0))
    expect_equal(readFirst("if (lag0(fl) == 0) fl <- 1 else fl <- 0\nout <- fl"), character(0))
    expect_equal(readFirst("mtime(t1) <- 2\nif (t > t1) {x <- 1} else {x <- 2}\nout <- x"), character(0))
    expect_equal(readFirst("y <- lag(y, 1) + a\nout <- y"), character(0))
  })

  test_that("a supplied value that is not used gives one warning (#3212)", {
    twice <- mod("WT <- WT/2\nWT <- WT*3")
    cap <- mod("if (WT > 70) {WT <- 70}")
    solveWarn <- function(...) {
      w <- character(0)
      withCallingHandlers(rxSolve(...), warning = function(e) {
        w <<- c(w, conditionMessage(e))
        invokeRestart("muffleWarning")
      })
      w
    }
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

  test_that("a covariate changed once, a default and a new name give no warning", {
    for (x in c("WT <- WT/70", "WT <- 5", "w <- WT\nif (WT > 70) {w <- 70}")) {
      expect_no_warning(rxSolve(mod(x), d))
    }
  })
})
