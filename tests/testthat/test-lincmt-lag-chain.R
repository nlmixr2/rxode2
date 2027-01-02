# An estimated linCmt() lag (rxode2lincmt's linCmtB which1 = -3, -12, -13, -14):
# the lag is a trailing argument of linCmtB() that the solve ignores, so the
# symbolic derivatives see it.  d cp/d tlag becomes the lag read, the second
# derivatives the -12/-13/-14 reads, and they match central differences of the
# solved model.  A case without a derivative is an error, never a silent 0.
rxTest({
  skip_on_cran()
  skip_if_not_installed("symengine")
  skip_if_not_installed("rxode2lincmt")

  single <- et(et(amt = 100, cmt = "depot"), .lagObs)
  txt <- .lagModel(.lagPk, "cp <- linCmt(cl, v, ka)", .lagEtas)

  test_that("the lag derivative text exists and plain models keep their text", {
    expect_true(grepl("linCmtB(rx__PTR__,t,2,1,1,-3,-3,", gsub(" ", "", txt), fixed = TRUE))
    expect_true(grepl(",-13,", txt, fixed = TRUE))
    expect_true(grepl(",-14,", txt, fixed = TRUE))
    nolag <- .lagModel(.lagPk[-4], "cp <- linCmt(cl, v, ka)", .lagEtas)
    # the delay is an argument only when the model declares one
    expect_false(grepl("exp(tlag)", nolag, fixed = TRUE))
    expect_false(grepl(",-3,", nolag, fixed = TRUE))
  })

  test_that("estimated lag: single dose", {
    .lagCheck(et(et(amt = 100, cmt = "depot"), .lagObs))
  })

  test_that("estimated lag: multiple doses", {
    .lagCheck(et(et(amt = 100, cmt = "depot", ii = 12, addl = 2), .lagObs))
  })

  test_that("estimated lag: steady state", {
    .lagCheck(et(et(amt = 100, cmt = "depot", ii = 12, addl = 2, ss = 1), .lagObs))
  })

  test_that("a delay assigned after linCmt() keeps its derivative", {
    for (before in list(NULL, "lag_d <- 0")) {
      m <- .lagModel(
        c(.lagPk[-4], before),
        "cp <- linCmt(cl, v, ka)",
        .lagEtas,
        after = c("lag_d <- exp(tlag)", "alag(depot) <- lag_d")
      )
      .lagCheck(single, m)
    }
  })

  test_that("alag(central) of an oral model is the delay of its doses", {
    m <- .lagModel(c(.lagPk[-4], "alag(central) <- exp(tlag)"), "cp <- linCmt(cl, v, ka)", .lagEtas)
    .lagCheck(et(et(amt = 100, cmt = "central"), .lagObs), m)
    # doses into the unlagged depot do not depend on it
    r <- rxSolve(rxode2(m), c(.lagTheta, eta.cl = 0.1, eta.v = -0.15), single, returnType = "data.frame")
    expect_equal(r$gl, rep(0, nrow(r)))
  })

  test_that("a conditional alag() has its derivative", {
    pruned <- rxPrune(rxode2(paste(
      c(
        .lagPk[-4],
        "if (WT > 70) {",
        "  alag(depot) <- exp(tlag)",
        "} else {",
        "  alag(depot) <- exp(tlag + 0.2)",
        "}",
        "cp <- linCmt(cl, v, ka)"
      ),
      collapse = "\n"
    )))
    lines <- strsplit(pruned, "\n", fixed = TRUE)[[1]]
    m <- .lagModel(grep("^cp=", lines, value = TRUE, invert = TRUE), "cp <- linCmt(cl, v, ka)", .lagEtas)
    for (wt in c(60, 80)) {
      .lagCheck(single, m, cov = c(WT = wt))
    }
  })

  test_that("a parameter rescaled in place before linCmt() counts once in the delay", {
    m <- .lagModel(
      c("WT <- WT/70", .lagPk[-4], "lag_d <- exp(tlag)", "lag_d <- lag_d*WT", "alag(depot) <- lag_d"),
      "cp <- linCmt(cl, v, ka)",
      .lagEtas,
      outFirst = TRUE
    )
    .lagCheck(single, m, cov = c(WT = 140))
  })

  test_that("a delay through an mtime() variable or a parameter named dose has its derivative", {
    m <- .lagModel(c(.lagPk[-4], "mtime(tl) <- exp(tlag)", "alag(depot) <- tl"), "cp <- linCmt(cl, v, ka)", .lagEtas)
    expect_match(m, ",-3,", fixed = TRUE)
    m <- .lagModel(c(.lagPk[-4], "alag(depot) <- exp(tlag)*(1 + dose/1000)"), "cp <- linCmt(cl, v, ka)", .lagEtas)
    .lagCheck(single, m, cov = c(dose = 100))
  })

  test_that("linCmtLag = TRUE promotes linCmt() by itself", {
    s <- rxS(rxode2(paste(c(.lagPk, "cp <- linCmt(cl, v, ka)"), collapse = "\n")), linCmtLag = TRUE)
    expect_match(.lagTxt(.lagD(get("cp", envir = s), "tlag")), ",-3,", fixed = TRUE)
  })

  test_that("rxS() has no delay argument unless it is asked for", {
    base <- rxode2(paste(c(.lagPk, "cp <- linCmt(cl, v, ka)"), collapse = "\n"))
    cpSE <- get("cp", envir = rxS(base, promoteLinSens = TRUE))
    expect_false(grepl("tlag", paste(cpSE), fixed = TRUE))
  })
})
