rxTest({
  # a classic EVID names its dose compartment itself; with or without a CMT column the record is that compartment's dose
  # (the dose-splitting directives read it)
  .states <- paste(sprintf("d/dt(c%d) <- -0.1 * c%d", 1:14, 1:14), collapse = "\n")
  .mod <- function(split, src) {
    rxode2(paste0(.states, "\n", split, "(c", src, ", c", src, ", c14)\n"))
  }
  .obs <- function(e) {
    rbind(e, data.frame(id = 1, time = c(1, 3, 6, 13, 30), evid = 0, amt = 0, ii = 0, ss = 0, rate = 0)[, names(e)])
  }
  .dose <- function(evid, amt, time = 0, ii = 0, ss = 0, rate = 0) {
    data.frame(id = 1, time = time, evid = evid, amt = amt, ii = ii, ss = ss, rate = rate)
  }
  .solve <- function(m, e) {
    as.data.frame(rxSolve(m, e, returnType = "data.frame", atol = 1e-10, rtol = 1e-10))
  }
  .check <- function(m, cmt, column, classic) {
    .col <- .obs(column)
    .col$cmt <- cmt
    .ref <- .solve(m, .col)
    # the split target was dosed
    expect_true(any(.ref$c14 > 1))
    .cls <- .obs(classic)
    .cls$ss <- .cls$rate <- NULL
    expect_equal(.solve(m, .cls), .ref)
    # a CMT column does not move the dose elsewhere
    for (.other in c(cmt, 1L)) {
      .cls$cmt <- .other
      expect_equal(.solve(m, .cls), .ref)
    }
  }

  for (.src in c(1L, 2L, 12L)) {
    test_that(paste("classic EVID bolus and infusion into compartment", .src, "with splitBolus()/splitInfusion()"), {
      .e <- .src * 100 + 1
      .b <- .mod("splitBolus", .src)
      .check(.b, .src, .dose(1, 100), .dose(.e, 100))
      .check(.b, .src, .dose(1, 100, ii = 12, ss = 1), .dose(.e + 9, 100, ii = 12))
      .i <- .mod("splitInfusion", .src)
      .check(.i, .src, .dose(1, 100, rate = 20), .dose(c(10000 + .e, 10000 + .e), c(20, -20), time = c(0, 5)))
    })
  }

  test_that("the output CMT of a classic EVID dose is the EVID's compartment", {
    .b <- .mod("splitBolus", 2L)
    .e <- etTrans(data.frame(id = 1, time = c(0, 1), evid = c(201, 0), amt = c(100, 0)), .b, addCmt = TRUE)
    expect_equal(sort(as.integer(.e$CMT[.e$EVID > 100])), c(2L, 14L))
  })
})
