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
    # a CMT column does not move the dose elsewhere; one that contradicts the EVID is reported, once
    for (.other in unique(c(cmt, 1L))) {
      .cls$cmt <- .other
      .warn <- character(0)
      .got <- withCallingHandlers(.solve(m, .cls), warning = function(w) {
        .warn <<- c(.warn, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
      expect_equal(.got, .ref)
      expect_equal(length(grep("'cmt' is ignored", .warn)), as.integer(.other != cmt))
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

  test_that("a translated table has no contradicting CMT", {
    .d <- data.frame(
      id = 1,
      time = c(0, 0, 4, 1, 6),
      evid = c(1, 1, 1, 0, 0),
      amt = c(100, 30, 50, 0, 0),
      rate = c(0, 10, 0, 0, 0),
      ii = c(12, 0, 0, 0, 0),
      ss = c(1, 0, 0, 0, 0)
    )
    .mods <- list(
      list(rxode2("d/dt(a) <- -0.1*a\nd/dt(b) <- 0.1*a - 0.2*b\nalag(b) <- 0.3"), c("b", "a", "b", "a", "b")),
      list(
        rxode2("cp <- linCmt(ka, cl, v)\nka <- 1\ncl <- 2\nv <- 20"),
        c("depot", "central", "depot", "central", "central")
      ),
      list(
        rxode2("cp <- linCmt(ka, cl, v)\nka <- 1\ncl <- 2\nv <- 20\nd/dt(e) <- cp - 0.2*e"),
        c("depot", "e", "central", "central", "e")
      )
    )
    for (.x in .mods) {
      .d$cmt <- .x[[2]]
      .t <- as.data.frame(etTrans(.d, .x[[1]], addCmt = TRUE))
      expect_no_warning(.t2 <- as.data.frame(etTrans(.t, .x[[1]], addCmt = TRUE)), message = "'cmt' is ignored")
      expect_equal(.t2$CMT[.t2$EVID > 100], .t$CMT[.t$EVID > 100])
    }
  })
})
