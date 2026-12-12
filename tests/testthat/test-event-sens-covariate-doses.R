rxTest({
  # f() reading a covariate, with a modeled alag(), for the other ways a dose
  # arrives: steady state, replace/multiply (evid 5/6), a dose the model pushes
  # with evid_(), a model with mtime(), and several subjects solved in parallel
  .ob <- c(1, 2, 2.5, 4.5, 6.5, 8, 9.5, 12.5, 14)
  .ev0 <- function(...) .esCovEv(.ob, ...)
  .chk <- function(name, ev, lab, cs = .esCovDefs[[name]]$cs, ...) {
    for (.ci in .esCovInterp) {
      .e <- .esCovFirst(name, ev, .ob, cs = cs, covsInterpolation = .ci, ...)
      expect_lt(max(.e), 1e-6, label = paste(lab, .ci))
    }
  }

  test_that("a steady-state bolus", {
    .chk("base", .ev0(ss = 1, ii = 6), "ss")
  })

  test_that("replace and multiply doses (evid 5, 6)", {
    for (.evid in c(5, 6)) {
      .ev <- .ev0()
      .r <- .ev[1, ]
      .r$time <- 0.5
      .r$evid <- .evid
      .r$amt <- if (.evid == 5) 100 else 1.5
      .r$WT <- .esCovWt(0.5)
      .ev <- rbind(.ev, .r)
      .chk("base", .ev[order(.ev$time), ], paste("evid", .evid))
    }
  })

  test_that("a dose pushed by the model with evid_(), and mtime()", {
    # the record at 4.1 makes the model push a dose at 5.2
    .ev <- .ev0()
    .r <- .ev[2, ]
    .r$time <- 4.1
    .r$WT <- .esCovWt(4.1)
    .ev <- rbind(.ev, .r)
    .ev <- .ev[order(.ev$time), ]
    .chk("misc", .ev, "pushed and mtime", cs = c("tf", "b", "tl"))
    # mtime() moves only its own row: at the data times its column is 0
    .s <- .esCovSolver("misc", .ev, .ob)(.esCovP)
    expect_true(all(.s$rx__sens_central_BY_tm__ == 0))
  })

  test_that("two subjects with different covariates, one and two threads", {
    .ev2 <- .ev0(ii = 4, addl = 1)
    .ev2$id <- 2L
    .ev2$WT <- 50 + 5 * .ev2$time
    for (.cores in 1:2) {
      .chk("base", rbind(.ev0(ii = 4, addl = 1), .ev2), paste("cores", .cores), cores = .cores)
    }
  })
})
