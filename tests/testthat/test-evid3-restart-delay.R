rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  .dde <- "a(0) <- 100\nd/dt(a) <- -0.2 * a\nd/dt(b) <- delay(a, 3) - 0.5 * b\n"

  test_that("a delay() reaching before a reset that restarts time reads the pre-history", {
    for (.x in list(
      list("", c("a", "b")),
      list("past(a, 3) <- 100 + 5 * t", c("a", "b")),
      list("la <- delay(a, 2)", c("a", "b", "la")),
      list("d/dt(c) <- delay(a, 1 + 0.1 * t) - c", c("a", "b", "c"))
    )) {
      .m <- rxode2(paste0(.dde, .x[[1]]))
      for (.meth in c("dop853", "dop853+ros4", "liblsoda", "cvode", "ros4", "ab", "dop853s")) {
        .evid3ExpectSame(.m, .x[[2]], method = .meth, tolerance = 1e-4, info = paste(.meth, .x[[1]]))
      }
    }
  })

  test_that("the pre-history of a delay() is the initial state of its own occasion", {
    .m <- rxode2("a(0) <- 2 * w\nd/dt(a) <- -0.2 * a\nd/dt(b) <- delay(a, 3) - 0.5 * b\nla <- delay(a, 2)")
    .w <- lapply(list(.evid3Restart, .evid3Apart), function(d) {
      d$w <- if (max(d$id) == 1) 60 + 10 * cumsum(d$evid == 3) else 50 + 10 * d$id
      d
    })
    for (.meth in c("dop853", "liblsoda", "cvode")) {
      .r <- lapply(.w, function(d) {
        as.data.frame(rxSolve(.m, d, method = .meth, atol = 1e-9, rtol = 1e-9))[, c("time", "a", "b", "la")]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = 1e-4, info = .meth)
    }
  })

  test_that("a steady state after a reset that restarts time keeps its delay() history", {
    .ss <- function(d) {
      .w <- d$evid == 1 & d$amt %in% c(50, 10)
      cbind(d, ii = ifelse(.w, 12, 0), ss = ifelse(.w, 1, 0))
    }
    .m <- rxode2(.dde)
    for (.meth in c("dop853", "liblsoda", "cvode")) {
      .r <- lapply(list(.evid3Restart, .evid3Apart), function(d) {
        as.data.frame(rxSolve(.m, .ss(d), method = .meth, atol = 1e-9, rtol = 1e-9))[, c("time", "a", "b")]
      })
      expect_equal(.r[[1]], .r[[2]], tolerance = 1e-4, info = .meth)
    }
    # an output delay() of that occasion, with another reset after it
    .m <- rxode2(paste0(.dde, "la <- delay(a, 4)"))
    .second <- function(d) {
      d <- cbind(d, ii = ifelse(d$amt == 50, 12, 0), ss = ifelse(d$amt == 50, 1, 0))
      as.data.frame(rxSolve(.m, d, method = "dop853", atol = 1e-9, rtol = 1e-9))[4:7, c("time", "a", "b", "la")]
    }
    expect_equal(.second(.evid3Restart), .second(.evid3Apart), tolerance = 1e-4)
  })

  # subject 1 has resets that do not restart time; subject 2 has one that does,
  # which shifts the records of both.  An observation at each reset runs the
  # history up to it.
  .e <- function(time, evid = 0, amt = 0) data.frame(time = time, evid = evid, amt = amt)
  .goesOn <- cbind(
    id = 1,
    cmt = 1,
    rbind(
      .e(0, 1, 50),
      .e(c(1, 5, 10 - 1e-7)),
      .e(10, 3),
      .e(10.5),
      .e(11, 1, 30),
      .e(c(12, 12.7 - 1e-7)),
      .e(12.7, 3),
      .e(c(13, 14, 16, 30))
    )
  )
  .both <- rbind(.goesOn, cbind(id = 2, cmt = 1, rbind(.e(0, 1, 50), .e(c(1, 24)), .e(0, 3), .e(c(1, 2, 5)))))

  test_that("a delay() reaches before a reset that does not restart time", {
    for (.x in c("", "past(a, 3) <- 100 + 5 * t", "d/dt(c) <- delay(a, 11.5) - c")) {
      .m <- rxode2(paste0(.dde, .x))
      for (.meth in c("dop853", "liblsoda", "cvode")) {
        .one <- as.data.frame(rxSolve(.m, .goesOn, method = .meth, atol = 1e-9, rtol = 1e-9))
        .two <- as.data.frame(rxSolve(.m, .both, method = .meth, atol = 1e-9, rtol = 1e-9))
        .two <- .two[.two$id == 1, ]
        .cols <- intersect(c("time", "a", "b", "c"), names(.one))
        expect_equal(.two[, .cols], .one[, .cols], tolerance = 1e-4, ignore_attr = TRUE, info = paste(.meth, .x))
      }
    }
  })

  test_that("the GPU methods restart the delay() history", {
    skip_on_cran()
    .m <- rxode2(.dde)
    .evid3ExpectSame(.m, c("a", "b"), method = "gpuT54", gpuBackend = "cpu", tolerance = 1e-4)
    # the device history cannot hold both kinds of reset
    expect_error(rxSolve(.m, .both, method = "gpuT54", gpuBackend = "cpu"), "restart time")
    expect_false(.rxGpuDelayMixedReset(.m, .evid3Restart))
    expect_false(.rxGpuDelayMixedReset(.m, .goesOn))
    expect_false(.rxGpuDelayMixedReset(rxode2("d/dt(a) <- -a"), .both))
  })
})
