rxTest({
  test_that("a solver's failure code gives its own text", {
    # lsoda's istate -1 is its first message; a step limit only subject 103
    # reaches gives it
    .m <- rxode2("d/dt(y) <- -k * y\ny(0) <- 1")
    .d <- data.frame(ID = rep(c(101, 102, 103), each = 4), TIME = rep(c(0, 1, 5, 10), 3), EVID = 0, CMT = "y")
    .p <- data.frame(ID = c(101, 102, 103), k = c(1, 2, 1e5))
    for (.cores in c(1L, 2L)) {
      .o <- capture.output(suppressWarnings(rxSolve(
        .m,
        .d,
        params = .p,
        method = "lsoda",
        maxsteps = 40,
        cores = .cores
      )))
      expect_identical(
        grep("^\\[IDID", .o, value = TRUE),
        "[IDID=-1, excess work done on this call (perhaps wrong jt).]: 1 warning(s) for subject(s): 103",
        label = paste("cores", .cores)
      )
    }
  })

  test_that("no solver failure sets an event-table bit", {
    # err = 1 is "Corrupted event table during sort (1)"; a driver's own failure
    # is rxSolverFail(), which sets rxErrSolverFail
    .src <- testthat::test_path("..", "..", "src")
    skip_if(!dir.exists(.src), "source tree not available (installed package)")
    .f <- c(
      list.files(.src, pattern = "\\.(c|cpp|h|hpp)$", full.names = TRUE, recursive = TRUE),
      list.files(
        testthat::test_path("..", "..", "inst", "include"),
        pattern = "\\.(h|hpp)$",
        full.names = TRUE,
        recursive = TRUE
      )
    )
    expect_true("odeinter.h" %in% basename(.f))
    # implicit_euler_rxode2.h is written when the package is configured (.gitignore), so a
    # source tree that was never built in place does not have it
    if (file.exists(file.path(.src, "Makevars"))) {
      expect_true("implicit_euler_rxode2.h" %in% basename(.f))
    }
    expect_true(any(grepl("/ode/", .f, fixed = TRUE)))
    # = 1, |= 1, += 1, = 1u, = (1) or = rxErrCorruptETSort on an err field
    .gate <- "(->|\\.)err *(\\|=|\\+=|=) *(1u?\\b|\\(1\\))|(->|\\.)err *= *rxErrCorruptETSort\\b"
    .hit <- vapply(
      .f,
      function(f) any(grepl(.gate, readLines(f, warn = FALSE), perl = TRUE)),
      logical(1)
    )
    expect_identical(basename(.f[.hit]), character(0))
  })

  test_that("a solver's own failure says so, for the bridges and the odeint checker", {
    .m <- rxode2("y(0) <- 1\nd/dt(y) <- -k * y")
    .d <- data.frame(ID = rep(101:104, each = 3), TIME = rep(c(0, 1, 2), 4), EVID = 0, CMT = "y")
    # an infinite rate: the bridges' non-finite right-hand side
    .p <- data.frame(ID = 101:104, k = c(1, 1, Inf, 1))
    for (.meth in c("f45", "dop54", "cvode")) {
      .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = .p, method = .meth)))
      expect_identical(
        .noDiag(.o),
        paste0("[solve error: ", .solverFail, "]: 1 warning(s) for subject(s): 103"),
        label = .meth
      )
    }
    # a step limit every subject reaches: odeinter.h's checker (rk4, ab), and
    # cvode's negative return, which has no IDID text
    for (.meth in c("rk4", "ab", "cvode")) {
      .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = c(k = 1), method = .meth, maxsteps = 3L)))
      expect_identical(
        .o,
        paste0("[solve error: ", .solverFail, "]: 4 warning(s) for subject(s): 101, 102, 103, 104"),
        label = .meth
      )
    }
    # liblsoda gives its istate text, as lsoda does
    .p <- data.frame(ID = 101:104, k = c(1e5, 1, 1, 1))
    .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = .p, method = "liblsoda", maxsteps = 40L)))
    expect_identical(
      .o,
      "[IDID=-1, excess work done on this call (perhaps wrong jt).]: 1 warning(s) for subject(s): 101"
    )
    # dop853 reports its step limit itself, with the x it stopped at: one line,
    # and no IDID line besides
    .o <- .cap(suppressWarnings(rxSolve(.m, .d, params = c(k = 1), method = "dop853", maxsteps = 1L)))
    expect_length(.o, 1L)
    expect_match(
      .o,
      "^\\[exit of dop853 at x = [-0-9.e+]+ \\+/- [-0-9.e+]+ \\([-0-9.e+]+/[-0-9.e+]+\\), more than nmax = 1 are needed\\]: 4 warning\\(s\\) for subject\\(s\\): 101, 102, 103, 104$"
    )
  })
})
