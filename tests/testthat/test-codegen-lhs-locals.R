rxTest({
  test_that("the generated C does not carry every lhs variable into every helper", {
    n <- 200
    txt <- paste0(
      "cl <- exp(tcl); v <- exp(tv)\n",
      "d/dt(depot) = -ka*depot\n",
      "d/dt(cent) = ka*depot - cl/v*cent\n",
      "f(depot) <- 0.9\nalag(depot) <- 0.5\n",
      "cp = cent/v\n",
      paste(
        sprintf("y%d = cp*%d + cl", seq_len(n), seq_len(n)),
        collapse = "\n"
      ),
      "\n"
    )
    mod <- rxode2(txt, modName = "cgLhsLocals", wd = tempfile("rxcg"))
    cl <- readLines(rxC(mod))
    # before: about 50 lines for every lhs (declare, silence, load in each helper)
    expect_lt(length(cl), 3000 + 15 * n)
    # a helper that never reads the lhs variable does not mention it
    dy <- cl[grep("_dydt\\(int \\*_neq", cl)[1]:length(cl)]
    dy <- dy[seq_len(grep("^}", dy)[1])]
    expect_false(any(grepl("\\by150\\b", dy)))
    # the solution is as the model says
    ev <- et(amt = 100, time = 0, cmt = "depot") |> et(c(1, 2, 4))
    s <- rxSolve(mod, c(tcl = 1, tv = 3, ka = 1), ev)
    expect_equal(s$y150, 150 * s$cp + s$cl)
    expect_equal(s$cl, rep(exp(1), 3))
    expect_false(anyNA(s$y200))
  })

  test_that("a user C macro naming a model variable keeps its declaration", {
    # the name never appears in the function body, only in extraC.h
    rxFunParse("MYMACLHS", 1, "#define MYMACLHS(x) ((x)*depot)")
    on.exit(rxRmFunParse("MYMACLHS"), add = TRUE)
    mod <- rxode2(
      "d/dt(depot) = -ka*depot\nka <- 1\ncp = MYMACLHS(2)",
      modName = "cgLhsMacro",
      wd = tempfile("rxcg")
    )
    # compiling is the check: the macro names depot, undeclared if it was dropped
    expect_no_error(
      s <- rxSolve(mod, et(amt = 100, time = 0, cmt = "depot") |> et(c(1, 2)))
    )
    expect_equal(s$depot, 100 * exp(-c(1, 2)), tolerance = 1e-4)
  })

  test_that("variables named only by header macros (_SYNC_simeps_, _CMT) stay declared", {
    mod <- rxode2(
      paste(
        "d/dt(depot) = -ka*depot",
        "d/dt(cent) = ka*depot - k*cent",
        "alag(depot) <- tlag",
        "w = 0",
        "if (CMT == 2) w = 1",
        "e = cent + err",
        "while (e < 0) {",
        "  simeps()",
        "  e = cent + err",
        "}",
        sep = "\n"
      ),
      modName = "cgLhsSync",
      wd = tempfile("rxcg")
    )
    # compiling is the check: the macros assign variables no line names
    s <- rxSolve(
      mod,
      c(ka = 1, k = 0.2, tlag = 0.5),
      et(amt = 100, cmt = "depot") |> et(c(1, 2, 4)),
      sigma = lotri(err ~ 0.01)
    )
    expect_equal(nrow(s), 3L)
    expect_true(all(s$e >= 0))
  })

  test_that("cmt (a header alias of CMT) keeps CMT declared and interpolated", {
    mod <- rxode2(
      "d/dt(depot) = -ka*depot\nw = 0\nif (cmt == 1) w = 1\nd/dt(c2) = w",
      modName = "cgLhsCmt",
      wd = tempfile("rxcg")
    )
    cl <- readLines(rxC(mod))
    dy <- cl[grep("_dydt\\(int \\*_neq", cl)[1]:length(cl)]
    dy <- dy[seq_len(grep("^}", dy)[1])]
    expect_true(any(grepl("double CMT = NA_REAL;", dy, fixed = TRUE)))
    # dydt reads CMT, so its covariates are not masked
    expect_false(any(grepl("_update_par_ptr_rd", dy, fixed = TRUE)))
    s <- rxSolve(mod, c(ka = 1), et(amt = 100, cmt = "depot") |> et(c(1, 2)))
    expect_equal(nrow(s), 2L)
  })
})
