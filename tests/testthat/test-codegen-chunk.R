rxTest({
  # A C compiler that fuses a*b - c (aarch64, -mfma, ...) rounds a cut function differently from
  # the whole one, because it fuses across statements but not across a call.  The models of the
  # equality tests are compiled with -ffp-contract=off so that they test the cutting.
  .noContract <- function(env = parent.frame()) {
    mk <- tempfile("Makevars")
    writeLines("CFLAGS = -g -O3 -ffp-contract=off", mk)
    withr::local_envvar(R_MAKEVARS_USER = mk, .local_envir = env)
  }

  .chunkTxt <- function(n = 40) {
    paste0(
      "ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv)\n",
      "d/dt(a0) = -ka*a0\n",
      paste(sprintf("d/dt(a%d) = ka*a%d - cl/v*a%d", seq_len(n), seq_len(n) - 1L, seq_len(n)), collapse = "\n"),
      "\ncp = a",
      n,
      "/v\n",
      "if (cp > 0.5) { z <- cp*2 } else { z <- cp/2 }\n",
      paste(sprintf("y%d = cp*%d + cl*z", seq_len(n), seq_len(n)), collapse = "\n"),
      "\n"
    )
  }
  .chunkSolve <- function(mod) {
    ev <- et(amt = 100, time = 0, cmt = "a0") |> et(c(0.5, 1, 2, 4, 8))
    as.data.frame(rxSolve(mod, c(tka = 0.1, tcl = 1, tv = 3, eta.cl = 0.2), ev, atol = 1e-10, rtol = 1e-10))
  }

  test_that("a long dydt and calc_lhs are cut into parts that give the same values", {
    .noContract()
    txt <- .chunkTxt()
    old <- options(rxode2.chunk.bytes = 0)
    on.exit(options(old), add = TRUE)
    mod0 <- rxode2(txt, modName = "cgChunk0", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 400)
    mod1 <- rxode2(txt, modName = "cgChunk1", wd = tempfile("rxcg"))
    c0 <- readLines(rxC(mod0))
    c1 <- readLines(rxC(mod1))
    expect_false(any(grepl("_rxCk_", c0, fixed = TRUE)))
    expect_true(any(grepl("^_rxCk_dydt_1\\(", c1)))
    expect_true(any(grepl("^_rxCk_lhs_1\\(", c1)))
    expect_gte(sum(grepl("^_rxCk_dydt_[0-9]+\\(", c1)), 3L)
    expect_identical(.chunkSolve(mod1), .chunkSolve(mod0))
  })

  .rob <- function(jac = "df(b)/dy(b) = -1e4*c - 6e7*b\n") {
    paste0(
      "d/dt(a) = -0.04*a + 1e4*b*c\nd/dt(b) = 0.04*a - 1e4*b*c - 3e7*b*b\nd/dt(c) = 3e7*b*b\n",
      "df(a)/dy(a) = -0.04\ndf(a)/dy(b) = 1e4*c\ndf(a)/dy(c) = 1e4*b\n",
      "df(b)/dy(a) = 0.04\n",
      jac,
      "df(b)/dy(c) = -1e4*b\ndf(c)/dy(b) = 6e7*b\n"
    )
  }
  .robSolve <- function(mod) {
    ev <- et(amt = 1, time = 0, cmt = "a") |> et(c(0.4, 4, 40, 400, 4000))
    as.data.frame(rxSolve(mod, ev, method = "lsoda", atol = 1e-12, rtol = 1e-10))
  }

  test_that("a stiff system with a user Jacobian: the cut Jacobian gives the same values", {
    .noContract()
    old <- options(rxode2.chunk.bytes = 0)
    on.exit(options(old), add = TRUE)
    m0 <- rxode2(.rob(), modName = "cgChunkJac0", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 1)
    m1 <- rxode2(.rob(), modName = "cgChunkJac1", wd = tempfile("rxcg"))
    expect_true(any(grepl("^_rxCk_jac_1\\(", readLines(rxC(m1)))))
    s0 <- .robSolve(m0)
    # the Jacobian is used: a changed entry changes the solve
    options(rxode2.chunk.bytes = 0)
    mw <- rxode2(.rob("df(b)/dy(b) = -1e4*c - 5e7*b\n"), modName = "cgChunkJacW", wd = tempfile("rxcg"))
    expect_false(identical(.robSolve(mw), s0))
    expect_identical(.robSolve(m1), s0)
  })

  test_that("a delay() model is cut and gives the same values (the parameters are those read at entry)", {
    .noContract()
    txt <- "x(0) = 1\nd/dt(x) = -delay(x, 2)\nd/dt(y) = wt\npast(x, 2) = 1\n"
    ev <- data.frame(id = 1, time = c(0, 0.5, 1), wt = c(10, 15, 20), evid = 0)
    sv <- function(m) {
      as.data.frame(rxSolve(m, ev, covsInterpolation = "linear", method = "dop853", atol = 1e-10, rtol = 1e-10))
    }
    old <- options(rxode2.chunk.bytes = 0)
    on.exit(options(old), add = TRUE)
    m0 <- rxode2(txt, modName = "cgChunkDel0", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 1)
    m1 <- rxode2(txt, modName = "cgChunkDel1", wd = tempfile("rxcg"))
    expect_true(any(grepl("^_rxCk_dydt_1\\(", readLines(rxC(m1)))))
    s0 <- sv(m0)
    expect_equal(s0$y, c(0, 6.25, 15), tolerance = 1e-6)
    expect_identical(sv(m1), s0)
  })

  test_that("subject constants with no key are cut and give the same values", {
    .noContract()
    txt <- "a = exp(1)\nb = exp(2)\nd/dt(x) = -a*x + b\n"
    sv <- function(m) as.data.frame(rxSolve(m, et(0, 5, length.out = 4), c(x = 1)))
    old <- options(rxode2.chunk.bytes = 0)
    on.exit(options(old), add = TRUE)
    m0 <- rxode2(txt, modName = "cgChunkZk0", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 1)
    m1 <- rxode2(txt, modName = "cgChunkZk1", wd = tempfile("rxcg"))
    expect_identical(sv(m1), sv(m0))
  })

  .subjTxt <- function(n) {
    paste0(
      paste(sprintf("v%d = exp(theta + %d)", seq_len(n), seq_len(n)), collapse = "\n"),
      "\nd/dt(x) = -ka*x\ntot = ",
      paste0("v", seq_len(n), collapse = " + "),
      "\n"
    )
  }
  .subjFn <- function(l) {
    i <- grep("^static void _rxSubjConst.*\\{$", l)[1]
    l[i:(i + which(l[i:length(l)] == "}")[1] - 1L)]
  }

  test_that("parameter-dependent subject constants are cut and give the same values", {
    .noContract()
    txt <- .subjTxt(300)
    sv <- function(m) as.data.frame(rxSolve(m, et(amt = 1, cmt = "x") |> et(1, 2), c(theta = 0.1, ka = 0.5)))
    old <- options(rxode2.chunk.bytes = 0)
    on.exit(options(old), add = TRUE)
    m0 <- rxode2(txt, modName = "cgChunkSj0", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 1)
    m1 <- rxode2(txt, modName = "cgChunkSj1", wd = tempfile("rxcg"))
    expect_true(any(grepl("^_rxCk_subj_1\\(", readLines(rxC(m1)))))
    expect_identical(sv(m1), sv(m0))
  })

  test_that("below the threshold or with the option 0 the subject function text is as without chunking", {
    txt <- .subjTxt(300)
    old <- options(rxode2.chunk.bytes = NULL)
    on.exit(options(old), add = TRUE)
    mD <- rxode2(txt, modName = "cgChunkTxt", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 0)
    m0 <- rxode2(txt, modName = "cgChunkTxt", wd = tempfile("rxcg"))
    fD <- .subjFn(readLines(rxC(mD)))
    f0 <- .subjFn(readLines(rxC(m0)))
    expect_false(any(grepl("_rxCk_", readLines(rxC(mD)), fixed = TRUE)))
    expect_identical(fD, f0)
    expect_equal(sum(grepl("if (_ch == NULL) {", fD, fixed = TRUE)), 1L)
  })

  test_that("changing rxode2.chunk.bytes compiles the model again", {
    txt <- "d/dt(a) = -kaCache*a\nkaCache <- 1\ny <- 2*a\nz <- 3*a\n"
    cut <- function(m) any(grepl("_rxCk_", readLines(rxC(m)), fixed = TRUE))
    old <- options(rxode2.chunk.bytes = 1)
    on.exit(options(old), add = TRUE)
    expect_true(cut(rxode2(txt)))
    options(rxode2.chunk.bytes = 0)
    expect_false(cut(rxode2(txt)))
    options(rxode2.chunk.bytes = 1)
    expect_true(cut(rxode2(txt)))
  })

  test_that("a function whose statements cannot move is left whole", {
    old <- options(rxode2.chunk.bytes = 1)
    on.exit(options(old), add = TRUE)
    # a plain model of that size is cut
    ctl <- rxode2("d/dt(a) = -ka*a\nka <- 1\ny <- 2*a\nz <- 3*a\n", modName = "cgChunkCtl", wd = tempfile("rxcg"))
    expect_true(any(grepl("_rxCk_lhs_1", readLines(rxC(ctl)), fixed = TRUE)))
    # the _CMT macro names a variable the statements never name
    mod <- rxode2("d/dt(a) = -ka*a\nka <- 1\nif (CMT == 3) { y <- a } else { y <- 2*a }\n",
                  modName = "cgChunkCmt", wd = tempfile("rxcg"))
    expect_false(any(grepl("_rxCk_lhs_", readLines(rxC(mod)), fixed = TRUE)))
    mod3 <- rxode2("d/dt(a) = -ka*a\nka <- 1\nif (cmt == 1) { y <- a } else { y <- 2*a }\n",
                   modName = "cgChunkCmt2", wd = tempfile("rxcg"))
    expect_false(any(grepl("_rxCk_lhs_", readLines(rxC(mod3)), fixed = TRUE)))
    # sum() and prod() use scratch arrays of the function
    mod2 <- rxode2("d/dt(a) = -ka*a\nka <- 1\ns <- sum(a, ka, 2*a)\np <- prod(a, ka, 2)\n",
                   modName = "cgChunkSum", wd = tempfile("rxcg"))
    expect_false(any(grepl("_rxCk_lhs_", readLines(rxC(mod2)), fixed = TRUE)))
    s <- rxSolve(mod2, et(amt = 10) |> et(1, 2))
    expect_equal(s$s, 3 * s$a + s$ka)
  })

  test_that("a model with user C code is left whole", {
    rxFunParse("MYMACCHK", 1, "#define MYMACCHK(x) ((x)*depot)")
    on.exit(rxRmFunParse("MYMACCHK"), add = TRUE)
    old <- options(rxode2.chunk.bytes = 1)
    on.exit(options(old), add = TRUE)
    mod <- rxode2("d/dt(depot) = -ka*depot\nka <- 1\ncp = MYMACCHK(2)\ncp2 = cp + 1\n",
                  modName = "cgChunkMacro", wd = tempfile("rxcg"))
    expect_false(any(grepl("_rxCk_lhs_", readLines(rxC(mod)), fixed = TRUE)))
    s <- rxSolve(mod, et(amt = 100, time = 0, cmt = "depot") |> et(c(1, 2)))
    expect_equal(s$depot, 100 * exp(-c(1, 2)), tolerance = 1e-4)
  })

  test_that("a cut function reads the parameters as at entry after a pushed dose", {
    # the push reads the modeled alag(), which leaves the pushed record's covariates behind
    txt <- paste(
      "alag(depot) <- 0.01*wt",
      "if (t >= 2 && t < 2.5) { evid_(t + 1, 1, 50, 1, 0, 0, 0, 0) }",
      "if (t >= 2 && t < 2.5) { evid_(t + 2, 1, wt, 1, 0, 0, 0, 0) }",
      "d/dt(depot) = -ka*depot",
      "d/dt(central) = ka*depot - cl*wt*central",
      "ka <- 1",
      "cl <- 0.01",
      sep = "\n"
    )
    ev <- data.frame(
      id = 1,
      time = c(0, 0, 1, 2, 3, 4, 6, 8),
      evid = c(1, rep(0, 7)),
      amt = c(100, rep(0, 7)),
      cmt = "depot",
      wt = c(10, 10, 20, 30, 40, 50, 60, 70)
    )
    sv <- function(m) as.data.frame(rxSolve(m, ev, addDosing = TRUE, atol = 1e-10, rtol = 1e-10))
    .noContract()
    old <- options(rxode2.chunk.bytes = 0)
    on.exit(options(old), add = TRUE)
    m0 <- rxode2(txt, modName = "cgChunkPush0", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 1)
    m1 <- rxode2(txt, modName = "cgChunkPush1", wd = tempfile("rxcg"))
    expect_true(any(grepl("^_rxCk_lhs_1\\(", readLines(rxC(m1)))))
    s1 <- sv(m1)
    expect_equal(sort(s1$amt[!is.na(s1$amt)]), c(30, 50, 100))
    expect_identical(s1, sv(m0))
  })
})
