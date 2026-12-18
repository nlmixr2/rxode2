rxTest({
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

  test_that("a user Jacobian is cut and gives the same values", {
    txt <- paste0(
      "ka <- 1.2; k <- 0.3\n",
      "d/dt(a) = -ka*a\nd/dt(b) = ka*a - k*b\nd/dt(c) = k*b\n",
      "df(a)/dy(a) = -ka\ndf(b)/dy(a) = ka\ndf(b)/dy(b) = -k\ndf(c)/dy(b) = k\n"
    )
    ev <- et(amt = 100, time = 0, cmt = "a") |> et(c(1, 2, 4))
    old <- options(rxode2.chunk.bytes = 0)
    on.exit(options(old), add = TRUE)
    m0 <- rxode2(txt, modName = "cgChunkJac0", wd = tempfile("rxcg"))
    options(rxode2.chunk.bytes = 1)
    m1 <- rxode2(txt, modName = "cgChunkJac1", wd = tempfile("rxcg"))
    expect_true(any(grepl("^_rxCk_jac_1\\(", readLines(rxC(m1)))))
    expect_identical(
      as.data.frame(rxSolve(m1, ev, method = "lsoda", atol = 1e-10, rtol = 1e-10)),
      as.data.frame(rxSolve(m0, ev, method = "lsoda", atol = 1e-10, rtol = 1e-10))
    )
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
})
