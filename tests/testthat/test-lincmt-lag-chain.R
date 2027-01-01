# An estimated linCmt() lag (rxode2lincmt's linCmtB which1 = -3, -12, -13, -14):
# the lag is a trailing argument of linCmtB() that the solve ignores, so the
# symbolic derivatives see it.  d cp/d tlag becomes the lag read, the second
# derivatives the -12/-13/-14 reads, and they match central differences of the
# solved model.  A case without a derivative is an error, never a silent 0.
rxTest({
  skip_on_cran()
  skip_if_not_installed("symengine")
  skip_if_not_installed("rxode2lincmt")

  .D <- function(e, v) symengine::D(e, symengine::Symbol(v))

  .lagTxt <- function(x) {
    .chr <- paste(x)
    rxFromSE(.chr)
  }

  .cp <- function(model) {
    get("cp", envir = rxS(rxode2(paste(model, collapse = "\n")), promoteLinSens = TRUE, linCmtLag = TRUE))
  }

  # `after` are the model lines following the linCmt() call
  .lagModel <- function(pk, lin, etas, after = NULL, outFirst = FALSE) {
    cpSE <- .cp(c(pk, lin, after))
    gl <- .D(cpSE, "tlag")
    lines <- c(
      pk,
      after,
      paste0("cp <- ", .lagTxt(cpSE)),
      paste0("gl <- ", .lagTxt(gl)),
      paste0("hll <- ", .lagTxt(.D(gl, "tlag")))
    )
    for (a in seq_along(etas)) {
      lines <- c(
        lines,
        sprintf("g%d <- %s", a, .lagTxt(.D(cpSE, etas[a]))),
        sprintf("hl%d <- %s", a, .lagTxt(.D(.D(cpSE, etas[a]), "tlag"))),
        sprintf("lh%d <- %s", a, .lagTxt(.D(gl, etas[a])))
      )
    }
    # the outputs are in terms of the parameters: before a model line rescales one
    if (outFirst) {
      .n <- length(c(pk, after))
      lines <- c(lines[-seq_len(.n)], lines[seq_len(.n)])
    }
    paste(lines, collapse = "\n")
  }

  # central differences (Richardson) of column `col` in tlag
  .lagFd <- function(m, theta, ev, col, h = 2e-3) {
    .sol <- function(d) {
      th <- theta
      th["tlag"] <- th["tlag"] + d
      as.data.frame(rxSolve(m, th, ev, returnType = "data.frame"))[[col]]
    }
    .d <- lapply(c(1, 2, 4), function(s) (.sol(h / s) - .sol(-h / s)) / (2 * h / s))
    .r1 <- (4 * .d[[2]] - .d[[1]]) / 3
    .r2 <- (4 * .d[[3]] - .d[[2]]) / 3
    (16 * .r2 - .r1) / 15
  }

  pk <- c(
    "cl <- exp(tcl + eta.cl)",
    "v <- exp(tv + eta.v)",
    "ka <- exp(tka)",
    "alag(depot) <- exp(tlag)"
  )
  theta <- c(tcl = log(2), tv = log(20), tka = log(0.8), tlag = -1)
  etas <- c("eta.cl", "eta.v")
  # no observation on a (lagged) dose time: exp(-1) = 0.368 shifts the doses
  obs <- c(0.9, 1.7, 3.1, 5.3, 8.2, 11.6, 12.9, 14.2, 18.7, 23.1, 30.4, 40.8)
  txt <- .lagModel(pk, "cp <- linCmt(cl, v, ka)", etas)

  test_that("the lag derivative text exists and plain models keep their text", {
    expect_true(grepl("linCmtB(rx__PTR__,t,2,1,1,-3,-3,", gsub(" ", "", txt), fixed = TRUE))
    expect_true(grepl(",-13,", txt, fixed = TRUE))
    expect_true(grepl(",-14,", txt, fixed = TRUE))
    nolag <- .lagModel(pk[-4], "cp <- linCmt(cl, v, ka)", etas)
    # the delay is an argument only when the model declares one
    expect_false(grepl("exp(tlag)", nolag, fixed = TRUE))
    expect_false(grepl(",-3,", nolag, fixed = TRUE))
  })

  .lagCheck <- function(ev, model = txt, th = theta, cov = NULL) {
    m <- rxode2(model)
    th <- c(th, eta.cl = 0.1, eta.v = -0.15, cov)
    r0 <- as.data.frame(rxSolve(m, th, ev, returnType = "data.frame"))
    ref <- c(gl = "cp", hll = "gl", hl1 = "g1", hl2 = "g2", lh1 = "g1", lh2 = "g2")
    for (col in names(ref)) {
      expect_false(anyNA(r0[[col]]), label = col)
      fd <- .lagFd(m, th, ev, ref[[col]])
      expect_lt(max(abs(r0[[col]] - fd)) / max(abs(fd)), 1e-6, label = col)
    }
  }

  test_that("estimated lag: single dose", {
    .lagCheck(et(et(amt = 100, cmt = "depot"), obs))
  })
  test_that("estimated lag: multiple doses", {
    .lagCheck(et(et(amt = 100, cmt = "depot", ii = 12, addl = 2), obs))
  })
  test_that("estimated lag: steady state", {
    .lagCheck(et(et(amt = 100, cmt = "depot", ii = 12, addl = 2, ss = 1), obs))
  })

  single <- et(et(amt = 100, cmt = "depot"), obs)

  test_that("a delay assigned after linCmt() keeps its derivative", {
    for (before in list(NULL, "lag_d <- 0")) {
      m <- .lagModel(
        c(pk[-4], before),
        "cp <- linCmt(cl, v, ka)",
        etas,
        after = c("lag_d <- exp(tlag)", "alag(depot) <- lag_d")
      )
      .lagCheck(single, m)
    }
  })

  test_that("alag(central) of an oral model is the delay of its doses", {
    m <- .lagModel(c(pk[-4], "alag(central) <- exp(tlag)"), "cp <- linCmt(cl, v, ka)", etas)
    .lagCheck(et(et(amt = 100, cmt = "central"), obs), m)
    # doses into the unlagged depot do not depend on it
    r <- rxSolve(rxode2(m), c(theta, eta.cl = 0.1, eta.v = -0.15), single, returnType = "data.frame")
    expect_equal(r$gl, rep(0, nrow(r)))
  })

  test_that("a conditional alag() has its derivative", {
    pruned <- rxPrune(rxode2(paste(
      c(
        pk[-4],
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
    m <- .lagModel(grep("^cp=", lines, value = TRUE, invert = TRUE), "cp <- linCmt(cl, v, ka)", etas)
    for (wt in c(60, 80)) {
      .lagCheck(single, m, cov = c(WT = wt))
    }
  })

  test_that("differently lagged depot and central refuse the lag derivative", {
    cpSE <- .cp(c(pk, "alag(central) <- exp(tlag2)", "cp <- linCmt(cl, v, ka)"))
    for (v in c("tlag", "tlag2")) {
      d1 <- .D(cpSE, v)
      for (d in list(d1, .D(d1, "eta.cl"), .D(d1, v))) {
        expect_error(
          rxode2(paste(c(pk, "alag(central) <- exp(tlag2)", paste0("gl <- ", .lagTxt(d))), collapse = "\n")),
          "alag"
        )
      }
    }
  })

  test_that("a third order delay derivative is an error, not a zero difference", {
    cpSE <- .cp(c(pk, "cp <- linCmt(cl, v, ka)"))
    for (v in list(
      c("tlag", "tlag", "tlag"),
      c("tlag", "tlag", "eta.cl"),
      c("eta.cl", "eta.v", "tlag")
    )) {
      d <- Reduce(.D, v, cpSE)
      expect_error(.lagTxt(d), "third order|Derivative")
    }
  })

  test_that("a parameter rescaled in place before linCmt() counts once in the delay", {
    m <- .lagModel(
      c("WT <- WT/70", pk[-4], "lag_d <- exp(tlag)", "lag_d <- lag_d*WT", "alag(depot) <- lag_d"),
      "cp <- linCmt(cl, v, ka)",
      etas,
      outFirst = TRUE
    )
    .lagCheck(single, m, cov = c(WT = 140))
  })

  test_that("a delay that changes within a subject refuses the lag derivatives", {
    m <- rxode2(.lagModel(c(pk[-4], "alag(depot) <- exp(tlag)*WT/70"), "cp <- linCmt(cl, v, ka)", etas))
    ev <- as.data.frame(et(et(amt = 100, cmt = "depot", ii = 12, addl = 1), obs))
    ev$id <- 1
    p <- c(theta, eta.cl = 0.1, eta.v = -0.15)
    ev$WT <- 60
    expect_false(anyNA(rxSolve(m, p, ev, returnType = "data.frame")$cp))
    ev$WT <- ifelse(ev$time > 10, 110, 60)
    expect_error(rxSolve(m, p, ev), "WT.*changes within a subject")
    # the same covariate elsewhere in the model is fine
    ok <- rxode2(.lagModel(c("cl <- exp(tcl + eta.cl)*WT/70", pk[-1]), "cp <- linCmt(cl, v, ka)", etas))
    r <- rxSolve(ok, p, ev, returnType = "data.frame")
    expect_equal(r$gl, .lagFd(ok, p, ev, "cp"), tolerance = 1e-6)
    # the second-order reads do not follow a parameter that changes between
    # records: NA there, not a wrong value
    d <- r$hll - .lagFd(ok, p, ev, "gl")
    expect_true(anyNA(r$hll))
    expect_lt(max(abs(d), na.rm = TRUE), 1e-6)
    # time, also through another variable
    expect_error(
      rxode2(.lagModel(c(pk[-4], "alag(depot) <- exp(tlag)*(1 + (t > 10))"), "cp <- linCmt(cl, v, ka)", etas)),
      "changes within a subject"
    )
  })

  test_that("a delay that reads the record or the dose history is refused", {
    for (.v in c("newind", "NEWIND", "podo0()", "dose0()", "dosenum()", "cmt")) {
      expect_error(
        rxode2(.lagModel(
          c(pk[-4], sprintf("alag(depot) <- exp(tlag)*(1+%s/1000)", .v)),
          "cp <- linCmt(cl, v, ka)",
          etas
        )),
        "changes within a subject",
        info = .v
      )
    }
  })

  test_that("a lag read behind a comparison, in a suppressed line, is found", {
    read <- "(OCC==1)*linCmtB(rx__PTR__,t,2,1,1,-3,-3,1,cl,v,0,0,0,0,ka,exp(tlag)*WT);"
    for (lhs in c("rx_e=", "rx_e~")) {
      expect_length(.rxLinCmtDoseTimeReads(paste0(lhs, read)), 1L)
    }
  })

  test_that("rxS() has no delay argument unless it is asked for", {
    base <- rxode2(paste(c(pk, "cp <- linCmt(cl, v, ka)"), collapse = "\n"))
    cpSE <- get("cp", envir = rxS(base, promoteLinSens = TRUE))
    expect_false(grepl("tlag", paste(cpSE), fixed = TRUE))
  })
})
