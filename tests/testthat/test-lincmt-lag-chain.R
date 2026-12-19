# An estimated linCmt() lag (rxode2lincmt's linCmtB which1 = -3, -12, -13, -14):
# the lag is a trailing argument of linCmtB() that the solve ignores, so the
# symbolic derivatives see it.  d cp/d tlag becomes the lag read, the mixed
# lag/eta derivative the -13 read, and both match central differences of the
# solved model.
rxTest({
  skip_on_cran()
  skip_if_not_installed("symengine")
  # the second-order lag reads (which1 -12, -13, -14) came with rxode2lincmt
  # PR 58 (version 0.1.1.9001); older installs return other values
  skip_if_not_installed("rxode2lincmt")
  skip_if(utils::packageVersion("rxode2lincmt") < "0.1.1.9001",
          "needs rxode2lincmt PR 58 (second-order lag reads)")

  .lagTxt <- function(x) {
    .chr <- paste(x)
    rxFromSE(.chr)
  }

  .lagModel <- function(pk, lin, etas) {
    base <- rxode2(paste(c(pk, lin), collapse = "\n"))
    s <- rxS(base, promoteLinSens = TRUE)
    cpSE <- get("cp", envir = s)
    D <- function(e, v) symengine::D(e, symengine::Symbol(v))
    lines <- c(pk, paste0("cp <- ", .lagTxt(cpSE)), paste0("gl <- ", .lagTxt(D(cpSE, "tlag"))))
    for (a in seq_along(etas)) {
      lines <- c(
        lines,
        sprintf("g%d <- %s", a, .lagTxt(D(cpSE, etas[a]))),
        sprintf("hl%d <- %s", a, .lagTxt(D(D(cpSE, etas[a]), "tlag")))
      )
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
    nolag <- .lagModel(pk[-4], "cp <- linCmt(cl, v, ka)", etas)
    # the delay is an argument only when the model declares one
    expect_false(grepl("exp(tlag)", nolag, fixed = TRUE))
    expect_false(grepl(",-3,", nolag, fixed = TRUE))
  })

  .lagCheck <- function(ev) {
    m <- rxode2(txt)
    th <- c(theta, eta.cl = 0.1, eta.v = -0.15)
    r0 <- as.data.frame(rxSolve(m, th, ev, returnType = "data.frame"))
    skip_if(anyNA(r0$gl), "rxode2lincmt without the lag reads")
    for (col in c("gl", "hl1", "hl2")) {
      ref <- if (col == "gl") "cp" else paste0("g", substring(col, 3))
      fd <- .lagFd(m, th, ev, ref)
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
})
