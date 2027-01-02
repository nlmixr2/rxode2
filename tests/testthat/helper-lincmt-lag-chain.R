# Shared by the test-lincmt-lag-chain*.R files: models with the derivatives of a
# modeled linCmt() lag written out (rxS(linCmtLag = TRUE)), and their check.
.lagD <- function(e, v) symengine::D(e, symengine::Symbol(v))

.lagTxt <- function(x) {
  .chr <- paste(x)
  rxFromSE(.chr)
}

.lagCp <- function(model) {
  get("cp", envir = rxS(rxode2(paste(model, collapse = "\n")), promoteLinSens = TRUE, linCmtLag = TRUE))
}

# `after` are the model lines following the linCmt() call
.lagModel <- function(pk, lin, etas, after = NULL, outFirst = FALSE) {
  cpSE <- .lagCp(c(pk, lin, after))
  gl <- .lagD(cpSE, "tlag")
  lines <- c(
    pk,
    after,
    paste0("cp <- ", .lagTxt(cpSE)),
    paste0("gl <- ", .lagTxt(gl)),
    paste0("hll <- ", .lagTxt(.lagD(gl, "tlag")))
  )
  for (a in seq_along(etas)) {
    lines <- c(
      lines,
      sprintf("g%d <- %s", a, .lagTxt(.lagD(cpSE, etas[a]))),
      sprintf("hl%d <- %s", a, .lagTxt(.lagD(.lagD(cpSE, etas[a]), "tlag"))),
      sprintf("lh%d <- %s", a, .lagTxt(.lagD(gl, etas[a])))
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

.lagPk <- c(
  "cl <- exp(tcl + eta.cl)",
  "v <- exp(tv + eta.v)",
  "ka <- exp(tka)",
  "alag(depot) <- exp(tlag)"
)
.lagTheta <- c(tcl = log(2), tv = log(20), tka = log(0.8), tlag = -1)
.lagEtas <- c("eta.cl", "eta.v")
# no observation on a (lagged) dose time: exp(-1) = 0.368 shifts the doses
.lagObs <- c(0.9, 1.7, 3.1, 5.3, 8.2, 11.6, 12.9, 14.2, 18.7, 23.1, 30.4, 40.8)

.lagCheck <- function(ev, model = .lagModel(.lagPk, "cp <- linCmt(cl, v, ka)", .lagEtas), th = .lagTheta, cov = NULL) {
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
