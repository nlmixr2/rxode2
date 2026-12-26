# Shared by test-lincmt-hessian.R and test-lincmt-event-sens.R: a linCmt() model
# with cp, its first-order (g<a>) and second-order (h<a><b>) sensitivities in the
# etas.  Definitions only, like every helper file.

.hessModel <- function(pk, lin, etas) {
  base <- rxode2(paste(c(pk, lin), collapse = "\n"))
  s <- rxS(base, promoteLinSens = TRUE)
  .toRx <- function(e) {
    .chr <- as.character(e)
    rxFromSE(.chr)
  }
  cpSE <- get("cp", envir = s)
  cpTxt <- .toRx(cpSE)
  lines <- c(pk, paste0("cp <- ", cpTxt))
  for (a in seq_along(etas)) {
    gaTxt <- .toRx(symengine::D(cpSE, symengine::Symbol(etas[a])))
    lines <- c(lines, sprintf("g%d <- %s", a, gaTxt))
    # back into the model's symengine environment, then once more
    .rt <- paste0("rxGa = ", gaTxt)
    rxToSE(.rt, envir = s)
    ga <- get("rxGa", envir = s)
    for (b in a:length(etas)) {
      lines <- c(lines, sprintf("h%d%d <- %s", a, b, .toRx(symengine::D(ga, symengine::Symbol(etas[b])))))
    }
  }
  paste(lines, collapse = "\n")
}
