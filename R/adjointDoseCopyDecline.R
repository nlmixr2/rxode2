## Why the dose copies of .rxAdjointDoseTangents() cannot carry the jump of a model, or NULL.
##
## The split copies count as doses (dosenum(), dose(), podo(), transit()); a lag that moves with an eta moves every
## time since a dose (tad(), tlast(), ...); and splitInfusion() does not reach the doses evid_() pushes, whose amount
## may also move with an eta.  None of these is a term of the copies.
## `mv` the model variables, `lag` whether an eta moves the lag.
.rxAdjointDoseCopyDecline <- function(mv, lag) {
  .reads <- function(fns) {
    grepl(paste0("(^|[^A-Za-z0-9_.])(", fns, ")\\("), mv$model[["normModel"]])
  }
  if (.reads("dosenum|dose0?|podo0?|transit")) {
    return("an eta in a dosing modifier of a model that reads dosenum(), dose(), podo() or transit()")
  }
  # (and the reserved variable tlast, written without parentheses)
  .tlast <- grepl("(^|[^A-Za-z0-9_.])tlast($|[^A-Za-z0-9_.(])", mv$model[["normModel"]])
  if (lag && (.tlast || .reads("tad0?|tafd0?|tlast0?|tfirst0?"))) {
    return("an eta in the lag of a dose into a model that reads the time since a dose (tad(), tlast(), ...)")
  }
  if (isTRUE(unname(mv$flags["evid_"]) > 0L)) {
    return("an eta in a dosing modifier of a model that pushes doses with evid_()")
  }
  NULL
}
