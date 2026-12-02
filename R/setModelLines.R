#' Replace a model's lines, dropping its now-stale description
#'
#' @param ui rxUi model
#' @param modelLines list of model lines
#' @return compressed rxUi with the new lines
#' @noRd
.setModelLines <- function(ui, modelLines) {
  .ui <- rxUiDecompress(ui)
  if (exists("description", envir = .ui$meta)) {
    rm("description", envir = .ui$meta)
  }
  model(.ui) <- modelLines
  rxUiCompress(.ui)
}
