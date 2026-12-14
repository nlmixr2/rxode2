# The report of a syntax error, pinned exactly (see test-syntax-error-report.R).
# It records what the report prints, odd lines included, so a case fails on any
# change, not only on a wrong one.

.syntaxErrorReportPinned <- function(model) {
  withr::local_options(crayon.enabled = FALSE, rxode2.suppress.syntax.info = 0L)
  .out <- utils::capture.output(.msg <- tryCatch(rxode2(model), error = function(e) conditionMessage(e)))
  list(output = .out, message = .msg)
}

.expectSyntaxErrorReports <- function(cases) {
  for (.nm in names(cases)) {
    .case <- cases[[.nm]]
    .got <- .syntaxErrorReportPinned(.case$model)
    expect_identical(.got$output, .case$output, info = .nm)
    expect_identical(.got$message, .case$message, info = .nm)
  }
}
