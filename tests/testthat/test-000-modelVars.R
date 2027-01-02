rxTest({
  .expectStrCmpParams <- function(obj, expected) {
    expect_equal(names(obj$strCmpParams), names(expected))
    expect_equal(obj$strCmpParams, expected)
    for (.nm in names(expected)) {
      expect_s3_class(obj$strCmpParams[[.nm]], "factor")
      expect_equal(levels(obj$strCmpParams[[.nm]]), levels(expected[[.nm]]))
      expect_equal(as.character(obj$strCmpParams[[.nm]]), as.character(expected[[.nm]]))
    }
  }

  test_that("modelvars", {
    skip_on_cran()
    rxUnloadAll()
    rigid.txt <- "
y1(0)    = 1
y2(0)    = 0
y3(0)    = 0.9
a1       = -2
a2       = 1.25
a3       = -0.5
d/dt(y1) = a1*y2*y3
d/dt(y2) = a2*y1*y3
d/dt(y3) = a3*y1*y2
"
    rigid0 <- rxGetModel(rigid.txt)

    rigid <- rxode2(rigid.txt)

    et <- eventTable()
    et$add.sampling(seq(0, 20, by = 0.01))

    out <- solve(rigid, et)

    expect_equal(rxModelVars(rigid), rxModelVars(rigid$cmpMgr$rxDll()))
    expect_equal(rxModelVars(rigid), rxModelVars(out))
    expect_equal(rigid0, rxModelVars(rigid))
  })

  test_that("modelvars track exhaustive string comparison covariates", {
    skip_on_cran()
    rxUnloadAll()

    modTxt <- "
x = 1
if (covB == \"same\" ||
    covA == \"alpha\" ||
    \"beta\" == covA ||
    covA != \"alpha\" ||
    \"same\" != covB ||
    covC == \"shared\" ||
    \"shared\" == covA ||
    covB == \"same\" ||
    ID == \"drop\" ||
    \"drop2\" != id ||
    covC != \"shared\" ||
    covB == \"gamma\" ||
    \"alpha\" == covB ||
    covA == \"beta\" ||
    covC == \"omega\") {
  x = 0
}
"

    expected <- list(
      covB = factor(c("same", "gamma", "alpha"), levels = c("same", "gamma", "alpha")),
      covA = factor(c("alpha", "beta", "shared"), levels = c("alpha", "beta", "shared")),
      covC = factor(c("shared", "omega"), levels = c("shared", "omega"))
    )

    parsed <- rxGetModel(modTxt)
    compiled <- rxode2(modTxt)

    .expectStrCmpParams(parsed, expected)
    .expectStrCmpParams(rxModelVars(compiled), expected)

    expect_equal(parsed, rxModelVars(compiled))
  })

  test_that("blank modelvars has same size", {
    blank <- rxModelVars("")
    full <- rxModelVars("y = 1")
    expect_equal(length(rxModelVars(blank)), length(full))
    expect_length(blank$strCmpParams, 0)
    expect_equal(names(blank$strCmpParams), character(0))
    expect_equal(
      tail(names(full), 9),
      c(
        "splitBolus",
        "strCmpParams",
        "md5",
        "splitInfusion",
        "splitInfusionBolus",
        "splitBolusInfusion",
        "transitDose",
        "readFirst",
        "infusionInto"
      )
    )
  })

  test_that("rxModelVars() of an unnamed list is an R error, not a crash (#2312)", {
    .msg <- "need an rxode2-type object to extract model variables"
    expect_error(rxModelVars(list()), .msg)
    expect_error(rxModelVars_(list()), .msg)
    expect_error(rxModelVars(list(1, "a")), .msg)
  })
})
