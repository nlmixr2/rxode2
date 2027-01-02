rxTest({
  .mk <- function(dose) {
    .f <- eval(parse(
      text = paste0(
        "function() {\n ini({\n tka <- 0.45; tcl <- 1; tv <- 3.45\n eta.v ~ 0.1\n sd1 <- 0.7\n })\n",
        " model({\n ka <- exp(tka)\n cl <- exp(tcl)\n v <- exp(tv + eta.v)\n",
        " d/dt(depot) <- -ka * depot\n d/dt(center) <- ka * depot - cl / v * center\n ",
        dose,
        "\n cp <- center / v\n cp ~ add(sd1)\n })\n}"
      )
    ))
    rxUiDecompress(rxode2(.f))
  }
  # (the last line is the endpoint)
  .lines <- function(ui) .rxModelDoseLines(ui, as.call(c(list(quote(`{`)), ui$lstExpr[-length(ui$lstExpr)])))

  test_that("a model without dosing calls has no dosing lines, records or added data", {
    .ui <- .mk("")
    .d <- data.frame(ID = 1, TIME = 0:1, AMT = c(1, 0), EVID = 1:0)
    expect_false(.rxModelDoseHas(.ui$lstExpr[[1]]))
    expect_null(.lines(.ui))
    expect_null(.rxModelDoseRecords(.ui))
    expect_identical(.rxModelDoseData(.ui, .d), .d)
    expect_length(.rxModelDoseSplit(.ui), 0L)
  })

  test_that("the dosing lines give the model's doses in a model generated without them", {
    .base <- c(
      "param(tka, tcl, tv, eta.v)",
      "d/dt(depot) = -exp(tka) * depot",
      "d/dt(center) = exp(tka) * depot - exp(tcl) / exp(tv + eta.v) * center"
    )
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45, eta.v = 0.2)
    .ev <- et(amt = 100) |> et(seq(0, 12, by = 0.5))
    for (.dose in c(
      "if (t > 5 & t < 6) bolus(v / 2, depot)",
      "a2 <- 5 * v\n if (t > 5) {\n if (t < 6) bolus(a2, depot)\n }",
      "if (t > 5 & t < 6) infuseDur(20, 2, center)",
      "if (t > 5 & t < 6) bolus(center / 4 + 1, depot)",
      "if (t > 5 & t < 6) bolus(center, center)",
      "if (t > 5 & t < 6) replace(30, center)",
      "if (t > 5 & t < 6) reset()",
      "if (t > 5 & t < 6) evid_(t, 1, 0, -center)",
      "if (t > 5 & t < 6) evid_(t, 1, 0, \"-center\")",
      "splitBolus(depot, depot, center)\n if (t > 5 & t < 6) bolus(20, depot)"
    )) {
      .ui <- .mk(.dose)
      .l <- .lines(.ui)
      .mod <- rxode2(paste(c(.rxModelDoseSplit(.ui), .base, .l), collapse = "\n"))
      .a <- rxSolve(.mod, .p, .ev, returnType = "data.frame")
      .b <- rxSolve(
        .ui$simulationModel,
        c(.p, sd1 = 0.7, rxerr.cp = 0),
        .ev,
        returnType = "data.frame"
      )
      expect_equal(.a$center, .b$center, tolerance = 1e-5, info = .dose)
      # the doses do act
      .none <- rxSolve(rxode2(paste(.base, collapse = "\n")), .p, .ev, returnType = "data.frame")
      expect_false(isTRUE(all.equal(.a$center, .none$center, tolerance = 1e-3)), info = .dose)
    }
  })

  test_that("a compartment name is kept and the same name as an amount is a value", {
    .l <- .lines(.mk("if (t > 5 & t < 6) bolus(center, center)"))
    expect_true(any(grepl("^rxDoseArg1~", .l)))
    expect_true(any(grepl("bolus\\(rxDoseArg1, *center", .l)))
  })

  test_that("the records describe each dosing call", {
    .r <- .rxModelDoseRecords(.mk(paste(
      "if (t > 5 & t < 6) replace(0, center)",
      "if (t > 9 & t < 10) infuse(20, 5, depot)",
      "if (t > 11 & t < 12) reset()",
      "if (t > 12 & t < 13) phantom(20, depot)",
      sep = "\n "
    )))
    expect_equal(.r$EVID, c(5, 1, 3))
    expect_equal(.r$RATE, c(0, 5, 0))
    expect_equal(.r$AMT, c(1, 20, 0))
  })

  test_that("the records take the data's way of naming a compartment", {
    .d <- data.frame(ID = 1, TIME = 0:1, AMT = c(1, 0), EVID = 1:0)
    .ui <- .mk("if (t > 5 & t < 6) bolus(20, center)")
    expect_equal(tail(.rxModelDoseData(.ui, .d)$CMT, 1), 2)
    .d$CMT <- factor(c("depot", "center"))
    expect_equal(tail(.rxModelDoseData(.ui, .d)$CMT, 1), "center")
    # a compartment that is turned off keeps its sign
    .off <- .mk("if (t > 5 & t < 6) evid_(t, 1, 0, -2)")
    expect_equal(tail(.rxModelDoseData(.off, .d)$CMT, 1), "-center")
  })
})
