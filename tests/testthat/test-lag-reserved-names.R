rxTest({
  # nlmixr2/rxode2#3069
  .model <- function(name, read) {
    paste(
      "d/dt(depot) <- -exp(tka) * depot",
      "d/dt(center) <- exp(tka) * depot - exp(tcl - tv) * center",
      paste(name, "<- center / exp(tv) * 1.5"),
      paste("d/dt(eff) <- 0.5 *", read, "- eff"),
      paste("cp2 <-", read),
      sep = "\n"
    )
  }
  .ev <- et(amt = 320, ii = 12, addl = 2) |> et(seq(0.5, 40, by = 1.7))
  .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
  .solve <- function(name, read) {
    .m <- rxode2(.model(name, read), calcSens = c("tcl", "tv"))
    .s <- rxSolve(.m, .p, .ev, returnType = "data.frame")
    names(.s) <- sub(paste0("^(rx__sens_)?", name, "(_BY_.*)?$"), "\\1aa\\2", names(.s))
    .s
  }

  test_that("a lagged variable with a name symengine reserves keeps its definition", {
    .ref <- .solve("aa", "lag0(aa)")
    for (.n in c("E", "I", "e", "Catalan", "EulerGamma", "GoldenRatio")) {
      .s <- .solve(.n, paste0("lag0(", .n, ")"))
      expect_equal(.s[names(.ref)], .ref, info = .n)
    }
  })

  test_that("a variable named like a dose history function is read as the variable", {
    .ref <- .solve("aa", "aa")
    expect_equal(.solve("tad", "tad")[names(.ref)], .ref)
  })
})
