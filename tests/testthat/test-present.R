rxTest({
  .m <- rxode2({
    d/dt(a) <- -0.1 * a
    w <- WT
    p <- present(WT)
    n <- is.na(WT)
    cl <- 70
    if (present(WT)) {
      cl <- WT
    }
  })
  .d <- data.frame(ID = rep(1:3, each = 3), TIME = 0:2, EVID = c(1, 0, 0), AMT = c(100, 0, 0))
  .solve <- function(...) rxSolve(.m, ..., returnType = "data.frame")

  test_that("present() makes its argument an optional input", {
    expect_equal(rxModelVars(.m)$optional, "WT")
    expect_true("WT" %in% rxModelVars(.m)$params)
    expect_equal(rxModelVars(rxNorm(.m))$optional, "WT")
    expect_equal(rxModelVars("b=WT")$optional, character(0))
    expect_error(rxSolve(rxode2("b=WT"), .d), "required for solving")
  })

  test_that("an input nothing supplies is NA and not present", {
    for (.cores in 1:2) {
      .s <- .solve(.d, cores = .cores)
      expect_true(all(.s$p == 0 & .s$n == 1 & is.na(.s$w) & .s$cl == 70))
    }
    expect_false("WT" %in% names(rxSolve(.m, .d)$params))
  })

  test_that("data, iCov and params supply an input", {
    .s <- .solve(cbind(.d, WT = 1:9))
    expect_true(all(.s$p == 1 & .s$n == 0))
    expect_equal(.s$cl, c(2, 3, 5, 6, 8, 9))
    .s <- .solve(.d, iCov = data.frame(ID = 1:3, WT = 5:7))
    expect_true(all(.s$p == 1))
    expect_equal(.s$cl[order(.s$id, .s$time)], .s$WT[order(.s$id, .s$time)])
    .s <- .solve(.d, params = c(WT = 50))
    expect_true(all(.s$p == 1 & .s$cl == 50))
    # NA is a supplied value
    .s <- .solve(.d, params = c(WT = NA_real_))
    expect_true(all(.s$p == 1 & .s$n == 1))
    .s <- suppressWarnings(.solve(cbind(.d, WT = NA_real_)))
    expect_true(all(.s$p == 1))
  })

  test_that("present() does not see a value the model gives the input", {
    .r <- rxode2("d/dt(a)=-0.1*a; WT = WT*2; p = present(WT)")
    expect_true(all(rxSolve(.r, .d, returnType = "data.frame")$p == 0))
    .s <- rxSolve(.r, .d, params = c(WT = 2), returnType = "data.frame")
    expect_true(all(.s$p == 1 & .s$WT == 4))
  })

  test_that("present() works in d/dt(), with dotted names and after serialization", {
    .r <- rxode2("d/dt(a) = -0.1*a*(1 + present(w.t)); p = present(w.t)")
    .e <- et(amt = 100) |> et(1)
    expect_equal(rxSolve(.r, .e, returnType = "data.frame")$a, 100 * exp(-0.1), tolerance = 1e-5)
    expect_equal(rxSolve(.r, .e, params = c(w.t = 0), returnType = "data.frame")$a, 100 * exp(-0.2), tolerance = 1e-5)
    .f <- withr::local_tempfile(fileext = ".rxbin")
    rxSolve(.r, .e, serializeFile = .f)
    expect_equal(rxSolve(.r, .f)$p, 0)
  })

  test_that("present() takes the name of an input", {
    for (.code in c(
      "b=present(1)",
      "b=present(x+y)",
      "b=present()",
      "b=present(x,y)",
      "b=present(time)",
      "WT=70;b=present(WT)",
      "WT=70*x;b=present(WT)",
      "d/dt(a)=-1;b=present(a)"
    )) {
      expect_error(suppressMessages(rxModelVars(.code)), info = .code)
    }
  })

  test_that("an absent input does not reach the pruned model or its derivatives", {
    .p <- rxPrune("cl=exp(ETA[1]);if(present(WT)){cl=cl*(WT/70)^0.75};d/dt(a)=-cl*a")
    expect_equal(rxToSE("present(WT)"), "present(WT)")
    expect_equal(rxFromSE("present(WT)"), "present(WT)")
    expect_equal(rxFromSE("Derivative(present(a),a)"), "0")
    .g <- suppressMessages(rxode2(.p, calcSens = "ETA[1]"))
    .e <- et(amt = 100) |> et(1)
    .s <- rxSolve(.g, .e, params = c("ETA[1]" = 0), returnType = "data.frame")
    expect_equal(.s$a, 100 * exp(-1), tolerance = 1e-5)
    expect_equal(.s$rx__sens_a_BY_ETA_1___, -100 * exp(-1), tolerance = 1e-5)
  })

  test_that("a ui model can have an optional covariate", {
    .f <- function() {
      ini({
        tcl <- 1
        add.sd <- 0.1
      })
      model({
        cl <- exp(tcl)
        if (present(WT)) {
          cl <- cl * WT / 70
        }
        d/dt(a) <- -cl * a
        cp <- a
        cp ~ add(add.sd)
      })
    }
    expect_equal(rxSolve(.f, .d, returnType = "data.frame")$cl, rep(exp(1), 6))
    expect_equal(rxSolve(.f, cbind(.d, WT = 140), returnType = "data.frame")$cl, rep(2 * exp(1), 6))
  })

  test_that("present(cmt) names the CMT input in any case", {
    .m <- rxode2("a = present(cmt)")
    expect_identical(rxModelVars(.m)$params, "CMT")
    # the translated data always have a CMT
    expect_equal(suppressWarnings(rxSolve(.m, et(0), returnType = "data.frame"))$a, 1)
  })
})
