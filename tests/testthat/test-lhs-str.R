rxTest({
  # the printed syntax-error listing of a model that fails to parse (the
  # condition itself says "see above")
  .listing <- function(code) {
    capture.output(expect_error(rxode2parse(code), "syntax errors", fixed = TRUE))
  }

  test_that("test lhs string assign lhs expression information", {
    p <- rxode2parse('a="oh no"')
    expect_equal(p$lhs, "a")
    expect_equal(p$slhs, character(0))
    expect_equal(p$strAssign, list(a = "oh no"))

    p <- rxode2parse('a<-"oh no"')
    expect_equal(p$lhs, "a")
    expect_equal(p$slhs, character(0))
    expect_equal(p$strAssign, list(a = "oh no"))

    p <- rxode2parse('a~"oh no"')
    expect_equal(p$slhs, "a")
    expect_equal(p$lhs, character(0))
    expect_equal(p$strAssign, list(a = "oh no"))

    p <- rxode2parse('a<-"oh no"\nb<-3+40')
    expect_equal(p$lhs, c("a", "b"))
    expect_equal(p$slhs, character(0))
    expect_equal(p$strAssign, list(a = "oh no"))
    expect_equal(p$lhsStr, c(a = TRUE, b = FALSE))

    p <- rxode2parse(
      '
if (APGAR == 10 || APGAR == 8 || APGAR == 9) {
    tAPGAR <- "High"
  } else if (APGAR == 1 || APGAR == 2 || APGAR == 3) {
    tAPGAR <- "Low"
  } else if (APGAR == 4 || APGAR == 5 || APGAR == 6 || APGAR == 7) {
    tAPGAR <- "Med"
  } else {
    tAPGAR<- "Med"
  }
'
    )

    expect_equal(p$strAssign, list(tAPGAR = c("High", "Low", "Med")))
    expect_equal(p$lhsStr, c(tAPGAR = TRUE))
    expect_equal(p$lhs, "tAPGAR")
    expect_equal(p$slhs, character(0))
    expect_equal(p$params, "APGAR")
    expect_equal(
      p$model["normModel"],
      c(
        normModel = "if (APGAR==10||APGAR==8||APGAR==9){\ntAPGAR <-\"High\";\n}\nelse {\nif (APGAR==1||APGAR==2||APGAR==3){\ntAPGAR <-\"Low\";\n}\nelse {\nif (APGAR==4||APGAR==5||APGAR==6||APGAR==7){\ntAPGAR <-\"Med\";\n}\nelse {\ntAPGAR <-\"Med\";\n}\n}\n}\n"
      )
    )

    p <- rxode2parse(
      '
if (APGAR == 10 || APGAR == 8 || APGAR == 9) {
    tAPGAR <- "High"
  } else if (APGAR == 1 || APGAR == 2 || APGAR == 3) {
    tAPGAR <- "Low"
  } else if (APGAR == 4 || APGAR == 5 || APGAR == 6 || APGAR == 7) {
    tAPGAR <- "Med"
  } else {
    tAPGAR<- "Med"
  }
   tAPGAR <- 1
'
    )

    p <- rxode2parse('levels(tAPGAR) <- c("High", "Med", "Low")\ntAPGAR <- "Low"')

    expect_equal(p$strAssign, list(tAPGAR = c("High", "Med", "Low")))
    expect_equal(p$lhsStr, c(tAPGAR = TRUE))
    expect_equal(p$lhs, "tAPGAR")
    expect_equal(p$slhs, character(0))
    expect_equal(
      p$model["normModel"],
      c(normModel = "levels(tAPGAR) <- c(\"High\", \"Med\", \"Low\");\ntAPGAR <-\"Low\";\n")
    )
  })

  f <- function() {
    expect_error(rxode2parse('a <- "matt"; a<- 2'))
    expect_error(rxode2parse('a <- "matt"; a<- 1'), NA)
    expect_error(rxode2parse('a <- "matt"; a <- "rxode2"; a<- 2'), NA)
    expect_error(rxode2parse('a <- "matt"; a <- "rxode2"; a<- 3'))
    expect_error(rxode2parse('a <- "matt"; a(0)<- 2'))
    expect_error(rxode2parse('a <- b; a <- "str"'))
    expect_error(rxode2parse('a <- 1; a <- "str"'))
    expect_error(rxode2parse("d/dt(a) <- -kel; a <- \"str\""))
    expect_error(rxode2parse("rate(a) <- -kel; a <- \"str\""))
    expect_error(rxode2parse("dur(a) <- -kel; a <- \"str\""))
    expect_error(rxode2parse("alag(a) <- -kel; a <- \"str\""))
    expect_error(rxode2parse("a(0) <- -kel; a <- \"str\""))
    expect_error(rxode2parse("a(0) <- 1; a <- \"str\""))
    expect_error(rxode2parse('a <- "matt"; d/dt(a)<- 2'))
    expect_error(rxode2parse('a <- "matt"; rate(a)<- 2'))
    expect_error(rxode2parse('a <- "matt"; dur(a)<- 2'))
    expect_error(rxode2parse('a <- "matt"; alag(a)<- 2'))
    expect_error(rxode2parse("a <- \"str\"; a(0) <- -kel"))
    expect_error(rxode2parse("a <- \"str\"; a(0) <- 1"))
    # so that pruned expressions can work
    expect_error(rxode2parse("a <- \"str\"; a <- 1+5"), NA)
    expect_error(rxode2parse("a <- \"str\"; a <- -1+5"), NA)
    expect_error(rxode2parse("a <- \"str\"; a <- +1+5"), NA)
  }

  test_that("test lhs string assign rxode2.syntax.allow.ini=TRUE", {
    withr::with_options(list(rxode2.syntax.allow.ini = TRUE, rxode2.syntax.require.ode.first = FALSE), {
      f()
    })
  })

  test_that("test lhs string assign rxode2.syntax.allow.ini=FALSE", {
    withr::with_options(list(rxode2.syntax.allow.ini = FALSE, rxode2.syntax.require.ode.first = FALSE), {
      f()
    })
  })

  test_that("lhs solve; tests lhs assign & str equals with lhs", {
    rx <- rxode2({
      if (t < 10) {
        a <- "<10"
      } else {
        a <- ">=10"
      }
      b <- 1
      if (a == "<10") {
        b <- 0;
      }
    })

    e <- et(1:20)

    s <- rxSolve(rx, e, returnType = "data.frame")

    expect_true(all(s$a[s$time < 10] == "<10"))
    expect_true(all(s$a[s$time >= 10] == ">=10"))
    expect_true(all(s$b[s$time < 10] == 0))
    expect_true(all(s$b[s$time >= 10] == 1))
  })

  test_that("out of bounds solve gives NA for factors", {
    rx <- rxode2({
      if (t < 10) {
        a <- "<10"
      } else {
        a <- ">=10"
      }
      a <- 1-3
      b <- 1
      if (a == "<10") {
        b <- 0;
      }
    })

    e <- et(1:20)

    s <- rxSolve(rx, e, returnType = "data.frame")

    expect_true(all(is.na(s$a)))

    rx <- rxode2({
      if (t < 10) {
        a <- "<10"
      } else {
        a <- ">=10"
      }
      a <- 1+20
      b <- 1
      if (a == "<10") {
        b <- 0;
      }
    })

    s <- rxSolve(rx, e, returnType = "data.frame")

    expect_true(all(is.na(s$a)))
  })

  test_that("lhs solve; tests lhs levels & str equals with lhs", {
    rx <- rxode2({
      levels(a) <- c("<10", ">=10")
      if (t < 10) {
        a <- 1
      } else {
        a <- 2
      }
      b <- 1
      if (a == "<10") {
        b <- 0;
      }
    })

    e <- et(1:20)

    s <- rxSolve(rx, e, returnType = "data.frame")

    expect_true(all(s$a[s$time < 10] == "<10"))
    expect_true(all(s$a[s$time >= 10] == ">=10"))
    expect_true(all(s$b[s$time < 10] == 0))
    expect_true(all(s$b[s$time >= 10] == 1))
  })

  test_that("levels1 statement solve", {
    rx <- rxode2({
      levels(a) <- "<10"
      if (t < 10) {
        a <- 1
      } else {
        a <- ">=10"
      }
      b <- 1
      if (a == "<10") {
        b <- 0;
      }
    })

    e <- et(1:20)

    s <- rxSolve(rx, e, returnType = "data.frame")

    expect_true(all(s$a[s$time < 10] == "<10"))
    expect_true(all(s$a[s$time >= 10] == ">=10"))
    expect_true(all(s$b[s$time < 10] == 0))
    expect_true(all(s$b[s$time >= 10] == 1))
  })

  test_that("levels extraction", {
    rx <- function() {
      model({
        levels(a) <- c("<10", ">=10")
        if (t < 10) {
          a <- 1
        } else {
          a <- 2
        }
        b <- 1
        if (a == "<10") {
          b <- 2;
        }
      })
    }

    rx <- rx()

    expect_equal(rx$levels, list(str2lang("levels(a) <- c(\"<10\", \">=10\")")))

    rx <- function() {
      model({
        levels(a) <- c("<10", ">=10")
        levels(b) <- c("low", "high")
        if (t < 10) {
          a <- 1
        } else {
          a <- 2
        }
        b <- 1
        if (a == "<10") {
          b <- 2;
        }
      })
    }

    rx <- rx()

    expect_equal(
      rx$levels,
      list(str2lang("levels(a) <- c(\"<10\", \">=10\")"), str2lang("levels(b) <- c(\"low\", \"high\")"))
    )

    rx <- function() {
      model({
        levels(a) <- c("<10", ">=10")
        levels(b) <- c("low", "high")
        levels(c) <- c("funny")
        if (t < 10) {
          a <- 1
        } else {
          a <- 2
        }
        b <- 1
        if (a == "<10") {
          b <- 2;
        }
        c <- 1
      })
    }

    rx <- rx()

    expect_equal(
      rx$levels,
      list(
        str2lang("levels(a) <- c(\"<10\", \">=10\")"),
        str2lang("levels(b) <- c(\"low\", \"high\")"),
        str2lang("levels(c) <- \"funny\"")
      )
    )
  })

  test_that("test symengine translation to integers", {
    v <- rxModelVars(
      "
levels(a) <- c(\"<10\", \">=10\")
b <- (a == \"<10\")*1 + (a == \">=10\")*2
"
    )

    s <- rxS(v)
    v <- as.character(s$b)
    expect_error(rxFromSE(v), NA)

    expect_equal(.rxPrune(str2lang("{a<-'a'; b<-1}"), strAssign = list(a = "a")), "a<-1\nb<-1")

    expect_equal(.rxPrune(str2lang("{a<-'a'; b<-1}"), strAssign = list(a = c("b", "a"))), "a<-2\nb<-1")

    expect_equal(.rxPrune(str2lang("{a<-'a'; b<-1}"), strAssign = list(c = c("b", "a"))), "a<-\"a\"\nb<-1")

    expect_equal(.rxPrune(str2lang("{b <- (a == 'a')}"), strAssign = list(c = c("b", "a"))), "b<-(a==\"a\")")

    expect_equal(.rxPrune(str2lang("{b <- (a == 'a')}"), strAssign = list(a = c("b", "a"))), "b<-(a==2)")

    expect_equal(.rxPrune(str2lang("{b <- (a == 'a')}"), strAssign = list(a = c("a"))), "b<-(a==1)")

    ## No test the other direction
    expect_equal(.rxPrune(str2lang("{b <- ('a' == a)}"), strAssign = list(c = c("b", "a"))), "b<-(\"a\"==a)")

    expect_equal(.rxPrune(str2lang("{b <- ('a' == a)}"), strAssign = list(a = c("b", "a"))), "b<-(2==a)")

    expect_equal(.rxPrune(str2lang("{b <- ('a' == a)}"), strAssign = list(a = c("a"))), "b<-(1==a)")

    ## neq
    expect_equal(.rxPrune(str2lang("{b <- (a != 'a')}"), strAssign = list(c = c("b", "a"))), "b<-(a!=\"a\")")

    expect_equal(.rxPrune(str2lang("{b <- (a != 'a')}"), strAssign = list(a = c("b", "a"))), "b<-(a!=2)")

    expect_equal(.rxPrune(str2lang("{b <- (a != 'a')}"), strAssign = list(a = c("a"))), "b<-(a!=1)")

    ## No test the other direction
    expect_equal(.rxPrune(str2lang("{b <- ('a' != a)}"), strAssign = list(c = c("b", "a"))), "b<-(\"a\"!=a)")

    expect_equal(.rxPrune(str2lang("{b <- ('a' != a)}"), strAssign = list(a = c("b", "a"))), "b<-(2!=a)")

    expect_equal(.rxPrune(str2lang("{b <- ('a' != a)}"), strAssign = list(a = c("a"))), "b<-(1!=a)")
  })

  test_that("a global object named like a string variable is not its symbol", {
    # a model variable's symbol is bound in the translation environment, whose
    # parents reach the global environment and the attached packages; an object
    # of the same name there must not stand in for it.  The comparison is
    # translated by .rxToSENameOrAtomic(), the product by the symbol walk in
    # .rxToSEenvRhs(); both bind an ordinary (not reserved) name
    .models <- list(
      comparison = list(
        code = "\nlevels(a) <- c(\"<10\", \">=10\")\nb <- (a == \"<10\")*1 + (a == \">=10\")*2\n",
        want = "1.0*rxEq(a, rxQ___3C10__rxQ) + 2.0*rxEq(a, rxQ___3E_3D10__rxQ)"
      ),
      product = list(code = "\nlevels(a) <- c(\"x\", \"y\")\nb <- a * 2\n", want = "2.0*a")
    )
    withr::defer(if (exists("a", envir = globalenv(), inherits = FALSE)) rm("a", envir = globalenv()))
    .shapes <- list(
      NULL,
      "p",
      1,
      c("p", "q"),
      1:3,
      function(...) 1,
      new.env(),
      quote(x + y),
      list(1, 2)
    )
    for (.m in names(.models)) {
      if (exists("a", envir = globalenv(), inherits = FALSE)) {
        rm("a", envir = globalenv())
      }
      .code <- .models[[.m]]$code
      .want <- .models[[.m]]$want
      expect_identical(as.character(rxS(rxModelVars(.code))$b), .want, label = paste(.m, "without a global"))
      for (.i in seq_along(.shapes)) {
        assign("a", .shapes[[.i]], envir = globalenv())
        expect_identical(
          as.character(rxS(rxModelVars(.code))$b),
          .want,
          label = paste(.m, "with global a, shape", .i)
        )
      }
    }
  })

  test_that("a global named like the THETA/ETA bookkeeping of a translation does not change it", {
    # ..maxTheta and ..maxEta are kept in the translation environment itself
    .code <- "y <- THETA[3] + ETA[2]"
    withr::defer(
      for (.n in c("..maxTheta", "..maxEta")) {
        if (exists(.n, envir = globalenv(), inherits = FALSE)) rm(list = .n, envir = globalenv())
      }
    )
    .s <- rxS(rxModelVars(.code))
    expect_identical(c(.s$..maxTheta, .s$..maxEta), c(3, 2))
    assign("..maxTheta", 99, envir = globalenv())
    assign("..maxEta", 77, envir = globalenv())
    .s <- rxS(rxModelVars(.code))
    expect_identical(c(.s$..maxTheta, .s$..maxEta), c(3, 2))
  })

  test_that("a global ..fixR or rx_r_ does not change the combined1 residual of .rxFixR()", {
    withr::defer(
      for (.n in c("..fixR", "rx_r_")) {
        if (exists(.n, envir = globalenv(), inherits = FALSE)) rm(list = .n, envir = globalenv())
      }
    )
    assign("..fixR", TRUE, envir = globalenv())
    assign("rx_r_", symengine::S("g"), envir = globalenv())
    .m <- new.env(parent = loadNamespace("symengine"))
    assign("rx_r_", symengine::S("sd"), envir = .m)
    .rxFixR(.m, "combined1")
    expect_identical(as.character(.m$rx_r_), "sd^2.0")
    expect_true(.m$..fixR)
    # a model without its own rx_r_ is left alone
    .m <- new.env(parent = loadNamespace("symengine"))
    .rxFixR(.m, "combined1")
    expect_false(exists("rx_r_", envir = .m, inherits = FALSE))
    expect_false(exists("..fixR", envir = .m, inherits = FALSE))
  })

  test_that("simulation model will include string information", {
    f <- function() {
      ini({
        tka <- 0.45
        tcl <- log(c(0, 2.7, 100))
        tv <- 3.45
        cl.wt <- 0
        v.wt <- 0
        eta.ka ~ 0.6
        eta.cl ~ 0.3
        eta.v ~ 0.1
        add.sd <- 0.7
      })
      model({
        if (time > 10) {
          timeText <- "time > 10"
        } else {
          timeText <- "time <= 10"
        }
        ka <- exp(tka + eta.ka)
        cl <- exp(tcl + eta.cl)+ WT ^ 2* cl.wt
        v <- exp(tv + eta.v+ WT * v.wt + b + c + d)
        linCmt() ~ add(add.sd)
      })
    }

    ui <- rxode(f)

    expect_error(ui$simulationModel, NA)

    mod <- ui$simulationModel

    expect_equal(rxModelVars(mod)$strAssign, list(timeText = c("time > 10", "time <= 10")))

    expect_error(ui$simulationIniModel, NA)

    mod <- ui$simulationIniModel

    expect_equal(rxModelVars(mod)$strAssign, list(timeText = c("time > 10", "time <= 10")))
  })

  test_that("CENS column does not produce malformed factor LHS columns", {
    rx <- rxode2({
      ka <- exp(tka)
      cl <- exp(tcl)
      v  <- exp(tv)
      d/dt(depot) = -ka * depot
      d/dt(cent)  = ka * depot - cl / v * cent
      cp = cent / v
    })
    # 3 subjects x 6 rows = 18 events; dfN = 7 (ID, TIME, EVID, AMT, DV, CMT, CENS).
    # glhs_str starts at gcens[2*7=14]; events 14-17 have CENS=1, which corrupts
    # glhs_str[0..3] = lhs_str for ka, cl, v, cp.
    dat <- data.frame(
      ID = rep(1:3, each = 6),
      TIME = rep(c(0, 0.5, 1.0, 1.5, 2.0, 2.5), 3),
      EVID = rep(c(1L, 0L, 0L, 0L, 0L, 0L), 3),
      AMT = rep(c(10, NA, NA, NA, NA, NA), 3),
      DV = rep(c(NA, 3.0, 2.0, 1.5, 1.0, 0.5), 3),
      CMT = rep(c(1L, 2L, 2L, 2L, 2L, 2L), 3),
      CENS = c(rep(0L, 14), rep(1L, 4))
    )
    params <- c(tka = log(0.5), tcl = log(0.3), tv = log(8))
    ret <- rxSolve(rx, params, dat)
    df <- as.data.frame(ret)
    for (col in c("ka", "cl", "v", "cp")) {
      expect_true(is.numeric(df[[col]]), label = paste0(col, " must be numeric, not a factor"))
      expect_true(any(!is.na(df[[col]])), label = paste0(col, " must not be all NA"))
    }
  })

  test_that("string comparisons use the string assignment numbering (#1456)", {
    m <- rxode2({
      tRACE <- "A"
      if (RACE == 2) tRACE <- "B"
      isB <- (tRACE == "B")
      isB2 <- ("B" == tRACE)
      notB <- (tRACE != "B")
      isC <- (tRACE == "C")
    })
    expect_equal(rxModelVars(m)$strAssign, list(tRACE = c("A", "B", "C")))
    s <- as.data.frame(rxSolve(m, data.frame(id = 1:2, time = 1, RACE = 1:2)))
    expect_equal(as.character(s$tRACE), c("A", "B"))
    expect_equal(s$isB, c(0, 1))
    expect_equal(s$isB2, c(0, 1))
    expect_equal(s$notB, c(1, 0))
    expect_equal(s$isC, c(0, 0))

    # comparison parsed before the first assignment
    m2 <- rxode2({
      isB <- 0
      if (time > 1) isB <- (tRACE == "B")
      tRACE <- "A"
      if (RACE == 2) tRACE <- "B"
      isA <- (tRACE == "A")
    })
    expect_equal(rxModelVars(m2)$strAssign, list(tRACE = c("B", "A")))
    # at time 2 the comparison sees the previous record's value
    s <- as.data.frame(rxSolve(m2, data.frame(id = rep(1:2, each = 2), time = rep(1:2, 2), RACE = rep(1:2, each = 2))))
    expect_equal(as.character(s$tRACE), c("A", "A", "B", "B"))
    expect_equal(s$isA, c(1, 1, 0, 0))
    expect_equal(s$isB, c(0, 0, 0, 1))

    # several literals compared before the first assignment keep their order
    m4 <- rxode2({
      isB <- 0
      isC <- 0
      if (time > 1) {
        isB <- (tRACE == "B")
        isC <- (tRACE == "C")
      }
      tRACE <- "A"
      if (RACE == 2) tRACE <- "C"
      isC2 <- (tRACE == "C")
    })
    expect_equal(rxModelVars(m4)$strAssign, list(tRACE = c("B", "C", "A")))
    s <- as.data.frame(rxSolve(m4, data.frame(id = rep(1:2, each = 2), time = rep(1:2, 2), RACE = rep(1:2, each = 2))))
    expect_equal(as.character(s$tRACE), c("A", "A", "C", "C"))
    expect_equal(s$isB, c(0, 0, 0, 0))
    expect_equal(s$isC, c(0, 0, 0, 1))
    expect_equal(s$isC2, c(0, 0, 1, 1))

    # levels() declared after a comparison
    m5 <- rxode2({
      isC <- 0
      isA <- 0
      if (time > 1) {
        isC <- (tRACE == "C")
        isA <- (tRACE == "A")
      }
      levels(tRACE) <- c("A", "B")
      tRACE <- "A"
      if (RACE == 2) tRACE <- "B"
      isB <- (tRACE == "B")
    })
    expect_equal(rxModelVars(m5)$strAssign, list(tRACE = c("C", "A", "B")))
    s <- as.data.frame(rxSolve(m5, data.frame(id = rep(1:2, each = 2), time = rep(1:2, 2), RACE = rep(1:2, each = 2))))
    expect_equal(as.character(s$tRACE), c("A", "A", "B", "B"))
    expect_equal(s$isB, c(0, 0, 1, 1))
    expect_equal(s$isA, c(0, 1, 0, 0))
    expect_equal(s$isC, c(0, 0, 0, 0))

    # levels() declared first
    m3 <- rxode2({
      levels(tRACE) <- c("A", "B")
      tRACE <- "A"
      if (RACE == 2) tRACE <- "B"
      isB <- (tRACE == "B")
    })
    s <- as.data.frame(rxSolve(m3, data.frame(id = 1:2, time = 1, RACE = 1:2)))
    expect_equal(s$isB, c(0, 1))
  })

  test_that("an out-of-range string assignment names the allowed values", {
    expect_match(
      .listing('a <- "matt"; a<- 2'),
      "the string variable 'a' can only be 1 or 'matt':",
      fixed = TRUE,
      all = FALSE
    )
    expect_match(
      .listing('a <- "matt"; a <- "rxode2"; a<- 3'),
      "the string variable 'a' can only be 1 to 2, or 'matt', 'rxode2':",
      fixed = TRUE,
      all = FALSE
    )
  })

  test_that("each string variable prunes to its own levels", {
    # the levels are looked up by the variable's name, not the first entry
    .sa <- list(lab0 = "x", label = c("a", "b"))
    expect_equal(.rxPrune(str2lang("{lab0 <- 'x'; label <- 'b'}"), strAssign = .sa), "lab0<-1\nlabel<-2")
    expect_equal(.rxPrune(str2lang("{z <- (label == 'b')}"), strAssign = .sa), "z<-(label==2)")
    expect_equal(.rxPrune(str2lang("{z <- ('a' != label)}"), strAssign = .sa), "z<-(1!=label)")
    # an unconditional string with an if/else string in one model
    .m <- rxode2("d/dt(y) <- -k*y\nlab0 <- \"x\"\nif (t > 1) {label <- \"a\"} else {label <- \"b\"}\ny(0) <- 1")
    # pruning gives valid model text (before, label kept its raw string)
    .p <- rxode2(rxNorm(rxGetModel(rxPrune(.m))))
    .ev <- et(c(0.5, 2))
    .orig <- rxSolve(.m, .ev, params = c(k = 1))
    .pruned <- rxSolve(.p, .ev, params = c(k = 1))
    expect_equal(as.character(.orig$label), c("b", "a"))
    expect_equal(as.numeric(.pruned$label), c(2, 1))
  })
})
