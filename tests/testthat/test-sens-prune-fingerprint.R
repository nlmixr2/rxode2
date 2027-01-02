rxTest({
  # The fingerprint of a pruned layout: an unedited model is never refused

  test_that("a pruned layout is not refused for how its expressions are rewritten on reload (#2512)", {
    skip_if_not_installed("symengine")
    .e <- c("eta.ka", "eta.cl", "eta.f")
    .ode <- "ka <- exp(tka + eta.ka)\n f(depot) <- exp(eta.f)\n %s\n d/dt(depot) <- -ka*depot\n d/dt(center) <- ka*depot - cl*center"
    for (.cl in c(
      ## cospi(t/12) reloads as cos(0.26*t), and M_PI changes the order of a product
      "cl <- exp(tcl + eta.cl)*(1 + 0.1*cos(2*pi*t/24))",
      "cl <- pi*exp(tcl + eta.cl)",
      "cl <- pi^2*exp(tcl + eta.cl)",
      ## a condition that overflows at one of the numbers tried
      "s1 <- sin(6.28*(t - exp(tcl + eta.cl))/per)\n cl <- ifelse(s1 > 0, s1, 0)*exp(tcl)",
      ## a shared tad() is reloaded with another name of the time
      "cl <- exp(tcl + eta.cl)*(1 + tad())",
      "cl <- exp(tcl + eta.cl)*(1 + tad(depot))",
      "cl <- exp(tcl + eta.cl)*(1 + tafd())",
      ## rxOptExpr() moves the condition to its own line
      "if (SEX == 1) { cl <- exp(tcl + eta.cl) } else { cl <- 1.3*exp(tcl + eta.cl) }",
      "if ((SEX == 1)*(RACE == 1)) { cl <- exp(tcl + eta.cl) } else { cl <- 1.3*exp(tcl + eta.cl) }",
      ## Rx_pow(center, 1.5)
      "cl <- exp(tcl + eta.cl)*center*sqrt(center)",
      ## one condition is moved inside the other
      "if (OCC == 1) { f1 <- a1 } else { f1 <- 0 }\n if (SEX == 1) { f2 <- a2 } else { f2 <- 0 }\n cl <- exp(tcl + eta.cl)*f1*f2"
    )) {
      .m <- sprintf(.ode, .cl)
      .txt <- withr::with_options(list(rxode2.sensPrune = TRUE), rxNorm(rxode2(.m, calcSens = .e, calcSens2 = .e)))
      expect_true(grepl("rx__sensEvFp__", .txt, fixed = TRUE))
      expect_error(.rxSensEventFpCheck(rxModelVars(.txt)), NA)
      .opt <- suppressMessages(rxOptExpr(.txt))
      expect_error(.rxSensEventFpCheck(rxModelVars(.opt)), NA)
      expect_error(
        .rxSensEventFpCheck(rxModelVars(sub("d/dt(center)=", "d/dt(center)=0.01*center+", .opt, fixed = TRUE))),
        "built for other modeled"
      )
    }
  })

  test_that("a pruned layout is not refused for an initial condition that reads a state (#2512)", {
    skip_if_not_installed("symengine")
    .ode <- "d/dt(a) <- -0.1*a\n d/dt(b) <- -0.2*b\n d/dt(c) <- -q*c\n"
    for (.i in c("a(0) <- 10*k\n b(0) <- 2*a + k", "b(0) <- k*b + k")) {
      for (.f in c("", "f(c) <- exp(k)\n ")) {
        .txt <- withr::with_options(
          list(rxode2.sensPrune = TRUE),
          rxNorm(rxode2(paste0(.ode, .f, .i), calcSens = c("k", "q"), calcSens2 = c("k", "q")))
        )
        expect_true(grepl("rx__sensEvFp__", .txt, fixed = TRUE))
        expect_error(.rxSensEventFpCheck(rxModelVars(.txt)), NA)
        .ed <- sub("b(0)=", "b(0)=3*k+", .txt, fixed = TRUE)
        expect_error(.rxSensEventFpCheck(rxModelVars(.ed)), "built for other modeled")
      }
    }
  })

  test_that("a pruned layout is not refused for the copies of its states an adjoint adds", {
    skip_if_not_installed("symengine")
    .e <- c("eta.ka", "eta.cl")
    .txt <- withr::with_options(
      list(rxode2.sensPrune = TRUE),
      rxNorm(rxode2(
        "d/dt(depot) <- -exp(tka + eta.ka)*depot\n d/dt(center) <- exp(tka + eta.ka)*depot - exp(tcl + eta.cl)*center",
        calcSens = .e,
        calcSens2 = .e
      ))
    )
    expect_true(grepl("rx__sensEvFp__", .txt, fixed = TRUE))
    .adj <- paste0(.txt, "\nd/dt(rx_as_center_ETA_1__)=-rx_as_center_ETA_1__;\nd/dt(rx_sg_center)=-rx_sg_center;\n")
    expect_error(.rxSensEventFpCheck(rxModelVars(.adj)), NA)
    # an edited state of the model itself is still refused
    .ed <- sub("d/dt(center)=", "d/dt(center)=0.01*center+", .adj, fixed = TRUE)
    expect_error(.rxSensEventFpCheck(rxModelVars(.ed)), "built for other modeled")
  })

  test_that("the value of an expression follows its meaning, not its text", {
    .v <- .rxSensExprValue
    expect_identical(.v("-a*cospi(0.0833333333333333*t)"), .v("-cos(0.261799387799149*t)*a"))
    expect_identical(.v("M_PI*b*a"), .v("a*3.14159265358979*b"))
    expect_identical(.v("Rx_pow_di(pi,2)*a"), .v("9.86960440108936*a"))
    expect_identical(.v("ifelse(((SEX==1)!=0), a, b)"), .v("ifelse((SEX==1), a, b)"))
    expect_identical(.v("max(a, b)"), .v("max(b, a)"))
    expect_identical(.v("ifelse(((sin(exp(a))>0)!=0), a, b)"), .v("ifelse((sin(exp(a))>0), a, b)"))
    expect_false(.v("ifelse((sin(exp(a))>0), a, b)") == .v("ifelse((sin(exp(a))>0), 2*a, b)"))
    expect_identical(.v("log1p(x)"), .v("log(1+x)"))
    expect_identical(.v("Rx_pow(x,1.5)"), .v("x^1.5"))
    expect_identical(.v("ifelse((a==1), b, 0)*d"), .v("ifelse((a==1), b*d, 0)"))
    expect_false(.v("10-d*tc-2.4e-8*vir*tc") == .v("10-d*tc-4.8e-8*vir*tc"))
    expect_false(.v("kin-kout*abs(e)") == .v("kin-kout*e"))
    ## differing operators, branches, constants, names and arguments are told apart
    .d <- c(
      "ifelse((SEX==1), a, b)",
      "ifelse((SEX==2), a, b)",
      "ifelse((SEX>1), a, b)",
      "ifelse((SEX==1), 2*a, b)",
      "ifelse((SEX==1), b, a)",
      "ifelse((SEX==\"m\"), a, b)",
      "ifelse((SEX==\"f\"), a, b)",
      "max(a, b)",
      "min(a, b)",
      "tad(a)",
      "tad(b)",
      "THETA[1]",
      "THETA[2]",
      "x!=0",
      "x"
    )
    expect_identical(anyDuplicated(vapply(.d, .v, character(1))), 0L)
    ## text that is not an expression is kept
    expect_identical(.v("a b"), "a b")
  })

  test_that("a pruned layout without its fingerprint is refused once the model has a modeled f()", {
    .txt <- "
    ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center
    f(depot) <- 1/(1 + exp(-tf))
    cp <- center/v"
    .fpCheck <- utils::getFromNamespace(".rxSensEventFpCheck", "rxode2")
    .mv <- rxModelVars(.build(.txt, c("eta.cl", "eta.ka", "tf"), TRUE, c("eta.cl", "eta.ka")))
    expect_true(.rxSensLooksPruned(.mv))
    expect_error(.fpCheck(.mv), NA)
    .l <- strsplit(.mv$model["normModel"], "\n")[[1]]
    expect_true(any(grepl("^rx__sensEvFp__", .l)))
    .mv$model["normModel"] <- paste(grep("^rx__sensEvFp__", .l, value = TRUE, invert = TRUE), collapse = "\n")
    expect_error(.fpCheck(.mv), "have no fingerprint")
  })
})
