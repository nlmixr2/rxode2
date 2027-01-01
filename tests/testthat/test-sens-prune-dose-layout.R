rxTest({
  ## Which second-order states a pruned build of a model with a modeled
  ## alag/F/rate/dur or mtime() keeps (#2164), and the third-order guard.
  .s2 <- function(x) grep("^rx__sens_.*_BY_.*_BY_.*__$", x, value = TRUE)

  test_that("a pair pruned at every state keeps a row, so the jumps still address the layout", {
    skip_if_not_installed("symengine")
    .m <- "f(x) <- exp(a)\n d/dt(x) <- b"
    .p <- c(a = 0.2, b = 0.5)
    .ev <- et(amt = 1, cmt = "x") |> et(amt = 1, cmt = "x", time = 2) |> et(c(1, 3, 4))
    .pr <- rxode2(.rxSensTangent(.m, c("a", "b"))$model)
    .full <- withr::with_options(
      list(rxode2.sensPrune = FALSE, rxode2.sensSymmetric = FALSE),
      rxode2(.m, calcSens = c("a", "b"), calcSens2 = c("a", "b"))
    )
    .a <- rxSolve(.full, .p, .ev, returnType = "data.frame")
    .b <- rxSolve(.pr, .p, .ev, returnType = "data.frame")
    for (.n in .s2(names(.b))) {
      expect_equal(.b[[.n]], .a[[.n]], tolerance = 1e-8, info = .n)
    }
    expect_gt(max(abs(.b$rx__sens_x_BY_a_BY_a__)), 0)
  })

  test_that("a third order keeps the second order of a modeled-dose model dense", {
    skip_if_not_installed("symengine")
    .m <- "f(y) <- exp(a)\n d/dt(x) <- -x\n d/dt(y) <- -b*y"
    .p <- c(a = 0.2, b = 0.5)
    .ev <- et(amt = 1, cmt = "y") |> et(amt = 1, cmt = "x") |> et(c(1, 2, 4))
    .build <- function(prune) {
      withr::with_options(
        list(rxode2.sensPrune = prune),
        rxode2(.m, calcSens = c("b", "a"), calcSens2 = "a", calcSens3 = "a")
      )
    }
    .pr <- .build(TRUE)
    .full <- .build(FALSE)
    expect_identical(rxModelVars(.pr)$state, rxModelVars(.full)$state)
    .a <- rxSolve(.full, .p, .ev, returnType = "data.frame")
    .b <- rxSolve(.pr, .p, .ev, returnType = "data.frame")
    expect_equal(.b$rx__sens_y_BY_a_BY_a__, .a$rx__sens_y_BY_a_BY_a__, tolerance = 1e-8)
    ## a third order on top of a pruned second order is refused
    .s <- .rxLoadPrune(rxModelVars(rxode2(.m)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, c("b", "a"))
    .rxSens(.s, c("b", "a"), prune = TRUE)
    .rxSens(.s, c("b", "a"), "a", prune = TRUE)
    expect_true(.s$..sens2Pruned)
    expect_error(.rxSens(.s, c("b", "a"), "a", "a", prune = FALSE), "second order unpruned")
    ## a dense rebuild of the second order clears it
    .rxSens(.s, c("b", "a"), "a", prune = FALSE)
    expect_false(.s$..sens2Pruned)
    expect_error(.rxSens(.s, c("b", "a"), "a", "a", prune = TRUE), NA)
    ## a second order pruning left unchanged allows a third order
    .s <- .rxLoadPrune(rxModelVars(rxode2("f(x) <- exp(a)\n d/dt(x) <- -x")), FALSE, pkTime = TRUE)
    .rxJacobian(.s, "a")
    .rxSens(.s, "a", prune = TRUE)
    .rxSens(.s, "a", "a", prune = TRUE)
    expect_false(.s$..sens2Pruned)
    expect_error(.rxSens(.s, "a", "a", "a", prune = TRUE), NA)
  })

  test_that("a second-order grid of one zero row keeps it", {
    skip_if_not_installed("symengine")
    .m <- "f(x) <- exp(a)\n d/dt(x) <- b"
    .pr <- withr::with_options(
      list(rxode2.sensPrune = TRUE),
      rxode2(.m, calcSens = "b", calcSens2 = "b")
    )
    expect_true("rx__sens_x_BY_b_BY_b__" %in% rxModelVars(.pr)$state)
  })

  test_that("a state-dependent dose parameter keeps the whole second order", {
    skip_if_not_installed("symengine")
    .m <- "ka <- exp(tka + etaKa); cl <- exp(tcl + etaCl)
    f(depot) <- 1/(1 + center/100)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl*center"
    .g <- .rxSensTangent(.m, c("etaKa", "etaCl"), "tcl")
    .sym <- .rxSensTangent(.m, c("etaKa", "etaCl"), "tcl", prune = FALSE, symmetric = TRUE)
    expect_identical(length(.s2(.g$tangent)), length(.s2(.sym$tangent)))
  })

  test_that("a pruned second order refuses a model edited to move other dose quantities (#2479)", {
    skip_if_not_installed("symengine")
    .m <- "f(y) <- exp(a)\n d/dt(x) <- -c*x\n d/dt(y) <- -b*y"
    .txt <- .rxSensTangent(.m, c("a", "b", "c"))$model
    .fp <- regmatches(.txt, gregexpr("rx__sensEvFp__~[0-9]+", .txt))[[1]]
    expect_length(.fp, 1L)
    expect_error(rxode2(.txt), NA)
    .msg <- "built for other modeled"
    ## a new modeled dose quantity, and a new parameter moving the existing one
    expect_error(rxode2(paste0("alag(x) <- b\n", .txt)), .msg)
    expect_error(rxode2(sub("f(y)=exp(a)", "f(y)=exp(a+b)", .txt, fixed = TRUE)), .msg)
    ## a parameter moving another quantity than before
    .m2 <- "f(y) <- exp(a)\n alag(x) <- exp(k)\n d/dt(x) <- -c*x\n d/dt(y) <- -b*y"
    .t2 <- .rxSensTangent(.m2, c("a", "b", "c"), "k")$model
    expect_error(rxode2(.t2), NA)
    expect_error(rxode2(sub("alag(x)=exp(k)", "alag(x)=exp(k+a)", .t2, fixed = TRUE)), .msg)
    ## an assignment merely ending in the fingerprint name, or a string holding it, is not one
    .d <- .rxSensTangent(.m, c("a", "b", "c"), prune = FALSE)$model
    expect_error(rxode2(paste0(.d, "\nmyrx__sensEvFp__~1\nlab <- \"rx__sensEvFp__~1\"")), NA)
    ## a pruned build without dose quantities that dropped a whole pair looks dense
    .np <- withr::with_options(
      list(rxode2.sensPrune = TRUE, rxode2.sensSymmetric = TRUE),
      rxNorm(rxode2("d/dt(x) <- a^2 + a*b", calcSens = c("b", "a"), calcSens2 = c("b", "a")))
    )
    expect_false(grepl("rx__sens_x_BY_b_BY_b__", .np, fixed = TRUE))
    expect_error(rxode2(.np), NA)
    expect_error(rxode2(paste0("f(x) <- exp(b)\n", .np)), .msg)
    ## a fully pruned layout keeps its fingerprint
    .fz <- rxNorm(.build("d/dt(depot) <- -ka*depot\n cp <- depot*exp(eta.e)", "eta.e", TRUE))
    expect_true(grepl("rx__sensEvFp__", .fz, fixed = TRUE))
    expect_error(rxode2(.fz), NA)
    expect_error(rxode2(paste0("f(depot) <- exp(eta.e)\n", .fz)), .msg)
    ## a pruned third order
    .t3 <- rxNorm(withr::with_options(
      list(rxode2.sensPrune = TRUE),
      rxode2("d/dt(x) <- a^2", calcSens = "a", calcSens2 = "a", calcSens3 = "a")
    ))
    expect_true(grepl("rx__sensEvFp__", .t3, fixed = TRUE))
    expect_error(rxode2(.t3), NA)
    expect_error(rxode2(paste0("f(x) <- exp(a)\n", .t3)), .msg)
    ## a user variable of that name is not a fingerprint
    expect_error(rxode2(paste0(.d, "\nrx__sensEvFp__~exp(c)")), NA)
    ## also with finite-difference event sensitivities
    expect_error(rxode2(paste0("alag(x) <- b\n", .txt), eventSens = "fd"), .msg)
    ## a dense build carries no fingerprint
    .dense <- .rxSensTangent(.m, c("a", "b", "c"), prune = FALSE)$model
    expect_false(grepl("rx__sensEvFp__", .dense, fixed = TRUE))
  })

  test_that("a pruned layout refuses a hand edit to an expression that keeps its parameters (#2512)", {
    skip_if_not_installed("symengine")
    .msg <- "built for other modeled"
    .m <- "ka <- exp(a)\n x(0) <- c\n f(y) <- exp(a)\n d/dt(x) <- -c*x\n d/dt(y) <- -b*y*ka"
    .txt <- .rxSensTangent(.m, c("a", "b", "c"))$model
    expect_error(rxode2(.txt), NA)
    expect_error(rxode2(sub("d/dt(x)=-c*x", "d/dt(x)=-2*c*x", .txt, fixed = TRUE)), .msg)
    expect_error(rxode2(sub("f(y)=exp(a)", "f(y)=2*exp(a)", .txt, fixed = TRUE)), .msg)
    expect_error(rxode2(sub("x(0)=c", "x(0)=2*c", .txt, fixed = TRUE)), .msg)
    ## a lag() expression
    .m2 <- "f(y) <- exp(a)\n alag(x) <- exp(k)\n d/dt(x) <- -c*x\n d/dt(y) <- -b*y"
    .t2 <- .rxSensTangent(.m2, c("a", "b", "c"), "k")$model
    expect_error(rxode2(.t2), NA)
    expect_error(rxode2(sub("alag(x)=exp(k)", "alag(x)=2*exp(k)", .t2, fixed = TRUE)), .msg)
    ## a pruned layout without dose quantities
    .np <- withr::with_options(
      list(rxode2.sensPrune = TRUE, rxode2.sensSymmetric = TRUE),
      rxNorm(rxode2("d/dt(x) <- a^2 + a*b", calcSens = c("b", "a"), calcSens2 = c("b", "a")))
    )
    expect_error(rxode2(.np), NA)
    expect_error(rxode2(sub("d/dt(x)=a*b+", "d/dt(x)=2*a*b+", .np, fixed = TRUE)), .msg)
    ## an equivalent rewrite of an expression is not an edit
    expect_error(rxode2(sub("d/dt(x)=-c*x", "d/dt(x)=-x*c", .txt, fixed = TRUE)), NA)
    ## time, a time switch and mtime() in a right-hand side or dose quantity
    ## (loaded as rx_time_pk by the build) are not edits
    .e <- c("eta.ka", "eta.cl", "eta.f")
    for (.t in c(
      "ka <- exp(tka + eta.ka); f(depot) <- exp(eta.f)*(1 + 0*t)\n d/dt(depot) <- -ka*depot*exp(-0.01*t)\n d/dt(center) <- ka*depot - exp(eta.cl)*center",
      "ka <- exp(tka + eta.ka)\n if (t > 5) { kk <- 2*exp(eta.cl) } else { kk <- exp(eta.cl) }\n f(depot) <- exp(eta.f)\n d/dt(depot) <- -ka*depot\n d/dt(center) <- ka*depot - kk*center",
      "ka <- exp(tka + eta.ka); mtime(tsw) <- exp(eta.f)\n kk <- exp(eta.cl)*(1 + (t >= tsw))\n d/dt(depot) <- -ka*depot\n d/dt(center) <- ka*depot - kk*center"
    )) {
      .tm <- rxNorm(withr::with_options(list(rxode2.sensPrune = TRUE), rxode2(.t, calcSens = .e, calcSens2 = .e)))
      expect_true(grepl("rx__sensEvFp__", .tm, fixed = TRUE))
      expect_error(rxode2(.tm), NA)
      expect_error(rxode2(sub("d/dt(depot)=", "d/dt(depot)=0.5*depot+", .tm, fixed = TRUE)), .msg)
    }
  })

  test_that("a pruned layout is not refused for how its expressions are rewritten on reload (#2512)", {
    skip_if_not_installed("symengine")
    .e <- c("eta.ka", "eta.cl", "eta.f")
    .ode <- "ka <- exp(tka + eta.ka)\n f(depot) <- exp(eta.f)\n %s\n d/dt(depot) <- -ka*depot\n d/dt(center) <- ka*depot - cl*center"
    for (.cl in c(
      ## cospi(t/12) reloads as cos(0.26*t), and M_PI changes the order of a product
      "cl <- exp(tcl + eta.cl)*(1 + 0.1*cos(2*pi*t/24))",
      "cl <- pi*exp(tcl + eta.cl)",
      ## rxOptExpr() moves the condition to its own line
      "if (SEX == 1) { cl <- exp(tcl + eta.cl) } else { cl <- 1.3*exp(tcl + eta.cl) }"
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

  test_that("the value of an expression follows its meaning, not its text", {
    .v <- .rxSensExprValue
    expect_identical(.v("-a*cospi(0.0833333333333333*t)"), .v("-cos(0.261799387799149*t)*a"))
    expect_identical(.v("M_PI*b*a"), .v("a*3.14159265358979*b"))
    expect_identical(.v("ifelse(((SEX==1)!=0), a, b)"), .v("ifelse((SEX==1), a, b)"))
    expect_identical(.v("max(a, b)"), .v("max(b, a)"))
    expect_identical(.v("log1p(x)"), .v("log(1+x)"))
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

  test_that("a pruned layout without a fingerprint refuses a model given dose quantities after pruning (#2479)", {
    skip_if_not_installed("symengine")
    .msg <- "built without the modeled"
    ## the per-state jump list of a pruned first order, built without a fingerprint
    .txt <- sub("rx__sensEvFp__~[0-9]+;?", "", rxNorm(.build(.warf, .warfE, TRUE)))
    expect_error(rxode2(.txt), NA)
    expect_error(rxode2(paste0(.txt, "\nf(depot) <- exp(eta.cl)")), .msg)
    expect_error(rxode2(paste0(.txt, "\nalag(center) <- 0.5")), .msg)
    expect_error(rxode2(paste0("mtime(tsw) <- 2\n", .txt)), .msg)
    ## a pruned second order whose fingerprint was dropped
    .m <- "f(y) <- exp(a)\n d/dt(x) <- -c*x\n d/dt(y) <- -b*y"
    .tg <- sub("rx__sensEvFp__~[0-9]+;?", "", .rxSensTangent(.m, c("a", "b", "c"))$model)
    expect_error(rxode2(.tg), .msg)
    ## a dense layout is not refused
    expect_error(rxode2(paste0(rxNorm(.build(.warf, .warfE, FALSE)), "\nf(depot) <- exp(eta.cl)")), NA)
  })
})
