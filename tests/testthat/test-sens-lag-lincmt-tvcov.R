# lag() of a linCmt() amount: a covariate that changes the derivative of a linCmt() parameter stops the solve (#3150)
rxTest({
  skip_if_not_installed("symengine")

  .p <- c(tcl = 0.3, tv = 1.5, tka = 0.1)
  .mod <- function(cl, v = "exp(tv)") {
    paste0(
      "cl <- ",
      cl,
      "\nv <- ",
      v,
      "\nka <- exp(tka)\ncc <- central/v\nprev <- lag0(cc, 1)\n",
      "d/dt(eff) <- 1 - 0.3*eff*(1 + prev)\ncp <- linCmt(cl, v, ka)\n"
    )
  }
  .wtCl <- .mod("exp(tcl)*(wt/70)^0.75")
  .stop <- "time-varying covariate 'wt'.*linToOde"
  .d <- data.frame(
    id = 1,
    time = c(0, 0.5, 1.5, 3, 4, 6, 8, 9, 14),
    evid = c(1, 0, 0, 0, 1, 0, 1, 0, 0),
    amt = c(100, 0, 0, 0, 100, 0, 100, 0, 0),
    cmt = "depot",
    wt = rep(c(70, 95, 50), each = 3)
  )

  .solve <- function(m, p = .p, d = .d, ...) {
    rxSolve(m, p, d, atol = 1e-12, rtol = 1e-12, method = "dop853", returnType = "data.frame", ...)
  }

  .check <- function(m, m0, by, d = .d, info = NULL) {
    .cd <- function(h) {
      .up <- .dn <- .p
      .up[by] <- .up[by] + h
      .dn[by] <- .dn[by] - h
      (.solve(m0, .up, d)$eff - .solve(m0, .dn, d)$eff) / (2 * h)
    }
    .fd <- (4 * .cd(5e-4) - .cd(1e-3)) / 3
    expect_equal(.solve(m, d = d)[[paste0("rx__sens_eff_BY_", by, "__")]], .fd, tolerance = 1e-6, info = info)
  }

  test_that("a time-varying covariate on a linCmt() parameter stops", {
    .m <- rxode2(.wtCl, calcSens = "tcl")
    for (.i in c("locf", "nocb", "midpoint")) {
      expect_error(.solve(.m, covsInterpolation = .i), .stop, info = .i)
    }
    # a branch, another parameter, and only the second subject
    expect_error(.solve(rxode2(.mod("exp(tcl)\nif (wt > 80) cl <- cl*1.5"), calcSens = "tcl")), .stop)
    expect_error(.solve(rxode2(.mod("exp(tcl)", "exp(tv)*wt/70"), calcSens = c("tcl", "tv"))), .stop)
    expect_error(.solve(.m, d = rbind(transform(.d, wt = 70), transform(.d, id = 2))), .stop)
    # the parameter itself as a time-varying column
    expect_error(.solve(rxode2(.mod("exp(tcl)"), calcSens = "tcl"), .p[-1], transform(.d, tcl = wt / 200)), "'tcl'")
    # the solve after a stop
    .check(.m, rxode2(.wtCl), "tcl", transform(.d, wt = 80), "constant after a stop")
  })

  test_that("a covariate that leaves the derivatives the same is served", {
    .check(rxode2(.wtCl, calcSens = "tv"), rxode2(.wtCl), "tv", info = "wt on cl, sensitivity of tv")
    .add <- .mod("exp(tcl) + 0.02*wt")
    .check(rxode2(.add, calcSens = "tcl"), rxode2(.add), "tcl", info = "additive")
    .first <- .mod("exp(tcl)*(first(wt)/70)^0.75")
    .check(rxode2(.first, calcSens = "tcl"), rxode2(.first), "tcl", transform(.d, wt = wt + 10), "first(wt)")
    expect_error(.solve(rxode2(.mod("exp(tcl)*wt/first(wt)"), calcSens = "tcl")), .stop)
    .wt0 <- .mod("exp(tcl)*(wt0/70)^0.75\nwt0 <- first(wt)")
    .wt0 <- sub("^(cl[^\n]*\n)(wt0[^\n]*\n)", "\\2\\1", .wt0)
    .check(rxode2(.wt0, calcSens = "tcl"), rxode2(.wt0), "tcl", info = "wt0 <- first(wt)")
    .dep <- sub("cc <- central/v", "cc <- depot/10", .wtCl, fixed = TRUE)
    .check(rxode2(.dep, calcSens = "tka"), rxode2(.dep), "tka", info = "depot, wt on cl")
    expect_equal(.solve(rxode2(.dep, calcSens = "tcl"))$rx__sens_eff_BY_tcl__, rep(0, 6))
    .dep <- sub("exp(tka)", "exp(tka)*wt/70", .dep, fixed = TRUE)
    expect_error(.solve(rxode2(.dep, calcSens = "tka")), .stop)
    .dn <- .mod("exp(tcl) + 0.1*dosenum()")
    .check(rxode2(.dn, calcSens = "tcl"), rxode2(.dn), "tcl", info = "additive dosenum()")
    .if <- .mod("exp(tcl)\nif (wt > 80) {\ncl <- cl + 1\n} else if (wt > 60) {\ncl <- cl + 2\n}")
    .check(rxode2(.if, calcSens = "tcl"), rxode2(.if), "tcl", info = "additive branches")
    .pd <- sub("0.3*eff", "0.3*eff*wt/70", .mod("exp(tcl)"), fixed = TRUE)
    .check(rxode2(.pd, calcSens = "tcl"), rxode2(.pd), "tcl", info = "wt in d/dt()")
    # different between the subjects, the same within each
    .two <- .solve(rxode2(.wtCl, calcSens = "tcl"), d = rbind(transform(.d, wt = 70), transform(.d, id = 2, wt = 90)))
    expect_true(all(is.finite(.two$rx__sens_eff_BY_tcl__)))
  })

  test_that("a derivative that reads the dose or record history stops when the model is built", {
    for (.f in c("tad()", "dosenum()", "lag0(wt, 1)", "diff0(wt)")) {
      expect_error(rxode2(.mod(paste0("exp(tcl)*(1 + 0.1*", .f, ")")), calcSens = "tcl"), "change with time", info = .f)
    }
    .again <- paste0("pw <- lag0(wt, 2)\npw <- pw/70\n", .mod("exp(tcl)*(1 + pw)"))
    expect_error(rxode2(.again, calcSens = "tcl"), "change with time", info = "assigned again")
  })

  test_that("the parameters are those that linCmt() read, not a later assignment", {
    .below <- function(cl, after) {
      paste0(
        "cl <- ",
        cl,
        "\nv <- exp(tv)\nka <- exp(tka)\ncp <- linCmt(cl, v, ka)\ncc <- cp\nprev <- lag0(cc, 1)\n",
        "d/dt(eff) <- 1 - 0.3*eff*(1 + prev)\ncl <- ",
        after,
        "\n"
      )
    }
    expect_error(.solve(rxode2(.below("exp(tcl)*(wt/70)^0.75", "exp(tcl)"), calcSens = "tcl")), .stop)
    expect_error(rxode2(.below("exp(tcl)*(1 + 0.1*t)", "exp(tcl)"), calcSens = "tcl"), "change with time")
    .m <- .below("exp(tcl)", "cl*wt/70")
    .check(rxode2(.m, calcSens = "tcl"), rxode2(.m), "tcl")
  })

  test_that("dotted names are read", {
    .m <- .mod("exp(tcl + eta.cl)*(wt.kg/70)^0.75")
    .q <- c(.p, eta.cl = 0.1)
    .dot <- function(wt) {
      .r <- .d
      .r$wt.kg <- wt
      .r
    }
    .g <- rxode2(.m, calcSens = "eta.cl")
    expect_error(.solve(.g, .q, .dot(.d$wt)), "time-varying covariate 'wt.kg'")
    # eta.cl and tcl enter as a sum
    .one <- .solve(.g, .q, .dot(80))$rx__sens_eff_BY_eta.cl__
    expect_equal(.one, .solve(rxode2(.m, calcSens = "tcl"), .q, .dot(80))$rx__sens_eff_BY_tcl__, tolerance = 1e-8)
    expect_true(any(.one != 0))
  })

  test_that("only conditions that do not change the value are dropped", {
    expect_equal(.rxIfelseFold("ifelse((a>1),x*y,0)+ifelse((a>1),0,x*y)"), "x * y")
    expect_equal(.rxIfelseFold("z*(ifelse((a>1),(x+y),0)+ifelse((a>1),0,(x+y)))"), "z * (x + y)")
    for (.t in c("x", "ifelse((a>1),2*x,0)+ifelse((a>1),0,x)", "ifelse((a>1),x,0)+ifelse((b>1),0,x)")) {
      expect_equal(.rxIfelseFold(.t), .t)
    }
  })

  test_that("linToOde() gives the sensitivities with a time-varying covariate", {
    .f <- function() {
      ini({
        tcl <- 0.3
        tv <- 1.5
        tka <- 0.1
      })
      model({
        cl <- exp(tcl) * (wt / 70)^0.75
        v <- exp(tv)
        ka <- exp(tka)
        cc <- central / v
        prev <- lag0(cc, 1)
        d/dt(eff) <- 1 - 0.3 * eff * (1 + prev)
        cp <- linCmt(cl, v, ka)
      })
    }
    .check(rxode2(rxNorm(linToOde(.f)), calcSens = "tcl"), rxode2(.wtCl), "tcl")
  })
})
