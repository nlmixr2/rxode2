rxTest({
  test_that("rxFix", {
    One.comp.transit.allo <- function() {
      ini({
        # Where initial conditions/variables are specified
        lktr <- log(1.15)  #log k transit (/h)
        lcl  <- log(0.15)  #log Cl (L/hr)
        lv   <- log(7)     #log V (L)
        ALLC <- fix(0.75)  #allometric exponent cl
        ALLV <- fix(1.00)  #allometric exponent v
        prop.err <- 0.15   #proportional error (SD/mean)
        add.err <- 0.6     #additive error (mg/L)
        eta.ktr ~ 0.5
        eta.cl ~ 0.1
        eta.v ~ 0.1
      })
      model({
        #Allometric scaling on weight
        cl <- exp(lcl + eta.cl + ALLC * logWT70)
        v  <- exp(lv + eta.v + ALLV * logWT70)
        ktr <- exp(lktr + eta.ktr)
        # RxODE-style differential equations are supported
        d/dt(depot)   = -ktr * depot
        d/dt(central) =  ktr * trans - (cl/v) * central
        d/dt(trans)   =  ktr * depot - ktr * trans
        ## Concentration is calculated
        cp = central/v
        # And is assumed to follow proportional and additive error
        cp ~ prop(prop.err) + add(add.err)
      })
    }

    tmp <- rxFixPop(One.comp.transit.allo)

    expect_equal(
      tmp$theta,
      c(lktr = 0.139761942375159, lcl = -1.89711998488588, lv = 1.94591014905531, prop.err = 0.15, add.err = 0.6)
    )

    tmp2 <- rxFixPop(tmp)

    expect_equal(
      tmp2$theta,
      c(lktr = 0.139761942375159, lcl = -1.89711998488588, lv = 1.94591014905531, prop.err = 0.15, add.err = 0.6)
    )

    tmp3 <- rxFixPop(tmp2, returnNull = TRUE)

    expect_true(is.null(tmp3))

    One.comp.transit.allo <- function() {
      ini({
        # Where initial conditions/variables are specified
        lktr <- log(1.15)  #log k transit (/h)
        lcl  <- log(0.15)  #log Cl (L/hr)
        lv   <- log(7)     #log V (L)
        ALLC <- 0.75  #allometric exponent cl
        ALLV <- 1.00  #allometric exponent v
        prop.err <- fix(0.15)   #proportional error (SD/mean)
        add.err <- fix(0.6)     #additive error (mg/L)
        eta.ktr ~ 0.5
        eta.cl ~ 0.1
        eta.v ~ 0.1
      })
      model({
        #Allometric scaling on weight
        cl <- exp(lcl + eta.cl + ALLC * logWT70)
        v  <- exp(lv + eta.v + ALLV * logWT70)
        ktr <- exp(lktr + eta.ktr)
        # RxODE-style differential equations are supported
        d/dt(depot)   = -ktr * depot
        d/dt(central) =  ktr * trans - (cl/v) * central
        d/dt(trans)   =  ktr * depot - ktr * trans
        ## Concentration is calculated
        cp = central/v
        # And is assumed to follow proportional and additive error
        cp ~ prop(prop.err) + add(add.err)
      })
    }

    tmp <- rxFixRes(One.comp.transit.allo)

    nlmixr_threecmt_mm_no_add_wtcl_pdtg_kout_delay2 <- function() {
      ini({
        tf_sc <- log(999)
        tf_infilt <- log(999)
        tka_sc <- log(999)
        tka_infilt <- log(999)
        tcl_low <- log(999)
        tcl_high <- log(999)
        tcl_c50 <- log(3000)
        e_wt_cl <- fixed(999)
        tv <- log(999)
        tq1 <- log(999)
        tvp1 <- log(10)
        tq2 <- log(999)
        tvp2 <- log(20)
        eta_cl~999
        eta_v~999
        prop_err <- 999
        tg_bl <- log(999)
        eta_tg_bl~999
        tg_kel <- log(999)
        tg_ec50 <- log(5000)
        tg_emax_kel <- log(2)
        ktr_tg <- log(999)
        prop_err_tg <- 999
      })
      model({
        # PK setup
        f_sc <- exp(tf_sc)
        f_infilt <- exp(tf_infilt)
        ka_sc <- exp(tka_sc)
        ka_infilt <- exp(tka_infilt)
        cl_low <- exp(tcl_low + eta_cl)*(WEIGHT_BL/85)^e_wt_cl
        cl_high <- exp(tcl_high + eta_cl)*(WEIGHT_BL/85)^e_wt_cl
        cl_c50 <- exp(tcl_c50)
        v <- exp(tv + eta_v)
        q1 <- exp(tq1)
        vp1 <- exp(tvp1)
        q2 <- exp(tq2)
        vp2 <- exp(tvp2)
        # PK micro-parameters
        ke_low <- cl_low/v
        ke_high <- cl_high/v
        kc_p1 <- q1/v
        kp1_c <- q1/vp1
        kc_p2 <- q2/v
        kp2_c <- q2/vp2
        # TG setup
        tgbl <- exp(tg_bl + eta_tg_bl)
        kin_tg <- tgbl*exp(tg_kel)
        ktr_TG <- exp(ktr_tg)
        TG(0) <- tgbl
        # differential equations
        cp <- CENTRAL/v*1e3 # 1e3 is for unit conversion
        ke <- ke_low + (ke_high - ke_low)*cp/(cp + cl_c50)
        kout_tg <- exp(tg_kel) + exp(tg_emax_kel)*TG_TR/(TG_TR + exp(tg_ec50))
        d/dt(IVINFILT) =             - ka_infilt * IVINFILT
        d/dt(SC)       = -ka_sc * SC
        d/dt(CENTRAL)  =  ka_sc * SC + ka_infilt * IVINFILT - ke*CENTRAL - kc_p1*CENTRAL + kp1_c*P1 - kc_p2*CENTRAL + kp2_c*P2
        d/dt(P1) =                                                         kc_p1*CENTRAL - kp1_c*P1
        d/dt(P2) =                                                                                    kc_p2*CENTRAL - kp2_c*P2
        f(SC) <- f_sc
        f(IVINFILT) <- f_infilt
        # TG transit model
        d/dt(TG_TR) = ktr_tg*cp - ktr_tg*TG_TR
        d/dt(TG) = kin_tg - kout_tg*TG
        # Residual error models
        cp ~ prop(prop_err)
        TG ~ prop(prop_err_tg)
      })
    }

    tmp <- rxFixPop(nlmixr_threecmt_mm_no_add_wtcl_pdtg_kout_delay2)

    expect_equal(
      tmp$theta,
      c(
        tf_sc = 6.90675477864855,
        tf_infilt = 6.90675477864855,
        tka_sc = 6.90675477864855,
        tka_infilt = 6.90675477864855,
        tcl_low = 6.90675477864855,
        tcl_high = 6.90675477864855,
        tcl_c50 = 8.00636756765025,
        tv = 6.90675477864855,
        tq1 = 6.90675477864855,
        tvp1 = 2.30258509299405,
        tq2 = 6.90675477864855,
        tvp2 = 2.99573227355399,
        prop_err = 999,
        tg_bl = 6.90675477864855,
        tg_kel = 6.90675477864855,
        tg_ec50 = 8.51719319141624,
        tg_emax_kel = 0.693147180559945,
        ktr_tg = 6.90675477864855,
        prop_err_tg = 999
      )
    )
  })

  test_that("rxFixPop excludes a fixed mixture proportion (mix() needs it named)", {
    # a fixed mixture proportion must NOT be literally substituted -- mix() requires
    # the proportion to be a named model-block variable, so re-parsing the
    # substituted model would throw from mix() (the error leaked to the console when
    # a downstream caller wrapped rxFixPop in try()).
    .mixMod <- function() {
      ini({
        tcl1 <- log(2); tcl2 <- log(0.5); tv <- log(32)
        eta.v ~ 0.1
        p1 <- fix(0.5)
        add.sd <- 0.7
      })
      model({
        v <- exp(tv + eta.v)
        cl <- mix(exp(tcl1), p1, exp(tcl2))
        ke <- cl / v
        d/dt(depot) <- -depot
        d/dt(center) <- depot - ke * center
        cp <- center / v
        cp ~ add(add.sd)
      })
    }
    .ui <- rxode2(.mixMod)
    # the only fixed theta is the mixture proportion, so there is nothing to
    # substitute -> NULL, and crucially no error from re-parsing mix().
    expect_error(.res <- rxFixPop(.ui, returnNull = TRUE), NA)
    expect_null(.res)
    # p1 is still a named parameter in the model
    expect_true("p1" %in% .ui$iniDf$name)
  })

  test_that("rxFixRes skips auto-generated literal residual rows (#1450)", {
    .ord <- function() {
      ini({
        th <- 0
        eta ~ 0.1
      })
      model({
        p0 <- expit(th + eta)
        Y ~ c(p0 = 0, 1)
      })
    }
    expect_error(.res <- rxFixRes(.ord, returnNull = TRUE), NA)
    expect_null(.res)
    expect_error(.res <- rxFixRes(.ord), NA)
    expect_equal(
      .res$iniDf$name,
      c("th", "eta", "rx.Y.ordinal", "rx.Y.ordinal2")
    )

    .mixed <- function() {
      ini({
        th <- 0
        eta ~ 0.1
        a <- fix(0.3)
      })
      model({
        cp <- exp(th + eta)
        cp ~ add(a) + prop(0.2)
      })
    }
    expect_error(.res <- rxFixRes(.mixed), NA)
    expect_false("a" %in% .res$iniDf$name)
    expect_true("rx.cp.prop" %in% .res$iniDf$name)
    expect_equal(.res$lstExpr[[2]], quote(a <- 0.3))
    expect_equal(.res$lstExpr[[3]], quote(cp ~ add(a) + prop(0.2)))

    .multi <- function() {
      ini({
        th <- 0
        eta ~ 0.1
        a <- fix(0.3)
        b <- fix(0.4)
      })
      model({
        cp <- exp(th + eta)
        eff <- cp
        cp ~ add(a)
        eff ~ add(0.1) + prop(b)
      })
    }
    expect_error(.res <- rxFixRes(.multi), NA)
    expect_equal(.res$iniDf$name, c("th", "rx.eff.add", "eta"))
    expect_equal(
      .res$lstExpr,
      list(
        quote(cp <- exp(th + eta)),
        quote(eff <- cp),
        quote(a <- 0.3),
        quote(cp ~ add(a)),
        quote(b <- 0.4),
        quote(eff ~ add(0.1) + prop(b))
      )
    )

    # a fixed residual named before its endpoint is assigned before that use
    .early <- function() {
      ini({
        th <- 0
        eta ~ 0.1
        a <- fix(0.3)
      })
      model({
        eff <- exp(th + eta) + a
        cp <- eff
        cp ~ add(a)
      })
    }
    expect_error(.res <- rxFixRes(.early), NA)
    expect_equal(.res$lstExpr[[1]], quote(a <- 0.3))
    expect_equal(.res$lstExpr[[2]], quote(eff <- exp(th + eta) + a))
  })

  test_that("rxFixPop keeps negative fixed values as valid operands", {
    f <- function() {
      ini({
        tcl <- 1
        lsd <- fixed(-0.35)
        k <- fixed(-0.5)
        add.sd <- 0.1
        eta.cl ~ 0.1
      })
      model({
        cl <- exp(tcl + eta.cl)
        a <- -lsd
        b <- -k^2
        c1 <- 3^k
        cp <- cl
        cp ~ add(add.sd)
      })
    }
    expect_error(.res <- rxFixPop(f), NA)
    expect_identical(.res$lstExpr[[2]], bquote(a <- -(.(-0.35))))
    expect_identical(.res$lstExpr[[3]], bquote(b <- -(.(-0.5))^2))
    expect_identical(.res$lstExpr[[4]], bquote(c1 <- 3^(.(-0.5))))
    expect_equal(eval(.res$lstExpr[[3]][[3]]), -0.25)

    g <- function() {
      ini({
        lsd <- fixed(-0.35)
        tcl <- 1
        eta.cl ~ 0.1
      })
      model({
        cl <- exp(tcl + eta.cl)
        sd <- exp(lsd)
        ll(err) ~ -lsd - 0.5 * log(2 * pi) - 0.5 * ((DV - cl) / sd)^2
      })
    }
    expect_error(rxFixPop(g), NA)
  })
})
