# A name with a dot (eta.cl) is one symbol in every text that symengine parses: each form gives what it gives with
# underscores.
rxTest({
  .dots <- c("eta.cl", "eta.km", "eta.k", "tf.x", "c.p", "t.lag")
  .plain <- function(x) {
    for (.d in .dots) {
      x <- gsub(.d, sub(".", "_", .d, fixed = TRUE), x, fixed = TRUE)
    }
    x
  }

  test_that(".rxSEparse() keeps dotted names, numbers and functions", {
    .f <- function(x) as.character(.rxSEparse(x))
    expect_equal(.f("eta.cl"), "eta.cl")
    expect_equal(as.character(symengine::D(.rxSEparse("x.a*x.a.b + 1.5*x"), symengine::Symbol("x.a"))), "x.a.b")
    expect_equal(.f("2.5e1*k"), as.character(symengine::S("2.5e1*k")))
    expect_equal(.f("exp(a_1.b)/a_1"), "exp(a_1.b)/a_1")
    for (.n in c("cl.", "c..l", ".cl", "..cl.x", "._cl", ".._x", "._")) {
      expect_equal(.f(.n), .n)
      .d <- symengine::D(.rxSEparse(paste0(.n, "*k + .5*k + 2.*x")), "k")
      expect_equal(as.numeric(symengine::subs(.d, symengine::Symbol(.n), symengine::S("2"))), 2.5, info = .n)
    }
    expect_error(.f("my.fun(x)"))
    # a name of the text is not taken as a placeholder
    .v <- symengine::subs(.rxSEparse("eta.cl + 10*rxDotTmp1x"), symengine::Symbol("eta.cl"), symengine::S("1"))
    expect_equal(as.numeric(symengine::subs(.v, symengine::Symbol("rxDotTmp1x"), symengine::S("2"))), 21)
  })

  test_that("switch times named with a leading dot are written into C as the model writes them", {
    expect_equal(
      .rxEventSensCExpr(".cl + ._on*.5 + ..a.b + 2.*x + 1.e3"),
      "_DoT_cl + _DoT__on*.5 + _DoT__DoT_a_DoT_b + 2.*x + 1.e3"
    )
    .m <- "mtime(tm) <- exp(lt)
      k <- 0.1
      if (t >= tm) k <- k + 0.4
      if (t >= t_on) k <- k + 0.4
      d/dt(x) <- -k*x
      x(0) <- 10"
    .run <- function(nm, on) {
      .p <- stats::setNames(c(log(2), on), c("lt", nm))
      .mod <- rxode2(gsub("t_on", nm, .m, fixed = TRUE), calcSens = "lt")
      as.data.frame(rxSolve(.mod, .p, et(3), atol = 1e-10, rtol = 1e-10))$rx__sens_x_BY_lt__
    }
    for (.n in c(".on", "._on")) {
      expect_equal(.run(.n, 2.5), .run("t_on", 2.5), info = .n)
      expect_true(all(is.na(tryCatch(suppressWarnings(.run(.n, 2)), error = function(e) NA_real_))), info = .n)
    }
  })

  test_that("the adjoint companions, with outputs that read a dotted parameter and with delay()", {
    .pk <- "d/dt(depot) = -exp(tka)*depot
      d/dt(cent) = exp(tka)*depot - exp(tcl + eta.cl)*cent - exp(tvm)*cent/(exp(eta.km) + cent)
      f(depot) = exp(tf.x)"
    .dde <- "d/dt(y) = -exp(tk + eta.k)*delay(y, 2)*y\ny(0) = 1"
    .cs <- c("tka", "tcl", "tvm", "tf.x", "eta.cl", "eta.km")
    .dd <- c("tk", "eta.k")
    .get <- function(m, cs, hvp = character(0), outputs = character(0), ...) {
      .x <- .rxAdjointExpand(m, cs, slots = FALSE, hvp = hvp, outputs = outputs, ...)
      c(.x[c("text", "vjpText")], .x$jacComp[c("text", "row", "col", "val")])
    }
    .same <- function(m, cs, hvp = character(0), outputs = character(0), ...) {
      .a <- .get(m, cs, hvp, outputs, ...)
      .b <- .get(.plain(m), .plain(cs), .plain(hvp), .plain(outputs), ...)
      expect_equal(rapply(.a, .plain, classes = "character", how = "replace"), .b)
      expect_true(any(grepl("eta.k", unlist(.a), fixed = TRUE)))
    }
    .same(.pk, .cs, .cs[5:6], "cent", jac = FALSE)
    .same(.pk, .cs, .cs[5:6], c("cent/exp(eta.cl)", "lgamma(eta.km)*cent"), jac = FALSE)
    .same(.pk, .cs, .cs[5:6], vjp = TRUE)
    .same(.dde, .dd)
    .same(.dde, .dd, stiff = TRUE)
  })

  test_that("forward sensitivities: delay(), lag() of a dotted variable, linCmt() into one", {
    .ev <- et(amt = 10, time = 1, cmt = 1) |> et(c(0.5, 2, 3.5, 6))
    .p <- c(tk = -1, eta.k = 0.1, tcl = 0, eta.cl = 0.2, tv = 1)
    .m <- list(
      delay = list("d/dt(y) = -exp(tk + eta.k)*delay(y, 2)*y/(1 + y)\ny(0) = 1", c("tk", "eta.k")),
      # (set twice: a lagged variable that is set once does not compile with sensitivities, with or without a dot.
      # This only checks that the dot makes no difference: the sensitivities through a lagged variable are #2679)
      lag = list(
        "c.p = exp(tk + eta.k)*t\nc.p = c.p + eta.k\nd/dt(y) = -c.p*y/10 - lag(c.p)*y/20",
        c("tk", "eta.k")
      ),
      linCmt = list("cl = exp(tcl + eta.cl)\nv = exp(tv)\nc.p = linCmt()\nz = c.p*2", c("tcl", "eta.cl"))
    )
    .solve <- function(m, cs, p) {
      .s <- as.data.frame(rxSolve(rxode2(m, calcSens = cs), p, .ev, atol = 1e-10, rtol = 1e-10))
      names(.s) <- .plain(names(.s))
      .s
    }
    for (.n in names(.m)) {
      .x <- .m[[.n]]
      .a <- .solve(.x[[1]], .x[[2]], .p)
      .b <- .solve(.plain(.x[[1]]), .plain(.x[[2]]), stats::setNames(.p, .plain(names(.p))))
      expect_setequal(names(.a), names(.b))
      expect_equal(.a, .b[names(.a)], tolerance = 1e-10, info = .n)
    }
  })

  test_that("a switch at the time of a moving mtime() is refused, not counted twice", {
    .m <- "mtime(tm) <- exp(lt)
      k <- 0.1
      if (t >= tm) k <- k + 0.4
      if (t >= t.on) k <- k + 0.4
      d/dt(x) <- -k*x
      x(0) <- 10"
    .run <- function(on, m = .m, nm = "t.on") {
      .p <- stats::setNames(c(log(2), on), c("lt", nm))
      as.data.frame(rxSolve(rxode2(m, calcSens = "lt"), .p, et(3), atol = 1e-10, rtol = 1e-10))$rx__sens_x_BY_lt__
    }
    .u <- gsub("t.on", "t_on", .m, fixed = TRUE)
    # apart from it: 0.8 * x(3)
    expect_equal(.run(2.5), .run(2.5, .u, "t_on"))
    .one <- function(...) tryCatch(suppressWarnings(.run(...)), error = function(e) NA_real_)
    expect_true(all(is.na(.one(2, .u, "t_on"))))
    expect_true(all(is.na(.one(2))))
  })

  test_that("a derivative that is zero once its switches are constant is dropped", {
    .z <- function(nm) {
      .x <- symengine::D(.rxSEparse(paste0("-rxGeq(t, 2)*exp(", nm, ")*cen")), symengine::Symbol("t"))
      .rxEventSensFromSE(.x)
    }
    expect_equal(.z("eta_f"), "0")
    expect_equal(.z("eta.f"), "0")
    # kept, the factor 0 meets the infinite slope of sqrt() at 0
    .m <- "d/dt(dep) <- -ka*dep
      d/dt(cen) <- ka*dep - sqrt((t >= 3)*eta_f)*cen
      alag(dep) <- exp(tl)"
    .run <- function(nm) {
      .mod <- rxode2(gsub("eta_f", nm, .m, fixed = TRUE), calcSens = "tl", calcSens2 = "tl")
      .p <- stats::setNames(c(0.3, 0.4, 1), c("tl", nm, "ka"))
      .s <- rxSolve(.mod, .p, et(amt = 10, time = 0, cmt = 1) |> et(c(0.5, 2, 3.5, 6)), atol = 1e-10, rtol = 1e-10)
      as.data.frame(.s)$rx__sens_cen_BY_tl_BY_tl__
    }
    .a <- .run("eta.f")
    expect_true(all(is.finite(.a)))
    expect_equal(.a, .run("eta_f"), tolerance = 1e-8)
  })

  test_that("a state named E is not Euler's number in the zero check", {
    .m <- "d/dt(Ex) <- exp(k_el)*t*(1 - log(Ex)) - 0.1*Ex
      Ex(0) <- 1
      alag(Ex) <- exp(tl)"
    .run <- function(st, nm) {
      .txt <- gsub("k_el", nm, gsub("Ex", st, .m, fixed = TRUE), fixed = TRUE)
      .mod <- rxode2(.txt, calcSens = "tl", calcSens2 = "tl")
      .s <- rxSolve(
        .mod,
        stats::setNames(c(0.3, -2), c("tl", nm)),
        et(amt = 1, time = 0, cmt = 1) |> et(c(2, 3.5, 6)),
        atol = 1e-10,
        rtol = 1e-10
      )
      as.data.frame(.s)[[paste0("rx__sens_", st, "_BY_tl_BY_tl__")]]
    }
    .ref <- .run("Ex", "k_el")
    expect_true(all(is.finite(.ref)) && all(.ref != 0))
    for (.n in c("k_el", "k.el")) {
      expect_equal(.run("E", .n), .ref, tolerance = 1e-6, info = .n)
    }
  })

  test_that("second order at a moving mtime(), with a right-hand side that reads time", {
    .m <- "mtime(tm) <- exp(lt)
      r <- k_el
      if (t >= tm) r <- r*2
      d/dt(x) <- -r*x*(1 + (t >= 5)*sqrt(k_el)) + t*k_el
      x(0) <- 10"
    .run <- function(nm) {
      .mod <- rxode2(gsub("k_el", nm, .m, fixed = TRUE), calcSens = "lt", calcSens2 = "lt")
      .p <- stats::setNames(c(0.5, 0.3), c("lt", nm))
      as.data.frame(rxSolve(.mod, .p, et(c(1, 3, 6)), atol = 1e-10, rtol = 1e-10))$rx__sens_x_BY_lt_BY_lt__
    }
    .a <- .run("k.el")
    expect_true(all(is.finite(.a)) && any(.a != 0))
    expect_equal(.a, .run("k_el"), tolerance = 1e-8)
  })

  test_that("rxSumProdModel(expand = TRUE) and the derivatives of a random-effect distribution", {
    .m <- "y = (eta.cl + 1)*(tcl + eta.k)\nd/dt(x) = -y*x"
    expect_equal(.plain(rxSumProdModel(.m, expand = TRUE)), rxSumProdModel(.plain(.m), expand = TRUE))
    .d <- .rxEtaDistD("exp(tf.x)*z + eta.k", "tf.x")
    expect_equal(.plain(.d), .rxEtaDistD("exp(tf_x)*z + eta_k", "tf_x"))
  })
})
