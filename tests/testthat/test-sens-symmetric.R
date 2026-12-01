rxTest({
  .mod <- "
  ka <- exp(tka + eta.ka); cl <- exp(tcl + eta.cl); v <- exp(tv + eta.v)
  d/dt(depot) <- -ka*depot
  d/dt(center) <- ka*depot - cl/v*center
  cp <- center/v"
  .et <- c("eta.ka", "eta.cl", "eta.v")
  .p <- c(tka = 0.4, tcl = -2, tv = 2, eta.ka = 0.05, eta.cl = 0.05, eta.v = 0.05)
  .ev <- et(amt = 100, cmt = "depot") |> et(seq(0.25, 48, length.out = 30))

  .sens2 <- function(symmetric) {
    .s <- .rxLoadPrune(rxModelVars(rxode2(.mod)), FALSE, pkTime = TRUE)
    .rxJacobian(.s, .et)
    .rxSens(.s, .et)
    .rxSens(.s, .et, .et, symmetric = symmetric)
    .s$..sens2
  }

  test_that("symmetric builds each unordered pair once", {
    .full <- .sens2(FALSE)
    .sym <- .sens2(TRUE)
    expect_length(.full, 2L * 3L * 3L)
    expect_length(.sym, 2L * 3L * 4L / 2L)
    ## the kept states keep their name and equation
    expect_true(all(.sym %in% .full))
    expect_identical(.sens2(TRUE), .sym)
  })

  test_that("default is the full grid", {
    expect_identical(.sens2(FALSE), {
      .s <- .rxLoadPrune(rxModelVars(rxode2(.mod)), FALSE, pkTime = TRUE)
      .rxJacobian(.s, .et)
      .rxSens(.s, .et)
      .rxSens(.s, .et, .et)
      .s$..sens2
    })
  })

  test_that("symmetric second order equals the full grid", {
    .full <- rxode2(.mod, calcSens = .et, calcSens2 = .et)
    .a <- rxSolve(.full, .p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    ## model text with the full grid's lines for the unordered pairs only
    .keep <- vapply(strsplit(.sens2(TRUE), "=", fixed = TRUE), `[`, "", 1L)
    .txt <- strsplit(rxNorm(.full), "\n")[[1]]
    .isS2 <- grepl("^d/dt\\(rx__sens_.*_BY_.*_BY_.*__\\)", .txt)
    .txt <- .txt[!.isS2 | vapply(.txt, function(x) any(startsWith(x, paste0(.keep, "="))), TRUE)]
    .sym <- rxode2(paste(.txt, collapse = "\n"))
    expect_length(grep("_BY_.*_BY_", rxModelVars(.sym)$state), 2L * 6L)
    .b <- rxSolve(.sym, .p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .s2 <- grep("_BY_.*_BY_", names(.b), value = TRUE)
    for (.c in c("cp", "rx__sens_center_BY_eta.cl__", .s2)) {
      expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-10, info = .c)
    }
    ## S_ab == S_ba in the full grid, so the dropped states are duplicates
    .sn <- function(st, a, b) paste0("rx__sens_", st, "_BY_", a, "_BY_", b, "__")
    expect_equal(.a[[.sn("center", "eta.ka", "eta.v")]], .a[[.sn("center", "eta.v", "eta.ka")]], tolerance = 1e-8)
    expect_equal(.a[[.sn("depot", "eta.cl", "eta.v")]], .a[[.sn("depot", "eta.v", "eta.cl")]], tolerance = 1e-8)
  })
  test_that("symmetric second order refuses replace/multiply records", {
    .full <- rxode2(.mod, calcSens = .et, calcSens2 = .et)
    .keep <- vapply(strsplit(.sens2(TRUE), "=", fixed = TRUE), `[`, "", 1L)
    .txt <- strsplit(rxNorm(.full), "\n")[[1]]
    .isS2 <- grepl("^d/dt\\(rx__sens_.*_BY_.*_BY_.*__\\)", .txt)
    .txt <- .txt[!.isS2 | vapply(.txt, function(x) any(startsWith(x, paste0(.keep, "="))), TRUE)]
    .sym <- rxode2(paste(.txt, collapse = "\n"))
    .tm <- c(0, 6, 1:12)
    .mk <- function(evid, cmt, amt) {
      .d <- data.frame(
        time = .tm,
        evid = c(1, evid, rep(0, 12)),
        cmt = c("depot", cmt, rep("center", 12)),
        amt = c(100, amt, rep(0, 12))
      )
      .d[order(.d$time, -.d$evid), ]
    }
    for (.d in list(.mk(5, "center", 50), .mk(6, "center", 0.5))) {
      expect_error(rxSolve(.sym, .p, .d, returnType = "data.frame"), "symmetric")
      ## events as the second argument
      expect_error(rxSolve(.sym, .d, .p, returnType = "data.frame"), "symmetric")
      ## a translated table carries classic codes
      expect_error(rxSolve(.sym, .p, etTrans(.d, .sym), returnType = "data.frame"), "symmetric")
      expect_error(rxSolve(.full, .p, .d, returnType = "data.frame"), NA)
    }
    ## compartment turn-off and ordinary doses are exact on the symmetric layout
    .off <- .mk(2, "-depot", 0)
    .a <- rxSolve(.full, .p, .off, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    .b <- rxSolve(.sym, .p, .off, atol = 1e-12, rtol = 1e-12, returnType = "data.frame")
    for (.c in grep("_BY_.*_BY_", names(.b), value = TRUE)) {
      expect_equal(.b[[.c]], .a[[.c]], tolerance = 1e-10, info = .c)
    }
    expect_error(rxSolve(.sym, .p, .ev, returnType = "data.frame"), NA)
  })
  test_that("symmetric second order refuses modeled f()/alag()/dur()", {
    .base <- "
    ka <- exp(tka + etaKa); cl <- exp(tcl + etaCl); v <- exp(tv)
    d/dt(depot) <- -ka*depot
    d/dt(center) <- ka*depot - cl/v*center
    cp <- center/v\n"
    .pp <- c(
      tka = 0.4,
      tcl = -2,
      tv = 2,
      tf = 0.3,
      talag = -1,
      tdr = 0.2,
      etaKa = 0.05,
      etaCl = 0.05,
      etaF = 0.05,
      etaAl = 0.05,
      etaD = 0.05
    )
    .cases <- list(
      list("f(depot) <- 1/(1+exp(-(tf+etaF)))", "etaF", .ev),
      list("alag(depot) <- exp(talag+etaAl)", "etaAl", .ev),
      list("dur(depot) <- exp(tdr+etaD)", "etaD", et(amt = 100, cmt = "depot", rate = -2) |> et(seq(0.5, 24, 1.5)))
    )
    for (.c in .cases) {
      .m <- paste0(.base, .c[[1]], "\n")
      .e <- c("etaKa", "etaCl", .c[[2]])
      .s <- .rxLoadPrune(rxModelVars(rxode2(.m)), FALSE, pkTime = TRUE)
      .rxJacobian(.s, .e)
      .rxSens(.s, .e)
      .rxSens(.s, .e, .e, symmetric = TRUE)
      .full <- rxode2(.m, calcSens = .e, calcSens2 = .e)
      .keep <- vapply(strsplit(.s$..sens2, "=", fixed = TRUE), `[`, "", 1L)
      .txt <- strsplit(rxNorm(.full), "\n")[[1]]
      .isS2 <- grepl("^d/dt\\(rx__sens_.*_BY_.*_BY_.*__\\)", .txt)
      .txt <- .txt[!.isS2 | vapply(.txt, function(x) any(startsWith(x, paste0(.keep, "="))), TRUE)]
      .sym <- rxode2(paste(.txt, collapse = "\n"))
      expect_error(rxSolve(.sym, .pp, .c[[3]], returnType = "data.frame"), "symmetric", info = .c[[1]])
      expect_error(rxSolve(.full, .pp, .c[[3]], returnType = "data.frame"), NA, info = .c[[1]])
    }
  })
  test_that("symmetric guard flags only layouts missing a (q, p) mirror", {
    .st <- c("x", "y", "rx__sens_x_BY_p_BY_p__", "rx__sens_y_BY_q_BY_q__")
    .m2 <- function(state, p, q) list(map2 = data.frame(state = state, p = p, q = q), fCmt = 1L)
    local_mocked_bindings(rxModelVars = function(...) list(state = .st))
    ## different diagonal parameters per state: not the symmetric layout
    local_mocked_bindings(.rxEventSensMap = function(...) .m2(c("x", "y"), c("p", "q"), c("p", "q")))
    expect_null(.rxSensSymmetricGuard(NULL, NULL))
    ## an off-diagonal pair without its mirror is the symmetric layout
    local_mocked_bindings(.rxEventSensMap = function(...) .m2(c("x", "x", "x"), c("p", "p", "q"), c("p", "q", "q")))
    expect_error(.rxSensSymmetricGuard(NULL, NULL), "symmetric")
    ## an mtime() switch jump addresses the full grid too
    local_mocked_bindings(rxModelVars = function(...) list(state = .st, nMtime = 1L))
    local_mocked_bindings(.rxEventSensMap = function(...) {
      .m <- .m2(c("x", "x", "x"), c("p", "p", "q"), c("p", "q", "q"))
      .m$fCmt <- NULL
      .m
    })
    expect_error(.rxSensSymmetricGuard(NULL, NULL), "mtime")
    ## rxEvid columns are read as their codes
    local_mocked_bindings(rxModelVars = function(...) list(state = .st))
    .d <- data.frame(time = 0:1, evid = rxEvid(c(1, 5)), cmt = 1, amt = 1)
    expect_error(.rxSensSymmetricGuard(NULL, .d), "evid 5/6")
  })
})
