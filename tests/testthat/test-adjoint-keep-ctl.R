rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The kept-record control of liblsodaadj, dop853s and ros4s (rxode2AdjKeepCtl, pointer slot 151): an inner plain solve keeps its forward
  # record, and the gradient's seeded solve at the same point replays it instead of solving forward again.  Off (the
  # default) nothing changes; on, the gradient is identical() to the re-solved one.
  # the rxode2 library loaded now (installed, or built by load_all)
  .so <- getLoadedDLLs()[["rxode2"]][["path"]]
  .ready <- function() {
    skip_on_cran()
    skip_on_os(c("windows", "mac"))
    skip_if_not_installed("Rcpp")
    skip_if_not_installed("nlmixr2data")
    skip_if(is.null(.so) || !file.exists(.so), "rxode2.so not found")
    withr::local_envvar(
      c(PKG_CPPFLAGS = paste0("-I", system.file("include", package = "Rcpp"))),
      .local_envir = parent.frame()
    )
    .ok <- !inherits(
      try(Rcpp::sourceCpp(testthat::test_path("adj-keep-ctl.cpp"), env = globalenv(), verbose = FALSE), silent = TRUE),
      "try-error"
    )
    skip_if_not(.ok, "the driver does not compile here")
  }
  .ctl <- function(what, sub = 0L, lay = NULL) adjKeepCtlCall(.so, as.integer(what), as.integer(sub), lay)
  .flat <- function(l) as.double(unlist(lapply(l, function(m) as.vector(t(m)))))
  # one oral dose as an infusion; a second dose after a reset
  .made <- function(rows) {
    function() {
      do.call(
        rbind,
        lapply(1:3, function(i) {
          .obs <- data.frame(time = c(0.5, 1, 2, 4, 8, 11, 13, 16, 24), amt = 0, rate = 0, evid = 0L)
          .d <- rbind(rows(i), .obs)
          .d$id <- i
          .d[order(.d$time, -.d$evid), ]
        })
      )
    }
  }
  .oral <- list(
    txt = "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*center",
    par = function(i) c(ka = 1.5 + 0.03 * i, cl = 2.7 + 0.05 * i, v = 31 + 0.4 * i)
  )
  .models <- list(
    theo = list(
      txt = "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*center",
      data = function() {
        .d <- nlmixr2data::theo_sd
        .d$EVID[.d$EVID == 101] <- 1L
        .d
      },
      par = function(i) c(ka = 1.5 + 0.03 * i, cl = 2.7 + 0.05 * i, v = 31 + 0.4 * i)
    ),
    warf = list(
      txt = "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*center",
      data = function() {
        .d <- nlmixr2data::warfarin
        .d <- .d[.d$dvid == "cp", , drop = FALSE]
        .d
      },
      par = function(i) c(ka = 0.5 + 0.01 * i, cl = 0.13 + 0.002 * i, v = 8 + 0.1 * i)
    ),
    infusion = c(
      .oral,
      data = .made(function(i) data.frame(time = c(0, 10), amt = 100 + i, rate = c(40, 25), evid = 1L))
    ),
    # (no step of dop853 reaches the edge of its stability region: every one is reversed)
    slow = list(
      txt = .oral$txt,
      par = function(i) c(ka = 0.2 + 0.01 * i, cl = 2.7 + 0.05 * i, v = 31 + 0.4 * i),
      data = .made(function(i) data.frame(time = c(0, 10), amt = 100 + i, rate = 0, evid = 1L))
    ),
    # (stiff: BDF steps, whose corrector goes through liblsoda's own matrix; one dose, since the record of a stiff
    # subject that restarts is not kept, see the test at the end)
    stiff = list(
      txt = "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*center\nd/dt(eff) <- 2000*(center/v - eff)",
      par = function(i) c(ka = 1.5 + 0.03 * i, cl = 2.7 + 0.05 * i, v = 31 + 0.4 * i),
      data = .made(function(i) data.frame(time = 0, amt = 100 + i, rate = 0, evid = 1L))
    ),
    # (a reset is one of the records the keep declines: the same gradient, solved forward)
    reset = c(
      .oral,
      kept = 0L,
      data = .made(function(i) data.frame(time = c(0, 10, 12), amt = c(100 + i, 0, 50), rate = 0, evid = c(1L, 3L, 1L)))
    )
  )
  # the subjects of the data set, one parameter row each; the seeded solve of the adjoint model at their parameters
  .setup <- function(s, nsub, stiff = FALSE, jac = FALSE) {
    .d <- s$data()
    names(.d) <- tolower(names(.d))
    .d <- .d[.d$id %in% unique(.d$id)[seq_len(nsub)], , drop = FALSE]
    .d$id <- match(.d$id, unique(.d$id))
    .ids <- sort(unique(.d$id))
    .p <- do.call(rbind, lapply(.ids, function(i) data.frame(id = i, t(s$par(i)))))
    .cs <- c("ka", "cl", "v")
    .x <- .rxAdjointExpand(s$txt, .cs, stiff = stiff, slots = FALSE, jac = !jac, stiffSp = stiff && jac)
    .m <- rxode2(.x$text)
    .ev <- .d[, intersect(c("id", "time", "amt", "rate", "evid", "cmt", "wt"), names(.d))]
    if (is.null(.ev$cmt)) {
      .ev$cmt <- ifelse(is.na(.ev$amt) | .ev$amt == 0, NA, "depot")
    }
    .nObs <- vapply(.ids, function(i) sum(.ev$id == i & (is.na(.ev$evid) | .ev$evid == 0)), 0L)
    .nb <- length(.x$st[!startsWith(.x$st, "rx__")])
    .cov <- withr::with_seed(5, lapply(.ids, function(i) matrix(rnorm(.nObs[i] * .nb), .nObs[i], .nb)))
    # (jac: the derivatives in a companion model, as nlmixr2est has them; the one-step methods replay with it only)
    .jl <- if (jac) {
      .j <- .x$jacComp
      list(model = .rxAdjointVjpModel(.m, .j$text), row = .j$row, col = .j$col, val = .j$val, h2 = .j$h2)
    }
    list(m = .m, p = .p, ev = .ev, x = .x, cov = .cov, ids = .ids, jac = .jl)
  }
  .grad <- function(S, cores = 1L, method = "liblsodaadj", tol = 1e-9, ...) {
    .rxAdjointSeeded(
      S$m,
      S$p,
      S$ev,
      NULL,
      S$x$np,
      passes = list(list(S$cov)),
      method = method,
      atol = tol,
      rtol = tol,
      cores = cores,
      jac = S$jac,
      ...
    )
  }
  # the inner solve: plain liblsoda at the same point with the gradient's seeds registered, keeping its record; each
  # subject is solved through ind_solve(), as est does (rxSolve()'s own loop, par_liblsoda(), keeps nothing)
  .inner <- function(S, cores = 1L, method = "liblsoda", tol = 1e-9, ...) {
    .off <- as.integer(cumsum(c(0L, vapply(S$cov, length, 0L)))[seq_along(S$cov)])
    .Call(`_rxode2_rxAdjSeedFixedSet`, .flat(S$cov), .off, as.integer(S$x$np), PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2"))
    rxSolve(S$m, S$p, S$ev, method = method, atol = tol, rtol = tol, cores = cores, ..., .setupOnly = 1L)
    on.exit(rxSolveFree(), add = TRUE)
    .plain <- if (method == "liblsoda") -1L else unname(odeMethodToInt(NULL)[method])
    adjKeepIndSolve(rxModelVars(S$m)$trans, length(S$ids), .so, cores, .plain)
    invisible()
  }
  test_that("keeping on with cores = 2: the replayed gradient is the re-solved one", {
    .ready()
    .S <- .setup(.models$theo, 6L)
    .n <- length(.S$ids)
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
    .ref <- .grad(.S, cores = 2L)
    .ctl(0L, .n)
    .ctl(1L, 0L, .lay)
    withr::defer({
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    })
    for (.r in 1:3) {
      .inner(.S, cores = 2L)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(1L, .n))
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      .rep <- .grad(.S, cores = 2L)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(1L, .n))
      expect_identical(.rep$grad, .ref$grad)
    }
  })
  # the gradient of S from the records of a plain solve, and what became of them
  .replayed <- function(S, method, tol = 1e-9, cores = 1L, kb = -1L) {
    .n <- length(S$ids)
    .code <- unname(odeMethodToInt(NULL)[paste0(method, "s")])
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(S$m), .code, PACKAGE = "rxode2")$lay
    on.exit({
      .ctl(10L, -1L)
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    })
    .ctl(0L, .n)
    .ctl(1L, 0L, .lay)
    .ctl(10L, kb)
    # (one maximal step for both solves: rxSolve() chooses it by the method)
    .inner(S, cores = cores, method = method, tol = tol, hmax = 100)
    .ask <- function(what) vapply(seq_len(.n) - 1L, function(i) .ctl(what, i), 0L)
    .kept <- .ask(5L)
    for (.i in seq_len(.n) - 1L) {
      .ctl(3L, .i, 1L)
    }
    .g <- .grad(S, cores = cores, method = paste0(method, "s"), tol = tol, hmax = 100)
    .done <- .ask(7L)
    list(
      kept = .kept,
      replayed = .done,
      g = .g$grad,
      again = .grad(S, cores = cores, method = paste0(method, "s"), tol = tol, hmax = 100)$grad
    )
  }
  for (.meth in c("dop853", "ros4")) {
    test_that(paste0(.meth, ": the adjoint reverses the steps of the plain solve"), {
      .ready()
      .adj <- paste0(.meth, "s")
      for (.nm in names(.models)) {
        .S <- .setup(.models[[.nm]], 3L, stiff = .rxAdjointMethodStiff(.adj), jac = TRUE)
        .k <- if (is.null(.models[[.nm]]$kept)) 1L else .models[[.nm]]$kept
        .ref <- .grad(.S, method = .adj, hmax = 100)
        expect_identical(.ref$ok, rep(1L, 3L), info = .nm)
        .r <- .replayed(.S, .meth)
        expect_identical(.r$kept, rep(.k, 3L), info = .nm)
        # (other steps than the reversal's own: equal to the accuracy of the solves, each checked at a tighter tolerance)
        .exact <- .grad(.S, method = .adj, tol = 1e-12, hmax = 100)$grad
        .err <- function(g) max(abs(unlist(g) - unlist(.exact))) / max(abs(unlist(.exact)))
        expect_lt(.err(.r$g), if (.meth == "ros4") 1e-5 else 1e-6, label = paste(.nm, "replayed"))
        # a record is replayed once
        expect_identical(.r$again, .ref$grad, info = .nm)
        # 1 and 2 threads
        expect_identical(.replayed(.S, .meth, cores = 2L)$g, .r$g, info = .nm)
        # (all steps come from the record.  rxSolve() gives a plain ros4 solve a model of its own, with the Jacobian: another
        # model's record is not taken.  nlmixr2est solves one model on both sides and tests it.)
        if (.nm == "slow" && .meth == "dop853") {
          expect_identical(.r$replayed, rep(1L, 3L))
          expect_false(identical(.r$g, .ref$grad))
        }
        if (.meth == "ros4") {
          expect_identical(.r$g, .ref$grad, info = .nm)
        }
      }
    })
    test_that(paste0(.meth, ": a record that passes the memory limit is not kept"), {
      .ready()
      .S <- .setup(.models$theo, 3L, stiff = .meth == "ros4", jac = TRUE)
      # 3 KB for three subjects: less than one solve's steps
      .r <- .replayed(.S, .meth, kb = 3L)
      expect_identical(.r$kept, rep(0L, 3L))
      expect_identical(.r$g, .grad(.S, method = paste0(.meth, "s"), hmax = 100)$grad)
    })
  }
  for (.meth in c("dop853", "ros4")) {
    test_that(paste0(.meth, ": the records hold no more than the memory limit"), {
      .ready()
      .S <- .setup(.models$theo, 3L, stiff = .meth == "ros4", jac = TRUE)
      .lay <- .Call(
        `_rxode2_rxAdjLayoutOf`,
        rxModelVars(.S$m),
        unname(odeMethodToInt(NULL)[paste0(.meth, "s")]),
        PACKAGE = "rxode2"
      )$lay
      withr::defer({
        .ctl(10L, -1L)
        .ctl(1L, 0L, NULL)
        .ctl(0L, 0L)
      })
      .held <- function(kb) {
        .ctl(0L, 0L)
        .ctl(0L, 3L)
        .ctl(1L, 0L, .lay)
        .ctl(10L, kb)
        # (twice: the buffers of the first records are reused)
        .inner(.S, method = .meth, hmax = 100)
        .inner(.S, method = .meth, hmax = 100)
        sum(vapply(0:2, function(i) .ctl(6L, i), 0))
      }
      .full <- ceiling(.held(-1L) / 1024)
      .kept <- 0L
      for (.kb in ceiling(.full * seq(0.5, 1.2, 0.05))) {
        .by <- .held(.kb)
        expect_lte(.by, .kb * 1024, label = paste("bytes held at a limit of", .kb, "KB"))
        .kept <- .kept + sum(vapply(0:2, function(i) .ctl(5L, i), 0L))
      }
      expect_gt(.kept, 0L)
      # a smaller limit releases what the slots hold
      .held(-1L)
      .ctl(10L, 3L)
      expect_lte(sum(vapply(0:2, function(i) .ctl(6L, i), 0)), 3 * 1024)
    })
  }
  for (.meth in c("dop853", "ros4", "liblsoda")) {
    test_that(paste0(.meth, ": a record made at another infusion rate or amount is not replayed"), {
      .ready()
      .mk <- function(rate, amt = 100) {
        c(.oral, data = .made(function(i) data.frame(time = c(0, 10), amt = amt, rate = rate, evid = 1L)))
      }
      .adj <- if (.meth == "liblsoda") "liblsodaadj" else paste0(.meth, "s")
      .set <- function(s) .setup(s, 3L, stiff = .meth == "ros4", jac = .meth != "liblsoda")
      .A <- .set(.mk(20))
      .lay <- .Call(
        `_rxode2_rxAdjLayoutOf`,
        rxModelVars(.A$m),
        unname(odeMethodToInt(NULL)[.adj]),
        PACKAGE = "rxode2"
      )$lay
      withr::defer({
        .ctl(1L, 0L, NULL)
        .ctl(4L, -1L)
      })
      .others <- list(rate = .mk(25), amt = .mk(20, 90))
      for (.nm in names(.others)) {
        # (the same model on both sides: the other data only)
        .B <- .A
        .B$ev <- .set(.others[[.nm]])$ev
        .g <- function() .grad(.B, method = .adj, hmax = 100)$grad
        .ref <- .g()
        .ctl(0L, 3L)
        .ctl(1L, 0L, .lay)
        .inner(.A, method = .meth, hmax = 100)
        for (.i in 0:2) {
          .ctl(3L, .i, 1L)
        }
        expect_identical(.g(), .ref, info = .nm)
        expect_identical(vapply(0:2, function(i) .ctl(7L, i), 0L), rep(0L, 3L), info = .nm)
        .ctl(1L, 0L, NULL)
      }
    })
  }
  test_that("a record made at other covariate values, or interpolated otherwise, is not replayed", {
    .ready()
    .data <- function(wt) {
      function() {
        .d <- .made(function(i) data.frame(time = 0, amt = 100, rate = 0, evid = 1L))()
        .d$wt <- wt + 5 * sin(.d$time)
        .d
      }
    }
    .S <- lapply(c(70, 95), function(wt) {
      .setup(
        list(
          txt = "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*(wt/70)*center",
          data = .data(wt),
          par = .oral$par
        ),
        3L
      )
    })
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S[[1]]$m), 202L, PACKAGE = "rxode2")$lay
    withr::defer({
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    })
    .cases <- list(
      same = list(1L, list(), 1L),
      values = list(2L, list(), 0L),
      interpolation = list(1L, list(covsInterpolation = "nocb"), 0L)
    )
    for (.nm in names(.cases)) {
      .c <- .cases[[.nm]]
      .g <- function() do.call(.grad, c(list(.S[[.c[[1]]]]), .c[[2]]))$grad
      .ref <- .g()
      .ctl(0L, 3L)
      .ctl(1L, 0L, .lay)
      .inner(.S[[1]])
      for (.i in 0:2) {
        .ctl(3L, .i, 1L)
      }
      expect_identical(.g(), .ref, info = .nm)
      expect_identical(vapply(0:2, function(i) .ctl(7L, i), 0L), rep(.c[[3]], 3L), info = .nm)
    }
  })
  test_that("a long solve does not inflate the records kept after it", {
    .ready()
    # subject 1 is dosed every hour for 300 h, the others once
    .s <- .oral
    .s$data <- function() {
      do.call(
        rbind,
        lapply(1:3, function(i) {
          .dt <- if (i == 1) 0:299 else 0
          .d <- rbind(
            data.frame(time = .dt, amt = 100, rate = 0, evid = 1L),
            data.frame(time = c(0.5, 1, 2, 4), amt = 0, rate = 0, evid = 0L)
          )
          .d$id <- i
          .d[order(.d$time, -.d$evid), ]
        })
      )
    }
    .S <- .setup(.s, 3L)
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
    withr::defer({
      .ctl(1L, 0L, NULL)
      .ctl(0L, 0L)
    })
    .ctl(0L, 0L) # (no buffers from the tests before)
    .ctl(0L, 3L)
    .ctl(1L, 0L, .lay)
    .inner(.S)
    expect_identical(vapply(0:2, function(i) .ctl(5L, i), 0L), rep(1L, 3L))
    .by <- vapply(0:2, function(i) .ctl(6L, i), 0L)
    expect_lt(max(.by[2:3]), .by[1] / 4)
  })
  test_that("keeping on leaves a linCmt() model's solve alone", {
    .ready()
    withr::local_options(rxode2.useLinCmt = TRUE)
    .S <- .setup(.models$theo, 3L)
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
    # pure linCmt(), and linCmt() next to an ODE state (which liblsoda integrates)
    .lin <- list(
      "ka <- 1; cl <- 3; v <- 30\ncp <- linCmt()",
      "ka <- 1; cl <- 3; v <- 30\ncp <- linCmt()\nd/dt(eff) <- cp - eff"
    )
    for (.txt in .lin) {
      .m <- rxode2(.txt)
      .L <- .S
      .L$m <- .m
      .L$p <- data.frame(id = .S$ids)
      .ctl(0L, 3L)
      .ctl(1L, 0L, .lay)
      # (through ind_solve(), where a record is kept: this model takes the plain solve)
      .inner(.L)
      expect_identical(vapply(0:2, function(i) .ctl(5L, i), 0L), rep(0L, 3L), info = .txt)
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    }
  })
  # theo -> warf -> theo: a model switch (a new solve buffer each time) must not leave a kept pointer behind
  for (.nm in c(names(.models), names(.models)[1])) {
    test_that(paste0(.nm, ": the replayed inner solve gives the gradient of the re-solved one"), {
      .ready()
      .S <- .setup(.models[[.nm]], 3L)
      .n <- length(.S$ids)
      .k <- if (is.null(.models[[.nm]]$kept)) 1L else .models[[.nm]]$kept
      .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
      .ref <- .grad(.S)
      expect_identical(.ref$ok, rep(1L, .n))
      # control off (the default): nothing kept, nothing replayed, the same gradient again
      expect_identical(.grad(.S)$grad, .ref$grad)
      .ctl(0L, .n)
      .ctl(1L, 0L, .lay)
      .inner(.S)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(.k, .n))
      # the memory estimate counts what the records hold
      expect_gte(
        rxMemoryAdjointComponents_(2L, 2L, .S$x$np, 1L, 20)[["adjointKeep"]],
        sum(vapply(seq_len(.n) - 1L, function(i) .ctl(6L, i), 0L))
      )
      .by <- vapply(seq_len(.n) - 1L, function(i) .ctl(6L, i), 0L)
      # (a slot keeps its buffers between objectives: the bytes say nothing about a declined record)
      expect_true(all(.by[seq_len(.n * .k)] > 0L))
      message(.nm, ": kept record bytes per subject ", paste(.by, collapse = " "))
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      .rep <- .grad(.S)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(.k, .n))
      expect_identical(.rep$grad, .ref$grad)
      expect_identical(.rep$ok, .ref$ok)
      # spent: a second gradient solves forward again
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(0L, .n))
      expect_identical(.grad(.S)$grad, .ref$grad)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(0L, .n))
      # a record not allowed to replay is not replayed; drop clears everything
      .inner(.S)
      expect_identical(.grad(.S)$grad, .ref$grad)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(0L, .n))
      .inner(.S)
      .ctl(4L, -1L)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(0L, .n))
      .none <- rep(0L, .n)
      .replayed <- function() vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L)
      # a new objective (the size call) drops every record kept before it
      .inner(.S)
      .ctl(0L, .n)
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      expect_identical(.grad(.S)$grad, .ref$grad)
      expect_identical(.replayed(), .none)
      # a record kept at other parameters is not replayed
      .S2 <- .S
      .S2$p$ka <- .S2$p$ka * 1.1
      .ref2 <- .grad(.S2)
      .inner(.S)
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      expect_identical(.grad(.S2)$grad, .ref2$grad)
      expect_identical(.replayed(), .none)
      # nor one made with another maximum order
      .refO <- .grad(.S, maxordn = 3L)
      .inner(.S)
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      expect_identical(.grad(.S, maxordn = 3L)$grad, .refO$grad)
      expect_identical(.replayed(), .none)
      .ctl(1L, 0L, NULL)
      # the end of a fit: size 0 frees every record
      .inner(.S)
      .ctl(0L, 0L)
      expect_identical(rxMemoryAdjointComponents_(2L, 2L, .S$x$np, 1L, 20)[["adjointKeep"]], 0)
    })
  }
  test_that("a replayed pair sweep that reads the states before the events: a lagged bolus landing on an infusion record", {
    .ready()
    # (the model, the solves and the reference: helper-adjoint-pairs.R)
    .h <- .adjPairsHarness()
    # the bolus goes into central and the infusion into depot, whose rate enters d^2 central/dt^2 with a factor that the
    # bolus changes (in the harness's own model the rate cancels between the two sides of the bolus)
    .h$.f[["central"]] <- "exp(tka+eka)*depot*(1 + central/50) - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
    .h$.ex <- lapply(.h$.f, function(.r) parse(text = .r)[[1]])
    .M <- .h$.mk("alag(central) = 0.5*exp(0.4*eka - 0.2*ecl + 0.1*eka*ecl)")
    .p <- .h$.p3
    # (subject 1: a lag of exactly 0.5, so that both records are at the very same time)
    .p$eka[1] <- .p$ecl[1] <- 0
    .ev0 <- .h$.ev3(function(t) data.frame(time = t, evid = 1, amt = 40, cmt = "central"), at = list(4, 4, 4))
    .ev0$rate <- 0
    .n <- 3L
    .lay <- rep(1L, 64L)
    withr::defer({
      .ctl(2L, 0L)
      .ctl(1L, 0L, NULL)
      .ctl(0L, 0L)
    })
    # an infusion that starts at the landing time, and one that stops there.  The records in the order of the data: the
    # bolus first, so that the rate before it is not the rate after both (by default the infusion goes first)
    .run <- function() .h$.run(.M, .p, .ev, tieOrder = "data")
    for (.back in c(0, 2)) {
      .ev <- rbind(.ev0, data.frame(id = 1, time = 4.5 - .back, evid = 1, amt = 20, cmt = "depot", rate = 10))
      .ev <- .ev[order(.ev$id, .ev$time, -.ev$evid), ]
      .ref <- suppressWarnings(.run())
      .h$.expectPairs(.ref)
      .ctl(0L, .n)
      .ctl(1L, 0L, .lay)
      # the same solve, asked to keep its record: it has no sweep
      .ctl(2L, 1L)
      suppressWarnings(.run())
      .ctl(2L, 0L)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(1L, .n))
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      .rep <- suppressWarnings(.run())
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(1L, .n))
      expect_identical(.rep$pair, .ref$pair, info = paste("infusion", .back, "before"))
    }
  })
  test_that("keeping on, stiff model with a second dose: a record of the plain restart is not kept", {
    .ready()
    # the gradient's solve restarts a stiff subject in BDF; the inner solve restarts as liblsoda does, so its steps are
    # not the gradient's and are dropped
    .stiff <- list(
      txt = "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*center\nd/dt(ce) <- 2000*(center/v - ce)",
      par = .oral$par,
      data = .made(function(i) data.frame(time = c(0, 12), amt = 100 + i, rate = 0, evid = 1L))
    )
    .S <- .setup(.stiff, 3L)
    .n <- length(.S$ids)
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
    .ref <- .grad(.S)
    .ctl(0L, .n)
    .ctl(1L, 0L, .lay)
    withr::defer({
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    })
    .inner(.S)
    expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(0L, .n))
    for (.i in seq_len(.n) - 1L) {
      .ctl(3L, .i, 1L)
    }
    expect_identical(.grad(.S)$grad, .ref$grad)
  })
})
