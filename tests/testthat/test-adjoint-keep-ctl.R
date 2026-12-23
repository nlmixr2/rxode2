rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The kept-record control of liblsodaadj, dop853s, ros4s and radauiia5s (rxode2AdjKeepCtl, pointer slot 151): an inner plain solve keeps its forward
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
    # (a reset is one of the records the keep declines: the same gradient, solved forward)
    reset = c(
      .oral,
      kept = 0L,
      data = .made(function(i) data.frame(time = c(0, 10, 12), amt = c(100 + i, 0, 50), rate = 0, evid = c(1L, 3L, 1L)))
    ),
    # replace and multiply records are kept: with a covariate that moves in time and a modeled lag time
    records = list(
      # (liblsoda keeps none for it; with the plain solver's steps dop853s is within its solve's error at 1e-9, about
      # 1e-6, of liblsoda's reversal: the two agree to all digits from 1e-11 on)
      lsKept = 0L,
      agree = 1e-5,
      txt = paste0(
        "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - cl/v*(wt/70)*center\n",
        "alag(depot) <- cl/10"
      ),
      par = .oral$par,
      data = function() {
        do.call(
          rbind,
          lapply(1:3, function(i) {
            .dose <- data.frame(
              time = c(0, 10, 12),
              amt = c(100 + i, 20, 0.5),
              evid = c(1L, 5L, 6L),
              cmt = c("depot", "center", "center")
            )
            .obs <- data.frame(time = c(0.5, 1, 2, 4, 8, 11, 13, 16, 24), amt = 0, evid = 0L, cmt = "center")
            .d <- rbind(.dose, .obs)
            .d$id <- i
            .d$wt <- 70 + i + .d$time
            .d[order(.d$time, -.d$evid), ]
          })
        )
      }
    )
  )
  # the subjects of the data set, one parameter row each; the seeded solve of the adjoint model at their parameters
  .setup <- function(s, nsub, stiff = FALSE) {
    .d <- s$data()
    names(.d) <- tolower(names(.d))
    .d <- .d[.d$id %in% unique(.d$id)[seq_len(nsub)], , drop = FALSE]
    .d$id <- match(.d$id, unique(.d$id))
    .ids <- sort(unique(.d$id))
    .p <- do.call(rbind, lapply(.ids, function(i) data.frame(id = i, t(s$par(i)))))
    .cs <- c("ka", "cl", "v")
    .x <- .rxAdjointExpand(s$txt, .cs, stiff = stiff, slots = FALSE)
    .m <- rxode2(.x$text)
    .ev <- .d[, intersect(c("id", "time", "amt", "rate", "evid", "cmt", "wt"), names(.d))]
    if (is.null(.ev$cmt)) {
      .ev$cmt <- ifelse(is.na(.ev$amt) | .ev$amt == 0, NA, "depot")
    }
    .nObs <- vapply(.ids, function(i) sum(.ev$id == i & (is.na(.ev$evid) | .ev$evid == 0)), 0L)
    .nb <- length(.x$st[!startsWith(.x$st, "rx__")])
    .cov <- withr::with_seed(5, lapply(.ids, function(i) matrix(rnorm(.nObs[i] * .nb), .nObs[i], .nb)))
    list(m = .m, p = .p, ev = .ev, x = .x, cov = .cov, ids = .ids)
  }
  .grad <- function(S, cores = 1L, method = "liblsodaadj", ...) {
    .rxAdjointSeeded(
      S$m,
      S$p,
      S$ev,
      NULL,
      S$x$np,
      passes = list(list(S$cov)),
      method = method,
      atol = 1e-9,
      rtol = 1e-9,
      cores = cores,
      ...
    )
  }
  # the inner solve: plain liblsoda at the same point with the gradient's seeds registered, keeping its record; each
  # subject is solved through ind_solve(), as est does (rxSolve()'s own loop, par_liblsoda(), keeps nothing)
  .inner <- function(S, cores = 1L, method = "liblsoda") {
    .off <- as.integer(cumsum(c(0L, vapply(S$cov, length, 0L)))[seq_along(S$cov)])
    .Call(`_rxode2_rxAdjSeedFixedSet`, .flat(S$cov), .off, as.integer(S$x$np), PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2"))
    rxSolve(S$m, S$p, S$ev, method = method, atol = 1e-9, rtol = 1e-9, cores = cores, .setupOnly = 1L)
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
  test_that("a record that passes the memory limit is not kept and the gradient is the re-solved one", {
    .ready()
    withr::defer(.rxOneStepCtl(.old), priority = "last")
    .old <- .rxOneStepCtl(1L)
    .S <- .setup(.models$theo, 3L)
    .n <- length(.S$ids)
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
    withr::defer({
      .ctl(10L, -1L)
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    })
    for (.meth in c("dop853", "ros4", "radauiia5")) {
      .ref <- .grad(.S, method = paste0(.meth, "s"))
      .ctl(0L, .n)
      .ctl(1L, 0L, .lay)
      # 3 KB for three subjects: less than one solve's steps
      .ctl(10L, 3L)
      .inner(.S, method = .meth)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(0L, .n), info = .meth)
      expect_identical(.grad(.S, method = paste0(.meth, "s"))$grad, .ref$grad, info = .meth)
      .ctl(10L, -1L)
      .inner(.S, method = .meth)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(1L, .n), info = .meth)
    }
  })
  test_that("a solve that throws while its record is open leaves no record behind", {
    .ready()
    .S <- .setup(.models$theo, 3L)
    .n <- length(.S$ids)
    .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
    withr::defer({
      .Call("_rxTestParFail", 0L, PACKAGE = "rxode2")
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    })
    # one state (fewer than the record left open), a first interval of many steps
    .one <- rxode2("d/dt(a) <- sin(5*t) - k*a")
    .ev <- data.frame(id = rep(1:4, each = 3), time = rep(c(0, 200, 201), 4), amt = rep(c(100, 0, 0), 4))
    .kept <- function() rxMemoryAdjointComponents_(2L, 2L, .S$x$np, 1L, 20)[["adjointKeep"]]
    for (.meth in c("dop853", "ros4", "radauiia5")) {
      .plain <- function(cores) as.data.frame(rxSolve(.one, c(k = 0.1), .ev, method = .meth, cores = cores))
      .ref <- .plain(1L)
      for (.cores in 1:2) {
        .ctl(0L, .n)
        .ctl(1L, 0L, .lay)
        .inner(.S, method = .meth)
        expect_identical(.ctl(5L, 0L), 1L, info = .meth)
        # mode 6: std::bad_alloc before the solve closes its record
        .Call("_rxTestParFail", 6L, PACKAGE = "rxode2")
        try(suppressWarnings(.inner(.S, cores = .cores, method = .meth)), silent = TRUE)
        .Call("_rxTestParFail", 0L, PACKAGE = "rxode2")
        # the failed solve replaces that subject's earlier record (the later subjects may not have been solved)
        expect_lt(sum(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L)), .n)
        .before <- .kept()
        expect_identical(.plain(.cores), .ref, info = .meth)
        # (a record left open would take the plain solve's steps)
        expect_identical(.kept(), .before, info = .meth)
      }
    }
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
  for (.meth in c("dop853", "ros4", "radauiia5")) {
    test_that(
      paste0(.meth, ": the adjoint reverses the kept steps of the inner solve, the gradient is the re-solved one"),
      {
        .ready()
        .adj <- paste0(.meth, "s")
        withr::defer(.rxOneStepCtl(.old), priority = "last")
        .old <- .rxOneStepCtl(1L)
        for (.nm in names(.models)) {
          .S <- .setup(.models[[.nm]], 3L, stiff = .rxAdjointMethodStiff(.adj))
          .n <- length(.S$ids)
          # (a reset keeps no record: the same gradient, each interval solved by the reversal)
          .k <- if (is.null(.models[[.nm]]$kept)) 1L else .models[[.nm]]$kept
          # (these solvers read the layout's number of base states only)
          .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
          .ref <- .grad(.S, method = .adj)
          expect_identical(.ref$ok, rep(1L, .n), info = .nm)
          # the same gradient as liblsoda's reversal, to the tolerance of the two solves
          .tol <- if (is.null(.models[[.nm]]$agree)) 1e-6 else .models[[.nm]]$agree
          expect_equal(.ref$grad, .grad(.setup(.models[[.nm]], 3L))$grad, tolerance = .tol, info = .nm)
          .ctl(0L, .n)
          .ctl(1L, 0L, .lay)
          .inner(.S, method = .meth)
          expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(.k, .n), info = .nm)
          for (.i in seq_len(.n) - 1L) {
            .ctl(3L, .i, 1L)
          }
          .rep <- .grad(.S, method = .adj)
          expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(.k, .n), info = .nm)
          # (a stiff solve of the reversal's own takes its Jacobian from the adjoint's derivative outputs, the inner solve
          # from the model's calc_jac(): equal to round-off, not bit for bit)
          expect_equal(.rep$grad, .ref$grad, tolerance = if (.meth == "dop853") 0 else 1e-9, info = .nm)
          # one replay spends the record: the next gradient solves again
          expect_identical(.grad(.S, method = .adj)$grad, .ref$grad, info = .nm)
          expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(0L, .n), info = .nm)
          .ctl(1L, 0L, NULL)
          .ctl(4L, -1L)
        }
      }
    )
  }
  # theo -> warf -> theo: a model switch (a new solve buffer each time) must not leave a kept pointer behind
  for (.nm in c(names(.models), names(.models)[1])) {
    test_that(paste0(.nm, ": the replayed inner solve gives the gradient of the re-solved one"), {
      .ready()
      .S <- .setup(.models[[.nm]], 3L)
      .n <- length(.S$ids)
      .k <- if (is.null(.models[[.nm]]$kept)) 1L else .models[[.nm]]$kept
      .k <- if (is.null(.models[[.nm]]$lsKept)) .k else .models[[.nm]]$lsKept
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
})
