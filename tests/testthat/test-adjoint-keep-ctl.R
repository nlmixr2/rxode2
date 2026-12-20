rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # The kept-record control of liblsodaadj (rxode2AdjKeepCtl, pointer slot 151): an inner plain solve keeps its forward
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
    )
  )
  # the subjects of the data set, one parameter row each; the seeded solve of the adjoint model at their parameters
  .setup <- function(s, nsub) {
    .d <- s$data()
    names(.d) <- tolower(names(.d))
    .d <- .d[.d$id %in% unique(.d$id)[seq_len(nsub)], , drop = FALSE]
    .d$id <- match(.d$id, unique(.d$id))
    .ids <- sort(unique(.d$id))
    .p <- do.call(rbind, lapply(.ids, function(i) data.frame(id = i, t(s$par(i)))))
    .cs <- c("ka", "cl", "v")
    .x <- .rxAdjointExpand(s$txt, .cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .ev <- .d[, intersect(c("id", "time", "amt", "evid", "cmt"), names(.d))]
    if (is.null(.ev$cmt)) {
      .ev$cmt <- ifelse(is.na(.ev$amt) | .ev$amt == 0, NA, "depot")
    }
    .nObs <- vapply(.ids, function(i) sum(.ev$id == i & (is.na(.ev$evid) | .ev$evid == 0)), 0L)
    .nb <- length(.x$st[!startsWith(.x$st, "rx__")])
    .cov <- withr::with_seed(5, lapply(.ids, function(i) matrix(rnorm(.nObs[i] * .nb), .nObs[i], .nb)))
    list(m = .m, p = .p, ev = .ev, x = .x, cov = .cov, ids = .ids)
  }
  .grad <- function(S, ...) {
    .rxAdjointSeeded(
      S$m,
      S$p,
      S$ev,
      NULL,
      S$x$np,
      passes = list(list(S$cov)),
      method = "liblsodaadj",
      atol = 1e-9,
      rtol = 1e-9,
      cores = 1L,
      ...
    )
  }
  # the inner solve: plain liblsoda at the same point with the gradient's seeds registered, keeping its record; each
  # subject is solved through ind_solve(), as est does (rxSolve()'s own loop, par_liblsoda(), keeps nothing)
  .inner <- function(S) {
    .off <- as.integer(cumsum(c(0L, vapply(S$cov, length, 0L)))[seq_along(S$cov)])
    .Call(`_rxode2_rxAdjSeedFixedSet`, .flat(S$cov), .off, as.integer(S$x$np), PACKAGE = "rxode2")
    on.exit(.Call(`_rxode2_rxAdjSeedFixedGet`, PACKAGE = "rxode2"))
    rxSolve(S$m, S$p, S$ev, method = "liblsoda", atol = 1e-9, rtol = 1e-9, cores = 1L, .setupOnly = 1L)
    on.exit(rxSolveFree(), add = TRUE)
    adjKeepIndSolve(rxModelVars(S$m)$trans, length(S$ids))
    invisible()
  }
  # theo -> warf -> theo: a model switch (a new solve buffer each time) must not leave a kept pointer behind
  for (.nm in c(names(.models), names(.models)[1])) {
    test_that(paste0(.nm, ": the replayed inner solve gives the gradient of the re-solved one"), {
      .ready()
      .S <- .setup(.models[[.nm]], 3L)
      .n <- length(.S$ids)
      .lay <- .Call(`_rxode2_rxAdjLayoutOf`, rxModelVars(.S$m), 202L, PACKAGE = "rxode2")$lay
      .ref <- .grad(.S)
      expect_identical(.ref$ok, rep(1L, .n))
      # control off (the default): nothing kept, nothing replayed, the same gradient again
      expect_identical(.grad(.S)$grad, .ref$grad)
      .ctl(0L, .n)
      .ctl(1L, 0L, .lay)
      .ctl(2L, 1L)
      .inner(.S)
      .ctl(2L, 0L)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(1L, .n))
      .by <- vapply(seq_len(.n) - 1L, function(i) .ctl(6L, i), 0L)
      expect_true(all(.by > 0L))
      message(.nm, ": kept record bytes per subject ", paste(.by, collapse = " "))
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      .rep <- .grad(.S)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(1L, .n))
      expect_identical(.rep$grad, .ref$grad)
      expect_identical(.rep$ok, .ref$ok)
      # spent: a second gradient solves forward again
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(0L, .n))
      expect_identical(.grad(.S)$grad, .ref$grad)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(0L, .n))
      # a record not allowed to replay is not replayed; drop clears everything
      .ctl(2L, 1L)
      .inner(.S)
      .ctl(2L, 0L)
      expect_identical(.grad(.S)$grad, .ref$grad)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L), rep(0L, .n))
      .ctl(2L, 1L)
      .inner(.S)
      .ctl(2L, 0L)
      .ctl(4L, -1L)
      expect_identical(vapply(seq_len(.n) - 1L, function(i) .ctl(5L, i), 0L), rep(0L, .n))
      .none <- rep(0L, .n)
      .replayed <- function() vapply(seq_len(.n) - 1L, function(i) .ctl(7L, i), 0L)
      # a new objective (the size call) drops every record kept before it
      .ctl(2L, 1L)
      .inner(.S)
      .ctl(2L, 0L)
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
      .ctl(2L, 1L)
      .inner(.S)
      .ctl(2L, 0L)
      for (.i in seq_len(.n) - 1L) {
        .ctl(3L, .i, 1L)
      }
      expect_identical(.grad(.S2)$grad, .ref2$grad)
      expect_identical(.replayed(), .none)
      .ctl(1L, 0L, NULL)
      .ctl(4L, -1L)
    })
  }
})
