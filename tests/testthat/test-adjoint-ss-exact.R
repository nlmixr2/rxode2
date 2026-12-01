rxTest({
  # Exact steady state on the explicit seeded fill: the ss state is the fixed point of
  # the frozen period map to round-off, so the seeded K-set gradients equal frozen-step
  # (rk4s) central differences of an ss iterated to round-off, and the x-only pairs equal
  # the seeded gradient of a set covering the S_eta rows.
  # base (x, S_eta), Michaelis-Menten elimination, Vmax above the dose rate; K-set covers on
  # x (.covC) and all (.covA) and the x-only pair set
  .ssTxt <- paste(
    c(
      "param(tka, tcl, tv, etacl, etav)",
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(center) = exp(tka)*depot - exp(tcl+etacl)*center/(exp(tv+etav)+center)",
      "d/dt(s_depot_1) = -exp(tka)*s_depot_1",
      "d/dt(s_depot_2) = -exp(tka)*s_depot_2",
      "d/dt(s_center_1) = exp(tka)*s_depot_1 - exp(tcl+etacl)*center/(exp(tv+etav)+center) - exp(tcl+etacl)*exp(tv+etav)/(exp(tv+etav)+center)^2*s_center_1",
      "d/dt(s_center_2) = exp(tka)*s_depot_2 + exp(tcl+etacl)*center*exp(tv+etav)/(exp(tv+etav)+center)^2 - exp(tcl+etacl)*exp(tv+etav)/(exp(tv+etav)+center)^2*s_center_2"
    ),
    collapse = "\n"
  )
  .ssXS <- function(
    txt,
    .cs = c("etacl", "etav", "tka"),
    .prm = c(tka = 0.3, tcl = 4.1, tv = 3, etacl = 0.1, etav = -0.05)
  ) {
    .xh <- .rxAdjointExpand(
      rxModelVars(txt),
      .cs,
      slots = FALSE,
      vjp = TRUE,
      jac = FALSE,
      hvp = c("etacl", "etav"),
      hess = 2L
    )
    .m <- rxode2(.xh$text)
    .vh <- .rxAdjointVjpModel(.m, .xh$vjpText)
    .vx <- .rxAdjointVjpModel(.m, .xh$pairXText)
    .st <- rxModelVars(.m)$state
    .tan <- matrix(-1L, 2L, .xh$ns)
    for (l in 1:2) {
      for (c in 1:2) {
        .tan[l, c] <- match(sprintf("s_%s_%d", .st[c], l), .st) - 1L
      }
    }
    .tobs <- c(0.5, 2, 8, 12, 24)
    .nO <- length(.tobs)
    set.seed(2)
    .covC <- matrix(0, .nO, .xh$ns)
    .covC[, 1:2] <- rnorm(2 * .nO)
    .covA <- matrix(rnorm(.nO * .xh$ns), .nO, .xh$ns)
    list(
      .xh = .xh,
      .m = .m,
      .vh = .vh,
      .vx = .vx,
      .st = .st,
      .tan = .tan,
      .cs = .cs,
      .prm = .prm,
      .tobs = .tobs,
      .nO = .nO,
      .covC = .covC,
      .covA = .covA,
      .pr = list(tan = .tan, par = 0:1, nRec = .xh$ns, hess = TRUE, set = c(0L, 0L))
    )
  }
  # Vmax (tcl) above the dose rate
  .rel <- function(a, b) max(abs(a - b) / pmax(abs(b), 1e-12 * max(abs(b))))

  # gradients (both covers), pairs vs the S-row seeded gradient and vs central differences of the
  # model's own S states, for each event table of evs
  .ssPairCheck <- function(S, evs) {
    list2env(S, environment())
    for (.k in names(evs)) {
      .ev <- evs[[.k]]
      .run <- function(p, passes, pairs = NULL) {
        .rxAdjointSeeded(
          .m,
          p,
          .ev,
          NULL,
          .xh$np,
          method = "rk4s",
          hmin = 0.05,
          vjp = .vh,
          vjpPairX = .vx,
          pairs = pairs,
          passes = passes
        )
      }
      .r <- .run(.prm, list(list(.covC, .covA)), .pr)
      expect_equal(.r$ok, 1L, label = .k)
      expect_true(all(is.finite(.r$pair)), label = .k)
      .J <- function(p, cv) {
        .d <- as.data.frame(rxSolve(
          .m,
          p,
          .ev,
          method = "rk4s",
          hmin = 0.05,
          ssAtol = 1e-300,
          ssRtol = 1e-15,
          maxSS = 20000,
          minSS = 10,
          returnType = "data.frame",
          addDosing = FALSE
        ))
        sum(cv * as.matrix(.d[, .st[seq_len(.xh$ns)]]))
      }
      for (.s in 1:2) {
        .cv <- list(.covC, .covA)[[.s]]
        .f <- .adjCd(function(p) .J(p, .cv), .prm, .cs)
        expect_lt(.rel(.r$grad[[1]][[.s]][1, ], .f), 1e-8, label = .k)
      }
      .H <- t(vapply(
        1:2,
        function(a) {
          .cvS <- matrix(0, .nO, .xh$ns)
          for (c in 1:2) {
            .cvS[, .tan[a, c] + 1] <- .covC[, c]
          }
          .run(.prm, list(list(.cvS)))$grad[[1]][[1]][1, 1:2]
        },
        numeric(2)
      ))
      .P <- matrix(.r$pair[1, c(1, 2, 2, 3)], 2)
      expect_lt(.rel(.P, .H), 1e-11, label = .k)
      # and central differences in eta_b of sum_o covC_o . S_a(t_o), the model's own S states
      .JS <- function(p, a) {
        .d <- as.data.frame(rxSolve(
          .m,
          p,
          .ev,
          method = "rk4s",
          hmin = 0.05,
          ssAtol = 1e-300,
          ssRtol = 1e-15,
          maxSS = 20000,
          minSS = 10,
          returnType = "data.frame",
          addDosing = FALSE
        ))
        sum(.covC[, 1:2] * as.matrix(.d[, .st[.tan[a, 1:2] + 1]]))
      }
      .Sfd <- vapply(1:2, function(a) .adjCd(function(p) .JS(p, a), .prm, c("etacl", "etav")), numeric(2))
      expect_lt(.rel(.P, t(.Sfd)), 1e-8, label = .k)
    }
  }

  test_that("exact ss: seeded K-sets and x-only pairs (bolus, infusion, continuous, ss=2)", {
    skip_if_not_installed("symengine")
    .ssS <- .ssXS(.ssTxt)
    list2env(.ssS, environment())
    .evs <- list(
      bolus = et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.tobs),
      inf = et(amt = 320, cmt = "center", ii = 12, ss = 1, rate = 160) |> et(.tobs),
      cont = et(amt = 0, cmt = "center", ss = 1, rate = 50) |> et(.tobs),
      ss2 = et(amt = 320, cmt = "depot", ii = 12, ss = 1) |>
        et(amt = 160, cmt = "depot", ii = 8, ss = 2, time = 6) |>
        et(.tobs)
    )
    .ssPairCheck(.ssS, .evs)
    # two ss=1 regimens in one subject: no exact IC for the second, so no pairs
    .ev2 <- et(amt = 320, cmt = "depot", ii = 12, ss = 1) |>
      et(amt = 160, cmt = "depot", ii = 12, ss = 1, time = 12) |>
      et(.tobs)
    .r2 <- .rxAdjointSeeded(
      .m,
      .prm,
      .ev2,
      NULL,
      .xh$np,
      method = "rk4s",
      hmin = 0.05,
      vjp = .vh,
      vjpPairX = .vx,
      pairs = .pr,
      passes = list(list(.covC, .covA))
    )
    expect_false(all(is.finite(.r2$pair)))
  })

  # modeled bioavailability reading a parameter that is not a pair direction: the F term
  # of every cycle is in the exact IC, and the slice-direction pairs stay exact
  test_that("exact ss: pairs with a modeled f() that reads no direction", {
    skip_if_not_installed("symengine")
    .txt <- paste(
      c(
        sub("param(tka, tcl, tv, etacl, etav)", "param(tka, tcl, tv, tf, etacl, etav)", .ssTxt, fixed = TRUE),
        "f(depot) = 1/(1+exp(-tf))"
      ),
      collapse = "\n"
    )
    .S <- .ssXS(
      .txt,
      c("etacl", "etav", "tka", "tf"),
      c(tka = 0.3, tcl = 4.1, tv = 3, tf = 0.2, etacl = 0.1, etav = -0.05)
    )
    .S$.pr$par <- 0:1
    .evs <- list(
      bolus = et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.S$.tobs),
      ss2 = et(amt = 320, cmt = "depot", ii = 12, ss = 1) |>
        et(amt = 160, cmt = "depot", ii = 8, ss = 2, time = 6) |>
        et(.S$.tobs)
    )
    .ssPairCheck(.S, .evs)
  })

  # gradient of the base states, eta in f() and in dur() (a modeled bioavailability and a
  # modeled duration at an ss dose): the ss state is the fixed point of the frozen period
  # map, so the seeded gradient equals central differences of an ss solved to round-off
  .ssFD <- function(.m, .ev, .prm, .cs, .cover, .ns) {
    .J <- function(p) {
      .d <- as.data.frame(rxSolve(
        .m,
        p,
        .ev,
        method = "rk4s",
        hmin = 0.05,
        ssAtol = 1e-300,
        ssRtol = 1e-15,
        maxSS = 20000,
        minSS = 10,
        returnType = "data.frame",
        addDosing = FALSE
      ))
      sum(.cover * as.matrix(.d[, rxModelVars(.m)$state[seq_len(.ns)]]))
    }
    .adjCd(.J, .prm, .cs)
  }
  .ssGrad <- function(txt, prm, cs, ev, cores = 1L, cover = NULL) {
    .x <- .rxAdjointExpand(rxModelVars(txt), cs, slots = FALSE)
    .m <- rxode2(.x$text)
    set.seed(11)
    if (is.null(cover)) {
      cover <- matrix(rnorm(5 * .x$ns), 5, .x$ns)
    }
    .g <- .rxAdjointSeeded(.m, prm, ev, cover, .x$np, method = "rk4s", hmin = 0.05, cores = cores)
    list(g = .g, m = .m, x = .x, cover = cover)
  }
  test_that("exact ss: gradient with eta in f() and dur()", {
    skip_if_not_installed("symengine")
    .tobs <- c(0.5, 2, 8, 12, 24)
    .base <- c(
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(center) = exp(tka)*depot - exp(tcl+etacl)*center/(exp(tv+etav)+center)"
    )
    .prm <- c(tka = 0.3, tcl = 4.1, tv = 3, tf = 0.2, tdur = 0.7, etacl = 0.1, etav = -0.05, etaf = 0.15, etad = -0.1)
    .cs <- c("etacl", "etav", "tka", "etaf", "etad", "tf", "tdur")
    .txtF <- paste(
      c("param(tka, tcl, tv, tf, tdur, etacl, etav, etaf, etad)", .base, "f(depot) = 1/(1+exp(-(tf+etaf)))"),
      collapse = "\n"
    )
    .txtD <- paste(
      c("param(tka, tcl, tv, tf, tdur, etacl, etav, etaf, etad)", .base, "dur(center) = exp(tdur+etad)"),
      collapse = "\n"
    )
    .evs <- list(
      bolus = list(.base, et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.tobs)),
      inf = list(.base, et(amt = 320, cmt = "center", ii = 12, ss = 1, rate = 160) |> et(.tobs)),
      f = list(.txtF, et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.tobs)),
      f2 = list(
        .txtF,
        et(amt = 320, cmt = "depot", ii = 12, ss = 1) |>
          et(amt = 160, cmt = "depot", ii = 8, ss = 2, time = 6) |>
          et(.tobs)
      ),
      dur = list(.txtD, et(amt = 320, cmt = "center", ii = 12, ss = 1, rate = -2) |> et(.tobs))
    )
    for (.k in names(.evs)) {
      .txt <- .evs[[.k]][[1]]
      if (length(.txt) > 1L) {
        .txt <- paste(c("param(tka, tcl, tv, tf, tdur, etacl, etav, etaf, etad)", .txt), collapse = "\n")
      }
      .ev <- .evs[[.k]][[2]]
      .cs1 <- if (.k %in% c("bolus", "inf")) c("etacl", "etav", "tka") else .cs
      .a <- .ssGrad(.txt, .prm, .cs1, .ev)
      expect_equal(.a$g$ok, 1L, label = .k)
      .f <- .ssFD(.a$m, .ev, .prm, .a$x$calcSens, .a$cover, .a$x$ns)
      expect_lt(.rel(as.vector(.a$g$grad), .f), 1e-8, label = .k)
      # one and four threads: the same bits
      .e4 <- et(.ev, id = 1:4)
      .c4 <- rep(list(.a$cover), 4)
      .b1 <- .ssGrad(.txt, .prm, .cs1, .e4, cores = 1L, cover = .c4)
      .b4 <- .ssGrad(.txt, .prm, .cs1, .e4, cores = 4L, cover = .c4)
      expect_equal(.b4$g$ok, rep(1L, 4L), label = .k)
      expect_identical(.b4$g$grad, .b1$g$grad, label = .k)
      expect_identical(.b4$g$grad[4, ], .a$g$grad[1, ], label = .k)
    }
  })

  # an event-block direction (eta in f()) at an ss dose: the pair row is refused, never wrong
  test_that("exact ss: pairs through an event-block direction are refused", {
    skip_if_not_installed("symengine")
    list2env(.ssXS(.ssTxt), environment())
    .txt <- paste(c(.ssTxt, "f(depot) = 1/(1+exp(-(0.2+etav)))"), collapse = "\n")
    .xh2 <- .rxAdjointExpand(
      rxModelVars(.txt),
      .cs,
      slots = FALSE,
      vjp = TRUE,
      jac = FALSE,
      hvp = c("etacl", "etav"),
      hess = 2L
    )
    .m2 <- rxode2(.xh2$text)
    .ev <- et(amt = 320, cmt = "depot", ii = 12, ss = 1) |> et(.tobs)
    .r <- suppressWarnings(.rxAdjointSeeded(
      .m2,
      .prm,
      .ev,
      NULL,
      .xh2$np,
      method = "rk4s",
      hmin = 0.05,
      vjp = .rxAdjointVjpModel(.m2, .xh2$vjpText),
      vjpPairX = .rxAdjointVjpModel(.m2, .xh2$pairXText),
      pairs = .pr,
      passes = list(list(.covC, .covA))
    ))
    expect_false(isTRUE(all(is.finite(.r$pair))) && .r$ok == 1L)
  })
})
