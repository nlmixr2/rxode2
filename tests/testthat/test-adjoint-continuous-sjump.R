rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # An eta in f(), alag(), rate(), dur() or an initial value moves the tangent (S) states at the events.  Model on
  # z = (x, S) with x = (depot, central) and the slice tangents s_<state>_<l> along etae (l = 1, the eta the event
  # reads) and etacl (l = 2).  The continuous seeded adjoint applies the jumps to the plain forward's S states and
  # transposes them: with a cover on (x, S) the gradient is sum_o C_x dx/dp + C_S d2x/d eta_l dp; with a cover on x
  # only, pair (a, b) is sum_o C_x d2x/d eta_a d eta_b.  Reference: nested finite differences of the plain x model.
  .s0 <- c(
    "d/dt(depot) = -exp(tka)*depot",
    "d/dt(central) = exp(tka)*depot - exp(tcl+etacl-tv)*central"
  )
  .sS <- c(
    "d/dt(s_depot_1) = -exp(tka)*s_depot_1",
    "d/dt(s_central_1) = exp(tka)*s_depot_1 - exp(tcl+etacl-tv)*s_central_1",
    "d/dt(s_depot_2) = -exp(tka)*s_depot_2",
    "d/dt(s_central_2) = exp(tka)*s_depot_2 - exp(tcl+etacl-tv)*(s_central_2 + central)"
  )
  .eta <- c("etae", "etacl")
  .x0 <- c("depot", "central")
  .prm0 <- c(
    tka = 0.3,
    tcl = 1,
    tv = 3,
    lF = log(0.8),
    llag = log(0.7),
    lR = log(40),
    lD = log(2.5),
    lc0 = log(4),
    etae = -0.1,
    etacl = -0.05
  )
  .obs <- c(0.5, 1, 2, 3, 4, 6, 8, 12, 16, 24)
  .obs2 <- c(.obs, 24 + c(0.5, 1, 2, 4, 8, 12))
  .e <- function(...) {
    .l <- list(...)
    .r <- .l[[1]]
    for (.i in seq_along(.l)[-1]) {
      .r <- .r |> et(.l[[.i]])
    }
    .r
  }
  .cases <- list(
    etaF = list(
      mod = "f(depot) = exp(lF + etae)",
      th = "lF",
      ev = et(amt = 50, cmt = "central") |> et(amt = 100, cmt = "depot", time = 24) |> et(.obs2)
    ),
    etaFcen = list(
      mod = "f(central) = exp(lF + etae)",
      th = "lF",
      ev = et(amt = 50, cmt = "central") |>
        et(amt = 100, cmt = "depot", time = 24) |>
        et(amt = 60, cmt = "central", time = 30) |>
        et(.obs2)
    ),
    etaLag = list(
      mod = "alag(depot) = exp(llag + etae)",
      th = "llag",
      ev = et(amt = 100, cmt = "depot") |> et(amt = 50, cmt = "depot", time = 12) |> et(.obs)
    ),
    etaFLag = list(
      mod = c("f(depot) = exp(lF + etae)", "alag(depot) = exp(llag + etae)"),
      th = c("lF", "llag"),
      ev = et(amt = 100, cmt = "depot", addl = 2, ii = 8) |> et(.obs2)
    ),
    etaRate = list(
      mod = "rate(central) = exp(lR + etae)",
      th = "lR",
      ev = et(amt = 100, cmt = "central", rate = -1) |>
        et(amt = 60, cmt = "central", rate = -1, time = 12) |>
        et(amt = 100, cmt = "depot", time = 24) |>
        et(.obs2)
    ),
    etaDur = list(
      mod = c("f(central) = exp(lF)", "dur(central) = exp(lD + etae)"),
      th = c("lF", "lD"),
      ev = et(amt = 100, cmt = "central", rate = -2) |>
        et(amt = 60, cmt = "central", rate = -2, time = 12) |>
        et(amt = 100, cmt = "depot", time = 24) |>
        et(.obs2)
    ),
    etaDataRate = list(
      mod = "f(central) = exp(lF + etae)",
      th = "lF",
      ev = et(amt = 100, cmt = "central", rate = 50) |>
        et(amt = 60, cmt = "central", rate = 30, time = 12) |>
        et(amt = 100, cmt = "depot", time = 24) |>
        et(.obs2)
    ),
    etaRateLag = list(
      mod = c("rate(central) = exp(lR + etae)", "alag(central) = exp(llag + etae)"),
      th = c("lR", "llag"),
      ev = et(amt = 100, cmt = "central", rate = -1) |> et(amt = 60, cmt = "central", rate = -1, time = 12) |> et(.obs2)
    ),
    replaceEtaF = list(
      mod = "f(central) = exp(lF + etae)",
      th = "lF",
      ev = et(amt = 100, cmt = "depot") |> et(amt = 30, cmt = "central", evid = 5, time = 6) |> et(.obs)
    ),
    multiplyEtaF = list(
      mod = "f(central) = exp(lF + etae)",
      th = "lF",
      ev = et(amt = 100, cmt = "depot") |> et(amt = 0.5, cmt = "central", evid = 6, time = 6) |> et(.obs)
    ),
    replaceBoth = list(
      mod = "f(depot) = exp(lF + etae)",
      th = "lF",
      ev = et(amt = 100, cmt = "depot") |>
        et(amt = 30, cmt = "central", evid = 5, time = 6) |>
        et(amt = 0.6, cmt = "depot", evid = 6, time = 9) |>
        et(.obs)
    ),
    # the initial value reads the eta; a reset restores it
    resetIC = list(
      mod = "central(0) = exp(lc0 + etae)",
      th = "lc0",
      ic = "s_central_1(0) = exp(lc0 + etae)",
      ev = et(amt = 100, cmt = "depot") |>
        et(time = 8, evid = 3) |>
        et(amt = 100, cmt = "depot", time = 8) |>
        et(c(0, 0.5, 2, 4, 8, 8, 11, 14))
    )
  )
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  .nOf <- function(k) sum(as.data.frame(k$ev)$evid == 0)
  # k$tdep: the absorption rate grows with t (the lag's second-order terms then need df/dt)
  .rhs <- function(x, k) if (isTRUE(k$tdep)) sub("exp(tka)*", "exp(tka)*(1+0.2*t)*", x, fixed = TRUE) else x
  .mkTxt <- function(k, tangents) {
    paste(
      c(
        sprintf("param(tka, tcl, tv, %s, etae, etacl)", paste(k$th, collapse = ", ")),
        .rhs(.s0, k),
        if (tangents) c(.rhs(.sS, k), k$ic),
        k$mod
      ),
      collapse = "\n"
    )
  }
  .build <- function(k, hess = TRUE) {
    .cs <- c(.eta, "tka", k$th)
    .x <- .rxAdjointExpand(.mkTxt(k, TRUE), .cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = .eta, hess = hess)
    .m <- rxode2(.x$text)
    .tan <- matrix(-1L, 2L, .x$ns)
    for (l in 1:2) {
      for (c in 1:2) {
        .tan[l, c] <- match(sprintf("s_%s_%d", .x0[c], l), .x$st) - 1L
      }
    }
    list(
      x = .x,
      m = .m,
      v = .rxAdjointVjpModel(.m, .x$vjpText),
      tan = .tan,
      cs = .cs,
      k = k,
      px = if (!is.null(.x$pairXText)) .rxAdjointVjpModel(.m, .x$pairXText)
    )
  }
  .pairs <- function(B, hess = TRUE) list(tan = B$tan, par = 0:1, hess = hess)
  .seeded <- function(B, cover, method = "dop853", tol = 1e-11, ...) {
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    suppressWarnings(.rxAdjointSeeded(
      B$m,
      .prm0[names(.prm0) %in% B$m$params],
      B$k$ev,
      cover,
      B$x$np,
      vjp = B$v,
      method = method,
      atol = tol,
      rtol = tol,
      ...
    ))
  }
  # x at the observations of the plain model: nObs x 2
  .xm <- function(k) rxode2(.mkTxt(k, FALSE))
  .xAt <- function(m, k, p) {
    .s <- as.data.frame(suppressWarnings(rxSolve(
      m,
      p,
      k$ev,
      method = "dop853",
      atol = 1e-13,
      rtol = 1e-13,
      addDosing = FALSE
    )))
    as.matrix(.s[, .x0])
  }
  # derivative(s) of the observed x along the named parameters: Richardson of the central differences (h, h / 2)
  .d <- function(f, p, nm, h) {
    .one <- function(h) {
      .pu <- p
      .pd <- p
      .pu[nm[1]] <- .pu[nm[1]] + h
      .pd[nm[1]] <- .pd[nm[1]] - h
      if (length(nm) == 1L) {
        return((f(.pu) - f(.pd)) / (2 * h))
      }
      .r <- function(q, s) {
        q[nm[2]] <- q[nm[2]] + s * h
        f(q)
      }
      if (nm[1] == nm[2]) {
        return((f(.pu) - 2 * f(p) + f(.pd)) / h^2)
      }
      (.r(.pu, 1) - .r(.pu, -1) - .r(.pd, 1) + .r(.pd, -1)) / (4 * h^2)
    }
    (4 * .one(h / 2) - .one(h)) / 3
  }
  .gradWant <- function(B, cover) {
    .k <- B$k
    .m <- .xm(.k)
    .p <- .prm0[names(.prm0) %in% .m$params]
    .f <- function(q) .xAt(.m, .k, q)
    vapply(
      B$cs,
      function(.nm) {
        .v <- sum(cover[, 1:2] * .d(.f, .p, .nm, 2e-2))
        for (.l in 1:2) {
          .v <- .v + sum(cover[, 2 + .l * 2 - 1 + 0:1][, 1:2] * .d(.f, .p, c(.eta[.l], .nm), 2e-2))
        }
        .v
      },
      0
    )
  }
  .pairWant <- function(B, cover) {
    .k <- B$k
    .m <- .xm(.k)
    .p <- .prm0[names(.prm0) %in% .m$params]
    .f <- function(q) .xAt(.m, .k, q)
    vapply(list(c(1, 1), c(1, 2), c(2, 2)), function(ab) sum(cover[, 1:2] * .d(.f, .p, .eta[ab], 2e-2)), 0)
  }
  set.seed(5)
  .cov <- function(k, n) matrix(rnorm(.nOf(k) * n), .nOf(k))
  # tangent state columns of z: x = 1:2, then s_depot_1, s_central_1, s_depot_2, s_central_2

  # a moving lag with a time-dependent right-hand side: its second-order terms carry f_t
  .cases$etaLagTdep <- c(.cases$etaLag, list(tdep = TRUE))
  for (.nm in names(.cases)) {
    test_that(paste0("continuous adjoint S-jump ", .nm, ": gradient and pair rows match finite differences"), {
      skip_if_not_installed("symengine")
      .k <- .cases[[.nm]]
      B <- .build(.k)
      # cover on x and the tangents: the gradient includes the second derivatives dS/dp
      .cA <- .cov(.k, 6L)
      .r <- .seeded(B, .cA, pairs = .pairs(B))
      expect_equal(.r$ok, 1L)
      expect_lt(.rel(as.vector(.r$grad), .gradWant(B, .cA)), 1e-6, label = paste(.nm, "gradient"))
      # cover on x only: the pair rows
      .cC <- cbind(.cov(.k, 2L), matrix(0, .nOf(.k), 4))
      .rp <- .seeded(B, .cC, pairs = .pairs(B))
      expect_equal(.rp$ok, 1L)
      expect_equal(dim(.rp$pair), c(1L, 3L))
      expect_false(anyNA(.rp$pair), label = paste(.nm, "pair rows"))
      expect_lt(.rel(as.vector(.rp$pair), .pairWant(B, .cC)), 1e-6, label = paste(.nm, "pair rows"))
    })
  }

  test_that("continuous adjoint S-jump: the x-only pair route and liblsoda agree", {
    skip_if_not_installed("symengine")
    for (.nm in c("etaF", "etaLag", "etaRate", "multiplyEtaF")) {
      .k <- .cases[[.nm]]
      B <- .build(.k, hess = 2L)
      .cC <- cbind(.cov(.k, 2L), matrix(0, .nOf(.k), 4))
      .ref <- .seeded(B, .cC, pairs = .pairs(B))
      .rx <- .seeded(B, .cC, pairs = .pairs(B), vjpPairX = B$px)
      expect_equal(.rx$ok, 1L)
      expect_lt(.rel(as.vector(.rx$pair), as.vector(.ref$pair)), 1e-6, label = paste(.nm, "x-only route"))
      expect_lt(.rel(as.vector(.rx$grad), as.vector(.ref$grad)), 1e-6)
      .rl <- .seeded(B, .cC, "liblsoda", 1e-10, pairs = .pairs(B))
      expect_equal(.rl$ok, 1L)
      expect_lt(.rel(as.vector(.rl$pair), as.vector(.ref$pair)), 1e-5, label = paste(.nm, "liblsoda"))
      expect_lt(.rel(as.vector(.rl$grad), as.vector(.ref$grad)), 1e-5)
    }
  })

  test_that("continuous adjoint S-jump: multiply jumps the tangent of a direction without an hvp parameter", {
    skip_if_not_installed("symengine")
    .k <- .cases$multiplyEtaF
    B <- .build(.k)
    .cA <- .cov(.k, 6L)
    .r <- .seeded(B, .cA, pairs = list(tan = B$tan, par = c(0L, -1L), hess = TRUE))
    expect_equal(.r$ok, 1L)
    expect_lt(.rel(as.vector(.r$grad), .gradWant(B, .cA)), 1e-6)
  })

  test_that("continuous adjoint S-jump: a modeled dur() window of a state that also has rate() declines", {
    skip_if_not_installed("symengine")
    .k <- list(
      mod = c("rate(central) = exp(lR + etae)", "dur(central) = exp(lD + etae)"),
      th = c("lR", "lD"),
      ev = et(amt = 100, cmt = "central", rate = -2) |> et(amt = 100, cmt = "depot", time = 24) |> et(.obs2)
    )
    B <- .build(.k)
    .r <- .seeded(B, .cov(.k, 6L), pairs = .pairs(B))
    expect_equal(.r$ok, 0L)
  })

  test_that("continuous adjoint S-jump: 1 and 4 threads give identical rows", {
    skip_if_not_installed("symengine")
    .k <- .cases$etaFLag
    B <- .build(.k, hess = 2L)
    .ev8 <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .d <- as.data.frame(et(amt = 100 * (1 + 0.1 * i), cmt = "depot", addl = 2, ii = 8) |> et(.obs2))
        .d$id <- i
        .d
      })
    )
    .cv <- lapply(1:8, function(i) {
      set.seed(i)
      cbind(matrix(rnorm(2 * length(.obs2)), length(.obs2), 2), matrix(0, length(.obs2), 4))
    })
    .run <- function(cores, method) {
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      .rxAdjointSeeded(
        B$m,
        .prm0[names(.prm0) %in% B$m$params],
        .ev8,
        .cv,
        B$x$np,
        vjp = B$v,
        method = method,
        atol = 1e-10,
        rtol = 1e-10,
        pairs = .pairs(B),
        vjpPairX = B$px,
        cores = cores
      )
    }
    for (.meth in c("dop853", "liblsoda", "sdirk43")) {
      .r1 <- .run(1L, .meth)
      .r4 <- .run(4L, .meth)
      expect_equal(.r1$ok, rep(1L, 8L))
      expect_true(all(is.finite(.r1$pair)))
      expect_identical(.r1$pair, .r4$pair)
      expect_identical(.r1$grad, .r4$grad)
    }
  })
})
