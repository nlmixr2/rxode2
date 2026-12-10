rxTest({
  # pair quadratures of the liblsodaadj reversal: sum_o cover_o . d2 x(t_o) / da db over the recorded steps
  .zm <- function(q = character(0), g = NULL) {
    .f <- c(
      depot = "-exp(tka+eka)*depot",
      central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
    )
    .st <- names(.f)
    .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
    .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
    .eta <- c("eka", "ecl")
    .tan <- function(.v, .d) {
      if (.v %in% .st) {
        sprintf("s_%s_%s", .v, .d)
      } else if (.v == .d) {
        "1"
      } else {
        "0"
      }
    }
    .l <- sprintf("param(%s)", paste(c("tka", "tcl", "tv", .eta, q), collapse = ", "))
    .pr <- list()
    for (.a in seq_along(.eta)) {
      for (.b in .a:length(.eta)) {
        .pr[[length(.pr) + 1L]] <- vapply(
          .ex,
          function(.e) {
            .t <- "0"
            for (.u in c(.st, .eta)) {
              for (.r in c(.st, .eta)) {
                .d2 <- D(D(.e, .u), .r)
                .wa <- .tan(.u, .eta[.a])
                .wb <- .tan(.r, .eta[.b])
                if (!identical(.d2, 0) && .wa != "0" && .wb != "0") {
                  .t <- sprintf("%s + (%s)*(%s)*(%s)", .t, .dp(.d2), .wa, .wb)
                }
              }
            }
            .t
          },
          ""
        )
      }
    }
    for (.c in .st) {
      .extra <- if (length(q)) {
        paste0(sprintf(" + %s*(%s)", q, vapply(.pr, function(.p) .p[[.c]], "")), collapse = "")
      } else {
        ""
      }
      .l <- c(.l, sprintf("d/dt(%s) = %s%s", .c, .f[[.c]], .extra))
    }
    for (.e in .eta) {
      for (.c in .st) {
        .t <- .dp(D(.ex[[.c]], .e))
        for (.j in .st) {
          .t <- sprintf("%s + (%s)*s_%s_%s", .t, .dp(D(.ex[[.c]], .j)), .j, .e)
        }
        .l <- c(.l, sprintf("d/dt(s_%s_%s) = %s", .c, .e, .t))
      }
    }
    paste(.l, collapse = "\n")
  }
  .jac <- function(m, x) c(list(model = .rxAdjointVjpModel(m, x$jacComp$text)), x$jacComp[c("row", "col", "val", "h2")])

  test_that("liblsodaadj pair rows equal the quadrature of parameters with the same integrand", {
    .eta <- c("eka", "ecl")
    .out <- c(o1 = "log(1 + central^2)*exp(ecl)")
    .x <- .rxAdjointExpand(.zm(), c(.eta, "tka"), slots = FALSE, jac = FALSE, hvp = .eta, hess = 2L, outputs = .out)
    expect_false(.x$jac)
    expect_false(any(grepl("rx__adjFX_", .x$text, fixed = TRUE)))
    expect_true(length(.x$jacComp$h2$row) > 0L)
    # the state Jacobian inside both tangent blocks is emitted once
    expect_lt(max(.x$jacComp$val) + 1L, length(.x$jacComp$row))
    .m <- rxode2(.x$text)
    .q <- sprintf("qq%d", 1:3)
    .xq <- .rxAdjointExpand(.zm(.q), .q, slots = FALSE, jac = FALSE)
    .mq <- rxode2(.xq$text)
    .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24))
    .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
    set.seed(4)
    .cv <- lapply(1:2, function(k) cbind(matrix(rnorm(16), 8, 2), matrix(0, 8, 4)))
    .tan <- rbind(match(c("s_depot_eka", "s_central_eka"), .x$st), match(c("s_depot_ecl", "s_central_ecl"), .x$st)) - 1L
    .tan <- cbind(.tan, matrix(-1L, 2, 4))
    .sd0 <- list(matrix(0, 8, 1), matrix(0, 8, 1))
    .run <- function(tol, sd) {
      .rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "liblsodaadj",
        atol = tol,
        rtol = tol,
        passes = list(.cv),
        jac = .jac(.m, .x),
        pairs = list(tan = .tan, par = 0:1, all = TRUE, outSeed = list(sd))
      )
    }
    .r <- .run(1e-8, .sd0)
    .rq <- .rxAdjointSeeded(
      .mq,
      c(.p, qq1 = 0, qq2 = 0, qq3 = 0),
      .ev,
      NULL,
      .xq$np,
      method = "liblsodaadj",
      atol = 1e-8,
      rtol = 1e-8,
      passes = list(.cv),
      jac = .jac(.mq, .xq)
    )
    .pk <- do.call(rbind, .r$pairK[[1]])
    .gq <- do.call(rbind, .rq$grad[[1]])
    expect_equal(dim(.pk), c(2L, 3L))
    expect_equal(.pk, .gq, tolerance = 1e-10)
    # forward second-order sensitivities (first-order of the z model), tight
    .fw <- rxode2(.zm(), calcSens = .eta)
    .s <- as.data.frame(rxSolve(
      .fw,
      .p,
      .ev,
      method = "liblsoda",
      atol = 1e-12,
      rtol = 1e-12,
      atolSens = 1e-12,
      rtolSens = 1e-12
    ))
    .s <- .s[match(c(0.5, 1, 2, 4, 8, 12.5, 16, 24), .s$time), ]
    .ref <- function(k, a, b) {
      sum(.cv[[k]][, 1] * .s[[sprintf("rx__sens_s_depot_%s_BY_%s__", a, b)]]) +
        sum(.cv[[k]][, 2] * .s[[sprintf("rx__sens_s_central_%s_BY_%s__", a, b)]])
    }
    .rt <- do.call(rbind, .run(1e-11, .sd0)$pairK[[1]])
    for (k in 1:2) {
      expect_equal(.rt[k, ], c(.ref(k, "eka", "eka"), .ref(k, "eka", "ecl"), .ref(k, "ecl", "ecl")), tolerance = 1e-7)
    }
    # output seeds add sum_o seed_o D2 G[W_a, W_b]
    .sd <- list(matrix(rnorm(8), 8, 1), matrix(rnorm(8), 8, 1))
    .ro <- do.call(rbind, .run(1e-8, .sd)$pairK[[1]]) - .pk
    .z <- as.data.frame(rxSolve(.m, .p, .ev, method = "liblsoda", atol = 1e-8, rtol = 1e-8))
    .z <- .z[match(c(0.5, 1, 2, 4, 8, 12.5, 16, 24), .z$time), ]
    .g <- quote(log(1 + central^2) * exp(ecl))
    .e <- c(as.list(.p), as.list(.z))
    .gc <- eval(D(.g, "central"), .e)
    .gcc <- eval(D(D(.g, "central"), "central"), .e)
    .gce <- eval(D(D(.g, "central"), "ecl"), .e)
    .gee <- eval(D(D(.g, "ecl"), "ecl"), .e)
    .want <- function(sd) {
      c(
        sum(sd * .gcc * .z$s_central_eka^2),
        sum(sd * (.gcc * .z$s_central_eka * .z$s_central_ecl + .gce * .z$s_central_eka)),
        sum(sd * (.gcc * .z$s_central_ecl^2 + 2 * .gce * .z$s_central_ecl + .gee))
      )
    }
    expect_equal(.ro[1, ], .want(.sd[[1]][, 1]), tolerance = 1e-9)
    expect_equal(.ro[2, ], .want(.sd[[2]][, 1]), tolerance = 1e-9)
    expect_true(is.finite(.gc[1]))
  })

  test_that("a parameter only an output reads is carried: first- and second-order rows against finite differences", {
    .eta <- c("eka", "ecl")
    .cs <- c(.eta, "base")
    .out <- c(o1 = "exp(base + ecl)*central/(1 + central)")
    .x <- .rxAdjointExpand(.zm(), .cs, slots = FALSE, jac = FALSE, hvp = .cs, hess = 2L, outputs = .out)
    expect_true(any(grepl("param(base)", strsplit(.x$text, "\n", fixed = TRUE)[[1]], fixed = TRUE)))
    .m <- rxode2(.x$text)
    expect_true("base" %in% rxModelVars(.m)$params)
    .tm <- c(0.5, 1, 2, 4, 8, 12.5, 16, 24)
    .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(.tm)
    .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05, base = 1.5)
    set.seed(9)
    .sd <- matrix(rnorm(8), 8, 1)
    .tan <- rbind(
      match(c("s_depot_eka", "s_central_eka"), .x$st),
      match(c("s_depot_ecl", "s_central_ecl"), .x$st),
      c(0L, 0L)
    ) -
      1L
    .tan <- cbind(.tan, matrix(-1L, 3, 4))
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = 1e-11,
      rtol = 1e-11,
      jac = .jac(.m, .x),
      passes = list(list(matrix(0, 8, 6))),
      pairs = list(tan = .tan, par = 0:2, all = TRUE, outSeed = list(list(.sd)), seedCover = TRUE)
    )
    # Phi(p) = sum_o seed_o G_o(y(t_o; p), p) by tight forward solves
    .base <- rxode2(paste(strsplit(.zm(), "\n", fixed = TRUE)[[1]][1:3], collapse = "\n"))
    .phi <- function(d) {
      .q <- .p
      .q[.cs] <- .q[.cs] + d
      .s <- as.data.frame(rxSolve(.base, .q[names(.q) != "base"], .ev, method = "liblsoda", atol = 1e-13, rtol = 1e-13))
      .c <- .s$central[match(.tm, .s$time)]
      sum(.sd[, 1] * exp(.q[["base"]] + .q[["ecl"]]) * .c / (1 + .c))
    }
    .h <- 1e-3
    .e <- function(i) {
      .v <- numeric(3)
      .v[i] <- .h
      .v
    }
    .g <- vapply(1:3, function(i) (.phi(.e(i)) - .phi(-.e(i))) / (2 * .h), 0)
    .H <- matrix(0, 3, 3)
    for (i in 1:3) {
      for (j in i:3) {
        .H[i, j] <- (.phi(.e(i) + .e(j)) - .phi(.e(i) - .e(j)) - .phi(.e(j) - .e(i)) + .phi(-.e(i) - .e(j))) /
          (4 * .h^2)
      }
    }
    expect_equal(as.vector(.r$grad[[1]][[1]]), .g, tolerance = 1e-6)
    expect_equal(as.vector(.r$pairK[[1]][[1]]), .H[upper.tri(.H, diag = TRUE)][c(1, 2, 4, 3, 5, 6)], tolerance = 1e-5)
    # an undeclared parameter in a companion stops
    expect_error(.rxAdjointVjpModel(.m, c(.x$jacComp$text, "d/dt(rx__zz__)=notAParameter")), "does not declare")
  })

  test_that("the companion's output rows read the observation's record", {
    # an output that reads covariates of the record (a weight, and the endpoint's CMT): they change between the
    # records, so the value read at an observation is that record's
    .eta <- c("eka", "ecl")
    .tm <- c(0.5, 1, 2, 4, 8, 12.5, 16, 24)
    .out <- c(o1 = "wt*(CMT==2)*central^2")
    .x <- .rxAdjointExpand(.zm(), .eta, slots = FALSE, jac = FALSE, hvp = .eta, hess = 2L, outputs = .out)
    .m <- rxode2(.x$text)
    .ev <- as.data.frame(et(amt = 100, cmt = "depot", ii = 12, addl = 1) |> et(.tm))
    .ev$wt <- ifelse(.ev$evid == 0, 1 + seq_len(nrow(.ev)) / 5, 7)
    .ev$cmt <- as.character(.ev$cmt)
    .ev$cmt[.ev$evid == 0] <- rep(c("central", "depot"), 4)
    .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
    set.seed(11)
    .sd <- matrix(rnorm(8), 8, 1)
    .tan <- rbind(match(c("s_depot_eka", "s_central_eka"), .x$st), match(c("s_depot_ecl", "s_central_ecl"), .x$st)) - 1L
    .tan <- cbind(.tan, matrix(-1L, 2, 4))
    .r <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      jac = .jac(.m, .x),
      passes = list(list(matrix(0, 8, 6))),
      pairs = list(tan = .tan, par = 0:1, all = TRUE, outSeed = list(list(.sd)))
    )
    .z <- as.data.frame(rxSolve(.m, .p, .ev, method = "liblsoda", atol = 1e-10, rtol = 1e-10))
    .z <- .z[match(.tm, .z$time), ]
    .w <- .ev$wt[.ev$evid == 0] * (.ev$cmt[.ev$evid == 0] == "central")
    # d2 (w (CMT == 2) c^2) [W_a, W_b] = 2 w (CMT == 2) s_a s_b
    expect_equal(
      as.vector(.r$pairK[[1]][[1]]),
      c(
        sum(.sd[, 1] * 2 * .w * .z$s_central_eka^2),
        sum(.sd[, 1] * 2 * .w * .z$s_central_eka * .z$s_central_ecl),
        sum(.sd[, 1] * 2 * .w * .z$s_central_ecl^2)
      ),
      tolerance = 1e-7
    )
  })

  test_that("a companion-only expansion without the dF block keeps the later blocks' offsets", {
    .x <- .rxAdjointExpand("d/dt(x) = -k*x\nx(0) = exp(k)", "k", slots = FALSE, jac = FALSE)
    expect_equal(.x$dfOff, -1L)
    .lhs <- rxModelVars(rxode2(.x$text))$lhs
    # (the sparse companion carries no dx0 block: its offset is -1 then, as for dfOff)
    .i <- match("rx__adjDx0_0_0__", .lhs)
    expect_equal(.x$dx0Off, if (is.na(.i)) -1L else .i - 1L)
  })

  test_that("pairs$all with several sets and output seeds when a dose modifier reads a direction", {
    # f(depot) reads eka: the pair rows carry the dose's terms, if the caller doses the tangent state too (its amount is
    # d f / d eka times the dose's); two sets fill the driver's buffers without overrunning
    .eta <- c("eka", "ecl")
    .out <- c(o1 = "log(1 + central^2)*exp(ecl)")
    .zf <- paste0(.zm(), "\nf(depot) = exp(eka)")
    .x <- .rxAdjointExpand(.zf, .eta, slots = FALSE, jac = FALSE, hvp = .eta, hess = 2L, outputs = .out)
    expect_true(any(.x$jacComp$h2$dep))
    .m <- rxode2(sub("f\\(depot\\)\\s*=\\s*exp\\(eka\\);?", "f(depot)=exp(eka);\nf(s_depot_eka)=exp(eka);", .x$text))
    .ev <- et(amt = 100, cmt = "depot", ii = 12, addl = 1) |>
      et(amt = 100, cmt = "s_depot_eka", ii = 12, addl = 1) |>
      et(c(0.5, 1, 2, 4, 8, 12.5, 16, 24))
    .p <- c(tka = 0.3, tcl = 1, tv = 3, eka = 0.1, ecl = -0.05)
    .cv <- withr::with_seed(5, lapply(1:2, function(k) cbind(matrix(rnorm(16), 8, 2), matrix(0, 8, 4))))
    .sd <- withr::with_seed(6, lapply(1:2, function(k) matrix(rnorm(8), 8, 1)))
    .tan <- rbind(match(c("s_depot_eka", "s_central_eka"), .x$st), match(c("s_depot_ecl", "s_central_ecl"), .x$st)) - 1L
    .tan <- cbind(.tan, matrix(-1L, 2, 4))
    .run <- function(seedCover) {
      .rxAdjointSeeded(
        .m,
        .p,
        .ev,
        NULL,
        .x$np,
        method = "liblsodaadj",
        atol = 1e-8,
        rtol = 1e-8,
        passes = list(.cv),
        jac = .jac(.m, .x),
        pairs = list(tan = .tan, par = 0:1, all = TRUE, outSeed = list(.sd), seedCover = seedCover)
      )
    }
    .r0 <- .rxAdjointSeeded(
      .m,
      .p,
      .ev,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = 1e-8,
      rtol = 1e-8,
      passes = list(.cv),
      jac = .jac(.m, .x)
    )
    .r <- .run(FALSE)
    expect_equal(.r$grad, .r0$grad)
    expect_true(all(is.finite(unlist(.r$pairK))))
    # the seeds join the sets' covers: gradient and Hessian of sum(cover * state) + sum(seed * o1), against differences
    .rc <- .run(TRUE)
    expect_equal(.rc$ok, 1L)
    .obj <- function(e, k) {
      .q <- .p
      .q[.eta] <- e
      .z <- as.data.frame(rxSolve(.m, .q, .ev, method = "liblsoda", atol = 1e-12, rtol = 1e-12))
      sum(.sd[[k]][, 1] * log(1 + .z$central^2) * exp(.q[["ecl"]])) +
        sum(.cv[[k]][, 1] * .z$depot + .cv[[k]][, 2] * .z$central)
    }
    .d <- function(g, h = 0.01) (8 * (g(h) - g(-h)) - g(2 * h) + g(-2 * h)) / (12 * h)
    .u <- diag(2)
    .g1 <- function(e, a, k) .d(function(h) .obj(e + h * .u[a, ], k))
    for (.k in 1:2) {
      .e <- .p[.eta]
      .g <- vapply(1:2, function(a) .g1(.e, a, .k), 0)
      .h <- mapply(function(a, b) .d(function(h) .g1(.e + h * .u[b, ], a, .k)), c(1, 1, 2), c(1, 2, 2))
      expect_equal(.rc$grad[[1]][[.k]][1:2], .g, tolerance = 1e-6)
      expect_equal(as.vector(.rc$pairK[[1]][[.k]]), .h, tolerance = 1e-5)
    }
    # a `val` shorter than the Jacobian's entries stops before the engine reads past it
    .jb <- .jac(.m, .x)
    .jb$val <- .jb$val[1L]
    expect_error(
      .rxAdjointSeeded(.m, .p, .ev, NULL, .x$np, method = "liblsodaadj", passes = list(.cv), jac = .jb),
      "one entry per Jacobian entry"
    )
  })

  test_that("a companion reads CMT as its solve model does (sensitivity states shift an endpoint's number)", {
    .o <- rxode2("param(k, CMT)\nd/dt(y) = -k*y\nd/dt(rx__sens_y_BY_k__) = -y - k*rx__sens_y_BY_k__\ncmt(ep)")
    .c <- .rxAdjointVjpModel(.o, c("d/dt(y)=0", "d/dt(rx__jac_0__)=-k", "d/dt(rx__h2_0__)=(CMT==2)*y"))
    .n <- gsub("[[:space:]]", "", rxNorm(.c))
    expect_true(grepl("rx__cmt__~CMT-", .n, fixed = TRUE))
    expect_false(grepl("(CMT==2)", .n, fixed = TRUE))
    expect_true(grepl("(rx__cmt__==2)*y", .n, fixed = TRUE))
    # without sensitivity states the number is the data's
    .o0 <- rxode2("param(k, CMT)\nd/dt(y) = -k*y\ncmt(ep)")
    .c0 <- .rxAdjointVjpModel(.o0, c("d/dt(y)=0", "d/dt(rx__jac_0__)=-k", "d/dt(rx__h2_0__)=(CMT==2)*y"))
    expect_false(grepl("rx__cmt__", rxNorm(.c0), fixed = TRUE))
  })
})
