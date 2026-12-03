rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The companion text of .rxAdjointExpand(vjp = TRUE, hvp = , outputs = ) is a
  # list of `d/dt(X)=expr` lines in which the states are inputs.  Each line is
  # evaluated here as a plain lhs of a model without states, at given inputs
  # and time, and checked against central finite differences of the model's own
  # right-hand side (itself evaluated the same way).
  .lhsModel <- function(lines) {
    .l <- sub("^d/dt\\(([^)]*)\\)\\s*(=|<-)", "o_\\1=", trimws(lines))
    .l <- sub("^o_([^=]*)=", "o_\\1 = ", .l)
    rxode2(paste(.l, collapse = "\n"))
  }
  .evalAt <- function(m, x, t = 1) {
    # x: data.frame, one row per evaluation point
    .p <- rxModelVars(m)$params
    .d <- x[, intersect(.p, names(x)), drop = FALSE]
    .d$id <- seq_len(nrow(x))
    .s <- as.data.frame(rxSolve(m, .d, et(t), returnType = "data.frame"))
    .o <- .s[, grepl("^o_", names(.s)), drop = FALSE]
    rownames(.o) <- NULL
    .o
  }
  .relErr <- function(a, b) max(abs(a - b)) / max(1, max(abs(b)))

  # the companion's value for each requested name at one input point
  .check <- function(txt, calcSens, outputs, point, t, hvpDir) {
    .m <- rxode2(txt)
    .ex <- .rxAdjointExpand(.m, calcSens, vjp = TRUE, hvp = calcSens, outputs = outputs)
    .st <- .ex$st
    .ns <- length(.st)
    .np <- length(calcSens)
    .nO <- length(outputs)
    .comp <- .lhsModel(.ex$vjpText)
    # right-hand side of the original model only
    .rhs <- .lhsModel(c(
      grep("^d/dt\\(", strsplit(rxNorm(.m), "\n")[[1]], value = TRUE, invert = TRUE),
      grep("^d/dt\\(", strsplit(rxNorm(.m), "\n")[[1]], value = TRUE)
    ))
    .fOf <- function(x) as.matrix(.evalAt(.rhs, x, t)[, paste0("o_", .st), drop = FALSE])
    .gOf <- function(x) {
      # outputs as lhs
      .mo <- .lhsModel(c(
        grep("^d/dt\\(", strsplit(rxNorm(.m), "\n")[[1]], value = TRUE, invert = TRUE),
        sprintf("d/dt(%s)=%s", names(outputs), outputs)
      ))
      as.matrix(.evalAt(.mo, x, t)[, paste0("o_", names(outputs)), drop = FALSE])
    }
    .L <- hvpDir$L
    .Wy <- hvpDir$Wy
    .Wp <- hvpDir$Wp
    .x0 <- as.data.frame(as.list(point))
    .in <- c(
      setNames(.L, sprintf("rx__vjpL_%d__", seq_len(.ns) - 1L)),
      setNames(.Wy, sprintf("rx__hvpWy_%d__", seq_len(.ns) - 1L)),
      setNames(.Wp, sprintf("rx__hvpWp_%d__", seq_len(.np) - 1L))
    )
    .full <- cbind(.x0, as.data.frame(as.list(.in)))
    .got <- .evalAt(.comp, .full, t)
    # constant-zero lines are not returned by the solve
    .gv <- function(nm) {
      .c <- paste0("o_", nm)
      vapply(.c, function(.k) if (.k %in% names(.got)) .got[[.k]][1] else 0, numeric(1))
    }
    .e <- numeric(0)
    # point as a vector over states then calcSens
    .vars <- c(.st, calcSens)
    .shift <- function(d, h) {
      .p <- .x0
      .p[, .vars] <- unlist(.x0[, .vars]) + h * d
      .p
    }
    # JVP: F_y Wy + F_p Wp
    .d <- c(.Wy, .Wp)
    .hh <- 1e-5
    .jv <- (.fOf(.shift(.d, .hh)) - .fOf(.shift(.d, -.hh))) / (2 * .hh)
    .e["jvp"] <- .relErr(.gv(sprintf("rx__jvpO_%d__", seq_len(.ns) - 1L)), as.vector(.jv))
    # VJP: gradient of L.F over (y, p)
    .grad <- function(x0) {
      vapply(
        seq_along(.vars),
        function(k) {
          .dk <- numeric(length(.vars))
          .dk[k] <- 1
          .p <- x0
          .p[, .vars] <- unlist(x0[, .vars]) + .hh * .dk
          .q <- x0
          .q[, .vars] <- unlist(x0[, .vars]) - .hh * .dk
          sum(.L * (.fOf(.p) - .fOf(.q))) / (2 * .hh)
        },
        numeric(1)
      )
    }
    .gr <- .grad(.x0)
    .e["vjpY"] <- .relErr(.gv(sprintf("rx__vjpL_%d__", seq_len(.ns) - 1L)), .gr[seq_len(.ns)])
    .e["vjpP"] <- .relErr(.gv(sprintf("rx__vjpQ_%d__", seq_len(.np) - 1L)), .gr[.ns + seq_len(.np)])
    # HVP: directional derivative of the (finite-difference-checked) VJP, which
    # is the companion's own vjpL / vjpQ evaluated at the shifted point
    .vjpAt <- function(x) {
      .g <- .evalAt(.comp, cbind(x, as.data.frame(as.list(.in))), t)
      unlist(.g[
        1,
        c(paste0("o_rx__vjpL_", seq_len(.ns) - 1L, "__"), paste0("o_rx__vjpQ_", seq_len(.np) - 1L, "__")),
        drop = FALSE
      ])
    }
    .hv <- (.vjpAt(.shift(.d, .hh * 10)) - .vjpAt(.shift(.d, -.hh * 10))) / (2e-4)
    .hv2 <- (.vjpAt(.shift(.d, .hh * 5)) - .vjpAt(.shift(.d, -.hh * 5))) / (1e-4)
    .hvR <- (4 * .hv2 - .hv) / 3 # Richardson
    .e["hvpY"] <- .relErr(.gv(sprintf("rx__hvpOy_%d__", seq_len(.ns) - 1L)), .hvR[seq_len(.ns)])
    .e["hvpP"] <- .relErr(.gv(sprintf("rx__hvpOp_%d__", seq_len(.np) - 1L)), .hvR[.ns + seq_len(.np)])
    # outputs: first derivative along W, Hessian-vector products (Richardson on
    # the outer difference of an inner central-difference gradient)
    .gradG <- function(x0, k) {
      vapply(
        seq_along(.vars),
        function(j) {
          .dk <- numeric(length(.vars))
          .dk[j] <- 1
          .p <- x0
          .p[, .vars] <- unlist(x0[, .vars]) + .hh * .dk
          .q <- x0
          .q[, .vars] <- unlist(x0[, .vars]) - .hh * .dk
          (.gOf(.p)[1, k] - .gOf(.q)[1, k]) / (2 * .hh)
        },
        numeric(1)
      )
    }
    for (k in seq_len(.nO)) {
      .g0 <- .gradG(.x0, k)
      .e[paste0("ojv", k)] <- .relErr(.gv(sprintf("rx__ojvO_%d__", k - 1L)), sum(.g0 * .d))
      .hg <- function(s) (.gradG(.shift(.d, s), k) - .gradG(.shift(.d, -s), k)) / (2 * s)
      .hgR <- (4 * .hg(5e-4) - .hg(1e-3)) / 3
      .e[paste0("ohvY", k)] <- .relErr(.gv(sprintf("rx__ohvO_%d_%d__", k - 1L, seq_len(.ns) - 1L)), .hgR[seq_len(.ns)])
      .e[paste0("ohvP", k)] <- .relErr(
        .gv(sprintf("rx__ohvP_%d_%d__", k - 1L, seq_len(.np) - 1L)),
        .hgR[.ns + seq_len(.np)]
      )
    }
    .e
  }

  .models <- list(
    oral = list(
      txt = paste(
        "ka <- exp(tka + eka)",
        "cl <- exp(tcl + ecl)",
        "v <- exp(tv + ev)",
        "d/dt(depot) = -ka*depot",
        "d/dt(center) = ka*depot - cl/v*center",
        sep = "\n"
      ),
      sens = c("eka", "ecl", "ev"),
      out = c(cp = "center/exp(tv + ev)"),
      pt = c(depot = 80, center = 15, tka = 0.2, tcl = 0.1, tv = 3, eka = 0.1, ecl = -0.1, ev = 0.05),
      dir = list(L = c(0.7, -1.3), Wy = c(0.4, 0.9), Wp = c(1.1, -0.6, 0.3)),
      t = 1
    ),
    mm = list(
      txt = paste(
        "d/dt(a) = -vmax*a/(km + a) - k12*a + k21*b",
        "d/dt(b) = k12*a - k21*b",
        sep = "\n"
      ),
      sens = c("vmax", "km", "k12"),
      out = c(g = "a*b/(km + a)", h = "vmax*b"),
      pt = c(a = 5, b = 2, vmax = 3, km = 4, k12 = 0.3, k21 = 0.2),
      dir = list(L = c(1.2, 0.5), Wy = c(-0.5, 0.8), Wp = c(0.3, 0.7, -0.4)),
      t = 1
    ),
    branch = list(
      txt = paste(
        "if (t > 2) {",
        "  kk <- k*2",
        "} else {",
        "  kk <- k",
        "}",
        "d/dt(y) = -kk*y*z/(1 + z)",
        "d/dt(z) = kk*y - k2*z",
        sep = "\n"
      ),
      sens = c("k", "k2"),
      out = c(g = "y*z*k"),
      pt = c(y = 3, z = 1.5, k = 0.4, k2 = 0.25),
      dir = list(L = c(0.9, -0.4), Wy = c(0.6, -0.2), Wp = c(0.5, 1.0)),
      t = c(1, 3)
    )
  )

  for (.n in names(.models)) {
    .mm <- .models[[.n]]
    for (.t in .mm$t) {
      test_that(paste0("symbolic JVP / VJP / HVP match finite differences: ", .n, " t=", .t), {
        .e <- .check(.mm$txt, .mm$sens, .mm$out, .mm$pt, .t, .mm$dir)
        expect_true(all(.e < 1e-6), info = paste(names(.e), signif(.e, 3), collapse = "; "))
      })
    }
  }

  test_that("literal-zero shortcut gives the plain path's output", {
    .m <- rxode2("d/dt(depot) = -ka*depot\nd/dt(center) = ka*depot - cl/v*center")
    .ex1 <- .rxAdjointExpand(.m, c("ka", "cl", "v"), vjp = TRUE, hvp = c("ka", "cl"))
    local_mocked_bindings(.rxSEisZero = function(e) FALSE, .package = "rxode2")
    .ex0 <- .rxAdjointExpand(.m, c("ka", "cl", "v"), vjp = TRUE, hvp = c("ka", "cl"))
    expect_identical(.ex1$text, .ex0$text)
    expect_identical(.ex1$vjpText, .ex0$vjpText)

    # rxFromSE() on a name bound to a symengine value (the shortcut returns only for a literal 0)
    .x <- symengine::S("x")
    .zero <- symengine::D(.x, symengine::S("y"))
    .nz <- symengine::D(.x * .x, .x)
    .one <- .x - .x + 1
    expect_identical(rxFromSE(.nz), "2*x")
    expect_identical(rxFromSE(.one), "1")
    expect_identical(rxFromSE(.zero), "0")
  })

  test_that(".rxAdjointVjpModel() compiles the companion with the model's parameters", {
    .m <- rxode2("d/dt(depot) = -ka*depot\nd/dt(center) = ka*depot - cl/v*center")
    .ex <- .rxAdjointExpand(.m, c("ka", "cl", "v"), vjp = TRUE)
    .vm <- .rxAdjointVjpModel(.m, .ex$vjpText)
    expect_identical(rxModelVars(.vm)$params[seq_along(rxModelVars(.m)$params)], rxModelVars(.m)$params)
    expect_true(all(c("rx__vjpL_0__", "rx__vjpQ_2__") %in% rxModelVars(.vm)$state))
    # no companion without vjp = TRUE, and the default expansion is unchanged
    expect_null(.rxAdjointExpand(.m, "ka")$vjpText)
  })
  test_that("scalar Hessian lines equal the HVP rows; hess = k gives the x-only companion", {
    .m <- rxode2("d/dt(depot) = -ka*depot\nd/dt(center) = ka*depot - cl/v*center")
    .cs <- c("ka", "cl", "v")
    .f <- .rxAdjointExpand(.m, .cs, vjp = TRUE, hvp = .cs, hess = TRUE)
    .x <- .rxAdjointExpand(.m, .cs, vjp = TRUE, hvp = .cs, hess = 1L)
    expect_null(.f$pairXText)
    expect_identical(.f$hess, TRUE)
    expect_identical(.x$hess, 1L)
    # hessO_a_b over (depot, ka, cl, v) for hess = 1 is the upper triangle of 4 variables
    .hl <- function(t) grep("^d/dt[(]rx__hessO_", t, value = TRUE)
    expect_length(.hl(.x$pairXText), 10L) # upper triangle over (depot, ka, cl, v)
    expect_false(any(grepl("rx__vjpL_1__|center", .x$pairXText)))
    expect_true(any(grepl("^d/dt[(]rx__vjpQ_0__", .x$pairXText)))
    # integer hess: the full companion keeps every equation's terms in the leading
    # block (d2(k*a^2)/da2 from the second equation); the x-only one only its own
    .m2 <- rxode2("d/dt(a) = -k*a\nd/dt(b) = k*a*a")
    .e2 <- .rxAdjointExpand(.m2, "k", vjp = TRUE, hvp = "k", hess = 1L)
    .h00 <- function(t) grep("^d/dt[(]rx__hessO_0_0__", t, value = TRUE)
    expect_true(grepl("rx__vjpL_1__", .h00(.e2$vjpText)))
    expect_false(any(grepl("rx__vjpL_1__", .h00(.e2$pairXText))))
    # H W (from the symmetric upper triangle) equals the companion's HVP block
    .ev <- function(lines, inp) {
      .l <- sub("^d/dt\\(([^)]*)\\)\\s*=", "o_\\1 =", trimws(lines))
      .mm <- rxode2(paste(.l, collapse = "\n"))
      .d <- as.data.frame(as.list(inp))
      .d$id <- 1L
      .s <- as.data.frame(rxSolve(.mm, .d, et(1), returnType = "data.frame"))
      .n <- sub(" =.*", "", .l)
      setNames(vapply(.n, function(.q) if (.q %in% names(.s)) .s[[.q]][1] else 0, numeric(1)), .n)
    }
    .in <- c(
      depot = 80,
      center = 15,
      ka = 1.3,
      cl = 3.1,
      v = 20,
      rx__vjpL_0__ = 0.7,
      rx__vjpL_1__ = -1.3,
      rx__hvpWy_0__ = 0.4,
      rx__hvpWy_1__ = 0.9,
      rx__hvpWp_0__ = 1.1,
      rx__hvpWp_1__ = -0.6,
      rx__hvpWp_2__ = 0.3
    )
    .g <- .ev(.f$vjpText, .in)
    .H <- matrix(0, 5, 5)
    .u <- .g[grepl("^o_rx__hessO_", names(.g))]
    .ab <- do.call(
      rbind,
      lapply(strsplit(sub("^o_rx__hessO_([0-9]+)_([0-9]+)__$", "\\1,\\2", names(.u)), ","), as.integer)
    ) +
      1L
    for (k in seq_along(.u)) {
      .H[.ab[k, 1], .ab[k, 2]] <- .H[.ab[k, 2], .ab[k, 1]] <- .u[k]
    }
    .w <- unname(.in[c("rx__hvpWy_0__", "rx__hvpWy_1__", "rx__hvpWp_0__", "rx__hvpWp_1__", "rx__hvpWp_2__")])
    .hv <- as.vector(.H %*% .w)
    .ref <- c(.g[grepl("^o_rx__hvpOy_", names(.g))], .g[grepl("^o_rx__hvpOp_", names(.g))])
    expect_equal(unname(.hv), unname(.ref), tolerance = 1e-10)
    # hess = 1 restricts the full companion's Hessian to rows and columns, keeping
    # every equation's terms: (depot, ka, cl, v) are full indices 1, 3, 4, 5
    .gx <- .ev(.x$vjpText, .in)
    .ux <- .gx[grepl("^o_rx__hessO_", names(.gx))]
    .abx <- do.call(
      rbind,
      lapply(strsplit(sub("^o_rx__hessO_([0-9]+)_([0-9]+)__$", "\\1,\\2", names(.ux)), ","), as.integer)
    ) +
      1L
    .map <- c(1L, 3L, 4L, 5L)
    expect_equal(unname(.ux), .H[cbind(.map[.abx[, 1]], .map[.abx[, 2]])], tolerance = 1e-10)
  })

  test_that("hess must be a state count whose leading states do not read the later ones", {
    .m <- rxode2("d/dt(depot) = -ka*depot\nd/dt(center) = ka*depot - cl/v*center")
    expect_error(.rxAdjointExpand(.m, "ka", vjp = TRUE, hvp = "ka", hess = 3L), "hess")
    expect_error(.rxAdjointExpand(.m, "ka", vjp = TRUE, hvp = "ka", hess = 1.5), "hess")
    expect_error(.rxAdjointExpand(.m, "ka", vjp = TRUE, hvp = "ka", hess = 0L), "hess")
    .m2 <- rxode2("d/dt(a) = -ka*a + k21*b\nd/dt(b) = ka*a - k21*b")
    expect_error(.rxAdjointExpand(.m2, "ka", vjp = TRUE, hvp = "ka", hess = 1L), "later states")
    expect_true(length(.rxAdjointExpand(.m2, "ka", vjp = TRUE, hvp = "ka", hess = 2L)$pairXText) > 0L)
  })
})
