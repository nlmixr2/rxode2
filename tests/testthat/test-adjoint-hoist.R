test_that("kernel lines: parameter-only subexpressions left inline are hoisted, same trees", {
  .h <- utils::getFromNamespace(".rxAdjointHoistInline", "rxode2")
  ln <- c(
    "rx_expr_17=(rx_expr_10)*rx__vjpL_8__",
    "d/dt(x)=(-rx_expr_29-exp(rx_expr_30-(rx_expr_27)))*L1+(rx_expr_29*rx_expr_14+exp(rx_expr_30-(rx_expr_27))*rx_expr_14)*center",
    "d/dt(z)=(-4+rx_expr_0)*y+rnorm()*y",
    "d/dt(w)=0",
    "d/dt(v)=(-rx_expr_0)*y"
  )
  lhs <- trimws(sub("[~=].*$", "", ln))
  rhs <- sub("^[^~=]*[~=]", "", ln)
  known <- c("rx_expr_10", "rx_expr_29", "rx_expr_30", "rx_expr_27", "rx_expr_14", "rx_expr_0")
  r <- .h(rhs, lhs, rep(FALSE, length(ln)), known)
  expect_equal(r$name, c("rx_expr_h1", "rx_expr_h2", "rx_expr_h3"))
  expect_equal(r$line, 2:3)
  # a hoisted subtree is replaced by its name, the rest of the tree unchanged
  expect_equal(str2lang(sub("^[^=]*=", "", r$repl[1])), quote(rx_expr_h1 * L1 + rx_expr_h2 * center))
  expect_equal(str2lang(r$text[1]), quote((-rx_expr_29 - exp(rx_expr_30 - (rx_expr_27)))))
  # an impure call (rnorm) and a bare sign / parenthesis are left in place
  expect_equal(str2lang(sub("^[^=]*=", "", r$repl[2])), quote(rx_expr_h3 * y + rnorm() * y))
  # the same values: each line evaluated before and after
  e <- list2env(list(
    rx_expr_10 = 1.3,
    rx_expr_29 = 0.7,
    rx_expr_30 = 2.1,
    rx_expr_27 = 0.4,
    rx_expr_14 = -0.2,
    rx_expr_0 = 3.3,
    L1 = 0.9,
    center = 11.5,
    y = 2.5
  ))
  for (k in seq_along(r$name)) {
    assign(r$name[k], eval(str2lang(r$text[k]), e), envir = e)
  }
  expect_identical(eval(str2lang(rhs[2]), e), eval(str2lang(sub("^[^=]*=", "", r$repl[1])), e))
})

rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  skip_on_cran()
  skip_if_not_installed("symengine")

  .txt <- paste(
    c(
      "param(tka, tcl, tv, etacl, etav)",
      "d/dt(depot) = -exp(tka)*depot",
      "d/dt(center) = exp(tka)*depot - exp(tcl+etacl-tv-etav)*center",
      "d/dt(s_depot_1) = -exp(tka)*s_depot_1",
      "d/dt(s_depot_2) = -exp(tka)*s_depot_2",
      "d/dt(s_center_1) = exp(tka)*s_depot_1 - exp(tcl+etacl-tv-etav)*(center + s_center_1)",
      "d/dt(s_center_2) = exp(tka)*s_depot_2 + exp(tcl+etacl-tv-etav)*(center - s_center_2)"
    ),
    collapse = "\n"
  )
  .eta <- c("etacl", "etav")
  .cs <- c(.eta, "tka")
  .prm <- c(tka = 0.3, tcl = 1, tv = 3, etacl = 0.1, etav = -0.05)
  .ev <- et(amt = 320, cmt = "depot") |> et(c(0.5, 1, 2, 4, 6, 8, 12, 24))
  .nObs <- 8L
  .so <- list(method = "dop853s", atol = 1e-12, rtol = 1e-12)
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  .outs <- c(cp = "center/exp(tv+etav)", lc = "log(center)*exp(etacl)")
  .x0 <- c("depot", "center")
  .build <- function(vjpOnly = FALSE) {
    .x <- if (vjpOnly) {
      .rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE)
    } else {
      .rxAdjointExpand(.txt, .cs, slots = FALSE, vjp = TRUE, jac = FALSE, hvp = .eta, hess = 2L, outputs = .outs)
    }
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
      tan = .tan,
      v = .rxAdjointVjpModel(.m, .x$vjpText),
      px = if (!is.null(.x$pairXText)) .rxAdjointVjpModel(.m, .x$pairXText)
    )
  }
  set.seed(3)
  .cC <- cbind(matrix(rnorm(2 * .nObs), .nObs, 2), matrix(0, .nObs, 4))
  .cA <- matrix(rnorm(6 * .nObs), .nObs, 6)

  test_that("lean kernel: the compiled companion's gradient; the kernel is the one called", {
    B <- .build(TRUE)
    kl <- .rxAdjointKernels(B$m, list(lean = list(text = B$x$vjpText)))$lean
    skip_if(is.null(kl), "no kernel library")
    # parameter-only terms (exp(tka), exp(tcl + etacl - tv - etav)) are hoisted
    expect_gt(kl$nh, 0L)
    run <- function(kern, ...) {
      if (kern) {
        .un <- .rxAdjointRegister(kernels = list(lean = kl))
        on.exit(.un(), add = TRUE)
      }
      do.call(.rxAdjointSeeded, c(list(B$m, .prm, .ev, .cA, B$x$np, vjp = B$v), .so, list(...)))
    }
    a <- run(FALSE)
    b <- run(TRUE)
    expect_gt(b$vjpUsed, 0L)
    expect_lt(.rel(b$grad, a$grad), 1e-12)
    # several subjects with their own parameters, one and two threads
    ev3 <- et(amt = 320, cmt = "depot") |> et(c(0.5, 1, 2, 4, 6, 8, 12, 24)) |> et(id = 1:3)
    pm <- data.frame(
      id = 1:3,
      tka = c(0.3, 0.1, 0.5),
      tcl = c(1, 1.2, 0.8),
      tv = 3,
      etacl = c(0.1, -0.1, 0),
      etav = -0.05
    )
    cv <- list(.cA, .cA * 0.5, .cA[rev(seq_len(nrow(.cA))), ])
    r3 <- function(kern, cores) {
      if (kern) {
        .un <- .rxAdjointRegister(kernels = list(lean = kl))
        on.exit(.un(), add = TRUE)
      }
      do.call(.rxAdjointSeeded, c(list(B$m, pm, ev3, cv, B$x$np, vjp = B$v, cores = cores), .so))
    }
    r0 <- r3(FALSE, 1)
    expect_lt(.rel(r3(TRUE, 1)$grad, r0$grad), 1e-12)
    expect_lt(.rel(r3(TRUE, 2)$grad, r0$grad), 1e-12)
    # the kernel alone is the companion: .rxAdjointKernelTrans() needs no compiled model
    n <- length(rxModelVars(B$v)$state)
    .un <- .rxAdjointRegister(kernels = list(lean = kl))
    .Call(`_rxode2_rxAdjVjpSetModel`, .rxAdjointKernelTrans("lean"), n, PACKAGE = "rxode2")
    g <- do.call(.rxAdjointSeeded, c(list(B$m, .prm, .ev, .cA, B$x$np), .so))
    expect_lt(.rel(g$grad, a$grad), 1e-12)
    .un()
    g2 <- do.call(.rxAdjointSeeded, c(list(B$m, .prm, .ev, .cA, B$x$np), .so))
    .Call(`_rxode2_rxAdjVjpSetModel`, NULL, 0L, PACKAGE = "rxode2")
    expect_false(all(is.finite(g2$grad)))
    expect_error(.rxAdjointRegister(kernels = list(bogus = kl)), "unknown kernel role")
  })

  test_that("x-only pair and output kernels: the same pairs and output terms", {
    B <- .build(FALSE)
    expect_false(is.null(B$px))
    st <- rxModelVars(B$v)$state
    lns <- unlist(strsplit(paste(B$x$vjpText, collapse = "\n"), "\n", fixed = TRUE))
    dd <- grepl("^\\s*d/dt\\(", lns)
    nm <- ifelse(dd, sub("^\\s*d/dt\\(\\s*([^) ]+)\\s*\\).*$", "\\1", lns), NA_character_)
    isOut <- dd & grepl("^rx__o(jv|hv)[OP]_", nm)
    outTxt <- lns
    outTxt[dd & !isOut] <- sprintf("d/dt(%s)=0", nm[dd & !isOut])
    ks <- .rxAdjointKernels(
      B$m,
      list(pairX = list(text = B$x$pairXText), out = list(text = paste(outTxt, collapse = "\n"), quad = integer(0)))
    )
    skip_if(is.null(ks$pairX) || is.null(ks$out), "no kernel library")
    set.seed(11)
    seedO <- matrix(rnorm(2 * .nObs), .nObs, 2)
    run <- function(kernels) {
      if (!is.null(kernels)) {
        .un <- .rxAdjointRegister(kernels = kernels)
        on.exit(.un(), add = TRUE)
      }
      do.call(
        .rxAdjointSeeded,
        c(
          list(
            B$m,
            .prm,
            .ev,
            .cC,
            B$x$np,
            vjp = B$v,
            vjpPairX = B$px,
            pairs = list(tan = B$tan, par = 0:1, hess = TRUE, outSeed = seedO)
          ),
          .so
        )
      )
    }
    a <- run(NULL)
    for (k in list(ks["pairX"], ks["out"], ks)) {
      b <- run(k)
      expect_lt(.rel(as.vector(b$pair), as.vector(a$pair)), 1e-12)
      expect_lt(.rel(as.vector(b$pairOut), as.vector(a$pairOut)), 1e-12)
      expect_lt(.rel(as.vector(b$pairJdot[[1]]), as.vector(a$pairJdot[[1]])), 1e-12)
    }
    # the output kernel is the one read: a doubled output changes the output terms only
    dbl <- outTxt
    j <- which(grepl("^\\s*d/dt\\(rx__ojvO_0__\\)", dbl))
    expect_length(j, 1L)
    dbl[j] <- sub("=(.*)$", "=2*(\\1)", dbl[j])
    kd <- .rxAdjointKernels(B$m, list(out = list(text = paste(dbl, collapse = "\n"), quad = integer(0))))$out
    d <- run(list(out = kd))
    expect_equal(as.vector(d$pair), as.vector(a$pair), tolerance = 1e-12)
    expect_gt(.rel(as.vector(d$pairJdot[[1]]), as.vector(a$pairJdot[[1]])), 0.1)
    # a compact out kernel (only the states its output lines read) on the full layout's map
    keepSt <- unique(unlist(lapply(sub("^[^=~]*[=~]", "", outTxt[isOut]), function(r) all.vars(str2lang(r)))))
    keep <- !dd | isOut | (dd & nm %in% keepSt & !isOut)
    kc <- .rxAdjointKernels(
      B$m,
      list(out = list(text = paste(outTxt[keep], collapse = "\n"), quad = integer(0), full = st))
    )$out
    expect_false(is.null(kc))
    expect_gt(length(kc$map), 0L)
    expect_lt(kc$n, length(st))
    cc <- run(list(out = kc))
    expect_lt(.rel(as.vector(cc$pairOut), as.vector(a$pairOut)), 1e-12)
    expect_lt(.rel(as.vector(cc$pairJdot[[1]]), as.vector(a$pairJdot[[1]])), 1e-12)
  })

  test_that("the kernel entry is pointer-table slot 130", {
    .n <- names(.rxode2ptrs())
    expect_identical(.n[130], "rxode2AdjVjpKernelSet")
  })
})
