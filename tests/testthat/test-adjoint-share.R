rxTest({
  # The Jacobian companion's text is written with the sub-expressions of its entries shared on the symengine
  # expression graph (`.rxSeShare()`), in place of a pass of rxOptExpr() over the expanded text.  The values must
  # be those of the entries written one by one.
  .ev <- function(defs, text, env) {
    .e <- list2env(c(env, list(Rx_pow_di = function(a, b) a^b, Rx_pow = function(a, b) a^b, M_E = exp(1), M_PI = pi)))
    for (.l in defs) {
      .p <- regmatches(.l, regexpr("[~=]", .l), invert = TRUE)[[1]]
      assign(.p[1], eval(parse(text = .p[2]), .e), .e)
    }
    vapply(text, function(.t) eval(parse(text = .t), .e), 0)
  }

  test_that("shared text has the values of the expressions, also where symengine's hashes collide", {
    # exp(phi - 3 tv) and exp(2 phi - 4 tv) have the same symengine hash: equality, not the hash, identifies a node
    .a <- symengine::S("exp(phi - 3*tv)")
    .b <- symengine::S("exp(2*phi - 4*tv)")
    expect_false(isTRUE(.a == .b))
    .L <- symengine::S(rxToSE(
      "-0.5*((yob - central/exp(tv))^2/(exp(phi)*(central/exp(tv))^2 + 0.3) + log(exp(phi)*(central/exp(tv))^2 + 0.3))"
    ))
    .es <- list(
      .a + .b * .a + symengine::S("pi") * .b,
      symengine::D(symengine::D(.L, "central"), "phi"),
      symengine::D(symengine::D(.L, "tv"), "phi")
    )
    .sh <- .rxSeShare(.es)
    .env <- list(central = 7.7, tv = 1.4, phi = 0.3, yob = 2.2)
    .got <- .ev(.sh$defs, .sh$text, .env)
    .ref <- vapply(
      .es,
      function(.e) {
        eval(
          parse(text = rxFromSE(.e)),
          list2env(c(.env, list(Rx_pow_di = function(a, b) a^b, Rx_pow = function(a, b) a^b, M_PI = pi)))
        )
      },
      0
    )
    expect_equal(unname(.got), .ref, tolerance = 1e-13)
    expect_true(length(.sh$defs) > 0L)
  })

  test_that("the companion's tables are the same with and without sharing", {
    # a system with a contracted second-order state (fourth derivatives of the right-hand side in its tables)
    .txt <- paste(
      c(
        "param(tka, tcl, tv, phi, eka, ecl, yob, w)",
        "d/dt(depot) = -exp(tka + eka) * depot",
        "d/dt(central) = exp(tka + eka) * depot - exp(tcl + ecl - tv) * central * (1 + central / (40 + central))",
        "d/dt(s) = -exp(tcl + ecl - tv) * (1 + 2 * central / (40 + central) - central^2 / (40 + central)^2) * s",
        paste0(
          "d/dt(sg) = -exp(tcl + ecl - tv) * (1 + 2 * central / (40 + central) - central^2 / (40 + central)^2) * sg",
          " - w * exp(tcl + ecl - tv) * (2 / (40 + central) - 4 * central / (40 + central)^2",
          " + 2 * central^2 / (40 + central)^3) * s^2"
        )
      ),
      collapse = "\n"
    )
    .out <- c(
      L = paste0(
        "-0.5*((yob - central/exp(tv))^2/(exp(phi)*(central/exp(tv))^2 + 0.3)",
        " + log(exp(phi)*(central/exp(tv))^2 + 0.3))"
      )
    )
    .mk <- function(share) {
      withr::with_options(list(rxode2.adjointShare = share), {
        .rxAdjointExpand(
          rxModelVars(.txt),
          character(0),
          slots = FALSE,
          jac = FALSE,
          hvp = c("eka", "ecl", "tv", "phi"),
          outputs = .out,
          hess = TRUE
        )$jacComp
      })
    }
    .old <- .mk(FALSE)
    .new <- .mk(TRUE)
    expect_true(any(startsWith(.new$text, "rx_expr_s")))
    expect_false(any(startsWith(.old$text, "rx_expr_s")))
    expect_lt(sum(nchar(.new$text)), sum(nchar(.old$text)))
    set.seed(1)
    .nm <- c("depot", "central", "s", "sg", "tka", "tcl", "tv", "phi", "eka", "ecl", "yob", "w")
    .env <- as.list(stats::setNames(stats::runif(length(.nm), 0.3, 1.7), .nm))
    .tab <- function(j) {
      .l <- j$text[!grepl("^if \\(|^\\}$", j$text)]
      .d <- startsWith(.l, "d/dt(")
      .v <- .ev(.l[!.d], sub("^d/dt\\([^)]*\\)=", "", .l[.d]), .env)
      names(.v) <- sub("^d/dt\\(([^)]*)\\)=.*$", "\\1", .l[.d])
      c(
        stats::setNames(.v[paste0("rx__jac_", j$val, "__")], paste("j", j$row, j$col)),
        stats::setNames(.v[paste0("rx__h2_", j$h2$val, "__")], paste("h", j$h2$row, j$h2$u, j$h2$r))
      )
    }
    .a <- .tab(.old)
    .b <- .tab(.new)
    expect_setequal(names(.a), names(.b))
    expect_gt(length(.a), 30L)
    expect_lt(max(abs(.a - .b[names(.a)]) / pmax(1e-300, abs(.a))), 1e-11)
  })

  test_that("an expansion reads the temporaries of a shared text: lines and outputs", {
    # `rx_lapsh_<k>__` temporaries (est's text of an expansion) stand for their expressions in the lines and in the
    # outputs; the expansion has the same derivatives, and the temporaries are not parameters
    .plain <- "d/dt(a) <- -k*a\nd/dt(b) <- k*a - (k*a)^2*b"
    .shared <- "rx_lapsh_1__~k*a\nd/dt(a) <- -rx_lapsh_1__\nd/dt(b) <- rx_lapsh_1__ - rx_lapsh_1__^2*b"
    .x0 <- .rxAdjointExpand(rxModelVars(.plain), "k", slots = FALSE, outputs1 = "b*(k*a)")
    .x1 <- .rxAdjointExpand(rxModelVars(.shared), "k", slots = FALSE, outputs1 = "b*rx_lapsh_1__")
    expect_false(grepl("param(rx_lapsh", .x1$text, fixed = TRUE))
    expect_equal(.x1$st, .x0$st)
    expect_equal(lengths(.x1$jacComp[c("row", "col", "val")]), lengths(.x0$jacComp[c("row", "col", "val")]))
    expect_equal(.x1$jacComp$h2, .x0$jacComp$h2)
  })
})
