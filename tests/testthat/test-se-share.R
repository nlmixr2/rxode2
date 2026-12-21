rxTest({
  # .rxSeShare() writes symengine expressions with their sub-expressions shared (each distinct node once, as a
  # temporary).  The values must be those of the expressions written one by one.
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

  test_that("pi from rxS() is written as M_PI, not as a parameter (#2834)", {
    # rxS() holds pi as a symbol, symengine::S() as a constant
    .env <- list(b = 0.7, c = 1.3, pip = 2, x.pi = 3)
    for (.t in c(
      "log(2*pi)*b",
      "pi",
      "sin(pi*b)",
      "b/sqrt(pi)",
      "b^pi",
      "b^(b+pi)",
      "b^(pi*b)",
      "lgamma(pi)*b",
      "atan2(b,pi)+c",
      "(b>pi)*c",
      "pip*pi+x.pi"
    )) {
      .s <- rxS(paste0("a=", .t), TRUE, FALSE)
      .sh <- .rxSeShare(list(.s$a, .s$a * symengine::S("c")))
      .txt <- paste(c(sub("~", "=", .sh$defs), paste0("z", 1:2, "=", .sh$text)), collapse = "\n")
      expect_false("pi" %in% rxModelVars(.txt)$params, info = .t)
      .ref <- eval(str2lang(.t), .env)
      expect_equal(unname(.ev(.sh$defs, .sh$text, .env)), c(.ref, .ref * .env$c), info = .t)
    }
    .sh <- .rxSeShare(list(symengine::S("log(2*pi)*b")))
    expect_false("pi" %in% rxModelVars(paste0("z=", .sh$text))$params)
    # a string and a function named pi are kept
    .s <- rxS("a=(arm==\"drug-pi\")*pi", TRUE, FALSE)
    .txt <- .rxSeShare(list(.s$a))$text
    expect_match(.txt, "\"drug-pi\"", fixed = TRUE)
    expect_match(.txt, "M_PI", fixed = TRUE)
    expect_identical(gsub(.rxSePiRe, "M_PI", "pi(x,pi)", perl = TRUE), "pi(x,M_PI)")
    expect_identical(
      gsub(.rxSePiRe, "M_PI", r"(f((a=="b\"-pi"),pi,(a=="c")))", perl = TRUE),
      r"(f((a=="b\"-pi"),M_PI,(a=="c")))"
    )
  })

  test_that(".rxSens(share = TRUE) adds no pi parameter (#2834)", {
    .m <- "d/dt(x)=-exp(ETA_1_)*(1+sin(2*pi*t/24))*x"
    .mk <- function(share) {
      .model <- rxS(.m, TRUE, FALSE)
      invisible(.rxJacobian(.model, c("x", "ETA_1_")))
      .rxSens(.model, "ETA_1_", share = share)
    }
    .old <- .mk(FALSE)
    .new <- .mk(TRUE)
    expect_true(any(grepl("M_PI", .new, fixed = TRUE)))
    .base <- "d/dt(x)=-exp(ETA_1_)*(1+sinpi(t/12))*x"
    .par <- function(.s) rxModelVars(paste(c(.base, .s), collapse = "\n"))$params
    expect_identical(.par(.new), .par(.old))
    expect_false("pi" %in% .par(.new))
  })

  test_that(".rxSens(share = TRUE) writes the same sensitivities with shared temporaries", {
    .m <- paste(
      "d/dt(depot) = -ka * depot",
      "d/dt(center) = ka * depot - vm * center / (km + center / v) / v",
      sep = "\n"
    )
    .vars <- c("ka", "vm", "km")
    .mk <- function(share) {
      .model <- rxode2::rxS(rxode2::rxGetModel(.m), TRUE, promoteLinSens = FALSE)
      .st <- rxode2::rxStateOde(.model)
      invisible(rxode2::.rxJacobian(.model, c(.st, .vars)))
      .s1 <- rxode2::.rxSens(.model, .vars, share = share)
      .s2 <- rxode2::.rxSens(.model, .vars, .vars, share = share)
      .s3 <- rxode2::.rxSens(.model, .vars, .vars, .vars, share = share)
      list(s = list(.s1, .s2, .s3), txt = paste(c(.m, .s1, .s2, .s3), collapse = "\n"))
    }
    .old <- .mk(FALSE)
    .new <- .mk(TRUE)
    # same lines, same names; the temporaries sit in the first line of each block
    expect_equal(lengths(.new$s), lengths(.old$s))
    expect_equal(lapply(.new$s, names), lapply(.old$s, names))
    expect_true(all(vapply(.new$s, function(.x) startsWith(.x[[1L]], "rx_expr_s"), NA)))
    expect_false(any(grepl("rx_expr_s", unlist(.old$s), fixed = TRUE)))
    # the three blocks use their own temporary names
    expect_false(
      anyDuplicated(unlist(regmatches(.new$txt, gregexpr("rx_expr_s[0-9]_[0-9]+__(?=~)", .new$txt, perl = TRUE)))) > 0L
    )
    .ev <- rxode2::et(amt = 100, cmt = "depot") |> rxode2::et(seq(0.25, 12, by = 0.25))
    .p <- c(ka = 1.1, vm = 8, km = 2.5, v = 20)
    .sol <- function(.t) {
      as.data.frame(rxode2::rxSolve(rxode2::rxode2(.t), params = .p, .ev, atol = 1e-12, rtol = 1e-12))
    }
    .a <- .sol(.old$txt)
    .b <- .sol(.new$txt)
    expect_equal(names(.a), names(.b))
    .cols <- grep("^rx__sens_", names(.a), value = TRUE)
    expect_gt(length(.cols), 50L)
    for (.c in .cols) {
      expect_lt(max(abs(.a[[.c]] - .b[[.c]]) / (abs(.a[[.c]]) + 1e-8)), 1e-8)
    }
  })

  test_that(".rxSens(share = TRUE, prune = TRUE) reads no pruned sensitivity state", {
    # d(depot)/d(cl) and d(depot)/d(v) are pruned: the shared text must not read them
    .m <- paste(
      "d/dt(depot) = -ka * depot",
      "d/dt(center) = ka * depot - cl / v * center",
      "d/dt(eff) = kin - kout * eff",
      sep = "\n"
    )
    .vars <- c("ka", "cl", "v", "kin")
    .mk <- function(share) {
      .model <- rxode2::rxS(rxode2::rxGetModel(.m), TRUE, promoteLinSens = FALSE)
      .st <- rxode2::rxStateOde(.model)
      invisible(rxode2::.rxJacobian(.model, c(.st, .vars)))
      .s <- rxode2::.rxSens(.model, .vars, prune = TRUE, share = share)
      list(s = .s, txt = paste(c(.m, .s), collapse = "\n"))
    }
    .old <- .mk(FALSE)
    .new <- .mk(TRUE)
    expect_equal(names(.new$s), names(.old$s))
    for (.z in attr(.old$s, "sensZero")) {
      expect_false(grepl(.z, .new$txt, fixed = TRUE))
    }
    .ev <- rxode2::et(amt = 100, cmt = "depot") |> rxode2::et(seq(0.5, 12, by = 0.5))
    .p <- c(ka = 1.1, cl = 3, v = 20, kin = 2, kout = 0.4)
    .sol <- function(.t) {
      as.data.frame(rxode2::rxSolve(rxode2::rxode2(.t), params = .p, .ev, atol = 1e-12, rtol = 1e-12))
    }
    .a <- .sol(.old$txt)
    .b <- .sol(.new$txt)
    expect_equal(names(.a), names(.b))
    for (.c in grep("^rx__sens_", names(.a), value = TRUE)) {
      expect_lt(max(abs(.a[[.c]] - .b[[.c]]) / (abs(.a[[.c]]) + 1e-8)), 1e-8)
    }
  })

  .mkSens <- function(.m, .vars, share, ...) {
    .model <- rxode2::rxS(rxode2::rxGetModel(.m), TRUE, promoteLinSens = FALSE)
    .st <- rxode2::rxStateOde(.model)
    invisible(rxode2::.rxJacobian(.model, c(.st, .vars)))
    list(
      rxode2::.rxSens(.model, .vars, share = share, ...),
      rxode2::.rxSens(.model, .vars, .vars, share = share, ...)
    )
  }

  test_that(".rxSens(share = TRUE) keeps the unshared text for delay() and a modeled alag() moving tad()", {
    # the delay augmenters and the tad() augmenter read each entry as one d/dt line
    .d <- "d/dt(cen) = -k * cen + 0.1 * delay(cen, 1)\ncen(0) = 10"
    expect_identical(.mkSens(.d, "k", TRUE), .mkSens(.d, "k", FALSE))
    .tl <- "lag(depot) = tlag\nd/dt(depot) = -ka * depot\nd/dt(center) = ka * depot - k * center * exp(-0.1 * tad())"
    .old <- .mkSens(.tl, c("ka", "tlag"), FALSE)
    expect_true(any(grepl("rx__tls", unlist(.old), fixed = TRUE)))
    expect_identical(.mkSens(.tl, c("ka", "tlag"), TRUE), .old)
  })

  test_that(".rxSens(share = TRUE) with second-order symmetric pruning reads no pruned state", {
    .m <- "d/dt(depot) = -ka * depot\nd/dt(center) = ka * depot - cl / v * center\nd/dt(eff) = kin - kout * eff"
    .vars <- c("ka", "cl", "v", "kin")
    .old <- .mkSens(.m, .vars, FALSE, prune = TRUE, symmetric = TRUE)
    .new <- .mkSens(.m, .vars, TRUE, prune = TRUE, symmetric = TRUE)
    expect_equal(lapply(.new, names), lapply(.old, names))
    .z <- attr(.old[[2L]], "sensZero")
    expect_true(length(.z) > 0L)
    .txt <- paste(unlist(.new), collapse = "\n")
    for (.s in .z) {
      expect_false(grepl(.s, .txt, fixed = TRUE))
    }
  })
})
