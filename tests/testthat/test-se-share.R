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
})
