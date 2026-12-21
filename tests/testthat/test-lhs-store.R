rxTest({
  # The lhs store (rxLhsStoreSet/rxLhsStoreGet, slots 147-148) keeps the lhs
  # row updateSolve()'s calc_lhs() computes at each record, so a downstream
  # package can read a solve's outputs without calling calc_lhs() again (#1713).
  .storeOde <- rxode2({
    ka <- 1.2 * exp(eta.ka)
    cl <- 3
    v <- 30
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - cl / v * center
    cp <- center / v
    lcp <- log(cp + 1)
  })
  .storeLin <- rxode2({
    ka <- 1.2 * exp(eta.ka)
    cl <- 3
    v <- 30
    cp <- linCmt()
    lcp <- log(cp + 1)
  })

  .storeEv <- et(amt = 100, cmt = "depot", id = 1:3, ii = 12, addl = 1) |>
    et(seq(0.5, 24, by = 2.5), id = 1:3)
  .storePar <- data.frame(eta.ka = c(-0.3, 0, 0.4))

  .storeRows <- function(mod, on, nsolve) {
    on.exit(rxSolveFree(), add = TRUE)
    rxSolve(mod, .storePar, .storeEv, .setupOnly = 1L)
    .Call("_rxTestLhsStore", .rxode2ptrs(), on, nsolve, PACKAGE = "rxode2")
  }

  for (.m in list(ode = .storeOde, linCmt = .storeLin)) {
    test_that("the stored observation rows are rxSolve()'s outputs", {
      .ref <- as.data.frame(rxSolve(.m, .storePar, .storeEv, returnType = "data.frame"))
      .s <- .storeRows(.m, 1L, 1L)
      expect_equal(.s$nlhs, length(.m$lhs))
      for (.id in 1:3) {
        .r <- .s$rows[[.id]]
        expect_false(is.null(.r))
        .obs <- .r[.s$evid[[.id]] == 0L, , drop = FALSE]
        .refId <- .ref[.ref$id == .id, ]
        expect_equal(.obs[, which(.m$lhs == "cp")], .refId$cp)
        expect_equal(.obs[, which(.m$lhs == "lcp")], .refId$lcp)
      }
    })
  }

  test_that("the store is empty when off or before a solve", {
    .off <- .storeRows(.storeOde, 0L, 1L)
    expect_equal(.off$nlhs, 0L)
    expect_true(all(vapply(.off$rows, is.null, logical(1))))
    .none <- .storeRows(.storeOde, 1L, 0L)
    expect_true(all(vapply(.none$rows, is.null, logical(1))))
  })

  test_that("a repeated solve keeps the store and a new setup turns it off", {
    .two <- .storeRows(.storeOde, 1L, 2L)
    expect_false(any(vapply(.two$rows, is.null, logical(1))))
    .new <- .storeRows(.storeOde, NA_integer_, 1L)
    expect_true(all(vapply(.new$rows, is.null, logical(1))))
  })
})
