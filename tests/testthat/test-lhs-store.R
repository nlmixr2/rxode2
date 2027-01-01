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

  .storeRows <- function(mod, on, nsolve, peer = NULL) {
    on.exit(rxSolveFree(), add = TRUE)
    rxSolve(mod, .storePar, .storeEv, .setupOnly = 1L)
    .s <- .Call("_rxTestLhsStore", .rxode2ptrs(), on, nsolve, if (!is.null(peer)) rxModelVars(peer), PACKAGE = "rxode2")
    # the memory estimate's bytes per record while the store is as left here
    .b <- function(n) rxMemoryLhsStoreComponents_(3L, 1L, n)[["lhsStore"]]
    .s$recordBytes <- (.b(100) - .b(0)) / 100
    .s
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

  test_that("rows that differ from the output at an event time are not offered", {
    # the output counts the events before a record's time, the solve also the one at it
    .tte <- rxode2({
      d / dt(a) <- -a
      since <- time - tteTime(101)
    })
    .d <- data.frame(id = rep(1:2, each = 3), time = rep(1:3, 2), evid = 0, dv = c(0, 1, 0, 0, 0, 0))
    .ref <- rxSolve(.tte, events = .d, returnType = "data.frame", addDosing = TRUE)
    expect_equal(.ref$since[.ref$id == 1], c(0, 1, 1))
    on.exit(rxSolveFree(), add = TRUE)
    rxSolve(.tte, events = .d, .setupOnly = 1L)
    .s <- .Call("_rxTestLhsStore", .rxode2ptrs(), 2L, 1L, NULL, PACKAGE = "rxode2")
    expect_null(.s$rows[[1]])
    .obs <- .s$rows[[2]][.s$evid[[2]] == 0L, which(.tte$lhs == "since")]
    expect_equal(.obs, .ref$since[.ref$id == 2])
  })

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

  # the installed model's states and parameters with a wider row and transform values
  .storePeer <- rxode2({
    ka <- 1.2 * exp(eta.ka)
    cl <- 3
    v <- 30
    d / dt(depot) <- -ka * depot
    d / dt(center) <- ka * depot - cl / v * center
    cp <- center / v
    lcp <- log(cp + 1)
    rx_yj_ <- 2
    rx_lambda_ <- 0.2 + 0.01 * t + 0.1 * eta.ka
    rx_hi_ <- 3 + 0.02 * t
    rx_low_ <- 0.5 * eta.ka
    lcp2 <- 2 * lcp
  })

  test_that("asked with 1, a peer's solve leaves the subjects unread", {
    .p <- .storeRows(.storeOde, 1L, 1L, .storePeer)
    expect_equal(.p$nlhs, length(.storeOde$lhs))
    expect_true(all(vapply(.p$rows, is.null, logical(1))))
    expect_equal(.p$recordBytes, 8 * length(.storeOde$lhs))
  })

  test_that("asked with 2, a peer's rows and transform values are kept", {
    .ref <- as.data.frame(rxSolve(.storePeer, .storePar, .storeEv, returnType = "data.frame", addDosing = FALSE))
    .p <- .storeRows(.storeOde, 2L, 1L, .storePeer)
    expect_equal(.p$nlhs, -length(.storeOde$lhs))
    .lhs <- .storePeer$lhs
    expect_equal(.p$recordBytes, 8 * (length(.lhs) + 4))
    for (.id in 1:3) {
      .r <- .p$rows[[.id]]
      expect_equal(ncol(.r), length(.lhs))
      .obs <- .p$evid[[.id]] == 0L
      .refId <- .ref[.ref$id == .id, ]
      expect_equal(.r[.obs, which(.lhs == "lcp2")], .refId$lcp2)
      expect_equal(.p$trans[[.id]], unname(.r[, match(c("rx_yj_", "rx_lambda_", "rx_hi_", "rx_low_"), .lhs)]))
    }
  })

  test_that("a solve after a peer's keeps the estimate of the wider buffer", {
    on.exit(rxSolveFree(), add = TRUE)
    rxSolve(.storeOde, .storePar, .storeEv, .setupOnly = 1L)
    .Call("_rxTestLhsStore", .rxode2ptrs(), 2L, 0L, rxModelVars(.storePeer), PACKAGE = "rxode2")
    .s <- .Call("_rxTestLhsStore", .rxode2ptrs(), NA_integer_, 1L, NULL, PACKAGE = "rxode2")
    expect_equal(ncol(.s$rows[[1]]), length(.storeOde$lhs))
    .b <- function(n) rxMemoryLhsStoreComponents_(3L, 1L, n)[["lhsStore"]]
    expect_equal((.b(100) - .b(0)) / 100, 8 * (length(.storePeer$lhs) + 4))
  })

  test_that("rows withheld at an event time are offered again after a solve that reads no event", {
    .plain <- rxode2({
      d / dt(a) <- -a
      since <- time
    })
    .tte <- rxode2({
      d / dt(a) <- -a
      since <- time - tteTime(101)
    })
    expect_equal(.tte$params, .plain$params)
    .d <- data.frame(id = rep(1:2, each = 3), time = rep(1:3, 2), evid = 0, dv = c(0, 1, 0, 0, 0, 0))
    on.exit(rxSolveFree(), add = TRUE)
    rxSolve(.plain, events = .d, .setupOnly = 1L)
    .p <- .Call("_rxTestLhsStore", .rxode2ptrs(), 2L, 0L, rxModelVars(.tte), PACKAGE = "rxode2")
    expect_null(.p$rows[[1]])
    .s <- .Call("_rxTestLhsStore", .rxode2ptrs(), NA_integer_, 1L, NULL, PACKAGE = "rxode2")
    expect_equal(.s$rows[[1]][.s$evid[[1]] == 0L, 1], c(1, 2, 3))
  })
})
