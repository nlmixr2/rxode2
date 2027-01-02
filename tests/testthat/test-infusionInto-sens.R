## Event ("jump") sensitivities of doses into an infusionInto() port, up to third order, with a
## nonlinear target: against the same dose given directly to the target, and against central
## differences of the next lower order (the only check when both paths are dosed).
rxTest({
  for (.prop in names(.iiProps)) {
    test_that(paste0("a dose into a port has the sensitivities of the direct dose (", .prop, ")"), {
      .port <- .iiMod(.iiTxt(.prop, TRUE), 2)
      .direct <- .iiMod(.iiTxt(.prop, FALSE), 2)
      for (.k in names(.iiKind)[vapply(.iiKind, function(x) x$prop == .prop, logical(1))]) {
        for (.s in names(.iiSched)) {
          .a <- .iiSolve(.port, .iiEv(.k, .iiSched[[.s]], "port"))
          .b <- .iiSolve(.direct, .iiEv(.k, .iiSched[[.s]], "central"))
          .n <- .iiNames(.b)
          expect_length(.n, 2 * (1 + 4 + 16))
          .lab <- paste0(.k, ", ", .s)
          for (.i in .n) {
            expect_lt(.iiRel(.a[[.i]], .b[[.i]]), 1e-7, label = paste(.lab, .i))
          }
          # the lag jump is there to be compared
          expect_gt(max(abs(.a$rx__sens_central_BY_tl__)), 1)
          .iiExpectPortZero(.a, .lab)
        }
      }
    })
  }

  test_that("the third-order sensitivities of a modeled duration on a port match the direct dose", {
    .cs <- c("tl", "td", "vm")
    .port <- .iiMod(.iiTxt("dur", TRUE), 3, .cs)
    .direct <- .iiMod(.iiTxt("dur", FALSE), 3, .cs)
    for (.s in c("single", "ss=1")) {
      .a <- .iiSolve(.port, .iiEv("modeled duration", .iiSched[[.s]], "port"))
      .b <- .iiSolve(.direct, .iiEv("modeled duration", .iiSched[[.s]], "central"))
      .n <- .iiNames(.b)
      expect_true("rx__sens_central_BY_td_BY_td_BY_td__" %in% .n)
      for (.i in .n) {
        expect_lt(.iiRel(.a[[.i]], .b[[.i]]), 1e-7, label = paste(.s, .i))
      }
      .iiExpectPortZero(.a, .s)
    }
  })

  test_that("two modeled durations into one compartment have the right sensitivities", {
    .m <- lapply(0:2, function(o) .iiMod(paste0(.iiBoth, .iiPort, .iiOde), o, .iiBothCs))
    .evs <- list(
      single = .iiBothEv(c("central", "port")),
      addl = .iiBothEv(c("central", "port"), ii = 12, addl = 2),
      "ss=1" = .iiBothEv("port", ii = 12, ss = 1)
    )
    for (.s in names(.evs)) {
      for (.o in 1:2) {
        .iiExpectFd(.m[[.o + 1]], .m[[.o]], .evs[[.s]], paste0(.s, ", order ", .o), .iiBothCs, .iiBothPar)
      }
    }
  })

  test_that("two ports of one target each move their own sensitivities", {
    .txt <- paste0(
      .iiBoth,
      "\nalag(port2) <- 2 * exp(tl)\ndur(port2) <- 1.5 * exp(d1)",
      "\ninfusionInto(port2, central)\nd/dt(port2) <- 0",
      .iiPort,
      .iiOde
    )
    .m <- lapply(0:2, function(o) .iiMod(.txt, o, .iiBothCs))
    .e <- .iiBothEv(c("port", "port2"))
    for (.o in 1:2) {
      .iiExpectFd(.m[[.o + 1]], .m[[.o]], .e, paste("two ports, order", .o), .iiBothCs, .iiBothPar)
    }
  })

  test_that("a dose pushed into a port has the sensitivities of the direct dose", {
    for (.rate in c(0, 25)) {
      .txt <- function(port) {
        paste0(
          .iiTxt("none", port),
          sprintf("\nif (t == 1.7) evid_(t + 0.1, 1, 50, %s, %d, 0, 0, 0)", if (port) "port" else "central", .rate)
        )
      }
      .a <- .iiSolve(.iiMod(.txt(TRUE), 2), .iiEv("bolus", list(), "port"))
      .b <- .iiSolve(.iiMod(.txt(FALSE), 2), .iiEv("bolus", list(), "central"))
      .none <- .iiSolve(.iiMod(.iiTxt("none", FALSE), 0), .iiEv("bolus", list(), "central"))
      # the push happened
      expect_gt(max(.a$central[.a$time > 2]), 1.1 * max(.none$central[.none$time > 2]))
      for (.i in .iiNames(.b)) {
        expect_lt(.iiRel(.a[[.i]], .b[[.i]]), 1e-7, label = paste("pushed, rate", .rate, .i))
      }
      .iiExpectPortZero(.a, "pushed")
    }
  })

  test_that("the adjoint sensitivity methods refuse infusionInto()", {
    .m <- .iiMod(.iiTxt("dur", TRUE), 1)
    expect_error(
      rxSolve(.m, .iiPar, .iiEv("modeled duration", list(), "port"), method = "rk4s"),
      "infusionInto\\(\\) is not supported with the adjoint"
    )
  })
})
