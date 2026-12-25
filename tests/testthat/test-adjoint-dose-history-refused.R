rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  .txt <- function(x) sprintf("d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*(1 + 0.02*%s)*center", x)
  .p <- c(ka = 1.2, k = 0.2)
  .one <- et(amt = 100, cmt = "depot")
  .obs <- c(1.5, 5, 9.3, 14, 21)
  .events <- list(
    three = .one |> et(amt = 60, cmt = "depot", time = 8) |> et(amt = 80, cmt = "depot", time = 13) |> et(.obs),
    addl = et(amt = 100, cmt = "depot", ii = 8, addl = 2) |> et(.obs)
  )
  .sens <- function(x, ev, method) rxSolveAdjointRk4(.txt(x), ev, params = .p, calcSens = names(.p), method = method)

  test_that("the parser flags a model that reads a dose history that moves with every dose", {
    .flag <- function(x) unname(rxModelVars(.txt(x))$flags["doseHist"])
    for (.x in c(
      "tad(depot)",
      "tad()",
      "tad0(depot)",
      "tlast(depot)",
      "tlast0()",
      "dose(depot)",
      "dose0(depot)",
      "podo(depot)",
      "podo()",
      "podo0(depot)",
      "dosenum()"
    )) {
      expect_equal(.flag(.x), 1L, label = .x)
    }
    for (.x in c("tafd(depot)", "tafd0()", "tfirst(depot)", "tfirst0(depot)", "t")) {
      expect_equal(.flag(.x), 0L, label = .x)
    }
    expect_equal(
      unname(rxModelVars("d/dt(depot) <- transit(3, mtt) - ka*depot")$flags["doseHist"]),
      1L
    )
  })

  test_that("cvodesadj and abs refuse it when the model pushes the second dose itself", {
    .push <- paste0(.txt("tad(depot)"), "\nif (t >= 5 && dosenum() == 1) bolus(60, 1, 0, 0, 0)")
    for (.m in c("cvodesadj", "abs")) {
      expect_error(
        rxSolveAdjointRk4(.push, .one |> et(.obs), params = .p, calcSens = names(.p), method = .m),
        "dose history",
        info = .m
      )
    }
  })

  test_that("cvodesadj and abs refuse it with a modeled alag()", {
    .lag <- sub("\n", "\nalag(depot) <- 2\n", .txt("dosenum()"))
    for (.m in c("cvodesadj", "abs")) {
      expect_error(
        rxSolveAdjointRk4(.lag, .one |> et(.obs), params = .p, calcSens = names(.p), method = .m),
        "dose history",
        info = .m
      )
    }
  })

  test_that("cvodesadj and abs solve a dose history the event records change, and a plain model", {
    .late <- et(amt = 100, cmt = "depot", time = 5) |> et(c(1, 3, 6.5, 9.3, 14))
    for (.m in c("cvodesadj", "abs")) {
      for (.c in list(
        list("tad(depot)", .one |> et(.obs)),
        list("tad(depot)", .events$three),
        list("dosenum()", .events$addl),
        list("dosenum()", .late),
        list("tafd(depot)", .events$addl),
        list("t", .events$addl)
      )) {
        .fd <- .adjFd(.txt(.c[[1]]), .c[[2]], .p)
        .a <- .sens(.c[[1]], .c[[2]], .m)
        for (.n in names(.fd)) {
          expect_lt(max(abs(.a[[.n]] - .fd[[.n]])) / max(abs(.fd[[.n]]), 1), 1e-3, label = paste(.m, .c[[1]], .n))
        }
      }
    }
  })
})
