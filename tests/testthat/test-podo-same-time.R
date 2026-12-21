rxTest({
  # Boluses at one time into one compartment add up in podo()/dose() (#2755)
  .m <- function() {
    model({
      d / dt(depot) <- -0.5 * depot
      d / dt(central) <- 0.5 * depot - 0.1 * central
      # the depot amount from the dose history (no depot state read)
      d / dt(hist) <- -0.5 * podo(depot) * exp(-0.5 * tad(depot))
      p <- podo(depot)
      d <- dose(depot)
      p0 <- podo0()
      d0 <- dose0()
    })
  }

  test_that("same-time boluses into one compartment add up in podo()/dose()", {
    .e <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 20, time = 0, cmt = "depot") |>
      et(seq(0.5, 4, by = 0.5))
    .s <- rxSolve(.m, .e)
    .one <- rxSolve(.m, et(amt = 120, time = 0, cmt = "depot") |> et(seq(0.5, 4, by = 0.5)))
    expect_equal(.s$p, rep(120, nrow(.s)))
    expect_equal(.s$d, rep(120, nrow(.s)))
    expect_equal(.s$p0, rep(120, nrow(.s)))
    expect_equal(.s$d0, rep(120, nrow(.s)))
    # the right-hand side reads the sum too
    expect_equal(.s$hist, .one$hist, tolerance = 1e-6)
    expect_equal(.s$hist, .s$depot - 120, tolerance = 1e-4)
  })

  test_that("addDosing rows show the running sum", {
    .e <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 20, time = 0, cmt = "depot") |>
      et(amt = 7, time = 5, cmt = "depot") |>
      et(amt = 3, time = 5, cmt = "depot") |>
      et(c(1, 6))
    .s <- rxSolve(.m, .e, addDosing = TRUE)
    expect_equal(.s$time, c(0, 0, 1, 5, 5, 6))
    expect_equal(.s$p, c(100, 120, 120, 7, 10, 10))
  })

  test_that("same-time doses into other compartments do not add up", {
    .e <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 20, time = 0, cmt = "central") |>
      et(1)
    .s <- rxSolve(.m, .e)
    expect_equal(.s$p, 100)
  })

  test_that("podo0() is podo() of the compartment dosed last", {
    .e <- et(amt = 100, time = 0, cmt = "depot") |>
      et(amt = 50, time = 0, cmt = "central") |>
      et(amt = 20, time = 0, cmt = "depot") |>
      et(1)
    .s <- rxSolve(.m, .e)
    expect_equal(.s$p0, 120)
    expect_equal(.s$p, 120)
  })

  test_that("subjects solved on several threads keep their own sums", {
    .one <- function(id, a2) {
      .d <- as.data.frame(
        et(amt = 100, time = 0, cmt = "depot") |>
          et(amt = a2, time = 0, cmt = "depot") |>
          et(amt = 5, time = 2, cmt = "depot") |>
          et(c(1, 3))
      )
      .d$id <- id
      .d
    }
    .d <- do.call(rbind, lapply(1:20, function(i) .one(i, i)))
    .s <- rxSolve(.m, .d, cores = 2)
    expect_equal(.s$p[.s$time == 1], 100 + 1:20)
    expect_equal(.s$p[.s$time == 3], rep(5, 20))
  })

  test_that("addl repeats of same-time doses add up once per time", {
    .e <- et(amt = 100, time = 0, cmt = "depot", ii = 12, addl = 2) |>
      et(amt = 20, time = 0, cmt = "depot", ii = 12, addl = 2) |>
      et(c(1, 13, 25))
    .s <- rxSolve(.m, .e)
    expect_equal(.s$p, c(120, 120, 120))
    .one <- rxSolve(.m, et(amt = 120, time = 0, cmt = "depot", ii = 12, addl = 2) |> et(c(1, 13, 25)))
    expect_equal(.s$hist, .one$hist, tolerance = 1e-6)
  })

  test_that("transit() reads the summed dose", {
    .t <- function() {
      model({
        d / dt(depot) <- transit(3, 2) - 0.5 * depot
      })
    }
    .e <- et(amt = 100, time = 0, cmt = "depot", evid = 7) |>
      et(amt = 20, time = 0, cmt = "depot", evid = 7) |>
      et(seq(0.5, 6, by = 0.5))
    .one <- et(amt = 120, time = 0, cmt = "depot", evid = 7) |>
      et(seq(0.5, 6, by = 0.5))
    expect_equal(rxSolve(.t, .e)$depot, rxSolve(.t, .one)$depot, tolerance = 1e-6)
  })

  test_that("a phantom dose and a bolus at one time do not add up", {
    .t <- function() {
      model({
        d / dt(depot) <- transit(3, 2) - 0.5 * depot
      })
    }
    .e <- et(amt = 100, time = 0, cmt = "depot", evid = 7) |>
      et(amt = 20, time = 0, cmt = "depot", evid = 1) |>
      et(seq(0.5, 6, by = 0.5))
    .tr <- et(amt = 100, time = 0, cmt = "depot", evid = 7) |>
      et(seq(0.5, 6, by = 0.5))
    # transit() reads the phantom amount; the bolus only decays
    expect_equal(
      rxSolve(.t, .e)$depot,
      rxSolve(.t, .tr)$depot + 20 * exp(-0.5 * seq(0.5, 6, by = 0.5)),
      tolerance = 1e-5
    )
  })

  test_that("lagged same-time boluses add up in the solve and the output", {
    .ml <- function() {
      model({
        alag(depot) <- 0.5
        d / dt(depot) <- -0.5 * depot
        d / dt(hist) <- -0.5 * podo0(depot) * exp(-0.5 * tad0(depot))
        p <- podo(depot)
      })
    }
    .g <- seq(0.25, 5, by = 0.25)
    .s <- rxSolve(.ml, et(amt = 100, time = 1, cmt = "depot") |> et(amt = 20, time = 1, cmt = "depot") |> et(.g))
    .one <- rxSolve(.ml, et(amt = 120, time = 1, cmt = "depot") |> et(.g))
    expect_equal(.s$hist, .one$hist, tolerance = 1e-6)
    expect_equal(.s$p, .one$p)
  })

  test_that("same-time infusions keep their former podo()", {
    .e <- et(amt = 100, time = 0, cmt = "depot", rate = 50) |>
      et(amt = 20, time = 0, cmt = "depot", rate = 10) |>
      et(1)
    .s <- rxSolve(.m, .e)
    expect_equal(.s$p, 100)
  })
  test_that("forward sensitivities of a lagged dose see the summed podo()", {
    .p <- c("tlag", "tka")
    .th <- c(tlag = log(0.5), tka = log(0.7))
    .mj <- rxode2(
      paste0(
        "ka <- exp(tka)\n",
        "alag(depot) <- exp(tlag)\n",
        "d/dt(depot) <- -ka * depot\n",
        "d/dt(hist) <- -ka * podo0(depot) - 0.1 * hist\n"
      ),
      calcSens = .p
    )
    .grid <- seq(0.13, 6, 0.21)
    .two <- et(amt = 100, time = 1, cmt = "depot") |>
      et(amt = 20, time = 1, cmt = "depot") |>
      et(.grid)
    .one <- et(amt = 120, time = 1, cmt = "depot") |> et(.grid)
    sj <- rxSolve(.mj, .two, .th)
    s1 <- rxSolve(.mj, .one, .th)
    h <- 1e-5
    for (.sp in .p) {
      pp <- .th
      pp[.sp] <- pp[.sp] + h
      pm <- .th
      pm[.sp] <- pm[.sp] - h
      fd <- (rxSolve(.mj, .two, pp)$hist - rxSolve(.mj, .two, pm)$hist) / (2 * h)
      .n <- paste0("rx__sens_hist_BY_", .sp, "__")
      expect_equal(sj[[.n]], fd, tolerance = 1e-4, info = .sp)
      expect_equal(sj[[.n]], s1[[.n]], tolerance = 1e-6, info = .sp)
    }
  })
  # records at one time sort by compartment, so the two depot boluses stay next to each other
  test_that("liblsodaadj: lagged same-time boluses with a dose into another compartment", {
    withr::local_options(rxode2.useLinCmt = FALSE)
    .txt <- paste0(
      "d/dt(depot) = -exp(lka)*depot\n",
      "d/dt(central) = exp(lka)*depot - exp(lcl-lv)*central*(1+0.002*podo0(depot))\n",
      "alag(depot) = exp(tlag)\nalag(central) = exp(tlag)"
    )
    .p <- c(lka = log(1.2), lcl = log(3), lv = log(30), tlag = log(0.9))
    .x <- .rxAdjointExpand(.txt, names(.p), slots = FALSE)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    .plain <- rxode2(.txt)
    .obs <- c(0.2, 1.1, 2.2, 4.3, 6.7, 8.1, 11.3, 14.4)
    .e <- as.data.frame(
      et(amt = 100, time = 1, cmt = "depot") |>
        et(amt = 50, time = 1, cmt = "central") |>
        et(amt = 20, time = 1, cmt = "depot") |>
        et(.obs)
    )
    .e$id <- 1L
    withr::local_seed(2)
    .cv <- matrix(rnorm(length(.obs) * 2), length(.obs), 2)
    .r <- suppressWarnings(.rxAdjointSeeded(
      .m,
      .p,
      .e,
      NULL,
      .x$np,
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      passes = list(list(list(.cv))),
      jac = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    ))
    expect_equal(as.integer(.r$ok), 1L)
    .f <- function(p) {
      .s <- as.data.frame(rxSolve(.plain, p, .e, atol = 1e-13, rtol = 1e-13))
      .s <- .s[.s$time %in% .obs, ]
      sum(.cv * as.matrix(.s[, c("depot", "central")]))
    }
    .ref <- vapply(
      names(.p),
      function(n) {
        .h <- 1e-4 * max(1, abs(.p[[n]]))
        .d <- function(h) {
          .a <- .p
          .b <- .p
          .a[n] <- .a[n] + h
          .b[n] <- .b[n] - h
          (.f(.a) - .f(.b)) / (2 * h)
        }
        (4 * .d(.h / 2) - .d(.h)) / 3
      },
      numeric(1)
    )
    expect_lt(max(abs(as.numeric(.r$grad[[1]][[1]]) - .ref)) / max(abs(.ref)), 1e-7)
  })
})
