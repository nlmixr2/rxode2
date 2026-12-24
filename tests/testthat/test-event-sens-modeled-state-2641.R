rxTest({
  # A modeled rate()/dur() that reads a state: its event sensitivities read the
  # state and its sensitivities, so the stop removes the forcing its start added
  # only when it reads them where the start did; read at the stop, a residual
  # forcing kept the dosed compartment's sensitivity off 0 after the infusion
  # (rxode2#2641).
  .p <- c(tka = log(0.8), b = 0.1)
  .modText <- function(line) {
    paste0(
      "ka <- exp(tka)\n",
      line,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(central) <- ka * depot - central / 10\n"
    )
  }
  .nm <- function(...) {
    .a <- c(...)
    paste0("rx__sens_", .a[1], "_BY_", paste(.a[-1], collapse = "_BY_"), "__")
  }
  # central is not empty when the infusion into depot starts, and a second
  # infusion starts while the first runs
  .obs <- c(1, 2.5, 4, 6, 9, 12, 15, 24, 48, 240)
  .ev <- function(rate) {
    et(time = 0, amt = 20, cmt = "central") |>
      et(time = 1, amt = 100, rate = rate, cmt = "depot") |>
      et(time = 3, amt = 50, rate = rate, cmt = "depot") |>
      et(.obs)
  }

  .cases <- list(
    list(line = "rate(depot) <- 10 + b*ka*central", rate = -1),
    list(line = "dur(depot) <- 2 + b*ka*central/10", rate = -2),
    # f() reading a state: the stop's dF/dp and F*amt as the start read them
    list(line = "rate(depot) <- 10 + b*ka\nf(depot) <- 1 + b*central/100", rate = -1),
    list(line = "dur(depot) <- 2 + b*ka\nf(depot) <- 1 + b*central/100", rate = -2)
  )

  for (.c in .cases) {
    test_that(paste("event sensitivities of a modeled infusion reading a state:", .c$line), {
      .m <- rxode2(.modText(.c$line), calcSens = names(.p), calcSens2 = names(.p))
      .e <- .ev(.c$rate)
      .sv <- function(pp) {
        .s <- as.data.frame(rxSolve(
          .m,
          pp,
          .e,
          atol = 1e-12,
          rtol = 1e-12,
          atolSens = 1e-12,
          rtolSens = 1e-12,
          # higher orders cannot follow a rate that changes while it runs
          rateAtDoseTime = TRUE,
          durAtDoseTime = TRUE
        ))
        .s[.s$time %in% .obs, ]
      }
      .s <- .sv(.p)
      h <- 3e-5
      for (.q in names(.p)) {
        .a <- .p
        .a[.q] <- .a[.q] + h
        .b <- .p
        .b[.q] <- .b[.q] - h
        .u <- .sv(.a)
        .l <- .sv(.b)
        for (.st in c("depot", "central")) {
          .fd <- (.u[[.st]] - .l[[.st]]) / (2 * h)
          expect_equal(.s[[.nm(.st, .q)]], .fd, tolerance = 1e-5, info = paste(.c$line, .st, .q))
          for (.r in names(.p)) {
            .fd2 <- (.u[[.nm(.st, .r)]] - .l[[.nm(.st, .r)]]) / (2 * h)
            expect_equal(.s[[.nm(.st, .r, .q)]], .fd2, tolerance = 1e-5, info = paste(.c$line, .st, .r, .q))
          }
        }
      }
      # the depot is empty long after the infusions, and so are its sensitivities
      .last <- .s[.s$time == 240, ]
      expect_lt(abs(.last$depot), 1e-6)
      for (.q in names(.p)) {
        expect_lt(abs(.last[[.nm("depot", .q)]]), 1e-6, label = paste(.c$line, .q))
      }
    })
  }

  .cases3 <- list(
    list(line = "rate(depot) <- 10 + 0.1*ka*(central + depot)", rate = -1, p = c(tka = log(0.8), tl = log(0.5))),
    list(line = "dur(depot) <- 2 + 0.1*ka*(central + depot)/10", rate = -2, p = c(tka = log(0.8), tl = log(0.5))),
    # f() reading a state, without the lag (b is not a lag direction)
    list(line = "rate(depot) <- 10 + b*ka\nf(depot) <- 1 + b*central/100", rate = -1, p = c(tka = log(0.8), b = 0.1)),
    list(line = "dur(depot) <- 2 + b*ka\nf(depot) <- 1 + b*central/100", rate = -2, p = c(tka = log(0.8), b = 0.1))
  )
  for (.c in .cases3) {
    test_that(paste("third order of a modeled infusion reading a state decays:", .c$line), {
      # with a lag, the lag jumps the depot's sensitivities at the start: the
      # stop's third order reads the hierarchy the start's did, before that jump
      # (the second infusion finds the depot full).  Only the decay is checked:
      # the third order while the infusions run is #2778.
      .pl <- .c$p
      .txt <- paste0(.modText(.c$line), if ("tl" %in% names(.pl)) "alag(depot) <- exp(tl)\n" else "")
      .m <- rxode2(.txt, calcSens = names(.pl), calcSens2 = names(.pl), calcSens3 = names(.pl))
      .s <- as.data.frame(rxSolve(
        .m,
        .pl,
        .ev(.c$rate),
        atol = 1e-12,
        rtol = 1e-12,
        atolSens = 1e-12,
        rtolSens = 1e-12,
        rateAtDoseTime = TRUE,
        durAtDoseTime = TRUE
      ))
      .last <- .s[.s$time == 240, ]
      .cols <- grep("^rx__sens_(depot|central)_BY_", names(.s), value = TRUE)
      expect_length(.cols, 2 * (2 + 4 + 8))
      for (.col in .cols) {
        expect_lt(abs(.last[[.col]]), 1e-6, label = paste(.c$line, .col))
      }
    })
  }
})
