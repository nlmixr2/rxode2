rxTest({
  # A compartment declared only by cmt() (here `cp`, as a model with an
  # observable endpoint gets) is numbered after the ODE states and has no slot
  # in the state vector, which holds op->neq values per record.  Subjects'
  # state vectors are consecutive slices of one buffer, laid out last subject
  # first, so the value the generated initial-condition function wrote for
  # `cp` landed on the first state of the previous subject's first record.
  .evOneRecord <- data.frame(id = 2L, time = 0, amt = 0, evid = 0L, cmt = "eff")

  test_that("initializing a one-record subject leaves the previous subject's states alone", {
    .m <- rxode2({
      d/dt(eff) <- kin - kin / e0 * eff
      eff(0) <- e0
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      cp <- central / v + 10 * eff
      cmt(cp)
    })
    expect_equal(rxModelVars(.m)$state, c("eff", "depot", "central"))
    expect_equal(rxModelVars(.m)$stateExtra, "cp")
    # eff starts at its steady state e0 = 2 and stays there, and nothing is
    # dosed.  Subject 1 has the most records, so a single-threaded solve runs
    # it first, and subject 2's initialization then overwrote its eff at t = 0.
    .ev <- rbind(
      data.frame(id = 1L, time = c(0, 1, 2), amt = 0, evid = 0L, cmt = "eff"),
      .evOneRecord
    )
    .s <- rxSolve(
      .m,
      c(kin = 1, e0 = 2, ka = 0.5, cl = 10, v = 50),
      .ev,
      cores = 1L,
      returnType = "data.frame"
    )
    expect_equal(.s$eff, rep(2, 4))
    expect_equal(.s$cp, rep(20, 4))
  })

  test_that("a reset on a subject's last record leaves the previous subject's states alone", {
    # evid = 3 sets the initial conditions again, into the reset record's slot;
    # on the subject's last record the next slot is the previous subject's
    # first record.
    .m <- rxode2({
      d/dt(eff) <- kin - kin / e0 * eff
      eff(0) <- e0
      d/dt(depot) <- -ka * depot
      d/dt(central) <- ka * depot - cl / v * central
      cp <- central / v + 10 * eff
      cmt(cp)
    })
    .ev <- rbind(
      data.frame(id = 1L, time = c(0, 1, 2, 3), amt = 0, evid = 0L, cmt = "eff"),
      data.frame(id = 2L, time = c(0, 1), amt = 0, evid = c(0L, 3L), cmt = "eff")
    )
    .s <- rxSolve(
      .m,
      c(kin = 1, e0 = 2, ka = 0.5, cl = 10, v = 50),
      .ev,
      cores = 1L,
      returnType = "data.frame"
    )
    expect_equal(.s$id, c(1L, 1L, 1L, 1L, 2L))
    expect_equal(.s$eff, rep(2, 5))
  })

  test_that("a linCmt() model's cmt() compartment is not written by the initial conditions", {
    # The cmt() compartment is declared between eff and the linCmt()
    # compartments, but its value goes after all the states (__DDT1__ is 3).
    .m <- rxode2({
      Cc <- linCmt(cl, v, ka)
      d/dt(eff) <- kin - kin / e0 * eff
      eff(0) <- e0
      cp <- Cc + 10 * eff
      cmt(cp)
    })
    expect_equal(rxModelVars(.m)$state, c("eff", "depot", "central"))
    expect_equal(rxModelVars(.m)$stateExtra, "cp")
    .ev <- rbind(
      data.frame(id = 1L, time = 0, amt = 100, evid = 1L, cmt = "depot"),
      data.frame(id = 1L, time = c(0, 4), amt = 0, evid = 0L, cmt = "eff"),
      .evOneRecord
    )
    .s <- rxSolve(
      .m,
      c(ka = 0.5, cl = 10, v = 50, kin = 1, e0 = 2),
      .ev,
      cores = 1L,
      addDosing = TRUE,
      returnType = "data.frame"
    )
    expect_equal(.s$evid, c(1L, 0L, 0L, 0L))
    expect_equal(.s$eff, rep(2, 4))
    expect_equal(.s$depot[1:2], c(100, 100))
  })

  .m <- rxode2({
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central
    d/dt(eff) <- kin - kin / e0 * eff
    eff(0) <- e0
    cp <- central / v + 10 * eff
    cmt(cp)
  })
  .p <- c(ka = 0.5, cl = 10, v = 50, kin = 1, e0 = 2)

  test_that("the stored state of a t = 0 dose record keeps the dose", {
    .ev <- rbind(
      data.frame(id = 1L, time = 0, amt = 100, evid = 1L, cmt = "depot"),
      data.frame(id = 1L, time = c(0, 1), amt = 0, evid = 0L, cmt = "eff"),
      .evOneRecord
    )
    .s <- rxSolve(
      .m,
      .p,
      .ev,
      cores = 1L,
      addDosing = TRUE,
      returnType = "data.frame"
    )
    expect_equal(.s$evid[1:2], c(1L, 0L))
    expect_equal(.s$depot[1:2], c(100, 100))
  })

  test_that("a t = 0 dose is not lost while another thread initializes a one-record subject", {
    # The overwrite reached the dose only when subject 2's initialization ran
    # between the dose and the copy of subject 1's state into its next record:
    # in 13% to 28% of 2-thread solves, by machine load.  100 solves without a
    # loss pass by chance with probability at most 0.87^100, about 1e-6.
    .ev <- rbind(
      data.frame(id = 1L, time = 0, amt = 100, evid = 1L, cmt = "depot"),
      data.frame(id = 1L, time = seq(0, 24, by = 0.5), amt = 0, evid = 0L, cmt = "eff"),
      .evOneRecord
    )
    .depot0 <- vapply(
      seq_len(100),
      function(.k) {
        .s <- rxSolve(.m, .p, .ev, cores = 2L, returnType = "data.frame")
        .s$depot[.s$id == 1 & .s$time == 0]
      },
      numeric(1)
    )
    expect_equal(.depot0, rep(100, 100))
  })
})
