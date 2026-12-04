rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The continuous seeded adjoint on the user's own solver (.rxContAdj): the gradient of
  # sum_o cover_o . z(t_o) of a seeded solve, against the forward sensitivities of the same
  # solver at the same tolerance, and against Richardson finite differences of the solve.
  .models <- list(
    # oral one compartment, linear
    oral = list(
      txt = "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl - lv)*central",
      cs = c("lka", "lcl", "lv"),
      prm = c(lka = log(1.2), lcl = log(3), lv = log(30)),
      dose = "depot",
      amt = 100,
      obs = c(0.5, 1, 2, 4, 8, 12, 24)
    ),
    # Michaelis-Menten elimination, nonlinear
    mm = list(
      txt = "d/dt(central) = -exp(lvm)*central/(exp(lkm) + central)/exp(lv)*central - exp(lk0)*central",
      cs = c("lvm", "lkm", "lv", "lk0"),
      prm = c(lvm = log(8), lkm = log(20), lv = log(10), lk0 = log(0.05)),
      dose = "central",
      amt = 150,
      obs = c(0.25, 1, 2, 3, 6, 10, 20)
    ),
    # transit absorption into a two compartment disposition
    tr = list(
      txt = paste0(
        "d/dt(tr1) = -exp(lktr)*tr1\nd/dt(depot) = exp(lktr)*tr1 - exp(lka)*depot\n",
        "d/dt(central) = exp(lka)*depot - (exp(lcl - lv) + exp(lq - lv))*central + exp(lq - lv2)*periph\n",
        "d/dt(periph) = exp(lq - lv)*central - exp(lq - lv2)*periph"
      ),
      cs = c("lktr", "lka", "lcl", "lv", "lq", "lv2"),
      prm = c(lktr = log(2), lka = log(1.1), lcl = log(2.5), lv = log(20), lq = log(1.5), lv2 = log(40)),
      dose = "tr1",
      amt = 200,
      obs = c(0.5, 1, 2, 3, 5, 8, 12, 24)
    )
  )
  .nsub <- 4L
  .evOf <- function(m, nsub = 1L) {
    .one <- function(i) {
      .d <- as.data.frame(et(amt = m$amt * (1 + 0.2 * i), cmt = m$dose) |> et(m$obs))
      .d$id <- i
      .d
    }
    do.call(rbind, lapply(seq_len(nsub), .one))
  }
  .cover <- function(m, nb, nsub, seed = 3) {
    set.seed(seed)
    lapply(seq_len(nsub), function(i) matrix(rnorm(length(m$obs) * nb), length(m$obs), nb))
  }
  .prep <- function(m) {
    .x <- .rxAdjointExpand(m$txt, m$cs, slots = FALSE, vjp = TRUE, jac = FALSE)
    .mod <- rxode2(.x$text)
    list(
      x = .x,
      mod = .mod,
      states = rxStateOde(rxode2(m$txt)),
      vjp = .rxAdjointVjpModel(.mod, .x$vjpText),
      fwd = rxode2(.rxAdjointExpand(m$txt, m$cs)$text)
    )
  }
  .seeded <- function(m, pp, method, tol, nsub = 1L, cores = 1L, ...) {
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .ev <- .evOf(m, nsub)
    .nb <- length(pp$states)
    .rxAdjointSeeded(
      pp$mod,
      m$prm,
      .ev,
      .cover(m, .nb, nsub),
      pp$x$np,
      method = method,
      vjp = pp$vjp,
      atol = tol,
      rtol = tol,
      cores = cores,
      ...
    )
  }
  # forward sensitivities of the same solver: grad_p = sum_o cover_o . dz(t_o)/dp
  .fwdGrad <- function(m, pp, method, tol, nsub = 1L, ...) {
    .nb <- length(pp$states)
    .cv <- .cover(m, .nb, nsub)
    .ret <- matrix(0, nsub, length(m$cs))
    for (i in seq_len(nsub)) {
      .s <- as.data.frame(rxSolve(
        pp$fwd,
        m$prm,
        .evOf(m, nsub)[.evOf(m, nsub)$id == i, ],
        method = method,
        atol = tol,
        rtol = tol,
        ...
      ))
      for (p in seq_along(m$cs)) {
        for (j in seq_len(.nb)) {
          .ret[i, p] <- .ret[i, p] + sum(.cv[[i]][, j] * .s[[paste0("rx__sens_", pp$states[j], "_BY_", m$cs[p], "__")]])
        }
      }
    }
    .ret
  }
  .fdGrad <- function(m, pp, nsub = 1L) {
    .nb <- length(pp$states)
    .cv <- .cover(m, .nb, nsub)
    .ret <- matrix(0, nsub, length(m$cs))
    for (i in seq_len(nsub)) {
      .f <- .adjFd(m$txt, .evOf(m, nsub)[.evOf(m, nsub)$id == i, ], m$prm, m$cs)
      for (p in seq_along(m$cs)) {
        for (j in seq_len(.nb)) {
          .ret[i, p] <- .ret[i, p] + sum(.cv[[i]][, j] * .f[[paste0("rx__sens_", pp$states[j], "_BY_", m$cs[p], "__")]])
        }
      }
    }
    .ret
  }
  .rel <- function(a, b) max(abs(a - b)) / max(abs(b))
  # the solvers: a method, its tolerance (rtol = atol) and what is allowed to differ
  # ros4's own forward sensitivities are far less accurate than its states at this tolerance (3e-4 apart from
  # the finite differences), so the comparison with them is loose there; the gradient itself agrees with the
  # finite differences to 1e-10
  .cfg <- list(
    dop853 = list(method = "dop853", tol = 1e-10, fwd = 1e-9, fd = 1e-8),
    liblsoda = list(method = "liblsoda", tol = 1e-10, fwd = 1e-7, fd = 1e-8),
    rk4 = list(method = "rk4", tol = 1e-8, fwd = 1e-8, fd = 1e-8, hmin = 0.005),
    dop54 = list(method = "dop54", tol = 1e-9, fwd = 1e-7, fd = 1e-7),
    vern65 = list(method = "vern65", tol = 1e-9, fwd = 1e-7, fd = 1e-7),
    ros4 = list(method = "ros4", tol = 1e-9, fwd = 1e-3, fd = 1e-8),
    sdirk43 = list(method = "sdirk43", tol = 1e-10, fwd = 1e-6, fd = 1e-8),
    radauiia5 = list(method = "radauiia5", tol = 1e-10, fwd = 1e-8, fd = 1e-8),
    lsoda = list(method = "lsoda", tol = 1e-9, fwd = 1e-6, fd = 1e-7),
    cvode = list(method = "cvode", tol = 1e-9, fwd = 1e-6, fd = 1e-7)
  )
  .extra <- function(cf) if (is.null(cf$hmin)) list() else list(hmin = cf$hmin)

  for (.mn in names(.models)) {
    .m <- .models[[.mn]]
    .pp <- .prep(.m)
    .fd <- .fdGrad(.m, .pp)
    for (.cn in names(.cfg)) {
      .cf <- .cfg[[.cn]]
      test_that(
        paste0("continuous adjoint: ", .mn, " on ", .cn, " matches forward sensitivities and finite differences"),
        {
          .r <- do.call(.seeded, c(list(.m, .pp, .cf$method, .cf$tol), .extra(.cf)))
          expect_equal(.r$ok, 1L)
          .g <- .r$grad
          .fw <- do.call(.fwdGrad, c(list(.m, .pp, .cf$method, .cf$tol), .extra(.cf)))
          expect_lt(.rel(.g, .fw), .cf$fwd)
          expect_lt(.rel(.g, .fd), .cf$fd)
        }
      )
    }
  }

  # the retrace plug-in (explicit Runge-Kutta forwards): the transpose of the forward's own steps
  .retraceCfg <- c("dop853", "rk4", "dop54", "vern65")
  test_that("retrace: explicit Runge-Kutta forwards agree with the generic walk to tolerance", {
    .m <- .models$tr
    .pp <- .prep(.m)
    for (.cn in .retraceCfg) {
      .cf <- .cfg[[.cn]]
      .rxContAdj(backward = "generic")
      .gg <- do.call(.seeded, c(list(.m, .pp, .cf$method, .cf$tol), .extra(.cf)))$grad
      .rxContAdj(backward = "retrace")
      .st <- .rxContAdj()
      expect_equal(.st[5], 2)
      .gr <- do.call(.seeded, c(list(.m, .pp, .cf$method, .cf$tol), .extra(.cf)))$grad
      expect_lt(.rel(.gr, .gg), 100 * .cf$tol)
    }
    .rxContAdj(backward = "retrace")
  })

  test_that("retrace: methods without a tableau take the generic walk and still work", {
    .m <- .models$oral
    .pp <- .prep(.m)
    .r <- .seeded(.m, .pp, "bs", 1e-9)
    expect_equal(.r$ok, 1L)
    expect_lt(.rel(.r$grad, .fdGrad(.m, .pp)), 1e-6)
  })

  test_that("continuous adjoint: 1 and 4 threads give identical gradients", {
    .m <- .models$tr
    .pp <- .prep(.m)
    for (.cn in c("dop853", "rk4", "dop54", "liblsoda", "ros4", "sdirk43", "radauiia5")) {
      .cf <- .cfg[[.cn]]
      .g1 <- .seeded(.m, .pp, .cf$method, .cf$tol, nsub = 8L, cores = 1L)$grad
      .g4 <- .seeded(.m, .pp, .cf$method, .cf$tol, nsub = 8L, cores = 4L)$grad
      .g4b <- .seeded(.m, .pp, .cf$method, .cf$tol, nsub = 8L, cores = 4L)$grad
      expect_true(all(is.finite(.g1)))
      expect_identical(.g1, .g4)
      expect_identical(.g4, .g4b)
    }
  })

  # keep / replay: a plain solve of the keep model is kept per subject and a seeded solve of the same inputs
  # takes its history from it instead of solving the forward again
  .kp <- function(what, m = NULL, n = 0L) {
    .Call(`_rxode2_rxAdjKeepR`, as.integer(what), if (is.null(m)) NULL else rxModelVars(m)$trans, as.integer(n))
  }
  # the same forward map without the adjoint output lines: a model another solve can replay from
  .fwdOnly <- function(pp) rxode2(paste(grep("^rx__adj", pp$x$text, value = TRUE, invert = TRUE), collapse = "\n"))
  .keepRun <- function(m, pp, keepModel, cf, nsub, cores = 1L, id = 0L) {
    .kp(1L, keepModel, nsub)
    if (id > 0L) {
      .kp(10L, keepModel, id)
      .kp(10L, pp$mod, id)
    }
    .kp(2L)
    .rxContAdj(1)
    do.call(
      rxSolve,
      c(
        list(keepModel, m$prm, .evOf(m, nsub), method = cf$method, atol = cf$tol, rtol = cf$tol, cores = 1L),
        .extra(cf)
      )
    )
    .rxContAdj(0)
    do.call(.seeded, c(list(m, pp, cf$method, cf$tol, nsub = nsub, cores = cores), .extra(cf)))
  }
  test_that("continuous adjoint: a forward-map id ignores output lines and names", {
    .pp <- .prep(.models$tr)
    .fo <- .fwdOnly(.pp)
    .id <- .rxAdjointFwdId(.pp$mod)
    expect_true(.id > 0L)
    expect_equal(.rxAdjointFwdId(.fo), .id)
    expect_false(.rxAdjointFwdId(.prep(.models$oral)$mod) == .id)
    expect_equal(.rxAdjointFwdId(rxode2("if (t > 1) { d/dt(a) = -a } else { d/dt(a) = -2*a }")), 0L)
    # covariate interpolation is part of the forward map
    expect_false(
      .rxAdjointFwdId(rxode2("locf(k)\nd/dt(x) = p*k*x")) == .rxAdjointFwdId(rxode2("linear(k)\nd/dt(x) = p*k*x"))
    )
    # the order of initial conditions that read each other, and the covariate interpolation, are part of the map
    .ic <- "d/dt(x) = -k*x\nd/dt(y) = -y\n"
    expect_false(
      .rxAdjointFwdId(rxode2(paste0(.ic, "x(0) = p\ny(0) = 1 + x"))) ==
        .rxAdjointFwdId(rxode2(paste0(.ic, "y(0) = 1 + x\nx(0) = p")))
    )
    expect_false(
      .rxAdjointFwdId(rxode2("locf(WT)\nd/dt(x) = -k*WT*x")) == .rxAdjointFwdId(rxode2("nocb(WT)\nd/dt(x) = -k*WT*x"))
    )
    # an assignment the id does not read (mtime()) gives no id: its value would not count
    expect_equal(.rxAdjointFwdId(rxode2("mtime(t1) = 5\nd/dt(a) = -ka * a * (1 + (t >= t1))")), 0L)
    # Jacobian rows of the leading states number their columns as a model of those states alone
    .lead <- paste(
      "d/dt(depot) = -ka * depot",
      "d/dt(central) = ka * depot - cl * central",
      "df(central)/dy(depot) = ka",
      "df(central)/dy(cl) = -central",
      sep = "\n"
    )
    .id2 <- .rxAdjointFwdId(rxode2(.lead))
    expect_true(.id2 > 0L)
    expect_equal(.rxAdjointFwdId(rxode2(paste0(.lead, "\nd/dt(peri) = central - peri")), nLead = 2L), .id2)
  })
  test_that("continuous adjoint: an NA mode leaves the setting unchanged", {
    .old <- .rxContAdj(0)
    on.exit(.rxContAdj(.old[1]), add = TRUE)
    .rxContAdj(NA_integer_)
    expect_equal(.rxContAdj()[1], 0)
  })
  test_that("continuous adjoint: nLead keys the Jacobian lines like the smaller model", {
    .jac <- "df(b)/dy(a) = ka\ndf(a)/dy(ka) = -a"
    .small <- rxode2(paste0("d/dt(a) = -ka*a\nd/dt(b) = ka*a - k*b\n", .jac))
    .big <- rxode2(paste0(
      "d/dt(a) = -ka*a\nd/dt(b) = ka*a - k*b\nd/dt(sa) = -ka*sa\nd/dt(sb) = ka*sa - k*sb\n",
      .jac
    ))
    expect_true(.rxAdjointFwdId(.small) > 0L)
    expect_equal(.rxAdjointFwdId(.big, nLead = 2L), .rxAdjointFwdId(.small))
  })
  test_that("continuous adjoint: an armed keep store leaves a linCmt() model's plain solve alone", {
    .lm <- rxode2("cl = 1; v = 10; ka = 1; d/dt(eff) = linCmt() - eff")
    .lev <- et(amt = 100) |> et(seq(0.5, 12, by = 0.5))
    .r0 <- rxSolve(.lm, .lev, method = "dop853")
    on.exit(
      {
        .rxContAdj(0)
        .kp(0L)
      },
      add = TRUE
    )
    .kp(1L, .lm, 1L)
    .rxContAdj(1)
    .r1 <- rxSolve(.lm, .lev, method = "dop853")
    expect_equal(.r1$eff, .r0$eff)
  })
  for (.cn in c("dop853", "liblsoda", "rk4")) {
    test_that(paste0("continuous adjoint: keep / replay on ", .cn, " reproduces the gradient"), {
      .m <- .models$tr
      .pp <- .prep(.m)
      .cf <- .cfg[[.cn]]
      on.exit(.kp(0L), add = TRUE)
      .ref <- do.call(.seeded, c(list(.m, .pp, .cf$method, .cf$tol, nsub = 4L), .extra(.cf)))$grad
      # the plain solve of the seeded model itself: its history is the seeded solve's, replayed bitwise
      .r <- .keepRun(.m, .pp, .pp$mod, .cf, 4L)
      .st <- .kp(2L)
      expect_gt(.st[1], 0)
      expect_equal(.st[2:3], c(4, 0))
      expect_identical(.r$grad, .ref)
      # a model with the same forward map, kept under its id
      .kp(0L)
      .r <- .keepRun(.m, .pp, .fwdOnly(.pp), .cf, 4L, id = .rxAdjointFwdId(.pp$mod))
      expect_equal(.kp(2L)[2:3], c(4, 0))
      expect_lt(.rel(.r$grad, .ref), 1e-8)
      # another parameter vector does not match the kept solve: solved, not replayed
      .m2 <- .m
      .m2$prm[1] <- .m2$prm[1] + 0.01
      .r2 <- do.call(.seeded, c(list(.m2, .pp, .cf$method, .cf$tol, nsub = 4L), .extra(.cf)))
      expect_true(all(.r2$ok == 1L))
      expect_equal(.kp(2L)[2:3], c(4, 4))
      .kp(0L)
      expect_equal(.kp(2L)[1], 0)
    })
  }
  test_that("continuous adjoint: a kept solve under other inits= or solver options is not replayed", {
    .m <- .models$tr
    .pp <- .prep(.m)
    on.exit(.kp(0L), add = TRUE)
    for (.cn in c("dop853", "liblsoda")) {
      .cf <- .cfg[[.cn]]
      .ref <- do.call(.seeded, c(list(.m, .pp, .cf$method, .cf$tol, nsub = 2L), .extra(.cf)))$grad
      for (.o in list(list(inits = c(depot = 0, central = 50)), list(minSS = 20L))) {
        .kp(1L, .pp$mod, 2L)
        .kp(2L)
        .rxContAdj(1)
        do.call(
          rxSolve,
          c(
            list(.pp$mod, .m$prm, .evOf(.m, 2L), method = .cf$method, atol = .cf$tol, rtol = .cf$tol, cores = 1L),
            .extra(.cf),
            .o
          )
        )
        .rxContAdj(0)
        .r <- do.call(.seeded, c(list(.m, .pp, .cf$method, .cf$tol, nsub = 2L), .extra(.cf)))
        expect_equal(.kp(2L)[2:3], c(0, 2))
        expect_identical(.r$grad, .ref)
        .kp(0L)
      }
    }
  })

  test_that("continuous adjoint: a plain solve is identical with the keep store armed", {
    .m <- .models$tr
    .plain <- rxode2(.m$txt)
    on.exit(.kp(0L), add = TRUE)
    for (.cn in c("dop853", "liblsoda", "rk4")) {
      .cf <- .cfg[[.cn]]
      .solve <- function() {
        as.data.frame(do.call(
          rxSolve,
          c(
            list(.plain, .m$prm, .evOf(.m, 3L), method = .cf$method, atol = .cf$tol, rtol = .cf$tol, cores = 1L),
            .extra(.cf)
          )
        ))
      }
      .a <- .solve()
      .kp(1L, .plain, 3L)
      .kp(2L)
      .rxContAdj(1)
      .b <- .solve()
      .rxContAdj(0)
      .kp(0L)
      expect_identical(.a, .b)
    }
  })

  test_that("continuous adjoint: replayed gradients are identical for 1 and 4 threads", {
    .m <- .models$tr
    .pp <- .prep(.m)
    on.exit(.kp(0L), add = TRUE)
    .cf <- .cfg$dop853
    .g1 <- .keepRun(.m, .pp, .pp$mod, .cf, 8L, cores = 1L)$grad
    .g4 <- .seeded(.m, .pp, .cf$method, .cf$tol, nsub = 8L, cores = 4L)$grad
    expect_identical(.g1, .g4)
    expect_equal(.kp(2L)[2], 16)
  })

  # a stiff model (effect compartment with a fast equilibration): LSODA switches to BDF, so the backward
  # marches the BDF runs with the linearly implicit step
  .stiff <- list(
    txt = paste0(
      "d/dt(central) = -exp(lcl - lv)*central\n",
      "d/dt(eff) = exp(lke0)*(central/exp(lv) - eff)\n",
      "d/dt(res) = exp(lkr)*eff - exp(lkd)*res"
    ),
    cs = c("lcl", "lv", "lke0", "lkr", "lkd"),
    prm = c(lcl = log(3), lv = log(30), lke0 = log(2000), lkr = log(0.5), lkd = log(0.3)),
    dose = "central",
    amt = 300,
    obs = c(0.5, 1, 2, 4, 8, 12, 24)
  )
  test_that("continuous adjoint: a stiff liblsoda forward is reversed by the implicit step", {
    .pp <- .prep(.stiff)
    .r <- .seeded(.stiff, .pp, "liblsoda", 1e-9)
    expect_equal(.r$ok, 1L)
    expect_lt(.rel(.r$grad, .fwdGrad(.stiff, .pp, "liblsoda", 1e-9)), 1e-4)
    expect_lt(.rel(.r$grad, .fdGrad(.stiff, .pp)), 1e-5)
    .g1 <- .seeded(.stiff, .pp, "liblsoda", 1e-9, nsub = 8L, cores = 1L)$grad
    .g4 <- .seeded(.stiff, .pp, "liblsoda", 1e-9, nsub = 8L, cores = 4L)$grad
    expect_identical(.g1, .g4)
  })

  # a BDF run whose costate is autonomous and linear: the ROS3P error estimate vanishes there, so the step is
  # also bounded by the forward's steps
  test_that("continuous adjoint: an autonomous linear costate over a BDF run stays accurate", {
    .al <- list(
      txt = "d/dt(y) = exp(lk0) - 0.5*y\nd/dt(s) = 2000*(y - s)",
      cs = "lk0",
      prm = c(lk0 = log(5)),
      dose = "y",
      amt = 1,
      obs = c(4, 8, 20)
    )
    .pp <- .prep(.al)
    .r <- .seeded(.al, .pp, "liblsoda", 1e-9)
    expect_equal(.r$ok, 1L)
    expect_lt(.rel(.r$grad, .fwdGrad(.al, .pp, "liblsoda", 1e-11)), 1e-4)
  })

  test_that("continuous adjoint: a stiff liblsoda replay keeps the method of each step", {
    .pp <- .prep(.stiff)
    .cf <- .cfg$liblsoda
    on.exit(.kp(0L), add = TRUE)
    .cf$tol <- 1e-9
    .ref <- .seeded(.stiff, .pp, "liblsoda", 1e-9, nsub = 3L)$grad
    .r <- .keepRun(.stiff, .pp, .pp$mod, .cf, 3L)
    expect_equal(.kp(2L)[2:3], c(3, 0))
    expect_identical(.r$grad, .ref)
  })

  test_that("continuous adjoint: a decline gives one message and no gradient", {
    .m <- .models$oral
    .pp <- .prep(.m)
    # turning a compartment off is not a jump the engine differentiates
    .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(time = 3, cmt = "-depot") |> et(.m$obs))
    .ev$id <- 1L
    .msgs <- character(0)
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .nb <- 2L
    .out2 <- capture.output(
      .out <- capture.output(
        .r <- withCallingHandlers(
          .rxAdjointSeeded(
            .pp$mod,
            .m$prm,
            .ev,
            matrix(1, length(.m$obs), .nb),
            .pp$x$np,
            method = "dop853",
            vjp = .pp$vjp,
            atol = 1e-8,
            rtol = 1e-8
          ),
          warning = function(w) {
            .msgs <<- c(.msgs, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        ),
        type = "output"
      ),
      type = "message"
    )
    .msgs <- c(.msgs, .out, .out2)
    expect_equal(.r$ok, 0L)
    expect_equal(sum(grepl("continuous adjoint", .msgs)), 1L)
  })

  test_that("continuous adjoint: a solver without a step history declines with one message", {
    .m <- .models$oral
    .pp <- .prep(.m)
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    # ab and indLin report no accepted steps; sem and sb3a (symplectic) report only their coordinate half; ros6 and iiic6
    # take steps too long for the Hermite history of a stiff rate (radauiia5 has its own retrace record)
    for (.meth in c("ab", "sem", "sb3a", "ros6", "iiic6")) {
      .msgs <- character(0)
      .out2 <- capture.output(
        .out <- capture.output(
          .r <- withCallingHandlers(
            .rxAdjointSeeded(
              .pp$mod,
              .m$prm,
              .evOf(.m),
              matrix(1, length(.m$obs), 2L),
              .pp$x$np,
              method = .meth,
              vjp = .pp$vjp
            ),
            warning = function(w) {
              .msgs <<- c(.msgs, conditionMessage(w))
              invokeRestart("muffleWarning")
            }
          ),
          type = "output"
        ),
        type = "message"
      )
      .msgs <- c(.msgs, .out, .out2)
      expect_equal(.r$ok, 0L, info = .meth)
      expect_equal(sum(grepl("records no step history", .msgs)), 1L, info = .meth)
    }
  })

  test_that("continuous adjoint: off by default, the expansion is solved forward only", {
    expect_equal(.rxContAdj()[1], 0)
    .m <- .models$oral
    .pp <- .prep(.m)
    .r <- .rxAdjointSeeded(
      .pp$mod,
      .m$prm,
      .evOf(.m),
      matrix(1, length(.m$obs), 2L),
      .pp$x$np,
      method = "dop853",
      vjp = .pp$vjp
    )
    expect_equal(.r$ok, 0L)
  })

  for (.meth in c("dop853", "liblsoda")) {
    test_that(
      paste("continuous adjoint: the cover sets of one pass share one march and agree with their own sweeps,", .meth),
      {
        skip_on_cran()
        .m <- .models$tr
        .pp <- .prep(.m)
        .nb <- length(.pp$states)
        .ns <- 3L
        .sets <- lapply(1:3, function(k) .cover(.m, .nb, .ns, seed = 10 + k))
        .run <- function(passes, cores = 1L) {
          .rxContAdj(1)
          on.exit(.rxContAdj(0))
          .rxAdjointSeeded(
            .pp$mod,
            .m$prm,
            .evOf(.m, .ns),
            NULL,
            .pp$x$np,
            method = .meth,
            vjp = .pp$vjp,
            atol = 1e-10,
            rtol = 1e-10,
            cores = cores,
            passes = passes
          )$grad[[1]]
        }
        .one <- lapply(.sets, function(s) .run(list(list(s)))[[1]])
        .all <- .run(list(.sets))
        # one set alone is the single march; three share one march and its step control: the march's tolerance
        # (liblsoda: the mirror's decoupled march over the Adams run, the costate rows at decTol times the tolerance)
        for (.k in 1:3) {
          expect_equal(.all[[.k]], .one[[.k]], tolerance = if (.meth == "liblsoda") 1e-5 else 1e-7, info = .k)
        }
        expect_identical(.run(list(.sets), cores = 4L), .all)
        # the kernel of the three-column text (one call per stage) is the same companion
        .xk <- .rxAdjointExpand(.m$txt, .m$cs, slots = FALSE, vjp = TRUE, jac = FALSE, vjpCols = 3L)
        skip_if_not_installed("symengine")
        .kk <- .rxAdjointKernels(.pp$mod, list(leanK = list(text = .xk$vjpKText)))$leanK
        skip_if(is.null(.kk), "no kernel library")
        .un <- .rxAdjointRegister(kernels = list(leanK = .kk))
        on.exit(.un())
        .allK <- .run(list(.sets))
        for (.k in 1:3) {
          expect_equal(.allK[[.k]], .all[[.k]], tolerance = if (.meth == "liblsoda") 1e-8 else 1e-10, info = .k)
        }
        expect_identical(.run(list(.sets), cores = 4L), .allK)
      }
    )
  }

  test_that("continuous adjoint: the cover sets of one pass share one march and agree with their own sweeps", {
    skip_on_cran()
    .m <- .models$tr
    .pp <- .prep(.m)
    .nb <- length(.pp$states)
    .ns <- 3L
    .sets <- lapply(1:3, function(k) .cover(.m, .nb, .ns, seed = 10 + k))
    .run <- function(passes, cores = 1L) {
      .rxContAdj(1)
      on.exit(.rxContAdj(0))
      .rxAdjointSeeded(
        .pp$mod,
        .m$prm,
        .evOf(.m, .ns),
        NULL,
        .pp$x$np,
        method = "dop853",
        vjp = .pp$vjp,
        atol = 1e-10,
        rtol = 1e-10,
        cores = cores,
        passes = passes
      )$grad[[1]]
    }
    .one <- lapply(.sets, function(s) .run(list(list(s)))[[1]])
    .all <- .run(list(.sets))
    # one set alone is the single march; three share one march and its step control: the march's tolerance
    for (.k in 1:3) {
      expect_equal(.all[[.k]], .one[[.k]], tolerance = 1e-7, info = .k)
    }
    expect_identical(.run(list(.sets), cores = 4L), .all)
    # the kernel of the three-column text (one call per stage) is the same companion
    .xk <- .rxAdjointExpand(.m$txt, .m$cs, slots = FALSE, vjp = TRUE, jac = FALSE, vjpCols = 3L)
    skip_if_not_installed("symengine")
    .kk <- .rxAdjointKernels(.pp$mod, list(leanK = list(text = .xk$vjpKText)))$leanK
    skip_if(is.null(.kk), "no kernel library")
    .un <- .rxAdjointRegister(kernels = list(leanK = .kk))
    on.exit(.un())
    .allK <- .run(list(.sets))
    for (.k in 1:3) {
      expect_equal(.allK[[.k]], .all[[.k]], tolerance = 1e-10, info = .k)
    }
    expect_identical(.run(list(.sets), cores = 4L), .allK)
  })

  # the implicit-RK retrace records its stage states in the forward's own step routine and takes every cover set of a pass
  # through the same stage matrices: the sets of one pass agree with their own sweeps to roundoff, 1 and 4 threads are identical
  for (.meth in c("sdirk43", "radauiia5")) {
    test_that(paste0("retrace: the cover sets of one pass on ", .meth, " agree with their own sweeps"), {
      .m <- .models$mm
      .pp <- .prep(.m)
      .nb <- length(.pp$states)
      .ns <- 3L
      .sets <- lapply(1:3, function(k) .cover(.m, .nb, .ns, seed = 10 + k))
      .run <- function(passes, cores = 1L) {
        .rxContAdj(1)
        on.exit(.rxContAdj(0))
        .rxAdjointSeeded(
          .pp$mod,
          .m$prm,
          .evOf(.m, .ns),
          NULL,
          .pp$x$np,
          method = .meth,
          vjp = .pp$vjp,
          atol = 1e-10,
          rtol = 1e-10,
          cores = cores,
          passes = passes
        )$grad[[1]]
      }
      .one <- lapply(.sets, function(s) .run(list(list(s)))[[1]])
      .all <- .run(list(.sets))
      for (.k in 1:3) {
        expect_equal(.all[[.k]], .one[[.k]], tolerance = 1e-10, info = .k)
      }
      expect_identical(.run(list(.sets), cores = 4L), .all)
    })
  }

  test_that("continuous adjoint: only the initial condition swept, constant coefficients (the VJP body is constants)", {
    # the swept parameter enters through a(0) only (a modeled f() declines here): the VJP companion is a
    # constant-coefficient system, which rxOptExpr() once turned from (1)*a into -a (optExpression = TRUE)
    .mods <- c(
      "d/dt(a) = -a\nd/dt(b) = a - b\nd/dt(c) = b - 0.5*c",
      "d/dt(a) = -2*a\nd/dt(b) = 2*a - 1*b\nd/dt(c) = 1*b - 0.5*c",
      "d/dt(a) = -a*a\nd/dt(b) = a*b - b/(1+a)\nd/dt(c) = b - 0.5*c",
      "d/dt(a) = -a/(1+a)\nd/dt(b) = a/(1+a) - 0.3*b\nd/dt(c) = 0.3*b - c",
      "d/dt(a) = (b - a)/2\nd/dt(b) = (a - b)/3 - 0.1*b\nd/dt(c) = b",
      "d/dt(a) = -1*a + 1*b\nd/dt(b) = -1*b + 1*a*0.5\nd/dt(c) = (1)*a",
      "d/dt(a) = -a^2 + b\nd/dt(b) = -0.5*b + 1*a\nd/dt(c) = a*b",
      "d/dt(a) = b\nd/dt(b) = -9*a - 0.05*b\nd/dt(c) = a"
    )
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    for (.i in seq_along(.mods)) {
      .txt <- paste0("a(0) = exp(lF)\n", .mods[.i])
      .st <- rxStateOde(rxode2(.txt))
      .prm <- c(lF = log(0.8))
      .ev <- as.data.frame(et(amt = 1, cmt = "a") |> et(amt = 0.5, cmt = "a", time = 5) |> et(seq(1, 20, by = 1.7)))
      .ev$id <- 1L
      .x <- .rxAdjointExpand(.txt, "lF", slots = FALSE, vjp = TRUE, jac = FALSE)
      .mod <- rxode2(.x$text)
      set.seed(3)
      .cv <- matrix(rnorm(sum(.ev$evid == 0) * length(.st)), ncol = length(.st))
      .fd <- .adjFd(.txt, .ev, .prm, "lF")
      .ref <- sum(vapply(
        seq_along(.st),
        function(j) sum(.cv[, j] * .fd[[paste0("rx__sens_", .st[j], "_BY_lF__")]][seq_len(nrow(.cv))]),
        0
      ))
      for (.opt in c(TRUE, FALSE)) {
        .vj <- .rxAdjointVjpModel(.mod, .x$vjpText, optExpression = .opt)
        .r <- .rxAdjointSeeded(
          .mod,
          .prm,
          .ev,
          list(.cv),
          .x$np,
          method = "dop853",
          vjp = .vj,
          atol = 1e-10,
          rtol = 1e-10
        )
        expect_equal(.r$ok, 1L, info = paste(.i, .opt))
        expect_equal(as.numeric(.r$grad), .ref, tolerance = 1e-6, info = paste(.i, .opt))
      }
    }
  })

  # one-subject seeded continuous gradient and its finite-difference reference
  .seedOne <- function(txt, cs, prm, ev, cv, method = "dop853", ...) {
    .x <- .rxAdjointExpand(txt, cs, slots = FALSE, vjp = TRUE, jac = FALSE)
    .mod <- rxode2(.x$text)
    .vj <- .rxAdjointVjpModel(.mod, .x$vjpText)
    .rxContAdj(1)
    on.exit(.rxContAdj(0))
    .rxAdjointSeeded(.mod, prm, ev, list(cv), .x$np, method = method, vjp = .vj, ...)
  }
  .fdOne <- function(txt, cs, prm, ev, cv) {
    .st <- rxStateOde(rxode2(txt))
    .f <- .adjFd(txt, ev, prm, cs)
    vapply(
      cs,
      function(p) {
        sum(vapply(
          seq_along(.st),
          function(j) sum(cv[, j] * .f[[paste0("rx__sens_", .st[j], "_BY_", p, "__")]][seq_len(nrow(cv))]),
          0
        ))
      },
      0
    )
  }

  test_that("continuous adjoint: the initial condition at a reset reads the reset record's covariates", {
    .txt <- "x(0) = exp(lp) * WT\nd/dt(x) = -0.3*x"
    .ev <- data.frame(
      id = 1,
      time = c(0, 1, 2, 3, 4),
      evid = c(0, 0, 3, 0, 0),
      amt = 0,
      cmt = 1,
      WT = c(2, 2, 3, 3, 3)
    )
    .prm <- c(lp = log(1.5))
    .cv <- matrix(1, 4, 1)
    .r <- .seedOne(.txt, "lp", .prm, .ev, .cv)
    expect_equal(.r$ok, 1L)
    expect_equal(as.numeric(.r$grad), unname(.fdOne(.txt, "lp", .prm, .ev, .cv)), tolerance = 1e-6)
  })

  test_that("continuous adjoint: cvode with observations inside one step", {
    .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lk)*central"
    .prm <- c(lka = log(1.2), lk = log(0.2))
    .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(c(0.5, 0.51, 0.52, 1, 1.001, 1.002, 5, 5.01, 20)))
    .ev$id <- 1L
    .cv <- matrix(1, 9, 2)
    .r <- .seedOne(.txt, c("lka", "lk"), .prm, .ev, .cv, method = "cvode", atol = 1e-9, rtol = 1e-9)
    expect_equal(.r$ok, 1L)
    expect_equal(as.numeric(.r$grad), unname(.fdOne(.txt, c("lka", "lk"), .prm, .ev, .cv)), tolerance = 1e-6)
  })

  test_that("continuous adjoint: lsoda recording keeps the interval's maxsteps limit", {
    .txt <- "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lk)*central"
    .ev <- as.data.frame(et(amt = 100, cmt = "depot") |> et(c(1, 5, 20)))
    .ev$id <- 1L
    # as the plain solve: excess work fails the subject
    expect_error(
      suppressWarnings(.seedOne(
        .txt,
        c("lka", "lk"),
        c(lka = log(1.2), lk = log(0.2)),
        .ev,
        matrix(1, 3, 2),
        method = "lsoda",
        maxsteps = 3
      )),
      "could not solve"
    )
  })

  test_that("continuous adjoint: a compartment turn-off declines", {
    .ev <- data.frame(id = 1, time = c(0, 1, 2, 3), evid = c(0, 2, 1, 0), amt = c(0, 0, 10, 0), cmt = c(1, -1, 1, 1))
    .msg <- capture.output(
      .r <- suppressWarnings(.seedOne("x(0) = exp(lp)\nd/dt(x) = 0", "lp", c(lp = 0), .ev, matrix(1, 2, 1))),
      type = "message"
    )
    expect_equal(.r$ok, 0L)
  })
})
