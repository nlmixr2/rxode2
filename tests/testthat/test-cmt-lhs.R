rxTest({
  # Each model differs in a constant: models that differ only in a cmt() that
  # keeps the compartment order share one compiled model.

  test_that("a constant assigned to a cmt() variable is computed, in either order", {
    ev <- et(amt = 100, cmt = "central") |> et(c(0, 1, 2))
    for (.c in list(
      # the derivative reads cp after its assignment (cp/cp == 1)
      list(code = "k <- 0.1\ncp <- 5\nd/dt(central) <- -k*central*cp/5\ncmt(cp)\ny <- cp", cp = 5),
      list(code = "k <- 0.1\nd/dt(central) <- -k*central\ncmt(cp)\ncp <- 6\ny <- cp", cp = 6)
    )) {
      m <- rxode2(.c$code)
      mv <- rxModelVars(m)
      expect_identical(mv$stateExtra, "cp")
      expect_identical(mv$lhs, c("cp", "y"))
      # cp is assigned in the model, not a parameter with a default value
      expect_identical(mv$params, "k")
      expect_identical(mv$ini, c(k = 0.1))
      s <- as.data.frame(rxSolve(m, ev, rtol = 1e-10, atol = 1e-12))
      expect_identical(s$cp, rep(.c$cp, 3))
      expect_identical(s$y, rep(.c$cp, 3))
      expect_equal(s$central, 100 * exp(-0.1 * c(0, 1, 2)), tolerance = 1e-8)
    }
  })

  test_that("a suppressed constant declared with cmt() is computed, in either order", {
    ev <- et(c(0, 1, 2))
    for (.c in list(
      list(code = "d/dt(central) <- -k*central\ncp ~ 31\ncmt(cp)\ny <- cp", cp = 31),
      list(code = "d/dt(central) <- -k*central\ncmt(cp)\ncp ~ 32\ny <- cp", cp = 32)
    )) {
      m <- rxode2(.c$code)
      mv <- rxModelVars(m)
      expect_identical(mv$stateExtra, "cp")
      expect_identical(mv$lhs, "y")
      expect_identical(mv$params, "k")
      expect_identical(mv$ini, setNames(numeric(0), character(0)))
      s <- as.data.frame(rxSolve(m, c(k = 0.1), ev))
      expect_identical(s$y, rep(.c$cp, 3))
    }
  })

  test_that("rxModelVars()$ini keeps its names next to a cmt() constant", {
    ev <- et(c(0, 1, 2))
    # a parameter default and the built-in pi
    m <- rxode2("kk <- 0.3\ncp <- 15\nd/dt(central) <- -kk*central*pi/pi\ncmt(cp)\ny <- cp + kk")
    expect_identical(rxModelVars(m)$ini, c(kk = 0.3, pi = pi))
    expect_identical(as.data.frame(rxSolve(m, ev))$y, rep(15.3, 3))
    # a model that gives pi a value does not get the built-in one
    m <- rxode2("pi <- 3\ncp <- 14\nd/dt(central) <- -k*central*pi/3\ncmt(cp)\ny <- cp")
    expect_identical(rxModelVars(m)$ini, c(pi = 3))
    expect_identical(as.data.frame(rxSolve(m, c(k = 0.1), ev))$y, rep(14, 3))
  })

  test_that("a constant reassigned before cmt() keeps the reassignment", {
    ev <- et(c(0, 1, 2))
    m <- rxode2("d/dt(central) <- -k*central\ncp <- 7\nif (t > 1) cp <- 8\ncmt(cp)\ny <- cp")
    expect_identical(rxModelVars(m)$ini, setNames(numeric(0), character(0)))
    s <- as.data.frame(rxSolve(m, c(k = 0.1), ev))
    expect_identical(s$cp, c(7, 7, 8))
    expect_identical(s$y, c(7, 7, 8))
    m <- rxode2("d/dt(central) <- -k*central\ncp <- 9\ncp <- cp + 1\ncmt(cp)\ny <- cp")
    expect_identical(rxModelVars(m)$ini, setNames(numeric(0), character(0)))
    s <- as.data.frame(rxSolve(m, c(k = 0.1), ev))
    expect_identical(s$cp, c(10, 10, 10))
    expect_identical(s$y, c(10, 10, 10))
  })

  test_that("an x(0) is the compartment's initial value whether cmt() comes before or after it", {
    ev <- et(c(0, 1, 2))
    for (.c in list(
      list(code = "k <- 0.1\nx(0) <- 50\ncmt(x)\nd/dt(x) <- -k*x", x0 = 50),
      list(code = "k <- 0.1\nd/dt(x) <- -k*x\nx(0) <- 60\ncmt(x)", x0 = 60),
      list(code = "k <- 0.1\nd/dt(x) <- -k*x\ncmt(x)\nx(0) <- 70", x0 = 70),
      list(code = "k <- 0.1\ncmt(x)\nx(0) <- 80\nd/dt(x) <- -k*x", x0 = 80)
    )) {
      m <- rxode2(.c$code)
      expect_identical(rxModelVars(m)$ini, c(k = 0.1, x = .c$x0))
      s <- as.data.frame(rxSolve(m, ev, rtol = 1e-10, atol = 1e-12))
      expect_equal(s$x, .c$x0 * exp(-0.1 * c(0, 1, 2)), tolerance = 1e-8)
    }
  })

  test_that("an x(0) of an assigned cmt() variable is refused, in any order", {
    .err <- function(code) {
      .out <- capture.output(expect_error(rxode2(code), "syntax errors"))
      expect_match(paste(.out, collapse = "\n"), "'cp(0)' present, but d/dt(cp) not defined", fixed = TRUE)
    }
    .h <- "d/dt(central) <- -k*central\n"
    # the cp(0) after the cmt() was emitted as cp = 3, replacing central/10
    .err(paste0(.h, "cp <- central/10\ncmt(cp)\ncp(0) <- 3"))
    .err(paste0(.h, "cp <- 5\ncmt(cp)\ncp(0) <- 3"))
    .err(paste0(.h, "cmt(cp)\ncp <- central/10\ncp(0) <- 3"))
    .err(paste0(.h, "cp(0) <- 3\ncp <- central/10\ncmt(cp)"))
  })

  test_that("a state with a d/dt() in each branch of an if/else is accepted", {
    # the second d/dt(x) is a d/dt() of an existing compartment, which is
    # checked for an assignment
    m <- rxode2("k <- 0.1\nx(0) <- 40\nif (t > 1) {\n  d/dt(x) <- -k*x\n} else {\n  d/dt(x) <- -2*k*x\n}")
    expect_identical(rxModelVars(m)$state, "x")
    expect_identical(rxModelVars(m)$ini, c(k = 0.1, x = 40))
    s <- as.data.frame(rxSolve(m, et(c(0, 1, 2)), rtol = 1e-10, atol = 1e-12))
    expect_equal(s$x, 40 * exp(-c(0, 0.2, 0.3)), tolerance = 1e-8)
  })

  test_that("d/dt() of a variable assigned and declared with cmt() is refused, in any order", {
    # the parser prints the reason and raises "syntax errors"
    .err <- function(code) {
      .out <- capture.output(expect_error(rxode2(code), "syntax errors"))
      expect_match(paste(.out, collapse = "\n"), "cannot assign state variable cp;", fixed = TRUE)
    }
    .h <- "d/dt(central) <- -k*central\n"
    .err(paste0(.h, "cp <- central/v\ncmt(cp)\nd/dt(cp) <- ka*central"))
    .err(paste0(.h, "cmt(cp)\ncp <- central/v\nd/dt(cp) <- ka*central"))
    .err(paste0(.h, "cp <- 5\ncmt(cp)\nd/dt(cp) <- ka*central"))
    .err(paste0(.h, "cmt(cp)\ncp <- 5\nd/dt(cp) <- ka*central"))
    .err(paste0(.h, "cp <- 5\nif (t > 1) cp <- 6\ncmt(cp)\nd/dt(cp) <- ka*central"))
    # a compartment property declares the compartment as cmt() does
    .err(paste0(.h, "f(cp) <- 0.5\ncp <- central/v\nd/dt(cp) <- ka*central"))
    for (.p in c("alag", "rate", "dur")) {
      .err(paste0(.h, .p, "(cp) <- 0.5\ncp <- central/v\nd/dt(cp) <- ka*central"))
    }
    # as without cmt()
    .err(paste0(.h, "cp <- central/v\nd/dt(cp) <- ka*central"))
    .err(paste0(.h, "cp <- 5\nd/dt(cp) <- ka*central"))
  })

  test_that("a suppressed `~` assignment to a state is refused as `<-` is, in any order", {
    # later reads of a `~`-assigned state would see the assignment, not the state
    .msg <- function(code) {
      .out <- capture.output(expect_error(rxode2(code), "syntax errors"))
      .e <- grep("annot assign state variable cp", .out, value = TRUE)
      expect_length(.e, 1L)
      sub("^:[0-9]+: |^:ERR: ", "", .e)
    }
    .h <- "d/dt(central) <- -k*central\n"
    .first <- "cannot assign state variable cp; For initial condition assignment use 'cp(0) = #'.:"
    for (.op in c("~", "<-")) {
      # the assignment before the d/dt(), with or without cmt()
      expect_identical(.msg(paste0(.h, "cp ", .op, " central/v\nd/dt(cp) <- ka*central")), .first)
      expect_identical(.msg(paste0(.h, "cp ", .op, " 5\nd/dt(cp) <- ka*central")), .first)
      expect_identical(.msg(paste0(.h, "cp ", .op, " central/v\ncmt(cp)\nd/dt(cp) <- ka*central")), .first)
      expect_identical(.msg(paste0(.h, "cmt(cp)\ncp ", .op, " central/v\nd/dt(cp) <- ka*central")), .first)
      expect_identical(.msg(paste0(.h, "f(cp) <- 0.5\ncp ", .op, " central/v\nd/dt(cp) <- ka*central")), .first)
    }
    # the assignment after the d/dt(), with or without cmt(): the message the
    # parser gives an assignment to an existing state
    .after <- "Cannot assign state variable cp; For initial condition assigment use 'cp(0) =':"
    for (.op in c("~", "<-")) {
      expect_identical(.msg(paste0(.h, "d/dt(cp) <- ka*central\ncp ", .op, " central/v")), .after)
      expect_identical(.msg(paste0(.h, "d/dt(cp) <- ka*central\ncmt(cp)\ncp ", .op, " central/v")), .after)
    }
  })

  test_that("a suppressed `~` variable that x(0), f(), indLin() or a rate constant declares is refused", {
    # these declare the compartment through add_deState(), as a d/dt() does
    .why <- ":ERR: cannot assign state variable cp; For initial condition assignment use 'cp(0) = #'.:"
    .msg <- function(code) {
      .out <- capture.output(expect_error(rxode2(code), "syntax errors"))
      grep("cannot assign state variable cp", .out, value = TRUE)
    }
    .h <- "d/dt(central) <- -k*central\n"
    expect_identical(.msg(paste0(.h, "cp ~ central/v\ncp(0) <- 3\nd/dt(cp) <- ka*central")), .why)
    expect_identical(.msg(paste0(.h, "cp(0) <- 3\ncp ~ central/v\nd/dt(cp) <- ka*central")), .why)
    .m <- "matExp()\ncmt(depot)\ncmt(central)\nk_depot_central = ka\n"
    expect_identical(.msg(paste0(.m, "cp ~ central/v\nk_central_cp = ka")), .why)
    expect_identical(.msg(paste0(.m, "cp ~ central/v\nindLin(cp) <- 1.5")), .why)
    expect_identical(.msg(paste0(.m, "cp ~ central/v\nf(cp) <- 0.5\nk_central_cp = ka")), .why)
    expect_identical(.msg(paste0(.m, "cp ~ central/v\ncp(0) <- 3\nk_central_cp = ka")), .why)
  })

  test_that("a suppressed d/dt(x) ~ ... is still a state, in each branch of an if/else", {
    m <- rxode2("k <- 0.1\nx(0) <- 90\nif (t > 1) {\n  d/dt(x) ~ -k*x\n} else {\n  d/dt(x) ~ -2*k*x\n}\ny <- x")
    expect_identical(rxModelVars(m)$state, "x")
    expect_identical(rxModelVars(m)$state.ignore, 1L)
    s <- as.data.frame(rxSolve(m, et(c(0, 1, 2)), rtol = 1e-10, atol = 1e-12))
    expect_equal(s$y, 90 * exp(-c(0, 0.2, 0.3)), tolerance = 1e-8)
  })

  test_that("a suppressed `~` assignment to a variable that is not a state is computed", {
    ev <- et(amt = 100, cmt = "central") |> et(c(0, 1, 2))
    for (.c in list(
      list(code = "d/dt(central) <- -k*central\ncp ~ central/(2*v)\ny <- cp", extra = character(0), d = 2),
      list(code = "d/dt(central) <- -k*central\ncp ~ central/(3*v)\ncmt(cp)\ny <- cp", extra = "cp", d = 3)
    )) {
      m <- rxode2(.c$code)
      expect_identical(rxModelVars(m)$state, "central")
      expect_identical(rxModelVars(m)$stateExtra, .c$extra)
      expect_identical(rxModelVars(m)$lhs, "y")
      s <- as.data.frame(rxSolve(m, c(k = 0.1, v = 10), ev, rtol = 1e-10, atol = 1e-12))
      expect_equal(s$y, 100 * exp(-0.1 * c(0, 1, 2)) / (.c$d * 10), tolerance = 1e-8)
    }
  })
})
