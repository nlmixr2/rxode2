# Subject i gets a dose of 10 * i and a weight of 1 (2 for every third), so no
# two of the first few subjects share a concentration: a subject solved with
# another's inputs gives a different cp.
.paramsRowsData <- function(ids = c(11, 12, 13)) {
  .n <- length(ids)
  .wt <- 1 + (seq_len(.n) %% 3 == 0)
  .dose <- data.frame(id = ids, time = 0, evid = 1, amt = 10 * seq_len(.n), cmt = "central", wt = .wt)
  .obs <- data.frame(
    id = rep(ids, each = 2),
    time = rep(c(1, 2), .n),
    evid = 0,
    amt = 0,
    cmt = "central",
    wt = rep(.wt, each = 2)
  )
  .d <- rbind(.dose, .obs)
  .d[order(match(.d$id, ids), .d$time, -.d$evid), ]
}

.paramsRowsModel <- function() {
  rxode2({
    d / dt(central) <- -k * central
    cp <- central / (v * wt)
  })
}

# The model with a random effect on k, for omega = simulation
.paramsRowsEtaModel <- function() {
  rxode2({
    k <- kpop * exp(eta.k)
    d / dt(central) <- -k * central
    cp <- central / (v * wt)
  })
}

# The model as a ui with an eta, so rxSolve() simulates from its omega
.paramsRowsUi <- function() {
  ini({
    tk <- log(0.5)
    tv <- log(2)
    eta.k ~ 0.1
  })
  model({
    k <- exp(tk + eta.k)
    v <- exp(tv)
    d / dt(central) <- -k * central
    cp <- central / (v * wt)
  })
}

# Each subject solved on its own with the named parameter vector.
.paramsRowsPerId <- function(m, d, p) {
  .ret <- numeric(0)
  for (.id in unique(d$id)) {
    .ret <- c(.ret, as.data.frame(rxSolve(m, d[d$id == .id, ], params = p))$cp)
  }
  .ret
}

.paramsRowsErr <- function(expr) {
  tryCatch(
    {
      force(expr)
      NA_character_
    },
    error = conditionMessage
  )
}

.paramsRowsMsg <- function(id, subjects = c(11, 12, 13)) {
  paste0(
    "'params' has one row, for id ",
    id,
    ", but the data has ",
    length(subjects),
    " subjects\nsubjects: ",
    paste(subjects, collapse = ", "),
    "\n",
    "give one row per subject, or drop the id column to use the row for all"
  )
}

rxTest({
  test_that("a one-row params data frame or matrix is used for every subject", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    p <- c(k = 0.5, v = 2)
    .want <- .paramsRowsPerId(m, d, p)
    expect_equal(length(.want), 6L)
    expect_false(anyNA(.want))
    # the subjects differ, so a solve that gave every subject the first's
    # inputs would not match
    expect_true(all(abs(diff(.want[c(1, 3, 5)])) > 1))
    expect_identical(as.data.frame(rxSolve(m, d, params = p))$cp, .want)
    expect_identical(as.data.frame(rxSolve(m, d, params = data.frame(k = 0.5, v = 2)))$cp, .want)
    expect_identical(as.data.frame(rxSolve(m, d, params = cbind(k = 0.5, v = 2)))$cp, .want)
    # either argument order
    expect_identical(as.data.frame(rxSolve(m, data.frame(k = 0.5, v = 2), d))$cp, .want)
    expect_identical(as.data.frame(rxSolve(m, d, data.frame(k = 0.5, v = 2)))$cp, .want)
    # an unnamed matrix in the model's parameter order; the data's wt is used,
    # as it is over a named vector's
    expect_equal(rxModelVars(m)$params, c("k", "v", "wt"))
    expect_identical(as.data.frame(rxSolve(m, d, params = c(k = 0.5, v = 2, wt = 100)))$cp, .want)
    expect_identical(as.data.frame(rxSolve(m, d, params = matrix(c(0.5, 2, 100), 1)))$cp, .want)
    expect_identical(as.data.frame(rxSolve(m, d, params = data.frame(k = 0.5, v = 2), cores = 2))$cp, .want)
    # two subjects are recycled to as well
    .d2 <- .paramsRowsData(ids = c(11, 12))
    expect_identical(
      as.data.frame(rxSolve(m, .d2, params = data.frame(k = 0.5, v = 2)))$cp,
      .paramsRowsPerId(m, .d2, p)
    )
  })

  test_that("a one-row params is reported as one set, as a named vector is", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    sv <- rxSolve(m, d, params = c(k = 0.5, v = 2))
    sd <- rxSolve(m, d, params = data.frame(k = 0.5, v = 2))
    expect_equal(sd$params, data.frame(k = 0.5, v = 2))
    expect_equal(sd$params, sv$params)
    expect_equal(names(sd$counts), c("slvr", "dadt", "jac"))
    expect_equal(nrow(sd$counts), 3L)
    # and after .DollarNames() first
    sm <- rxSolve(m, d, params = cbind(k = 0.5, v = 2))
    expect_true("params" %in% utils::.DollarNames(sm, ""))
    expect_equal(sm$params, data.frame(k = 0.5, v = 2))
    expect_equal(names(sm$counts), c("slvr", "dadt", "jac"))
    expect_equal(nrow(sm$counts), 3L)
  })

  test_that("a multi-row params is reported with its id (and sim.id) columns", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    .p3 <- data.frame(k = c(0.5, 0.6, 0.7), v = 2)
    .p6 <- data.frame(k = seq(0.5, 1, by = 0.1), v = 2)
    # behind `$`
    sp <- rxSolve(m, d, params = .p3)
    expect_identical(names(sp$params), c("id", "k", "v"))
    expect_identical(as.character(sp$params$id), c("11", "12", "13"))
    expect_identical(names(sp$counts), c("id", "slvr", "dadt", "jac"))
    sp6 <- rxSolve(m, d, params = .p6)
    expect_identical(names(sp6$params), c("sim.id", "id", "k", "v"))
    expect_identical(sp6$params$sim.id, rep(1:2, each = 3))
    expect_identical(names(sp6$counts), c("sim.id", "id", "slvr", "dadt", "jac"))
    expect_identical(nrow(sp6$counts), 6L)
    # .DollarNames() first gives the same tables
    sm <- rxSolve(m, d, params = .p3)
    expect_true("params" %in% utils::.DollarNames(sm, ""))
    expect_identical(sm$params, sp$params)
    expect_identical(sm$counts, sp$counts)
    sm6 <- rxSolve(m, d, params = .p6)
    expect_true("params" %in% utils::.DollarNames(sm6, ""))
    expect_identical(sm6$params, sp6$params)
    expect_identical(sm6$counts, sp6$counts)
  })

  test_that("a one-row params with an id column refuses more subjects", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    expect_identical(.paramsRowsErr(rxSolve(m, d, params = data.frame(id = 12, k = 0.5, v = 2))), .paramsRowsMsg("12"))
    expect_identical(.paramsRowsErr(rxSolve(m, d, params = data.frame(ID = 2, k = 0.5, v = 2))), .paramsRowsMsg("2"))
    expect_identical(.paramsRowsErr(rxSolve(m, d, params = cbind(k = 0.5, Id = 7, v = 2))), .paramsRowsMsg("7"))
    expect_identical(.paramsRowsErr(rxSolve(m, d, params = data.frame(id = "a", k = 0.5, v = 2))), .paramsRowsMsg("a"))
    expect_identical(
      .paramsRowsErr(rxSolve(m, d, params = data.frame(id = factor("b"), k = 0.5, v = 2))),
      .paramsRowsMsg("b")
    )
    # either argument order
    expect_identical(.paramsRowsErr(rxSolve(m, data.frame(id = 12, k = 0.5, v = 2), d)), .paramsRowsMsg("12"))
    expect_identical(.paramsRowsErr(rxSolve(m, d, data.frame(id = 12, k = 0.5, v = 2))), .paramsRowsMsg("12"))
    # two subjects
    expect_identical(
      .paramsRowsErr(rxSolve(m, .paramsRowsData(ids = c(11, 12)), params = data.frame(id = 12, k = 0.5, v = 2))),
      .paramsRowsMsg("12", c(11, 12))
    )
    # the subjects are the data's labels, character or factor
    .dc <- .paramsRowsData(ids = c("a", "b", "c"))
    expect_identical(
      .paramsRowsErr(rxSolve(m, .dc, params = data.frame(id = "b", k = 0.5, v = 2))),
      .paramsRowsMsg("b", c("a", "b", "c"))
    )
    .df <- .dc
    .df$id <- factor(.df$id, levels = c("a", "b", "c"))
    expect_identical(
      .paramsRowsErr(rxSolve(m, .df, params = data.frame(id = "b", k = 0.5, v = 2))),
      .paramsRowsMsg("b", c("a", "b", "c"))
    )
    # the error leaves rxode2 able to solve
    expect_identical(
      as.data.frame(rxSolve(m, d, params = c(k = 0.5, v = 2)))$cp,
      .paramsRowsPerId(m, d, c(k = 0.5, v = 2))
    )
  })

  test_that("the refusal holds when the solve simulates from the row", {
    d <- .paramsRowsData()
    # a ui with an eta simulates its omega around the row
    expect_identical(
      .paramsRowsErr(rxSolve(.paramsRowsUi, d, params = data.frame(id = 12, tk = log(0.5), tv = log(2)))),
      .paramsRowsMsg("12")
    )
    # and so does a model given omega =
    expect_identical(
      .paramsRowsErr(rxSolve(
        .paramsRowsEtaModel(),
        d,
        params = data.frame(id = 12, kpop = 0.5, v = 2),
        omega = lotri::lotri(eta.k ~ 0.1)
      )),
      .paramsRowsMsg("12")
    )
  })

  test_that("a chunked solve checks the row against every subject", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    for (.cs in 1:2) {
      expect_identical(
        .paramsRowsErr(rxSolve(
          m,
          d,
          params = data.frame(id = 12, k = 0.5, v = 2),
          file = tempfile("pr"),
          chunkSize = .cs
        )),
        .paramsRowsMsg("12"),
        label = .cs
      )
    }
  })

  test_that("a chunked solve's $params has a row per subject for one shared row", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    .old <- options(rxode2.oom.backend = "rds")
    on.exit(options(.old), add = TRUE)
    .want <- data.frame(id = c(11, 12, 13), k = 0.5, v = 2)
    for (.p in list(
      c(k = 0.5, v = 2),
      data.frame(k = 0.5, v = 2),
      matrix(c(0.5, 2), 1, dimnames = list(NULL, c("k", "v")))
    )) {
      # chunks of 2 and 1 subjects used to give tables that would not rbind
      for (.cs in 1:2) {
        .s <- rxSolve(m, d, params = .p, file = tempfile("pr"), chunkSize = .cs)
        .pars <- as.data.frame(.s$params)
        .pars$id <- as.numeric(as.character(.pars$id))
        expect_equal(.pars, .want, label = paste(class(.p)[1], .cs))
      }
    }
  })

  test_that("a parallel chunked solve's $params has a row per subject for one shared row", {
    skip_if_not_installed("mirai")
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    .old <- options(rxode2.oom.backend = "rds")
    on.exit(options(.old), add = TRUE)
    .want <- data.frame(id = c(11, 12, 13), k = 0.5, v = 2)
    for (.p in list(c(k = 0.5, v = 2), data.frame(k = 0.5, v = 2))) {
      .s <- rxSolve(m, d, params = .p, file = tempfile("pr"), chunkSize = 2, parallel = 2)
      .pars <- as.data.frame(.s$params)
      .pars$id <- as.numeric(as.character(.pars$id))
      expect_equal(.pars, .want, label = class(.p)[1])
    }
  })

  test_that("the refusal lists the first ten subjects", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData(ids = 1:40)
    expect_identical(
      .paramsRowsErr(rxSolve(m, d, params = data.frame(id = 2, k = 0.5, v = 2))),
      paste0(
        "'params' has one row, for id 2, but the data has 40 subjects\n",
        "subjects: 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, ... (30 more)\n",
        "give one row per subject, or drop the id column to use the row for all"
      )
    )
  })

  test_that("a named vector of many parameters is one row of $params by either route", {
    .np <- 1500L
    .m <- rxode2(paste0("param(", paste0("p", seq_len(.np), collapse = ", "), ")\nd/dt(x) <- -p1 * x"))
    .p <- stats::setNames(seq_len(.np) / 1000, paste0("p", seq_len(.np)))
    .want <- as.data.frame(as.list(.p), check.names = FALSE)
    .s1 <- rxSolve(.m, et(0:2), params = .p, inits = c(x = 1))
    expect_identical(.s1$params, .want)
    .s2 <- rxSolve(.m, et(0:2), params = .p, inits = c(x = 1))
    expect_true("params" %in% utils::.DollarNames(.s2, ""))
    expect_identical(.s2$params, .want)
  })

  test_that("a multi-row params' $params fills the model's ini values by either route", {
    .m <- rxode2({
      k <- 0.3
      v <- 2
      d / dt(central) <- -k * central
      cp <- central / (v * wt)
    })
    d <- .paramsRowsData()
    .p <- data.frame(k = c(0.5, 0.6, 0.7))
    .s1 <- rxSolve(.m, d, params = .p)
    expect_identical(names(.s1$params), c("id", "k", "v"))
    expect_identical(.s1$params$k, .p$k)
    expect_identical(.s1$params$v, rep(2, 3))
    .s2 <- rxSolve(.m, d, params = .p)
    expect_true("params" %in% utils::.DollarNames(.s2, ""))
    expect_identical(.s2$params, .s1$params)
  })

  test_that("a solve builds $params, $counts and its event table only when they are used", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData()
    .p <- data.frame(k = c(0.5, 0.6, 0.7), v = 2)
    .built <- function(s) {
      .e <- attr(class(s), ".rxode2.env")
      vapply(c(".params.dat", "counts", ".et", ".injectedPars.raw"), exists, logical(1), envir = .e, inherits = FALSE)
    }
    .s <- rxSolve(m, d, params = .p)
    expect_identical(unname(.built(.s)), c(FALSE, FALSE, FALSE, FALSE))
    expect_identical(names(.s$counts), c("id", "slvr", "dadt", "jac"))
    expect_identical(unname(.built(.s)), c(FALSE, TRUE, FALSE, FALSE))
    .s <- rxSolve(m, d, params = .p)
    .dn <- utils::.DollarNames(.s, "")
    expect_true(all(c("params", "counts", "k", "add.dosing", "get.EventTable") %in% .dn))
    expect_identical(unname(.built(.s)), c(TRUE, FALSE, FALSE, FALSE))
    .s <- rxSolve(m, d, params = .p)
    expect_identical(.s$k, .p$k)
    expect_identical(unname(.built(.s)), c(TRUE, FALSE, FALSE, FALSE))
    .s <- rxSolve(m, d, params = .p)
    expect_true(is.function(.s$add.dosing))
    expect_identical(unname(.built(.s)), c(FALSE, FALSE, TRUE, FALSE))
    expect_identical(.s$counts, rxSolve(m, d, params = .p)$counts)
  })

  test_that("a model with no parameters has a 0 x 0 $params by either route", {
    .m <- rxode2("d/dt(x) <- -x")
    .s1 <- rxSolve(.m, et(0:2), inits = c(x = 1))
    expect_identical(dim(.s1$params), c(0L, 0L))
    .s2 <- rxSolve(.m, et(0:2), inits = c(x = 1))
    expect_true("params" %in% utils::.DollarNames(.s2, ""))
    expect_identical(.s2$params, .s1$params)
  })

  test_that("one subject takes its one row whatever its id", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData(ids = 11)
    .want <- .paramsRowsPerId(m, d, c(k = 0.5, v = 2))
    expect_identical(as.data.frame(rxSolve(m, d, params = data.frame(id = 5, k = 0.5, v = 2)))$cp, .want)
  })

  test_that("a multi-row params id column out of data order is warned about (#1520)", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData(ids = c(11, 12, 13, 14))
    .p <- data.frame(id = c(11, 12, 13, 14), k = c(1, 2, 3, 4) / 10, v = 2)
    .want <- as.data.frame(rxSolve(m, d, params = .p))$cp
    # ids in data order, as numbers, characters or a factor, give no warning
    expect_no_warning(rxSolve(m, d, params = .p))
    expect_no_warning(rxSolve(m, d, params = transform(.p, id = as.character(id))))
    expect_no_warning(rxSolve(m, d, params = transform(.p, id = factor(id))))
    expect_no_warning(rxSolve(m, d, params = as.matrix(.p)))
    expect_no_warning(rxSolve(m, d, params = .p[, -1]))
    # numeric ids compare by value
    .d5 <- .paramsRowsData(ids = c(1e5, 2e5))
    expect_no_warning(rxSolve(m, .d5, params = data.frame(id = c(1e5, 2e5), k = 0.5, v = 2)))
    expect_warning(rxSolve(m, .d5, params = data.frame(id = c(2e5, 1e5), k = 0.5, v = 2)), "row 1 has id 200000")
    # repeated per simulation
    expect_no_warning(rxSolve(m, d, params = rbind(.p, .p)))
    # out of order: warned, and still used by position
    .o <- .p
    .o$id <- c(13, 11, 14, 12)
    expect_warning(.s <- rxSolve(m, d, params = .o), "row 1 has id 13 but is used for subject 11")
    expect_identical(as.data.frame(.s)$cp, .want)
    expect_warning(rxSolve(m, d, params = as.matrix(.o)), "does not match the data's subjects")
    expect_warning(rxSolve(m, d, params = transform(.p, ID = id + 80, id = NULL)), "row 1 has id 91")
    expect_warning(rxSolve(m, d, params = rbind(.p, .o)), "row 5 has id 13")
    # warnIdSort = FALSE silences it
    expect_no_warning(.s <- rxSolve(m, d, params = .o, warnIdSort = FALSE))
    expect_identical(as.data.frame(.s)$cp, .want)
    # one-subject data is a population simulation, and is exempt
    expect_no_warning(rxSolve(m, .paramsRowsData(ids = 11), params = .o))
  })

  test_that("a chunked solve warns about a params id order once", {
    m <- .paramsRowsModel()
    d <- .paramsRowsData(ids = c(11, 12, 13, 14))
    .o <- data.frame(id = c(13, 11, 14, 12), k = c(1, 2, 3, 4) / 10, v = 2)
    .n <- 0L
    withCallingHandlers(
      rxSolve(m, d, params = .o, file = tempfile("pr"), chunkSize = 2),
      warning = function(w) {
        if (grepl("does not match the data's subjects", conditionMessage(w))) {
          .n <<- .n + 1L
        }
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(.n, 1L)
    expect_no_warning(rxSolve(m, d, params = .o, file = tempfile("pr"), chunkSize = 2, warnIdSort = FALSE))
  })

  test_that("a chunked solve gives each chunk its subjects' rows of a multi-row params", {
    m <- .paramsRowsModel()
    .old <- options(rxode2.oom.backend = "rds")
    on.exit(options(.old), add = TRUE)
    .key <- function(s) {
      .s <- as.data.frame(s)
      if (is.null(.s$sim.id)) {
        .s$sim.id <- 1L
      }
      .s$id <- as.character(.s$id)
      .s <- .s[order(.s$sim.id, match(.s$id, unique(.s$id)), .s$time), c("sim.id", "id", "time", "cp")]
      rownames(.s) <- NULL
      .s
    }
    for (.nid in 3:4) {
      d <- .paramsRowsData(ids = 10 + seq_len(.nid))
      .p <- data.frame(k = seq_len(.nid) / 10, v = 2)
      for (.pp in list(.p, rbind(.p, transform(.p, k = k * 2)))) {
        .want <- .key(rxSolve(m, d, params = .pp))
        for (.cs in 1:3) {
          expect_identical(
            .key(rxSolve(m, d, params = .pp, file = tempfile("pr"), chunkSize = .cs)),
            .want,
            label = paste(.nid, nrow(.pp), .cs)
          )
        }
      }
    }
  })
})
