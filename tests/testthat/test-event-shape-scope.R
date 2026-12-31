rxTest({
  # The installed event-sensitivity shape belongs to one model.  A caller that solves through ind_solve() without
  # resetting it (nlmixr2est's solve pools) can integrate another model while the shape stays installed; the shape's
  # jumps (a replace, a multiply, a compartment turned off) must not act on that model's compartments: for a plain
  # 10-state model they are the compartments a 2-state, 2-parameter shape reserves for tangents.
  .shapeShim <- function() {
    .inc <- system.file("include", package = "rxode2")
    skip_if(!file.exists(file.path(.inc, "rxode2.h")), "rxode2 headers not installed")
    .dir <- tempfile("shapesh")
    dir.create(.dir)
    .c <- file.path(.dir, "shapesh.c")
    .src <- c(
      "#include <rxode2.h>",
      "#include <pthread.h>",
      "typedef void (*t_ind_solve)(rx_solve *, unsigned int, t_dydt_liblsoda,",
      "  t_dydt_lsoda_dum, t_jdum_lsoda, t_dydt, t_update_inis, int);",
      "typedef rx_solve *(*t_getRx)(void);",
      "SEXP shapesh(SEXP trans) {",
      "  const char *lib = CHAR(STRING_ELT(trans, 0));",
      "  t_dydt f = (t_dydt) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 3)));",
      "  t_update_inis u = (t_update_inis) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 8)));",
      "  t_dydt_lsoda_dum fl = (t_dydt_lsoda_dum) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 9)));",
      "  t_jdum_lsoda jd = (t_jdum_lsoda) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 10)));",
      "  t_dydt_liblsoda fll = (t_dydt_liblsoda) R_GetCCallable(lib, CHAR(STRING_ELT(trans, 13)));",
      "  t_ind_solve is = (t_ind_solve) R_GetCCallable(\"rxode2\", \"ind_solve\");",
      "  t_getRx gr = (t_getRx) R_GetCCallable(\"rxode2\", \"getRxSolve_\");",
      "  rx_solve *rx = gr();",
      "  rx_solving_options_ind *ind = &(rx->subjects[0]);",
      "  is(rx, 0, fll, fl, jd, f, u, 2);",
      "  int n = rx->op->neq, m = ind->n_all_times;",
      "  SEXP ret = PROTECT(Rf_allocVector(REALSXP, (R_xlen_t) n * m));",
      "  for (int k = 0; k < n * m; k++) REAL(ret)[k] = ind->solve[k];",
      "  UNPROTECT(1);",
      "  return ret;",
      "}",
      "SEXP shapejac(SEXP buf) {",
      "  t_getRx gr = (t_getRx) R_GetCCallable(\"rxode2\", \"getRxSolve_\");",
      "  rxEsShape s;",
      "  memcpy(&s, RAW(buf), sizeof(rxEsShape));",
      "  int n = gr()->op->neq, neq[2] = {n, 0};",
      "  double *J = (double *) R_alloc((size_t) n * n, sizeof(double));",
      "  double *y = (double *) R_alloc(n, sizeof(double));",
      "  memset(J, 0, (size_t) n * n * sizeof(double));",
      "  memset(y, 0, (size_t) n * sizeof(double));",
      "  s.es_calcJac(neq, 0.0, y, J, (unsigned int) n);",
      "  return Rf_ScalarReal(J[0]);",
      "}",
      "typedef int (*t_thr)(const void *, int);",
      "SEXP shapethr(SEXP buf) {",
      "  t_thr f = (t_thr) R_GetCCallable(\"rxode2\", \"rxode2EventSensThreadShape\");",
      "  int ok = Rf_isNull(buf) ? f(NULL, 0) : f(RAW(buf), (int) Rf_xlength(buf));",
      "  return Rf_ScalarInteger(ok);",
      "}",
      "typedef struct { t_thr f; const void *buf; int size; int ok; } shapeArg;",
      "static void *shapeSet(void *p) {",
      "  shapeArg *a = (shapeArg *) p;",
      "  a->ok = a->f(a->buf, a->size);",
      "  return NULL;",
      "}",
      "SEXP shapeother(SEXP buf) {",
      "  shapeArg a = {(t_thr) R_GetCCallable(\"rxode2\", \"rxode2EventSensThreadShape\"),",
      "    RAW(buf), (int) Rf_xlength(buf), 0};",
      "  pthread_t id;",
      "  if (pthread_create(&id, NULL, shapeSet, &a) != 0) return Rf_ScalarInteger(-1);",
      "  pthread_join(id, NULL);",
      "  return Rf_ScalarInteger(a.ok);",
      "}"
    )
    writeLines(.src, .c)
    .old <- setwd(.dir)
    on.exit(setwd(.old), add = TRUE)
    # system2(env=) is not applied on Windows: set the variable for this process
    .out <- withr::with_envvar(
      c(PKG_CPPFLAGS = paste0("-I", shQuote(.inc))),
      suppressWarnings(system2(
        file.path(R.home("bin"), "R"),
        c("CMD", "SHLIB", "shapesh.c"),
        stdout = TRUE,
        stderr = TRUE
      ))
    )
    .so <- file.path(.dir, paste0("shapesh", .Platform$dynlib.ext))
    if (!file.exists(.so)) {
      fail(paste(c("shapesh.c did not build:", .out), collapse = "\n"))
    }
    .dll <- dyn.load(.so)
    list(dll = .dll, so = .so, dir = .dir)
  }

  .mA <- rxode2("d/dt(a1) = -ka*a1\nd/dt(a2) = ka*a1 - k*a2", calcSens = c("ka", "k"))
  .mB <- rxode2(paste(c("d/dt(b1) = -kb*b1", sprintf("d/dt(b%d) = kb*b%d - kb*b%d", 2:10, 1:9, 2:10)), collapse = "\n"))

  test_that("a shape left installed does not act on a plain model another solve integrates", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    .ev <- et(amt = 100, cmt = "b6") |> et(c(1, 2, 4))
    rxSolve(.mB, c(kb = 0.5), .ev, .setupOnly = 1L)
    rxEventSensDeactivate()
    .ref <- .Call(.sh$dll$shapesh, rxModelVars(.mB)$trans)
    # the dose reached b6 (state 6 of 10), still there in the last row
    expect_gt(.ref[length(.ref) - 4L], 5)
    # model A's shape (2 states, 2 parameters: compartments 2 to 5 are tangents) stays installed
    expect_true(rxEventSensLoadModel(.mA))
    expect_equal(.rxGetEventSensDims()[["active"]], 1L)
    .got <- .Call(.sh$dll$shapesh, rxModelVars(.mB)$trans)
    expect_equal(.got, .ref)
    # a replace record (EVID 5) into b1 zeroes b3 and b5, the tangents of a1 in a model the shape fits; a multiply
    # record (EVID 6) would scale them
    .ev5 <- et(amt = 100, cmt = "b1") |>
      et(amt = 50, cmt = "b3") |>
      et(amt = 30, cmt = "b5") |>
      et(time = 0.5, amt = 7, evid = 5, cmt = "b1") |>
      et(time = 0.75, amt = 0.5, evid = 6, cmt = "b1") |>
      et(c(1, 2, 4))
    rxEventSensDeactivate()
    rxSolve(.mB, c(kb = 0.5), .ev5, .setupOnly = 1L)
    .ref5 <- .Call(.sh$dll$shapesh, rxModelVars(.mB)$trans)
    rxEventSensLoadModel(.mA)
    .got5 <- .Call(.sh$dll$shapesh, rxModelVars(.mB)$trans)
    expect_equal(.got5, .ref5)
  })
  # positive control: the owner solved through ind_solve() keeps its jumps.  A replace into a1 resets the tangents of
  # a1 (to amt*dF/dp = 0), so the solve with the shape differs from the solve without it.
  .evA <- et(amt = 100, cmt = "a1") |>
    et(time = 0.5, amt = 7, evid = 5, cmt = "a1") |>
    et(c(1, 2, 4))
  .pA <- c(ka = 1, k = 0.3)

  test_that("the shape still acts on the model it belongs to", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    rxSolve(.mA, .pA, .evA, .setupOnly = 1L)
    expect_true(rxEventSensLoadModel(.mA))
    .on <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    rxEventSensDeactivate()
    .off <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    expect_false(isTRUE(all.equal(.on, .off)))
  })

  test_that("the shape acts on its model after rxSolve_() swaps in the Jacobian model", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    rxSolve(.mA, .pA, .evA, .setupOnly = 1L)
    expect_true(rxEventSensLoadModel(.mA))
    .ref <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    rxSolveFree()
    .n <- 0L
    .jo <- NULL
    .real <- .rxJacSolveModelC
    local({
      # as for a solve set up from C: rxSolve_() swaps in the Jacobian model, whose dydt rxUpdateFuns() installs as
      # the shape's owner, while the caller keeps solving with the original dydt
      local_mocked_bindings(
        rxIsImplicit = function(method) FALSE,
        .rxJacSolveModelC = function(object) {
          .n <<- .n + 1L
          .jo <<- .real(object)
          .jo
        }
      )
      rxSolve(.mA, .pA, .evA, method = "ros4", .setupOnly = 1L)
    })
    expect_equal(.n, 1L)
    # the swap happened: the Jacobian model, not the original, is installed
    expect_false(is.null(.jo))
    expect_equal(.rxGetEventSensDims()[["active"]], 1L)
    .got <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    expect_equal(.got, .ref, tolerance = 1e-4)
  })

  test_that("the shape belongs to the model it was loaded for, not to a model installed after it", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    rxSolve(.mA, .pA, .evA, .setupOnly = 1L)
    expect_true(rxEventSensLoadModel(.mA))
    .ref <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    rxSolveFree()
    # a peer with the same layout, set up as from C (no dims from rxSolve()) after the shape was loaded, as
    # nlmixr2est sets up its solve pool after rxEventSensLoadModel(inner)
    .mA2 <- rxode2(
      "d/dt(a1) = -ka*a1\nd/dt(a2) = ka*a1 - k*a2\nzz = a1 + a2",
      calcSens = c("ka", "k")
    )
    local({
      local_mocked_bindings(.rxSetEventSensDims = function(object) invisible(NULL))
      rxSolve(.mA2, .pA, .evA, .setupOnly = 1L)
    })
    expect_equal(.rxGetEventSensDims()[["active"]], 1L)
    .got <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    expect_equal(.got, .ref)
  })

  # Where the shape does belong to the model, a data dose into a tangent compartment is still not a dose.
  test_that("a data dose into a tangent compartment of the shape's own model is not a dose", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    .p <- c(ka = 1, k = 0.3)
    .obs <- c(1, 2, 4)
    # (a record naming the tangent of a1 along ka, by name: a compartment number past the model's is an extra one)
    .evT <- data.frame(
      time = c(0, 0, .obs),
      evid = c(1, 1, 0, 0, 0),
      amt = c(100, 50, 0, 0, 0),
      cmt = c("a1", "rx__sens_a1_BY_ka__", "a2", "a2", "a2")
    )
    .ev0 <- data.frame(time = c(0, .obs), evid = c(1, 0, 0, 0), amt = c(100, 0, 0, 0), cmt = c("a1", "a2", "a2", "a2"))
    rxSolve(.mA, .p, .evT, .setupOnly = 1L)
    rxEventSensLoadModel(.mA)
    .withT <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    rxEventSensDeactivate()
    rxSolve(.mA, .p, .ev0, .setupOnly = 1L)
    rxEventSensLoadModel(.mA)
    .without <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    # the tangent states of the two solves agree: the record was not applied (rows: the first is the t = 0 dose record)
    .n <- 6L
    .m1 <- matrix(.withT, nrow = .n)
    .m0 <- matrix(.without, nrow = .n)
    expect_equal(.m1[, ncol(.m1)], .m0[, ncol(.m0)])
  })

  # With second-order sensitivities every state past the base states is one: a record into a second-order state (the
  # adjoint's contracted-state copy of nlmixr2est's Laplace route reaches its inner Hessian model there) is no dose.
  test_that("a data dose into a second-order sensitivity compartment of the shape's own model is not a dose", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    .m2 <- rxode2("d/dt(a1) = -ka*a1\nd/dt(a2) = ka*a1 - k*a2", calcSens = c("ka", "k"), calcSens2 = c("ka", "k"))
    .st <- rxModelVars(.m2)$state
    # the first and the last second-order states
    .s2 <- grep("_BY_.*_BY_", .st, value = TRUE)
    .s2 <- .s2[c(1L, length(.s2))]
    expect_true(match(.s2[1L], .st) > 2L * (1L + 2L))
    expect_equal(match(.s2[2L], .st), length(.st))
    .p <- c(ka = 1, k = 0.3)
    .obs <- c(1, 2, 4)
    .evT <- data.frame(
      time = c(0, 0, 0, .obs),
      evid = c(1, 1, 1, 0, 0, 0),
      amt = c(100, 50, 50, 0, 0, 0),
      cmt = c("a1", .s2, "a2", "a2", "a2")
    )
    .ev0 <- data.frame(time = c(0, .obs), evid = c(1, 0, 0, 0), amt = c(100, 0, 0, 0), cmt = c("a1", "a2", "a2", "a2"))
    rxSolve(.m2, .p, .evT, .setupOnly = 1L)
    expect_true(rxEventSensLoadModel(.m2))
    .withT <- .Call(.sh$dll$shapesh, rxModelVars(.m2)$trans)
    rxEventSensDeactivate()
    rxSolve(.m2, .p, .ev0, .setupOnly = 1L)
    rxEventSensLoadModel(.m2)
    .without <- .Call(.sh$dll$shapesh, rxModelVars(.m2)$trans)
    .n <- length(.st)
    .m1 <- matrix(.withT, nrow = .n)
    .m0 <- matrix(.without, nrow = .n)
    expect_equal(.m1[, ncol(.m1)], .m0[, ncol(.m0)])
  })

  # the linCmt() compartments follow the second-order states: their doses stay doses
  test_that("a dose into a linCmt() compartment of a model with second-order sensitivities is still a dose", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    .mL <- rxode2(
      "d/dt(a) = -k*a\ncl = tcl\nv = tv\ncp = linCmt()",
      calcSens = c("k", "tcl"),
      calcSens2 = c("k", "tcl")
    )
    .st <- rxModelVars(.mL)$state
    expect_true(match("central", .st) > 1L + 2L + 4L)
    .p <- c(k = 0.3, tcl = 2, tv = 20)
    .ev <- data.frame(
      time = c(0, 0, 1, 2, 4),
      evid = c(1, 1, 0, 0, 0),
      amt = c(100, 50, 0, 0, 0),
      cmt = c("a", "central", "a", "a", "a")
    )
    rxSolve(.mL, .p, .ev, .setupOnly = 1L)
    expect_true(rxEventSensLoadModel(.mL))
    .with <- .Call(.sh$dll$shapesh, rxModelVars(.mL)$trans)
    rxEventSensDeactivate()
    rxSolve(.mL, .p, .ev, .setupOnly = 1L)
    .without <- .Call(.sh$dll$shapesh, rxModelVars(.mL)$trans)
    .m1 <- matrix(.with, ncol = 5L)
    .m0 <- matrix(.without, ncol = 5L)
    expect_gt(.m0[match("central", .st), 5L], 0)
    expect_equal(.m1[, 5L], .m0[, 5L])
  })

  test_that("a data dose into a compartment number past the model names the user's number in the warning", {
    .evN <- data.frame(time = c(0, 0, 1), evid = c(1, 1, 0), amt = c(100, 50, 0), cmt = c(1, 3, 2))
    # the plain model has two compartments; the model with sensitivities has four more behind them
    .mP <- rxode2("d/dt(a1) = -ka*a1\nd/dt(a2) = ka*a1 - k*a2")
    expect_warning(rxSolve(.mP, c(ka = 1, k = 0.3), .evN), "compartment 3 ignored")
    expect_warning(rxSolve(.mA, c(ka = 1, k = 0.3), .evN), "compartment 3 ignored")
  })

  test_that("rxSolve() ignores a data dose into a tangent compartment with a warning naming the compartment", {
    .p <- c(ka = 1, k = 0.3)
    .evT <- data.frame(
      time = c(0, 0, 1, 2),
      evid = c(1, 1, 0, 0),
      amt = c(100, 50, 0, 0),
      cmt = c("a1", "rx__sens_a1_BY_ka__", "a2", "a2")
    )
    .ev0 <- .evT[-2, ]
    expect_warning(.rT <- as.data.frame(rxSolve(.mA, .p, .evT)), "compartment 3 ignored")
    .r0 <- as.data.frame(rxSolve(.mA, .p, .ev0))
    expect_equal(
      .rT[, c("a1", "a2", grep("^rx__sens", names(.rT), value = TRUE))],
      .r0[, c("a1", "a2", grep("^rx__sens", names(.r0), value = TRUE))]
    )
  })

  # An R error or a missing rxode2EventSensThreadShape(NULL) can leave a thread on its own shape.
  test_that("installers write the installed shape while a thread shape is left on the thread", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      .Call(.sh$dll$shapethr, NULL)
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    .m3 <- rxode2("d/dt(c1) = -ka*c1\nd/dt(c2) = ka*c1 - k*c2", calcSens = c("ka"))
    expect_true(rxEventSensLoadModel(.m3))
    .b3 <- .rxEventSensShapeSave()
    .d3 <- .rxGetEventSensDims()
    expect_true(rxEventSensLoadModel(.mA))
    .bA <- .rxEventSensShapeSave()
    .dA <- .rxGetEventSensDims()
    expect_false(identical(.d3, .dA))
    # reading: the installed shape, not the thread's
    expect_equal(.Call(.sh$dll$shapethr, .b3), 1L)
    expect_identical(.rxGetEventSensDims(), .dA)
    expect_identical(.rxEventSensShapeSave(), .bA)
    # writing: a restore, a load and a dims call go to the installed shape
    for (.install in list(
      function() .rxEventSensShapeRestore(.bA),
      function() rxEventSensLoadModel(.mA),
      function() .Call(`_rxode2_eventSensSetDims`, 1L, 2L, 2L, 0L, 0L, 0L)
    )) {
      rxEventSensDeactivate()
      .Call(.sh$dll$shapethr, .b3)
      .install()
      .Call(.sh$dll$shapethr, NULL)
      expect_identical(.rxGetEventSensDims()[c("active", "nState", "nParam")], .dA[c("active", "nState", "nParam")])
    }
  })

  # handle_evid reads the Jacobian (matExp()/indLin() jumps) from the shape, not from the installed model
  test_that("a shape carries the Jacobian of its own model", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    .jac <- function(mult) {
      rxode2(
        paste0(
          "alag(a1) = tl\n",
          "d/dt(a1) = -", mult, "*ka*a1\n",
          "d/dt(a2) = ", mult, "*ka*a1 - k*a2\n",
          "df(a1)/dy(a1) = -", mult, "*ka\n",
          "df(a2)/dy(a1) = ", mult, "*ka\n",
          "df(a2)/dy(a2) = -k"
        ),
        calcSens = c("ka", "k", "tl"),
        eventSens = "jump"
      )
    }
    .m1 <- .jac(1)
    .m2 <- .jac(3)
    .p <- c(ka = 1, k = 0.3, tl = 0.4)
    .ev <- et(amt = 100, cmt = "a1") |> et(c(1, 2, 4))
    rxSolve(.m1, .p, .ev, .setupOnly = 1L)
    # the other model is the installed one
    rxSolve(.m2, .p, .ev, .setupOnly = 1L)
    # one solve: the subject's compartments are on for calc_jac
    .Call(.sh$dll$shapesh, rxModelVars(.m2)$trans)
    expect_true(rxEventSensLoadModel(.m1))
    .b1 <- .rxEventSensShapeSave()
    expect_equal(.Call(.sh$dll$shapejac, .b1), -1)
    expect_true(rxEventSensLoadModel(.m2))
    expect_equal(.Call(.sh$dll$shapejac, .rxEventSensShapeSave()), -3)
    # and a restored shape brings it back
    .rxEventSensShapeRestore(.b1)
    expect_equal(.Call(.sh$dll$shapejac, .rxEventSensShapeSave()), -1)
  })

  test_that("a rejected buffer leaves the thread on the shape it had, and another thread's shape is its own", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      .Call(.sh$dll$shapethr, NULL)
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    rxSolve(.mA, .pA, .evA, .setupOnly = 1L)
    expect_true(rxEventSensLoadModel(.mA))
    .bA <- .rxEventSensShapeSave()
    .on <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    rxEventSensDeactivate()
    .off <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    # an inactive shape without its stamp
    .bad <- .rxEventSensShapeSave()
    .bad[1:4] <- as.raw(0)
    expect_equal(.Call(.sh$dll$shapethr, .bA), 1L)
    expect_equal(.Call(.sh$dll$shapethr, .bad), 0L)
    expect_equal(.Call(.sh$dll$shapesh, rxModelVars(.mA)$trans), .on)
    .Call(.sh$dll$shapethr, NULL)
    # set on a second thread and left there: this thread stays on the installed (inactive) shape
    expect_equal(.Call(.sh$dll$shapeother, .bA), 1L)
    expect_equal(.Call(.sh$dll$shapesh, rxModelVars(.mA)$trans), .off)
  })

  test_that("a thread shape saved after rxSolve() does not act on a model installed later", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      .Call(.sh$dll$shapethr, NULL)
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    .ev5 <- et(amt = 100, cmt = "b1") |>
      et(amt = 50, cmt = "b3") |>
      et(time = 0.5, amt = 7, evid = 5, cmt = "b1") |>
      et(c(1, 2, 4))
    expect_true(rxEventSensLoadModel(.mA))
    # rxSolve() sets the dims, so the saved shape names no owner
    rxSolve(.mA, .pA, .evA, .setupOnly = 1L)
    .bA <- .rxEventSensShapeSave()
    rxSolve(.mB, c(kb = 0.5), .ev5, .setupOnly = 1L)
    rxEventSensDeactivate()
    .ref <- .Call(.sh$dll$shapesh, rxModelVars(.mB)$trans)
    expect_equal(.Call(.sh$dll$shapethr, .bA), 1L)
    expect_equal(.Call(.sh$dll$shapesh, rxModelVars(.mB)$trans), .ref)
  })

  test_that("a thread shape saved after an implicit method's setup keeps the jumps of its model", {
    skip_on_cran()
    .sh <- .shapeShim()
    on.exit({
      .Call(.sh$dll$shapethr, NULL)
      rxEventSensDeactivate()
      rxSolveFree()
      dyn.unload(.sh$so)
      unlink(.sh$dir, recursive = TRUE)
    })
    # as for a solve set up from C: rxSolve_() installs the Jacobian model in place of the model
    local({
      local_mocked_bindings(rxIsImplicit = function(method) FALSE)
      rxSolve(.mA, .pA, .evA, method = "ros4", .setupOnly = 1L)
    })
    .bA <- .rxEventSensShapeSave()
    rxSolve(.mA, .pA, .evA, .setupOnly = 1L)
    .on <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    rxEventSensDeactivate()
    .off <- .Call(.sh$dll$shapesh, rxModelVars(.mA)$trans)
    expect_false(isTRUE(all.equal(.on, .off)))
    expect_equal(.Call(.sh$dll$shapethr, .bA), 1L)
    expect_equal(.Call(.sh$dll$shapesh, rxModelVars(.mA)$trans), .on)
    # restored and saved again
    .rxEventSensShapeRestore(.bA)
    .bA2 <- .rxEventSensShapeSave()
    rxEventSensDeactivate()
    expect_equal(.Call(.sh$dll$shapethr, .bA2), 1L)
    expect_equal(.Call(.sh$dll$shapesh, rxModelVars(.mA)$trans), .on)
  })
})
