## Package-level cache: function object digest -> rxUi (list form).
## Populated by rxSolve.function; entries for uiUseData models are skipped.
.rxFunctionUiCache <- new.env(hash = TRUE, parent = emptyenv())

#' Assert an absolute tolerance is finite and strictly positive
#'
#' A zero absolute tolerance gives a zero error weight for zero states
#' (empty compartments, sensitivities), so the solve fails.
#'
#' @param x the tolerance
#' @param ... passed to `checkmate::assertNumeric()`
#' @param .var.name name used in the error message
#' @return nothing, called for its error
#' @noRd
#' @author Matthew L. Fidler
# the `output` sink of a matExp() model: a state only `k_<cmt>_output` rates
# create, which nothing reads and which has no rate or indLin() forcing of its
# own
.rxIndLinSinkState <- function(mv) {
  if (length(mv$indLin) == 0L || !("output" %in% mv$state)) {
    return(character(0))
  }
  # `output` as a name of its own, not inside `k_<cmt>_output`
  if (
    grepl(
      "(^|[^A-Za-z0-9_.])output([^A-Za-z0-9_.]|$)",
      mv$model["normModel"]
    )
  ) {
    return(character(0))
  }
  # a rate out of `output`
  if (any(grepl("^k[._]output[._]", c(mv$lhs, mv$slhs, mv$params)))) {
    return(character(0))
  }
  "output"
}

# per-state ssAtol for an indLin solve: the `output` sink only accumulates
# eliminated drug, so it never reaches a steady state and is left out of the
# ssAtol/ssRtol test (#1749).  Other states keep the solver's positional rule
# (a state past the end of `ssAtol` uses its first element); a converted model
# declares its source states first, so `output` follows them.
.rxIndLinSsAtol <- function(ssAtol, state, sink) {
  .sink <- state %in% sink
  if (!any(.sink)) {
    return(ssAtol)
  }
  .ret <- rep(ssAtol[1], length(state))
  .n <- min(length(state), length(ssAtol))
  .ret[seq_len(.n)] <- ssAtol[seq_len(.n)]
  .ret[.sink] <- .Machine$double.xmax
  .ret
}

# ssCmt names the compartments the steady-state advance solves, or with a
# leading "-" the ones it leaves out; the model's states are matched in
# rxSolve_() (src/rxData.cpp)
.rxAssertSsCmt <- function(ssCmt) {
  if (is.null(ssCmt)) {
    return(invisible())
  }
  checkmate::assertCharacter(
    ssCmt,
    any.missing = FALSE,
    min.len = 1,
    min.chars = 1,
    .var.name = "ssCmt"
  )
  .neg <- startsWith(ssCmt, "-")
  if (any(.neg) && !all(.neg)) {
    stop(
      "'ssCmt' names either the compartments to advance or, all starting with '-', the ones to leave out; not both", # nolint: line_length_linter.
      call. = FALSE
    )
  }
  invisible()
}

.rxAssertPositiveTol <- function(x, ..., .var.name = checkmate::vname(x)) {
  checkmate::assertNumeric(x, lower = 0, finite = TRUE, any.missing = FALSE, ..., .var.name = .var.name)
  if (any(x <= 0)) {
    stop("'", .var.name, "' must be > 0; a zero absolute tolerance fails on zero states", call. = FALSE)
  }
  invisible()
}

#' Options, Solving & Simulation of an ODE/solved system
#'
#' This uses rxode2 family of objects, file, or model specification to
#' solve a ODE system.  There are many options for a solved rxode2
#' model, the first are the required `object`, and `events` with the
#' some-times optional `params` and `inits`.
#'
#' The rest of the document focus on the different ODE solving
#' methods, followed by the core solving method's options, rxode2 event
#' handling options, rxode2's numerical stability options, rxode2's
#' output options, and finally internal rxode2 options or compatibility
#' options.
#'
#' @param object is a either a rxode2 family of objects, or a file-name
#'     with a rxode2 model specification, or a string with a rxode2
#'     model specification.
#'
#' @param params a numeric named vector with values for every
#'     parameter in the ODE system; the names must correspond to the
#'     parameter identifiers used in the ODE specification.  A data
#'     frame or matrix gives one row per subject (or per subject and
#'     simulation), matched to the subjects by position in data order;
#'     an `id` column is not used to match them, but one out of data
#'     order is warned about (see `warnIdSort`).  A one-row data frame
#'     or matrix is used for every subject, unless it has an `id`
#'     column and the data has more than one subject, which is an
#'     error;
#'
#' @param events an `eventTable` object describing the input
#'     (e.g., doses) to the dynamic system and observation sampling
#'     time points (see [eventTable()]);
#'
#' @param inits a vector of initial values of the state variables
#'     (e.g., amounts in each compartment), and the order in this
#'     vector must be the same as the state variables (e.g., PK/PD
#'     compartments);
#'
#' @param sigdig Specifies the "significant digits" that the ODE
#'   solving requests.  This is `NULL` by default, and while it is
#'   `NULL` it has no effect at all: `rxSolve()` uses the standard
#'   `atol`/`rtol` (and the standard sensitivity and steady-state
#'   tolerances).  `sigdig` only changes a tolerance when you ask for
#'   it explicitly.
#'
#'   When it is supplied, the tolerances are derived with one
#'   solver-independent formula -- the same for stiff, non-stiff and
#'   auto-switching solvers.  The `rtol` exponent IS `sigdig` and
#'   `atol` sits three orders below it:
#'
#'   * `rtol = 10^(-sigdig)`, `atol = 10^(-sigdig-3)`
#'   * the sensitivity tolerances match the main solve, so
#'     `rtolSens = rtol` and `atolSens = atol` (gradients and
#'     covariances are built from them)
#'   * the steady-state tolerances run one order looser than the
#'     corresponding main tolerance, so `ssRtol = ssRtolSens = 10*rtol`
#'     and `ssAtol = ssAtolSens = 10*atol`
#'
#'   Each of these is set only when you did not pass that tolerance
#'   yourself; a tolerance you supply always wins.  Because they are
#'   resolved independently, an explicit `atol`/`rtol` overrides the
#'   main solve but does *not* propagate to the sensitivity or
#'   steady-state tolerances -- set those directly if you need them
#'   changed too.
#'
#'   This mapping matches how `nlmixr2est` derives solver tolerances
#'   from its optimization `sigdig`, so a `sigdig` used for estimation
#'   and the same `sigdig` used for a plain `rxSolve()` mean the same
#'   thing.  Note it is keyed to `sigdig` as a request for that many
#'   significant digits, and is looser than the `atol`/`rtol` defaults
#'   for small `sigdig` -- at `sigdig = 4` it gives `rtol = 1e-4`
#'   against a default `rtol = 1e-6`.  Raise `sigdig`, or set
#'   `atol`/`rtol` directly, when you want a tighter solve.
#'
#' @param atol a numeric absolute tolerance (1e-8 by default) used
#'     by the ODE solver to determine if a good solution has been
#'     achieved;  This is also used in the solved linear model to check
#'     if prior doses do not add anything to the solution.  Must be
#'     `> 0`.
#'
#' @param rtol a numeric relative tolerance (`1e-6` by default) used
#'     by the ODE solver to determine if a good solution has been
#'     achieved. This is also used in the solved linear model to check
#'     if prior doses do not add anything to the solution.
#'
#' @param atolSens Sensitivity atol, can be different than atol with
#'     liblsoda.  This allows a less accurate solve for gradients (if
#'     desired).  Must be `> 0`.
#'
#' @param rtolSens Sensitivity rtol, can be different than rtol with
#'     liblsoda.  This allows a less accurate solve for gradients (if desired)
#'
#' @param maxsteps maximum number of (internally defined) steps allowed
#'     during one call to the solver. (5000 by default)
#'
#' @param hmin The minimum absolute step size allowed. The default
#'     value is 0.
#'
#'     For the fixed-step Boost methods `"rk4"`, `"trapz"`, `"ssp3"`, `"ab"`,
#'     `"abm"`, `"sem"`, `"sb3a"`, `"sb3am4"`, `"vv"`, `"mm"`, `"em"`, `"ros6"`,
#'     `"backwardEuler"`, `"gauss6"`, `"iiic6"`, `"radauiia5"`, `"geng5"`, and the
#'     libode fixed-step family (`"euler"`, `"midpoint"`, `"heun"`, `"ssp22"`,
#'     `"rk3"`, `"ssp53"`, `"s4"`, `"r4"`, `"ls44"`, `"ls54"`,
#'     `"ssp54"`, `"s5"`, `"rk5"`, `"c5"`, `"l5"`, `"lk5a"`, `"lk5b"`,
#'     `"b6"`, `"s7"`, `"s8_10"`, `"cv8"`, `"s8_12"`, `"s10"`, `"z10"`,
#'     `"o10"`, `"h10"`), this specifies the fixed step size.
#'     If `hmin=0` (the default), it uses a default of `0.01` for `"rk4"`,
#'     `"trapz"`, `"ssp3"`, `"ros6"`, `"backwardEuler"`, `"gauss6"`, `"iiic6"`,
#'     `"radauiia5"`, `"geng5"`, and all libode fixed-step methods; `0.0001` for
#'     `"ab"`, `"abm"`, `"sem"`, `"sb3a"`, `"sb3am4"`, `"vv"`, `"mm"`, and `"em"`.
#'     If the requested step size would cause the number of steps to exceed
#'     `maxsteps`, the step size is automatically increased to ensure the
#'     integration completes within the `maxsteps` limit.  For `"trapz"`, the step
#'     is also silently clamped to the interval length when the inter-event
#'     interval is shorter than the nominal step size, so short intervals (e.g.,
#'     between closely spaced doses) are always handled correctly.
#'
#'     For the adaptive methods `"f78"`, `"ck54"`, `"dop5"`, `"bs"`, `"f32"`,
#'     `"rk43"`, `"dop54"`, `"vern65"`, `"vern76"`, `"dop87"`, `"vern98"`,
#'     `"ros43"`, `"ros54p"`, `"sdirk43"`, the GPU methods, and all libode adaptive methods (`"bs32"`,
#'     `"ssp43"`, `"f45"`, `"t54"`, `"s54"`, `"pp54"`, `"pp54b"`,
#'     `"bs54"`, `"ss54"`, `"dp65"`, `"c65"`, `"tp64"`, `"v65r"`,
#'     `"v65"`, `"dverk65"`, `"tf65"`, `"tp75"`, `"tmy7"`, `"tmy7s"`,
#'     `"v76r"`, `"ss76"`, `"v78"`, `"dverk78"`, `"dp85"`, `"tp86"`,
#'     `"v87e"`, `"v87r"`, `"ev87"`, `"k87"`, `"f89"`, `"v89"`,
#'     `"t98a"`, `"v98r"`, `"s98"`, `"f108"`, `"c108"`, `"b109"`,
#'     `"s1110a"`, `"f1210"`, `"o129"`, `"f1412"`, the libode aliases
#'     `"dp54"`, `"v65e"`, `"v76e"`, `"dp87"`, `"v98e"`,
#'     `"ssp33"`, and the deSolve-derived methods `"lsode"`, `"bdf"`),
#'     this specifies the initial step size (default `0.01` when
#'     `hmin=0`); subsequent steps are chosen adaptively using `atol`, `rtol`,
#'     and `maxsteps`.
#'
#' @param hmax The maximum absolute step size allowed.  When
#'   `hmax=NA` (default), uses the average difference +
#'   hmaxSd*sd in times and sampling events of each subject, so a
#'   subject's solution does not depend on the other subjects in the data.
#'   The `hmaxSd` is a user specified parameter and which defaults to zero.  When
#'   `hmax=NULL` rxode2 uses the maximum difference in times in
#'   your sampling and events.  The value 0 is equivalent to infinite
#'   maximum absolute step size.  Either computed value is raised, when
#'   needed, so the longest gap between records or dosing interval takes at
#'   most half of `maxsteps`.
#'
#'   Note that for dense output methods (`"dop853"`, `"dop5"`, `"bs"`,
#'   `"ros4"`, `"cvode"`, `"liblsoda"`), `hmax` defaults to `NULL` to allow the solvers to
#'   determine the step size when `dense=TRUE`
#'
#'   For `method="indLin"`, `hmax` caps how long an interval is treated
#'   as having a CONSTANT matrix-exponential term before re-linearizing.
#'   A model with a state-dependent `indLin()` forcing now chooses its own
#'   relinearization step from a local error estimate, so `atol`/`rtol`
#'   (and `maxsteps`) are what control its accuracy and `hmax` only sets an
#'   upper bound on the step.  A model whose forcing reads no state, or
#'   which has none, has a rate matrix that is constant in the states, so
#'   there is no error to control and `hmax` only changes how many
#'   (mathematically equivalent) matrix exponentials are taken.
#'
#' @param hmaxSd The number of standard deviations of the time
#'     difference to add to hmax. The default is 0
#'
#' @param hini The step size to be attempted on the first step. The
#'     default value is determined by the solver (when `hini = 0`)
#'
#' @param maxordn The maximum order to be allowed for the nonstiff
#'     (Adams) method.  The default is 12.  It can be between 1 and
#'     12.
#'
#' @param order The order for the `"ab"`, `"abm"`, and `"mm"` methods.
#'     For `"ab"` and `"abm"`, the default is 5, and it can be between 1 and 8.
#'     For `"mm"` (Modified Midpoint), it represents the number of intermediate steps,
#'     the default is 5, and it must be a positive integer (>= 1).
#'
#' @param maxords The maximum order to be allowed for the stiff (BDF)
#'     method.  The default value is 5.  This can be between 1 and 5.
#'
#' @param mxhnil maximum number of messages printed (per problem)
#'     warning that `T + H = T` on a step (`H` = step size).  This must
#'     be positive to result in a non-default value.  The default
#'     value is 0 (or infinite).
#'
#' @param hmxi inverse of the maximum absolute value of `H` to are used.
#'     hmxi = 0.0 is allowed and corresponds to an infinite `hmax1
#'     (default).  `hmin` and `hmxi` may be changed at any time, but will
#'     not take effect until the next change of `H` is considered.
#'     This option is only considered with `method="liblsoda"`.
#'
#' @param istateReset Deprecated and ignored.  Solvers always restart
#'     their integrator after a dose, an infusion start or stop, a reset,
#'     replace or multiply (`evid` 3 to 6) and at an `mtime()` record, like
#'     `deSolve`; `istateReset = FALSE` warns and is treated as `TRUE`.
#'
#' @param indLinMatExpType This is them matrix exponential type that
#'     is use for rxode2.  Currently the following are supported:
#'
#' * `Al-Mohy` Uses the exponential matrix method of Al-Mohy Higham
#'   (2009); the default.  It is the fastest on the models where the
#'   exponential is a measurable share of the solve, and all four agree
#'   to solver tolerance.
#'
#' * `arma` Use the exponential matrix from RcppArmadillo
#'
#' * `expokit` Use the exponential matrix from Roger B. Sidje (1998)
#'
#' * `taylor` Taylor scaling and squaring, needing no linear solve
#'
#'
#' @param indLinMatExpOrder an integer, the order of approximation to
#'     be used, for the `expokit` value.  The best value for this
#'     depends on machine precision (and slightly on the matrix). We
#'     use `6` as a default.  It no longer applies to `Al-Mohy`, whose
#'     degree is not free to choose: each accuracy threshold in the
#'     Al-Mohy-Higham table belongs to one specific degree, so the
#'     degree and the scaling are selected together from the matrix
#'     norm.  `taylor` has always chosen its degree the same way.
#'
#' @param indLinPhiTol the requested accuracy tolerance on
#'     exponential matrix.
#'
#' @param indLinStepSearch how `method="indLin"` picks the relaxation factor
#'     for its fixed-point iteration.  `"secant"` (the default) estimates the
#'     iteration's contraction ratio from the last two residuals and costs
#'     nothing extra; `"exact"` spends one more matrix exponential per iteration
#'     to locate the residual-minimizing factor in closed form; `"none"` is
#'     plain, undamped Picard iteration.  All three converge to the same answer
#'     -- the relaxation does not move the fixed point -- so this trades
#'     iterations against work per iteration.
#'
#' @param indLinMaxIter the maximum number of `method="indLin"` fixed-point
#'     iterations per relinearization step.  Running out is not an error: the
#'     iteration contracts in proportion to the step, so the solver reads it as
#'     a step that is too long and retries with a shorter one.
#'
#' @param indLinRichardson how far `method="indLin"` extrapolates each
#'     relinearization step.  The base step is second order; running it also at
#'     half length and combining removes the leading error term for third order
#'     at three fixed-point solves, and adding a quarter-length run gives a
#'     three-entry Romberg column for fourth order at seven.  Each level pays
#'     for itself only once the tolerance is tight enough that taking far fewer
#'     steps outweighs the extra solves per step: a second-order step needing
#'     `N` steps becomes a `p`-th order one needing about `N^(2/p)`, so third
#'     order wins once `3*N^(2/3) < N` (`N > 27`) and fourth once
#'     `7*N^(1/2) < 3*N^(2/3)` (`N > 161`).  `"auto"` (the default) starts each
#'     interval second order and raises the level as the step the controller
#'     settles on crosses those thresholds.  `"never"` (or `FALSE`), `"always"`
#'     (or `TRUE`, third order) and `"always4"` (fourth order) force the choice.
#'
#' @param indLinIteration how `method="indLin"` solves each relinearization
#'     step.  `"picard"` is the relaxed fixed-point iteration; `"newton"`
#'     replaces it with a Newton iteration, which removes the contraction
#'     condition so convergence stops limiting the step; `"exprb"` uses an
#'     exponential Rosenbrock step, which does not iterate at all -- it puts the
#'     full linearization into the exponential, so nothing can fail to converge.
#'     Their costs differ sharply by problem: on a non-stiff model the iteration
#'     never limits the step and Picard is cheapest, while on a stiff one it is
#'     the only thing limiting it.  `"auto"` (the default) therefore starts on
#'     Picard and switches only once steps are actually being cut for
#'     non-convergence, so a model that never needs a Jacobian never forms one.
#'     `"exprb32"` is the Luan-Ostermann third-order exponential Rosenbrock
#'     pair, which carries its own embedded error estimate and so does not need
#'     the extrapolation column that `"exprb"` takes its estimate from.
#'
#' @param indLinJac where the forcing Jacobian comes from when
#'     `method="indLin"` needs one, which is only under the `"newton"`,
#'     `"exprb"` and `"exprb32"` iteration schemes -- Picard needs none, so a
#'     non-stiff model under the default `"auto"` scheme never forms one at
#'     all.  `"symbolic"` uses the model's own analytic Jacobian, available
#'     because the `matExp()` conversion emits `df()/dy()` lines, and costs no
#'     extra forcing evaluations; `"fd"` central-differences the forcing, at
#'     `2n` evaluations per Jacobian.  `"auto"` (the default) takes the
#'     symbolic one when the model carries it and falls back to finite
#'     differences otherwise -- which is what happens above
#'     `getOption("rxode2.indLinJacMaxStates")` states, where the symbolic
#'     emission is skipped to bound the symengine work at model build, and on a
#'     sensitivity model, whose `df()/dy()` lines cover the physical states only.
#'
#' @param indLinForcing how `method="indLin"` carries the `indLin()` forcing
#'     across one relinearization step.  `"ramp"` (the default) evaluates it at
#'     both ends of the step and integrates the line between them exactly, with
#'     the rate matrix taken at the step midpoint; `"constant"` holds it fixed
#'     across the step and averages a start-linearized and an end-linearized
#'     answer to reach the same second order.  The ramp step is symmetric, so
#'     its error expands in even powers of the step alone and
#'     `indLinRichardson` removes two orders per extrapolation level from it
#'     rather than one -- which is where most of the difference between the two
#'     shows up, since the default `indLinRichardson="auto"` extrapolates.  It
#'     applies to the `"picard"` and `"newton"` schemes; the exponential
#'     Rosenbrock ones never freeze the forcing.
#'
#' @param indLinPhiM  the maximum size for the Krylov basis
#'
#' @param minSS Minimum number of doses given before a steady-state dose,
#'     counting the extra dose a lag time adds; the steady state stops once
#'     this many doses are given and `ssAtol`/`ssRtol` are met.  It is raised
#'     to the fewest doses the regimen needs (2 with a lag time, more with
#'     overlapping infusions or a lag longer than `ii`).  `minSS = maxSS = n`
#'     gives exactly the state after `n` prior doses (Monolix
#'     `nbdoses = n`).  `linCmt()` models follow both, stopping at `minSS`
#'     doses when converged there and otherwise using their exact steady
#'     state.  A constant infusion (`ii = 0`), which has no doses, takes at
#'     least 5 and up to `max(maxSS, 10000)` convergence steps.
#'
#' @param maxSS Maximum number of doses given before a steady-state dose (at
#'     least `minSS`).  When `minSS < maxSS` and `ssAtol`/`ssRtol` are still
#'     unmet after `maxSS` doses, the last iterate is used and `rxSolve()`
#'     warns once.
#'
#' @param strictSS Boolean indicating if a strict steady-state is
#'     required. If a strict steady-state is (`TRUE`) required
#'     then at least `minSS` doses are administered and the
#'     total number of steady states doses will continue until
#'     `maxSS` is reached, or `atol` and `rtol` for
#'     every compartment have been reached.  However, if ODE solving
#'     problems occur after the `minSS` has been reached the
#'     whole subject is considered an invalid solve. If
#'     `strictSS` is `FALSE` then as long as `minSS`
#'     has been reached the last good solve before ODE solving
#'     problems occur is considered the steady state, even though
#'     either `atol`, `rtol` or `maxSS` have not
#'     been achieved.
#'
#' @param infSSstep Step size for determining if a constant infusion
#'     has reached steady state.  By default this is large value,
#'     12.
#'
#' @param ssAtol Steady state atol convergence factor.  Can be
#'     a vector based on each state.  Must be `> 0`.
#'
#' @param ssRtol Steady state rtol convergence factor.  Can be a
#'     vector based on each state.
#'
#' @param ssCmt Character vector naming the compartments the steady-state
#'     advance solves; names starting with `-` instead name the compartments
#'     it leaves out (eg `ssCmt = "-auc"` for an accumulating AUC).  A
#'     compartment left out (with its sensitivities) is not tested for
#'     convergence and keeps the value it had just before the steady-state
#'     dose.  The other compartments still see it change during the advance;
#'     to hold it there too, use the model variable `rxSsAdvance`.  By
#'     default (`NULL`) every compartment is advanced.
#'
#' @param ssAtolSens Sensitivity absolute tolerance (atol) for
#'     calculating if steady state has been achieved for sensitivity
#'     compartments.  Must be `> 0`.
#'
#' @param ssRtolSens Sensitivity relative tolerance (rtol) for
#'     calculating if steady state has been achieved for sensitivity compartments.
#'
#' @param maxAtolRtolFactor The maximum `atol`/`rtol` that
#'     FOCEi and other routines may adjust to.  By default 0.1
#'
#' @param tolFactor A per-individual tolerance multiplier (>= 1.0, or
#'     `NULL` for no effect).  When supplied, each individual's
#'     `atol`, `rtol`, `ssAtol`, and `ssRtol` are multiplied by
#'     this factor before the ODE solver is called, loosening the
#'     tolerances for that individual.  This is useful when a small
#'     number of subjects are numerically stiff and would otherwise
#'     cause solve failures: pass a larger factor for the
#'     problematic subjects and leave the rest at 1.0 (or omit them).
#'     The effective tolerance is always capped at `maxAtolRtolFactor`.
#'
#'     `tolFactor` may be:
#'     * `NULL` (default) -- no adjustment applied.
#'     * A single numeric value -- the same factor is applied to
#'       the first `length(tolFactor)` subjects in order.
#'     * A numeric vector -- applied element-wise to subjects in
#'       the order they appear.
#'     * A **named** numeric vector -- names are matched to subject
#'       IDs; unmatched subjects retain `tolFactor = 1.0`.
#'
#'     The per-subject factors used (after matching) are stored back
#'     in the solved object and accessible via `$tolFactor`.
#'
#' @param stateTrim When amounts/concentrations in one of the states
#'     are above this value, trim them to be this value. By default
#'     Inf.  Also trims to -stateTrim for large negative
#'     amounts/concentrations.  If you want to trim between a range
#'     say `c(0, 2000000)` you may specify 2 values with a lower and
#'     upper range to make sure all state values are in the
#'     reasonable range.
#'
#' @param safeZero Use safe zero divide. By default
#'     this is turned on but you may turn it off if you wish.
#'
#' @param safePow Use safe powers.  When enabled if your power is
#'   negative and your base is zero, this will return the `machine
#'   epsilon^(negative power)`.  By default this is turned on.
#'
#' @param safeLog Use safe log.  When enabled (`TRUE`, the default) if your value that you are taking log() of is
#' negative or zero, this will return `log(machine epsilon)`.  With `FALSE` both return the usual `NaN`/`-Inf`.  With
#' `2` only zero is floored to `log(machine epsilon)`; a *negative* argument is treated as a domain error and returns
#' `NaN`.  Use `2` when a hand-written likelihood takes `log()` of a parameter that must stay positive, so an invalid
#' value propagates as `NaN` instead of a large finite number the optimizer could mistake for a good fit.
#'
#' @param sumType Sum type to use for `sum()` in
#'     rxode2 code blocks.
#'
#' `pairwise` uses the pairwise sum (fast, default)
#'
#' `fsum` uses the PreciseSum package's fsum function (most accurate)
#'
#' `kahan` uses Kahan correction
#'
#' `neumaier` uses Neumaier correction
#'
#' `c` uses no correction: default/native summing
#'
#' @param prodType Product to use for `prod()` in rxode2 blocks
#'
#' `long double` converts to long double, performs the
#' multiplication and then converts back.
#'
#' `double` uses the standard double scale for multiplication.
#'
#' @param maxwhile represents the maximum times a while loop is
#'   evaluated before exiting.  By default this is 100000
#'
#' @param iCov A data frame of individual non-time varying covariates
#'   to combine with the `events` dataset.  The `iCov` dataset has one
#'   covariate per ID and should match the event table
#'
#' @param covsInterpolation specifies the interpolation method for
#'     time-varying covariates. When solving ODEs it often samples
#'     times outside the sampling time specified in `events`.
#'     When this happens, the time varying covariates are
#'     interpolated.  Currently this can be:
#'
#' * `"linear"` interpolation, which interpolates the covariate
#'     by solving the line between the observed covariates and extrapolating the new
#'     covariate value.  A `linCmt()` model refuses it for a covariate
#'     that varies within a subject and feeds the `linCmt()` parameters,
#'     since its closed form cannot follow the ramp; use another method or
#'     write the model as ODEs.
#'
#' * `"locf"` -- Last observation carried forward (the default).
#'
#' * `"nocb"` -- Next Observation Carried Backward.  This is the same method
#'       that NONMEM uses.
#'
#' * `"midpoint"` -- the mean of the two neighboring records over the whole
#'   interval between them, as `stats::approxfun(method = "constant", f = 0.5)`
#'   gives.
#'
#' * `"spline"` -- a natural cubic spline through the subject's covariate
#'   values, so the covariate and its first two derivatives are continuous
#'   in time.  `"pchip"` -- a monotone piecewise cubic Hermite interpolant
#'   (as Matlab's `pchip()`), which does not overshoot the data.  Both use
#'   the records with a value at their data times (the last record's value
#'   at a tied time), hold the first/last value outside them, and are linear
#'   with two values.  Like `"linear"`, a `linCmt()` model refuses them for a
#'   covariate that varies within a subject and feeds its parameters.
#'
#'   For time-varying covariates where a missing value is present, the
#'   interpolation method will use either "locf" or "nocb" throughout
#'   if they are the type of covariate interpolation that is selected.
#'
#'   When using the linear or midpoint interpolation, the lower point
#'   in the interpolation will use locf to interpolate missing
#'   covariates and the upper point will use the nocb to interpolate
#'   missing covariates.
#'
#' @param naInterpolation specifies the interpolation method for
#'   time-varying covariates when the instantaneous value is `NA` (not
#'   during an explicit interpolation) and the `covsInterpolation` is
#'   either `"midpoint"` or `"linear"`. This can be:
#'
#'   * `"locf"` -- last observation carried forward (default)
#'
#'   * `"nocb"` -- next observation carried backward.
#'
#'   This will look for the prior value (backwards/locf) when
#'   instantaneously missing, or the next value when instantaneously
#'   missing.  If all the covariates are missing and you find the
#'   end/beginning of the individual record, switch direction.  If all
#'   are really missing, then return missing.
#'
#' @param keepInterpolation specifies the interpolation method for
#'   variables in the `keep` column.  When `nlmixr2` creates `mtime`,
#'   `addl` doses etc, these items were not originally in the dataset.
#'   The interpolation methods you can choose are:
#'
#'   * `"locf"` -- last observation carried forward (default)
#'
#'   * `"nocb"` -- next observation carried backward.
#'
#'   * `"na"` -- no interpolation, simply put `NA` for the
#'   interpolated `keep` covariates.
#'
#'   The rows a `tte()` simulation adds take a data value: the next one
#'   with `"nocb"`, otherwise the last one at or before their time.
#'
#'
#' @param addCov A boolean indicating if covariates should be added
#'     to the output matrix or data frame. By default this is
#'     disabled.
#'
#' @param seed an object specifying if and how the random number
#'    generator should be initialized; when given, it takes precedence
#'    over an active [rxSetSeed()] stream for this solve, and the
#'    caller's `.Random.seed` is restored afterwards.  [rxControl()] only
#'    stores it; the seed is applied when the control is used by a solve.
#'    Re-solving a result by assignment (eg `s$params <- p`) reapplies its
#'    seed, while `update()` uses only a `seed` it is given
#'
#' @param nsim represents the number of simulations.  For rxode2, if
#'     you supply single subject event tables (created with
#'     `[eventTable()]`)
#'
#' @param thetaMat Named theta matrix.
#'
#' @param thetaLower Lower bounds for simulated population parameter
#'   variability (by default `-Inf`)
#'
#' @param thetaUpper Upper bounds for simulated population unexplained
#'   variability (by default `Inf`)
#'
#' @param thetaDf The degrees of freedom of a t-distribution for
#'     simulation.  By default this is `NULL` which is
#'     equivalent to `Inf` degrees, or to simulate from a normal
#'     distribution instead of a `t`-distribution.
#'
#' @param thetaIsChol Indicates if the `theta` supplied is a
#'     Cholesky decomposed matrix instead of the traditional
#'     symmetric matrix.
#'
#' @param nStud Number virtual studies to characterize uncertainty in estimated
#'        parameters.
#'
#' @param omega Estimate of Covariance matrix. When omega is a list,
#'   assume it is a block matrix and convert it to a full matrix for
#'   simulations.  When `omega` is `NA` and you are using it with a
#'   `rxode2` ui model, the between subject variability described by
#'   the `omega` matrix are set to zero.
#'
#' @param omegaIsChol Indicates if the `omega` supplied is a
#'     Cholesky decomposed matrix instead of the traditional
#'     symmetric matrix.
#'
#' @param omegaSeparation Omega separation strategy
#'
#' Tells the type of separation strategy when
#' simulating covariance with parameter uncertainty with standard
#' deviations modeled in the `thetaMat` matrix.
#'
#'  * `"lkj"` simulates the correlation matrix from the
#'    `rLKJ1` matrix with the distribution parameter `eta`
#'    equal to the degrees of freedom `nu` by `(nu-1)/2`
#'
#' *  `"separation"` simulates from the identity inverse Wishart
#'     covariance matrix with `nu` degrees of freedom.  This is then
#'     converted to a covariance matrix and augmented with the modeled
#'     standard deviations.  While computationally more complex than the
#'    `"lkj"` prior, it performs better when the covariance matrix
#'     size is greater or equal to 10
#'
#'  * `"auto"` chooses `"lkj"` when the dimension of the
#'     matrix is less than 10 and `"separation"` when greater
#'    than equal to 10.
#'
#'  * `"tnpri"` does not use a separation strategy at all: the omega
#'     entries themselves are carried in the `thetaMat` and are drawn from
#'     it jointly with the thetas, which is what a covariance step from
#'     NONMEM or 'nlmixr2' gives and what NONMEM calls `TNPRI`.  This keeps
#'     the off diagonal entries and the covariances between the thetas and
#'     the omega entries, which the strategies above redraw or discard.
#'     `omega` has to be a matrix, since the draws are added to it, and the
#'     `thetaMat` columns are matched to entries by name -- `om.eta.cl` or
#'     `eta.cl` for a diagonal, and `cov.eta.cl.eta.v` or `omega2.1` for an
#'     off diagonal.  A drawn matrix that is not positive definite is
#'     redrawn, see `priorPdRetry`.  `dfSub` is not used: an entry the
#'     `thetaMat` gives no variance stays at its estimate.
#'
#'  * `"invchol"` draws the same entries jointly with the thetas, but on the
#'     scale of the inverse Cholesky decomposition of the omega (with a log
#'     diagonal), so every drawn omega is positive definite and none is
#'     redrawn.  The `thetaMat` covariance of the entries is moved to that
#'     scale by the delta method at the `omega` estimate, which has to be
#'     positive definite.  Only the blocks of `omega` holding a drawn entry
#'     change, and an entry of such a block that the `thetaMat` gives no
#'     variance can move with the others.
#'
#' @param omegaXform When taking `omega` values from the `thetaMat`
#'   simulations (using the separation strategy for covariance
#'   simulation), how should the `thetaMat` values be turned int
#'   standard deviation values:
#'
#'   - `identity` This is when standard deviation values are
#'    directly modeled by the `params` and `thetaMat` matrix
#'
#'  - `variance` This is when the `params` and `thetaMat`
#'     simulates the variance that are directly modeled by the
#'     `thetaMat` matrix
#'
#'  - `log` This is when the `params` and `thetaMat`
#'     simulates `log(sd)`
#'
#'   - `nlmixrSqrt` This is when the `params` and
#'     `thetaMat` simulates the inverse cholesky decomposed matrix
#'     with the `x\^2` modeled along the diagonal.  This only works
#'      with a diagonal matrix.
#'
#'   - `nlmixrLog` This is when the `params` and
#'     `thetaMat` simulates the inverse cholesky decomposed matrix
#'      with the `exp(x\^2)` along the diagonal.  This only works
#'      with a diagonal matrix.
#'
#'   - `nlmixrIdentity` This is when the `params` and
#'      `thetaMat` simulates the inverse cholesky decomposed matrix.
#'      This only works with a diagonal matrix.
#'
#' @param omegaLower Lower bounds for simulated ETAs (by default -Inf)
#'
#' @param omegaUpper Upper bounds for simulated ETAs (by default Inf)
#'
#' @param omegaDf The degrees of freedom of a t-distribution for
#'     simulation.  By default this is `NULL` which is
#'     equivalent to `Inf` degrees, or to simulate from a normal
#'     distribution instead of a t-distribution.
#'
#' @param nSub Number between subject variabilities (`ETAs`) simulated for every
#'        realization of the parameters.
#'
#' @param dfSub Degrees of freedom to sample the between subject variability matrix from the
#'        inverse Wishart distribution (scaled) or scaled inverse chi squared distribution.
#'
#' @param sigma Named sigma covariance or Cholesky decomposition of a
#'     covariance matrix.  The names of the columns indicate
#'     parameters that are simulated.  These are simulated for every
#'     observation in the solved system. When `sigma` is `NA` and you are using it with a
#'    `rxode2` ui model, the unexplained variability described by
#'    the `sigma` matrix are set to zero.
#'
#' @param sigmaLower Lower bounds for simulated unexplained variability (by default -Inf)
#'
#' @param sigmaUpper Upper bounds for simulated unexplained variability (by default Inf)
#'
#' @param sigmaXform When taking `sigma` values from the `thetaMat`
#'   simulations (using the separation strategy for covariance
#'   simulation), how should the `thetaMat` values be turned int
#'   standard deviation values:
#'
#'  - `identity` This is when standard deviation values are
#'    directly modeled by the `params` and `thetaMat` matrix
#'
#'  - `variance` This is when the `params` and `thetaMat`
#'     simulates the variance that are directly modeled by the
#'     `thetaMat` matrix
#'
#'  - `log` This is when the `params` and `thetaMat`
#'     simulates `log(sd)`
#'
#'   - `nlmixrSqrt` This is when the `params` and
#'     `thetaMat` simulates the inverse cholesky decomposed matrix
#'     with the `x\^2` modeled along the diagonal.  This only works
#'      with a diagonal matrix.
#'
#'   - `nlmixrLog` This is when the `params` and
#'     `thetaMat` simulates the inverse cholesky decomposed matrix
#'      with the `exp(x\^2)` along the diagonal.  This only works
#'      with a diagonal matrix.
#'
#'   - `nlmixrIdentity` This is when the `params` and
#'      `thetaMat` simulates the inverse cholesky decomposed matrix.
#'      This only works with a diagonal matrix.
#'
#'
#' @param sigmaDf Degrees of freedom of the sigma t-distribution.  By
#'     default it is equivalent to `Inf`, or a normal distribution.
#'
#' @param sigmaIsChol Boolean indicating if the sigma is in the
#'     Cholesky decomposition instead of a symmetric covariance
#'
#' @param sigmaSeparation separation strategy for sigma;
#'
#' Tells the type of separation strategy when
#' simulating covariance with parameter uncertainty with standard
#' deviations modeled in the `thetaMat` matrix.
#'
#' * `"lkj"` simulates the correlation matrix from the
#'   `rLKJ1` matrix with the distribution parameter `eta`
#'   equal to the degrees of freedom `nu` by `(nu-1)/2`
#'
#' *  `"separation"` simulates from the identity inverse Wishart
#'    covariance matrix with `nu` degrees of freedom.  This is then
#'    converted to a covariance matrix and augmented with the modeled
#'    standard deviations.  While computationally more complex than the
#'    `"lkj"` prior, it performs better when the covariance matrix
#'    size is greater or equal to 10
#'
#' *  `"auto"` chooses `"lkj"` when the dimension of the
#'    matrix is less than 10 and `"separation"` when greater
#'    than equal to 10.
#'
#' *  `"tnpri"` draws the sigma entries jointly from the `thetaMat`, the
#'    same way `omegaSeparation="tnpri"` does for the omega; `dfObs` is
#'    not used.
#'
#' *  `"invchol"` draws them on the inverse Cholesky scale, the same way
#'    `omegaSeparation="invchol"` does for the omega.
#'
#' @param dfObs Degrees of freedom to sample the unexplained variability matrix from the
#'        inverse Wishart distribution (scaled) or scaled inverse chi squared distribution.
#'
#' @param usePrior Whether the prior distributions specified in the model's
#'   `ini({})` block drive the uncertainty simulation.  `NA` (or `"auto"`,
#'   the default) uses them whenever the model has them and variability is
#'   being simulated (`nStud > 1`, or whatever `simVariability` forces);
#'   `TRUE` requires them, and is an error when the model has none or when
#'   no variability would be simulated; `FALSE` ignores them and falls back
#'   to a supplied `thetaMat`/`dfSub`.  In auto mode a `thetaMat` given at
#'   the call site, carried in the model's `meta` block, or from an nlmixr2
#'   fit's covariance takes precedence over the priors on the population
#'   parameters, which are then not read, so an estimate that is not its
#'   prior mean (a MAP estimate) still simulates; a prior entry it does not
#'   draw is named in a warning.  `TRUE` makes the priors replace it.  The prior degrees of
#'   freedom take precedence over a `dfSub` carried in `meta`, with a
#'   warning; one given at the call site wins over them instead.
#'
#' @param priorPdRetry How many times a prior draw of a covariance matrix is
#'   retried when it is not positive definite.  After that many tries the
#'   nearest positive definite matrix of the kept draws is used and a
#'   warning is given.  Only prior draws retry; `cvPost()` is unchanged.
#'
#' @param priorOmega Internal.  The per-block prior degrees of freedom of the
#'   omega, built from the `ini({})` block; not meant to be set directly.
#'
#' @param priorOmegaEl Internal.  Which `thetaMat` columns are omega elements
#'   of a joint prior; not meant to be set directly -- use
#'   `omegaSeparation="tnpri"`.
#'
#' @param priorSigmaEl Internal.  Which `thetaMat` columns are sigma elements
#'   of a joint prior; not meant to be set directly -- use
#'   `sigmaSeparation="tnpri"`.
#'
#' @param resample A character vector of model variables to resample
#'   from the input dataset; This sampling is done with replacement.
#'   When `NULL` or `FALSE` no resampling is done.  When
#'   `TRUE` resampling is done on all covariates in the input
#'   dataset
#'
#' @param resampleID boolean representing if the resampling should be
#'   done on an individual basis `TRUE` (ie. a whole patient is
#'   selected) or each covariate is resampled independent of the
#'   subject identifier `FALSE`.  When `resampleID=TRUE`
#'   correlations of parameters are retained, where as when
#'   `resampleID=FALSE` ignores patient covariate correaltions.
#'   Hence the default is `resampleID=TRUE`.
#'
#' @param returnType This tells what type of object is returned.  The
#'   currently supported types are:
#'
#' * `"rxSolve"` (default) will return a reactive data frame
#'      that can change easily change different pieces of the solve and
#'      update the data frame.  This is the currently standard solving
#'      method in rxode2,  is used for `rxSolve(object, ...)`, `solve(object,...)`,
#'
#' * `"data.frame"` -- returns a plain, non-reactive data
#'      frame; Currently very slightly faster than `returnType="matrix"`
#'
#' * `"matrix"` -- returns a plain matrix with column names attached
#'     to the solved object.  This is what is used `object$run` as well as `object$solve`
#'
#' * `"data.table"` -- returns a `data.table`; The `data.table` is
#'     created by reference (ie `setDt()`), which should be fast.
#'
#' * `"tbl"` or `"tibble"` returns a tibble format.
#'
#' @param addDosing Boolean indicating if the solve should add rxode2
#'     EVID and related columns.  This will also include dosing
#'     information and estimates at the doses.  Be default, rxode2
#'     only includes estimates at the observations. (default
#'     `FALSE`). When `addDosing` is `NULL`, only
#'     include `EVID=0` on solve and exclude any model-times or
#'     `EVID=2`. If `addDosing` is `NA` the classic
#'     `rxode2` EVID events are returned. When `addDosing` is `TRUE`
#'     add the event information in NONMEM-style format; If
#'     `subsetNonmem=FALSE` rxode2 will also include extra event types
#'     (`EVID`) for ending infusion and modeled times:
#'
#'
#' * `EVID=-1` when the modeled rate infusions are turned
#' off (matches `rate=-1`)
#'
#' * `EVID=-2` When the modeled duration infusions are
#' turned off (matches `rate=-2`)
#'
#' * `EVID=-10` When the specified `rate` infusions are
#' turned off (matches `rate>0`)
#'
#' * `EVID=-20` When the specified `dur` infusions are
#' turned off (matches `dur>0`)
#'
#' * `EVID=101,102,103,...` Modeled time where 101 is the
#' first model time, 102 is the second etc.
#'
#' @param keep Columns to keep from either the input dataset or the
#'     `iCov` dataset.  With the `iCov` dataset, the column
#'     is kept once per line.  For the input dataset, if any records
#'     are added to the data LOCF (Last Observation Carried forward)
#'     imputation is performed.
#'
#' @param drop Columns to drop from the output
#'
#' @param idFactor This boolean indicates if original ID values
#'     should be maintained. This changes the default sequentially
#'     ordered ID to a factor with the original ID values in the
#'     original dataset.  By default this is enabled.
#'
#' @param subsetNonmem subset to NONMEM compatible EVIDs only.  By
#'   default `TRUE`.
#'
#' @param scale a numeric named vector with scaling for ode
#'     parameters of the system.  The names must correspond to the
#'     parameter identifiers in the ODE specification. Each of the
#'     ODE variables will be divided by the scaling factor.  For
#'     example `scale=c(center=2)` will divide the center ODE
#'     variable by 2.
#'
#' @param amountUnits This supplies the dose units of a data frame
#'     supplied instead of an event table.  This is for importing the
#'     data as an rxode2 event table.
#'
#' @param timeUnits This supplies the time units of a data frame
#'     supplied instead of an event table.  This is for importing the
#'     data as an rxode2 event table.
#'
#' @param theta A vector of parameters that will be named `THETA\[#\]` and
#'     added to parameters
#'
#' @param eta A vector of parameters that will be named `ETA\[#\]` and
#'     added to parameters
#'
#' @param from When there is no observations in the event table,
#'     start observations at this value. By default this is zero.
#'
#' @param to When there is no observations in the event table, end
#'     observations at this value. By default this is 24 + maximum
#'     dose time.
#'
#' @param length.out The number of observations to create if there
#'     isn't any observations in the event table. By default this is 200.
#'
#' @param by When there are no observations in the event table, this
#'     is the amount to increment for the observations between `from`
#'     and `to`.
#'
#' @param warnIdSort Warn when a multi-row `params` data frame or
#'     matrix has an `id` column that does not list the data's
#'     subjects in data order (rows are used by position, not by
#'     `id`).  Data with one subject is exempt.
#'
#' @param warnDrop Warn if column(s) were supposed to be dropped, but
#'     were not present.
#'
#' @param nDisplayProgress An integer indicating the minimum number
#'     of c-based solves before a progress bar is shown.  By default
#'     this is 10,000.
#'
#' @param simVariability determines if the variability is simulated.
#'   When `NA` (default) this is determined by the solver.
#'
#' @param ... Other arguments including scaling factors for each
#'     compartment.  This includes \code{S# =} numeric will scale a compartment
#'     \code{#} by a dividing the compartment amount by the scale factor,
#'     like NONMEM.
#'
#' @param a when using `solve()`, this is equivalent to the
#'     `object` argument.  If you specify `object` later in
#'     the argument list it overwrites this parameter.
#'
#' @param b when using `solve()`, this is equivalent to the
#'     `params` argument.  If you specify `params` as a
#'     named argument, this overwrites the output
#'
#' @param updateObject This is an internally used flag to update the
#'     rxode2 solved object (when supplying an rxode2 solved object) as
#'     well as returning a new object.  You probably should not
#'     modify it's `FALSE` default unless you are willing to
#'     have unexpected results.
#'
#' @param cores Number of cores used in parallel ODE solving.  This
#'    is equivalent to calling [setRxThreads()]
#'
#' @param compileCores Number of cores a caller that compiles models in
#'   the background (a nlmixr2est fit's setup) gives those compiles; at most
#'   `min(3, compileCores)` build at once.  `NULL` (default) follows `cores`,
#'   so the solving and compiling cores can be set separately.
#'
#' @param lsodaSensBlock When `TRUE`, `method = "liblsoda"` solves a
#'   forward-sensitivity model (states `rx__sens_<state>_BY_<par>__`, from
#'   `calcSens` or `calcSens2`) with a block iteration matrix: only the
#'   `n` x `n` Jacobian of the original states is differenced and factored,
#'   and each sensitivity block is solved with it (the diagonal block of
#'   every sensitivity block is that matrix; the couplings between blocks
#'   are dropped from the Newton matrix, not from the right-hand side).  The
#'   solution is the same within the solver tolerance.  It needs far fewer
#'   right-hand side calls and a smaller factorization for models with many
#'   sensitivities, at the price of more corrector work (more steps on small
#'   stiff systems).  Models that are not in the sensitivity layout, and the
#'   other methods, ignore it.  Default `FALSE`: the full iteration matrix,
#'   factored by its block lower-triangular structure when the sensitivity
#'   names give it (one LU of the original states' Jacobian, block forward
#'   substitution), else dense.
#'
#' @param band Jacobian band of the stiff solver, for `method = "liblsoda"`,
#'   `"lsoda"`, `"bdf"` and `"cvode"` (with `cvodeLinSolver = "dense"` or
#'   `"band"`).  `"auto"` (default) takes the band from which states each
#'   `d/dt()` depends on and uses it for models of at least 20 states whose
#'   band is at most a quarter of them wide, such as method-of-lines PDEs
#'   (see `rxPde()`); `TRUE` uses it whenever it is narrower than the system;
#'   `FALSE` keeps the dense Jacobian; `c(ml, mu)` gives the lower and upper
#'   bandwidth directly (too narrow a band gives a wrong Jacobian).
#'
#' @param ssReset When `TRUE`, an `ss = 1` dose starts its steady-state search
#'   from the initial conditions, as NONMEM does; `ss = 3` always starts from
#'   the current state.  When `FALSE` (default) `ss = 1` also starts from the
#'   current state.  The two differ only for a nonlinear model whose steady
#'   state depends on where the search starts.  The ODE states of a `linCmt()`
#'   model are reset; its linear compartments are not.
#'
#' @param nCoresRV Number of cores used for the simulation of the
#'   sigma variables.  By default this is 1. To reproduce the results
#'   you need to run on the same platform with the same number of
#'   cores. This is the reason this is set to be one, regardless of
#'   what the number of cores are used in threaded ODE solving.
#'
#' @param nLlikAlloc The number of log likelihood endpoints that are
#'   used in the model.  This allows independent log likelihood per
#'   endpoint in focei for nlmixr2.  It likely shouldn't be set,
#'   though it won't hurt anything if you do (just may take up more
#'   memory for larger allocations).
#'
#' @inheritParams odeMethodToInt
#'
#' @inheritParams rxode2parse
#'
#' @param useStdPow This uses C's `pow` for exponentiation instead of
#'   R's `R_pow` or `R_pow_di`.  By default this is `FALSE`
#'
#' @param ss2cancelAllPending When `TRUE` the `SS=2` event type
#'   cancels all pending doses like `SS=1`.  When `FALSE` the pending
#'   doses not canceled with `SS=2` (the infusions started before
#'   `SS=2` occurred are canceled, though).
#'
#' @param addlKeepsCov This determines if a dose given at a time other
#'   than its record's (an additional dosing item or a dose moved by
#'   `alag()`) takes the time-varying covariates imputed at its actual
#'   dosing time (`FALSE`) or keeps the covariates at the record of the
#'   dose (`TRUE`, as NONMEM does).  By default `FALSE`, or `TRUE` with
#'   `nonmem = TRUE`.  With `FALSE` under `nocb`, an `addl` repeat's
#'   `alag()` reads the dose record it repeats, which schedules the repeat
#'   (NONMEM's `ALAG1`), while its `f()`, `dur()` and `rate()` read the
#'   record where it is given, as `F1`, `D1` and `R1` do, so they can read
#'   different records.
#'
#' @param addlCovAtTime Boolean that sets what an `addl` repeat that does
#'   not keep its covariates (`addlKeepsCov = FALSE`) reads for `alag()` and
#'   `f()` when a data record falls at exactly its time and the covariate is
#'   filled from earlier records (`locf`, or `midpoint`/`linear` with
#'   `naInterpolation = "locf"`).  When `TRUE` that record counts, so the
#'   repeat reads the covariate value in effect at its time, as
#'   `addlKeepsCov = FALSE` imputes it.  When `FALSE` only the records before
#'   the repeat count, as NONMEM does.  By default (`NULL`) this is `TRUE`,
#'   or `FALSE` with `nonmem = TRUE`.
#'
#' @param addlDropSs When there are steady state doses with an `addl`
#'   specification the steady state flag is dropped with repeated
#'   doses (when `TRUE`) or retained (when `FALSE`)
#'
#' @param addlDropPastObs When `TRUE` (default) and only observations are
#'   returned (`addDosing` is `FALSE` or `NULL`), an `addl` series of a
#'   subject with observations stops after its first repeat past the
#'   subject's last record, as later repeats cannot change the output.  It is off with `resample`, and doses
#'   into an `alag()` compartment, subjects whose time moves back, models
#'   with model times, `evid_()` pushes, `lead()`, `last()` or a negative
#'   `lag()`, and an event table already translated by [etTrans()] keep every
#'   repeat.
#'
#' @param ssAtDoseTime Boolean that when `TRUE` back calculates the
#'   steady concentration at the actual time of dose, otherwise when
#'   `FALSE` the doses are shifted
#'
#' @param naTimeHandle Determines what time of handling happens when
#'   the time becomes `NA`: current options are:
#'
#'  - `ignore` this ignores the `NA` time input and passes it through.
#'
#'  - `warn` (default) this will produce a warning at the end of the
#'     solve, but continues solving passing through the `NA` time
#'
#'  - `error` this will stop this solve if this is not a parallel
#'     solved ODE (otherwise stopping can crash R)
#'
#' @param zeroVarParamHandle Determines what happens when `params`
#'   supplies a value for an omega/sigma item whose variance is zero
#'   (say `eta.base ~ fix(0)`).  Such an item is dropped from the matrix
#'   that is simulated from and given to the model as a literal zero
#'   instead; the options are:
#'
#'  - `warn` (default) replace the supplied value with zero and warn
#'
#'  - `ignore` replace the supplied value with zero silently
#'
#'  - `keep` use the supplied value instead of zero
#'
#' @param ssSolved When `TRUE` this will return the solved steady
#'   state solutions for the linear compartment model.  When `FALSE`
#'   this will solve to steady state using the linear solutions
#'   instead.  This is only used when the method only has `linCmt()`
#'   and does not mix ODEs with the solution.  The default is `TRUE`.
#'
#' @param linCmtSensType The type of linear compartment
#'   sensitivity/gradients to use.  The current options are:
#'
#' - `auto` (the default) -- forward-mode automatic differentiation
#'   (`AD`).  On an optimized build forward mode is at least as fast as
#'   reverse mode for every number of requested sensitivity directions on
#'   every configuration (reverse is 2-4x slower on a three compartment
#'   oral model: its per-row tape build costs more than the extra forward
#'   passes), so `auto` resolves to `AD` on every solve path.
#'
#' - `ADr` -- reverse-mode automatic differentiation
#'   (`stan::math::jacobian`): each row is differentiated on its own
#'   nested tape with one adjoint sweep per compartment, independent of
#'   how many directions are requested.  The tape is per thread, so this
#'   solves across threads like `AD`.  Slower than `AD` on an optimized
#'   build; kept as an explicit option for validation.
#'
#' - `AD` -- forward-mode automatic differentiation
#'   (`stan::math::fvar`), differentiating the same analytic solution on
#'   the C++ stack with one pass per requested direction; matches `ADr`
#'   to round-off.
#'
#' - `ADm` -- the same forward-mode differentiation carrying every
#'   requested direction through a single pass, so the solution itself
#'   (each exponential, division and eigen-decomposition) is evaluated
#'   once instead of once per direction.  Bitwise identical to `AD`, and
#'   unlike the amortized ordinary-row path it also shares the work on
#'   steady-state rows.
#'
#' - `forward` -- forward sensitivity where the step size is
#'    determined by shi 2021 optimization (only once per problem)
#'
#' - `forwardG` -- forward sensitivity where the step size is determined by the
#'    Gill 1983 optimization for forward differences (only once per problem).
#'
#' - `central` -- central sensitivity where the step size is
#'    determined by shi 2021 optimization (only once per problem)
#'
#' - `forward3` -- three point central difference where step size is
#'   determined by shi 2021 optimization for central differences (only
#'   once per problem)
#'
#' - `endpoint5` -- five point endpoint difference where step size is
#'   determined by the shi 2021 optimization for central differences
#'   (only once per problem)
#'
#' - `fowardH` -- forward sensitivity where the step size is fixed
#'
#' - `centralH` -- central sensitivity where the step size is fixed
#'
#' - `forward3H` -- three point central difference where step size is fixed
#'
#' - `endpoint5H` -- five point endpoint difference where step size is fixed
#'
#' @param linCmtSensH The step size for the forward and central
#'   differences when using the option `centralH`, `forwardH`,
#'   `foward3H` or `endpoint5H` options.
#'
#' @param linCmtSensPhi Which state-transition matrix a `linCmt()`
#'   sensitivity row propagates through, if any.  `TRUE` (the default) or
#'   `2` assembles the matrix and its parameter derivatives from their
#'   closed form in the constants the theta window already holds; that costs
#'   about one kernel evaluation, so it is assembled for any interval and
#'   cached where the interval repeats, and it carries the depot and
#'   infusion terms.  `1` assembles it instead by probing the kernel with
#'   unit-basis prior states, which costs one evaluation per direction per
#'   column and so is only worth paying on an interval that repeats;
#'   rate-bearing rows are excluded.  `FALSE` or `0` evaluates the closed
#'   form row by row in the order earlier versions used.  All three are the
#'   same exact closed-form solution evaluated in a different order, so they
#'   can differ in the last few digits; use `FALSE` to reproduce earlier
#'   results digit for digit.
#'   With 'rxode2lincmt' 0.1.1.9002 or later this has no effect: its one
#'   kernel needs no transition matrix.
#'
#' @param nonmem Boolean that when `TRUE` evaluates statements that do not
#'   depend on a state (like NONMEM's `$PK`) with `time` set to the time of
#'   the data record that ends the interval being integrated, the way NONMEM
#'   calls `$PK` at its records.  `d/dt()` and state-dependent statements keep
#'   the continuous time (like `$DES`).  `addl` repeats, infusion ends,
#'   lagged doses and doses added while solving do not end an interval;
#'   `mtime()` times do.  `f()`, `rate()` and `dur()` of an `addl` repeat
#'   read the time of the first data record at or after it (NONMEM's `F1`,
#'   `R1` and `D1`), and `alag()` the time of the dose record it repeats
#'   (`ALAG1`).  A modeled rate (`rate()`, `RATE = -1`) is re-read on
#'   each interval from the record that ends it, like NONMEM's `R1` (see
#'   `rateAtDoseTime`).  Covariate interpolation is still set by
#'   `covsInterpolation`.  It also sets the default `tieOrder` to `"data"`
#'   and turns on `addlKeepsCov`, `durAtDoseTime` and `doseAtRecord`, and
#'   turns off `addlCovAtTime`, unless
#'   they are given.
#'   By default `FALSE`, when `f()`, `rate()` and `dur()` of an `addl` repeat
#'   read the actual time of the `addl` dose.
#'
#' @param tieOrder How records of a subject that share a time are processed:
#'   `"evid"` processes resets first, then doses, then observations, so the
#'   result does not depend on the row order of the data; `"data"` processes
#'   them in the order of the rows in the data, the way NONMEM does (records
#'   a row expands to, like the reset of an `evid=4` dose or `addl` repeats,
#'   follow that row).  Doses added while solving follow the records at the
#'   same time.  An event table already translated by [etTrans()] keeps the
#'   order it was translated with.  By default (`NULL`) this is `"data"`
#'   when `nonmem = TRUE` and `"evid"` otherwise.
#'
#' @param resetCancelsPending When `TRUE` (default), a reset (`evid` 3 or
#'   4) cancels the doses of the records processed before it that have not
#'   yet entered: the remaining `addl` repeats and lagged (`alag()`) doses,
#'   as NONMEM does; an `ss = 1` dose cancels the lagged doses too.  When
#'   `FALSE` they are given after the reset.  A dose
#'   added while solving is cancelled only when it is lagged past the reset,
#'   a reset added while solving cancels lagged doses but not `addl`
#'   repeats, and an event table already translated by [etTrans()] keeps the
#'   `addl` repeats it was translated with.
#'
#' @param checkModeledRateDur When `TRUE` (default), translating the data
#'   warns when a bolus dose goes into a compartment with a modeled
#'   `rate()`/`dur()` (data `rate` is not `-1`/`-2`, so the model value is
#'   ignored), and when a dose requests a modeled rate (`-1`) or duration
#'   (`-2`) the model does not define.  `FALSE` turns the check off.
#'
#' @param rateAtDoseTime Boolean that when `TRUE` keeps a modeled rate
#'   (`rate()`, `RATE = -1`) at the value read at its dose.  When `FALSE` (the
#'   default) the rate is re-read at each data record until the dose is
#'   delivered: the rate read at a record holds until the next one, or with
#'   `nonmem = TRUE` the rate read with a record applies to the interval it
#'   ends.  A re-read rate changes the rate and moves the end of the infusion
#'   so the dose amount is kept.  Steady-state doses, doses added while
#'   solving and event sensitivities always keep the rate of the dose (a solve
#'   of a model with forward sensitivities then differs from the same model
#'   without them when the rate can change during an infusion).  The adjoint
#'   reads a modeled rate at the dose, so an adjoint solve stops when the
#'   rate can change (it reads time, a state, `newind`, a covariate or a statement
#'   that does) and the data request a modeled rate, unless `rateAtDoseTime = TRUE`.
#'
#' @param durAtDoseTime Boolean that when `TRUE` keeps a modeled duration
#'   (`dur()`, `RATE = -2`) at the value read at its dose.  When `FALSE` it is
#'   re-read at each data record like a modeled rate (see `rateAtDoseTime`):
#'   the infusion then ends at its start plus the new duration, delivering
#'   what is left evenly, or stops delivering when that end has passed.  By
#'   default (`NULL`) this is `TRUE` with `nonmem = TRUE`, as NONMEM fixes
#'   `D1` at the dose, and `FALSE` otherwise.
#'
#' @param doseAtRecord Boolean that when `TRUE` reads a dose's `f()`,
#'   `alag()`, `rate()` and `dur()` at the dose's own data record, the way
#'   NONMEM reads `F`, `ALAG`, `R` and `D` from the one record a dose has: an
#'   infusion's stop removes the rate its start added and ends at the start's
#'   lagged time plus the duration, and the records a dose expands to (an
#'   infusion's stop, a steady-state dose's companions) read the dose
#'   record's covariates, also when `alag()` moves the records.  When `FALSE`
#'   rxode2 reads each of these records at its own time, so a covariate or
#'   `t` that changes during an infusion changes what its stop reads.  By
#'   default (`NULL`) this is `TRUE` with `nonmem = TRUE` and `FALSE`
#'   otherwise.
#'
#' @param ssMethod How an iterated steady state is found: `"anderson"` (the
#'   default) finds the fixed point of the one-cycle map with Anderson
#'   acceleration (Anderson 1965, \doi{10.1145/321296.321305}; in the form of
#'   Walker and Ni 2011, \doi{10.1137/10078356X}); `"iterate"` repeats the
#'   dosing cycle until its trough converges, as rxode2 did before.
#'   It applies to steady-state boluses and infusions once `minSS` doses are
#'   given and stops only when both the cycle residual and the change of the
#'   cycle's starting state meet `ssAtol`/`ssRtol`, so a slowly accumulating
#'   state (a long half-life against the dosing interval, a slow peripheral
#'   compartment or saturable elimination) converges in far fewer cycles and
#'   closer to the true steady state.  When the accelerated iteration stalls,
#'   diverges or reaches `maxSS` (eg. dosing above the elimination capacity,
#'   with no steady state) it restarts plain iteration from where acceleration
#'   began, so the result is that of `"iterate"`.  A fixed dose count
#'   (`minSS = maxSS`) and a `delay()` model always iterate.  See
#'   `bench/ss_anderson_1762.R` in the package sources for the benchmark
#'   behind the default.
#'
#' @param gpuBackend Where the GPU methods (`"gpuT54"`, `"gpuVern76"`,
#'   `"gpuRos54p"`, `"gpuT54+gpuRos54p"`, `"gpuVern76+gpuRos54p"`)
#'   integrate: `"opencl"` on an OpenCL device through the suggested
#'   `OpenCL` package, `"cpu"` with the same integrators built as host C on
#'   `cores` threads (at most [getRxThreads()]), or `"auto"` (the default) for OpenCL when a device with
#'   the requested precision is available and the CPU otherwise
#'   (`options(rxode2.gpuBackend=)` pins what `"auto"` picks).  See
#'   [rxGpuInfo()].
#'
#' @param gpuDevice OpenCL device (its `index` in `rxGpuInfo()$devices`);
#'   `NULL` (the default) prefers a GPU with the requested precision.
#'
#' @param gpuPrecision `"double"` (the default) or `"float"` (OpenCL only).
#'
#' @param gpuBatch The most subjects the GPU methods integrate in one round
#'   (default 16384).  Each needs its own scratch while it waits.
#'
#' @param linCmtGillK The total number of possible steps to determine the
#'     optimal forward/central difference step size per parameter (by
#'     the Gill 1983 method).  If 0, no optimal step size is
#'     determined.  Otherwise this is the optimal step size
#'     determined.
#'
#' @param linCmtGillStep When looking for the optimal forward difference
#'     step size, this is This is the step size to increase the
#'     initial estimate by.  So each iteration the new step size =
#'     (prior step size)*gillStep
#'
#' @param linCmtGillFtol The gillFtol is the gradient error tolerance that
#'     is acceptable before issuing a warning/error about the gradient estimates.
#'
#' @param linCmtScale The scale of the linear compartment model.  This
#'   is applied to sensitivity approximation using numeric
#'   differences.  When `TRUE` or `NULL` use default scaling, when
#'   `FALSE` use no scaling.  If it is one element numeric, the value
#'   is duplicated 7 times and applies to all the parameters.
#'   Otherwise this is a seven element numeric vector implying the
#'   scaling for each of the linear compartmental model parameters.
#'
#' @param linCmtHcmt This represents the compartments considered when
#'   optimizing the forward difference step size.  When a character
#'   vector it can be any of the following (multiple allowed):
#'
#'   - `"depot"` -- depot compartment
#'
#'   - `"central"` -- central compartment
#'
#'   - `"peripheral1"` -- peripheral compartment
#'
#'   - `"peripheral2"` -- second peripheral compartment
#'
#'   - `"concentration"` -- concentration value (i.e. central
#'      compartment/volume)
#'
#' @param linCmtHmeanI This represents the type of sum done for each
#'   time-point of the linear solved systems (as defined by `"linCmtHcmt"`).
#'
#'  - `"arithmetic"` -- gives the arithmetic mean
#'
#'  - `"geometric"` -- gives the geometric mean
#'
#'  - `"harmonic"` -- gives the harmonic mean
#'
#' @param linCmtHmeanO This represents the type of sum done for the
#'   overall problem of the linear solved systems (first each time
#'   point mean is calculated with `linCmtHmeanI`).
#'
#' - `"arithmetic"` -- gives the arithmetic mean
#'
#' - `"geometric"` -- gives the geometric mean
#'
#' - `"harmonic"` -- gives the harmonic mean
#'
#' @param linCmtSuspect The tolerance for gradients in linear
#'   compartment solutions to re-compute when gradients seem to be
#'   zero.
#'
#' @param linCmtGillRtol The relative tolerance used for Gill 1983
#'   optimal step size determination.
#'
#' @param linCmtShiErr Shi difference error
#'
#' @param linCmtShiMax The maximum number of steps for the
#'   optimization of the forward-difference step size in linear
#'   compartment numeric difference.
#'
#' @param linCmtForwardMax The maximum number of points in a forward
#'   difference to take while calculating the gradients.  This is an
#'   integer from 1 to 3.  There is at least 1 extra point taken for
#'   gradient calculation, if the gradient is suspect another is taken
#'   (if this value is 2), and finally a third is calculated if the
#'   gradient is still suspect.
#'
#' @param maxExtra Integer; maximum number of events (doses and
#'   observations) that `evid_()` may push per individual per solve.
#'   When an individual exceeds this limit the solve is aborted for
#'   that individual (output filled with `NA`) and an error is raised
#'   after the full parallel solve completes.  Set to `0L` to allow
#'   unlimited pushes (use with care -- cascading `evid_()` calls can
#'   grow without bound).  Default is `100L`.
#'
#' @param indOwnAlloc Logical; when `TRUE` each individual's `dose`,
#'   `ii`, `all_times`, and `solve` arrays are allocated independently
#'   via `malloc`/`calloc` rather than as pointers into a single
#'   global buffer.  This enables per-individual reallocation for dose
#'   and observation-pushing with `evid_()` and related
#'   functions. When `FALSE` these arrays are allocated as a single
#'   global buffer, which is slightly faster and slightly more memory
#'   efficient but does not allow for dynamic dosing/observations.  By
#'   default this is `NA` which automatically decides based on if
#'   there is any dosing or observation pushing in the model.
#'
#' @param serializeFile Controls serialization-driven solves. When
#'   this is a file path, `rxSolve()` writes the pre-integration
#'   serialized state to that file and returns the file path invisibly
#'   without running the solve. When this is `TRUE`, `rxSolve()`
#'   writes the serialized state to a temporary `.rxbin` file, solves
#'   by reloading from that file, returns the solve result, and then
#'   removes the temporary file (mostly for testing). When solving
#'   from an existing serialization file via `rxSolve(model,
#'   "state.rxbin")`, only the model and serialization file are
#'   allowed because the file already stores the solve inputs and
#'   controls.
#'
#' @param dense Logical; when `TRUE` and the method supports dense output,
#'   enables continuous interpolation so the solver can take large internal
#'   steps and reconstruct the solution cheaply at each observation time.
#'   Dense-capable single methods are `"dop853"`, `"dop5"`, `"bs"`, `"ros4"`,
#'   `"cvode"` and `"liblsoda"` (which interpolates between its own steps
#'   either way; `dense = TRUE` lifts the `hmax` default).  `"dop853+ros4"` is the only dense AutoSwitch composite: the
#'   secondary must be dense too (`"ros4"` is the only stiff method that is),
#'   and handing a dense segment from the primary to the secondary mid-segment
#'   is implemented for a `"dop853"` primary.  Other composites solve densely
#'   only if you drop the secondary.  A warning is issued and `dense` is set to
#'   `FALSE` when a composite stiff secondary does not support dense output.
#'   Silently ignored for non-dense single methods.  Not yet supported for
#'   `linCmt()` models (a warning is emitted and the standard path is used
#'   instead).
#'
#' @param cvodeLinSolver Character; selects the linear solver used by the CVODE
#'   integrator when `method = "cvode"`.  Ignored for all other methods.
#'   Available choices and when to use them:
#'
#'   * `"dense"` (default) -- Direct LU factorization of the full Jacobian.
#'     Best for small to medium systems (typically fewer than ~50 compartments).
#'     Requires `O(n^2)` storage and `O(n^3)` work per Newton iteration.
#'
#'   * `"band"` -- Banded LU factorization, with the bandwidth from `band`
#'     (by default taken from which states each `d/dt()` depends on, and
#'     used whenever it is narrower than the system).  Suited to
#'     method-of-lines PDE models (see `rxPde()`), whose Jacobian is banded;
#'     falls back to `"dense"` when the band is as wide as the system.  With
#'     `"dense"` the band is still used when `band` selects it.
#'
#'   * `"gmres"` -- Generalized Minimal Residual iterative Krylov solver.
#'     Avoids explicit Jacobian formation, making it practical for large stiff
#'     systems (tens to hundreds of compartments) where LU factorization would
#'     dominate runtime.  Generally the first iterative solver to try.
#'
#'   * `"bicgstab"` -- Bi-Conjugate Gradient Stabilized iterative Krylov
#'     solver.  Similar use case to `"gmres"` but can converge faster on some
#'     non-symmetric problems.  Try if `"gmres"` is slow or fails to converge.
#'
#'   * `"tfqmr"` -- Transpose-Free Quasi-Minimal Residual iterative Krylov
#'     solver.  Another alternative for large systems; avoids the matrix
#'     transpose required by classical QMR.
#'
#'   For most pharmacometric models with fewer than ~50 compartments the default
#'   `"dense"` solver is fastest.  Switch to an iterative solver (`"gmres"` is
#'   a good first choice) only for large QSP or PBPK models where Jacobian
#'   factorization becomes the bottleneck.
#'
#' @param autoSwitchNonstifftol Numeric in `(0, 1]`; the stiffness ratio at
#'   which an interval is called stiff.  Each accepted step of a `dop853`
#'   primary estimates the dominant eigenvalue and forms
#'   `rho * h / S(dop853)` with `S(dop853) = 6.1`; a step above
#'   `autoSwitchNonstifftol` is a stiff verdict, and 15 verdicts hand the rest
#'   of the interval to the stiff secondary.  Only a `dop853` primary carries
#'   this estimate; any other primary switches when it fails.  Default `9/10`.
#'
#' @param autoSwitchStifftol Numeric in `(0, 1]`; the same ratio, but applied
#'   once the subject has already switched at least once -- that is, on the
#'   optimistic re-probe of the primary rather than on the first attempt.
#'   Lowering it below `autoSwitchNonstifftol` makes the re-probe give up
#'   sooner, so stiff mode is stickier.  Default `9/10`, equal to
#'   `autoSwitchNonstifftol`, i.e. a re-probe behaves like a first probe.
#'
#' @param autoSwitchDtfac Accepted for backwards compatibility and currently
#'   inert.  It scaled a suggested step size across a switch, for a predictive
#'   switching scheme that has been replaced by the reactive one described
#'   above.  Default `2.0`.
#'
#' @param autoSwitchMaxStiff Integer; number of consecutive intervals in which
#'   the primary reported stiffness before the solve stops probing it and stays
#'   on the stiff secondary.  Default `10L`.
#'
#' @param autoSwitchMaxNonstiff Integer; intervals to spend on the stiff
#'   secondary before optimistically probing the primary again.  Each probe
#'   that fails doubles the wait (capped at 64x), so a persistently stiff
#'   subject stops paying for probes.  Default `3L`.
#'
#' @param autoSwitchStiffFirst Logical; when `TRUE`, start each subject solve
#'   with the stiff solver instead of the non-stiff primary.  Default `FALSE`.
#'
#' @param autoSwitchSwitchMax Non-negative integer; minimum number of
#'   integration intervals that must elapse after a switch before the solver
#'   is allowed to switch back in the opposite direction.  Acts as an
#'   oscillation guard, and raises `autoSwitchMaxNonstiff` when it is larger.
#'   Set to `0L` to leave the wait to `autoSwitchMaxNonstiff` alone.
#'   Default `5L`.
#'
#' @param stiff2 Integer method code for the stiff secondary solver used in
#'   AutoSwitch composite methods.  Normally set automatically when `method` is
#'   a composite string of the form `"primary+stiff"` (e.g.
#'   `"dop853+ros4"`); the `"+"` notation is the preferred way to configure
#'   composite solving and `stiff2` need not be supplied directly.  When
#'   supplied as a raw integer it must be a stiff method code as returned by
#'   [odeMethodToInt()]; `0L` (the default) disables the stiff secondary and
#'   causes the solver to run as a plain non-composite method.  Dense output
#'   (`dense = TRUE`) is silently disabled when `stiff2` names a stiff method
#'   that does not support dense output; `"ros4"` (code `13L`) is the only
#'   stiff secondary that does support it.
#'
#' @param useLinCmt Logical; when `TRUE` and a function-style
#'   (`ini()`/`model()`) model contains linear-compartment ODEs that can be solved analytically,
#'   automatically convert them to a `linCmt()` call before solving.
#'   The detection and conversion use [odeToLin()]; the converted
#'   model is cached so the compilation cost is paid only once.  A
#'   model whose ODEs carry a term `linCmt()` cannot represent (an
#'   exogenous input such as `transit()` absorption, a zero-order or
#'   endogenous production rate, or a dose carried in a covariate
#'   column), or whose rates `linCmt()` would not rebuild exactly from
#'   the parameter names, or whose compartments it would renumber
#'   under event data addressing them by index, is solved with its
#'   original ODEs.  Set to `FALSE` to keep the original ODE solver.  This flag is also
#'   stored in the returned [rxControl()] object so that downstream
#'   hooks (e.g. in nlmixr2) can read and apply it.  The default is a
#'   `useLinCmt` set in the model's meta block, else the
#'   `rxode2.useLinCmt` option, or `FALSE` when it is unset.
#'
#' @param file Character string giving a file path prefix for out-of-memory
#'   chunk solving. When set, `rxSolve()` splits subjects into chunks, writes
#'   each chunk's result to `<file>_chunk_NNNNN.parquet` and its parameters
#'   to `<file>_params_NNNNN.parquet` (or `.rds` if `arrow` is unavailable),
#'   and returns an `rxSolveOom` object. The manifest is saved to
#'   `<file>_manifest.rds`; together they persist after the session ends. Set to `NULL` (default) to use the
#'   normal in-memory path.
#'
#'   A chunked solve draws the parameters once in the parent so that every
#'   chunk shares them, which is what keeps subjects in different chunks in
#'   the same study.  Four things that draw cannot express are a clear error
#'   rather than a quietly different answer: a joint (TNPRI) draw of the
#'   omega/sigma entries a `thetaMat` carries, sigma uncertainty
#'   (`dfObs > 0`), a per-subject parameter `data.frame`/`matrix` alongside an
#'   `omega`/`thetaMat`, and `nSub` greater than the number of subjects the
#'   event table has.
#'
#' @param chunkSize Integer; number of subjects per chunk when `file` is
#'   set. If `NULL` (default), the chunk size is auto-computed from available
#'   free RAM using `rxMemoryEstimate()`; with `parallel = n` that RAM is
#'   shared among the `n` daemons, less a per-daemon session overhead.
#'
#' @param parallel Integer; number of `mirai` daemons to use for parallel
#'   chunk solving when `file` is set. `0L` (default) uses serial solving.
#'   Requires the `mirai` package.  Each daemon holds a chunk at once, so an
#'   automatic `chunkSize` is sized for `1/n` of the free RAM.
#'
#' @return An \dQuote{rxSolve} solve object that stores the solved
#'   value in a special data.frame or other type as determined by
#'   `returnType`. By default this has as many rows as there are
#'   sampled time points and as many columns as system variables (as
#'   defined by the ODEs and additional assignments in the rxode2 model
#'   code).  It also stores information about the call to allow
#'   dynamic updating of the solved object.
#'
#'   The operations for the object are similar to a data-frame, but
#'   expand the `$` and `[[""]]` access operators and assignment
#'   operators to resolve based on different parameter values, initial
#'   conditions, solver parameters, or events (by updating the `time`
#'   variable).
#'
#'   You can call the [eventTable()] methods on the solved object to
#'   update the event table and resolve the system of equations.
#'
#' @section Failed subjects:
#'
#' A subject the solver cannot finish (for example a step it cannot take,
#' `maxsteps` exceeded, or a state that becomes non-finite) has `NA` for its
#' states, and anything computed from them, in every row, and `rxSolve()` warns
#' "some ID(s) could not solve the ODEs correctly" ("some ID(s) did not
#' converge the inductive linearization" for `method = "indLin"`). This needs
#' an `id`, `sim.id` or `resetno` column in the output to say which subject
#' failed; even when every subject fails it is a warning. When the output has
#' no such column (one subject, one simulation and no reset that restarts
#' time) the failure is an error, "could not solve the system" ("inductive
#' linearization did not converge" for `method = "indLin"`). Some failures are
#' errors with or without these columns: a modeled `alag()`, `rate()`, `dur()`
#' or `f()` that gives `NA`, a model `method = "vv"` cannot integrate, more
#' than `maxExtra` `evid_()` pushes, and a duration given with a steady-state
#' infusion. The per-subject reasons are printed before the warning or error,
#' unless the most recent `rxode2()` compile ran under [suppressMessages()].
#' There is no option to return `NA` rows for a lone subject; solve it together
#' with a second subject (for example two rows of `params`) and keep its rows,
#' or catch the error with [tryCatch()]. A package solving through rxode2's C
#' interface gets the same answer from `rxDfSolveRefused()`.
#'
#' @references
#'
#'  "New Scaling and Squaring Algorithm for the Matrix Exponential", by
#'  Awad H. Al-Mohy and Nicholas J. Higham, August 2009
#'
#' Roger B. Sidje (1998).  EXPOKIT: Software package for computing
#' matrix exponentials.  ACM - Transactions on Mathematical Software
#' *24*(1), 130-156.
#'
#' Hindmarsh, A. C.
#' *ODEPACK, A Systematized Collection of ODE Solvers*.
#' Scientific Computing, R. S. Stepleman et al. (Eds.),
#' North-Holland, Amsterdam, 1983, pp. 55-64.
#'
#' Petzold, L. R.
#' *Automatic Selection of Methods for Solving Stiff and Nonstiff
#' Systems of Ordinary Differential Equations*.
#' Siam J. Sci. Stat. Comput. 4 (1983), pp. 136-148.
#'
#' Hairer, E., Norsett, S. P., and Wanner, G.
#' *Solving ordinary differential equations I, nonstiff problems*.
#' 2nd edition, Springer Series in Computational Mathematics,
#' Springer-Verlag (1993).
#'
#' @seealso [rxode2()]
#' @author Matthew Fidler, Melissa Hallow and  Wenping Wang
#' @export
#' @family Solving
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     tka <- log(1); tcl <- log(0.1); tv <- log(10)
#'     eta.cl ~ 0.1
#'   })
#'   model({
#'     ka <- exp(tka); cl <- exp(tcl + eta.cl); v <- exp(tv)
#'     d/dt(depot) <- -ka * depot
#'     d/dt(center) <- ka * depot - cl / v * center
#'     cp <- center / v
#'   })
#' }
#' ev <- et(amt = 100, ii = 24, addl = 2) |> et(0:72)
#' # typical subject (between-subject variability removed)
#' s <- rxSolve(mod, ev, omega = NA)
#' head(s)
#' # change a parameter on the solved object; it re-solves
#' s$tka <- log(2)
#' head(s)
#' # 10 subjects with between-subject variability
#' s2 <- rxSolve(mod, ev, nSub = 10, seed = 42)
#' }
rxSolve <- function(
  object,
  params = NULL,
  events = NULL,
  inits = NULL,
  scale = NULL,
  method = c(
    "liblsoda",
    "lsoda",
    "dop853",
    "indLin",
    "f78",
    "rk4",
    "ck54",
    "ab",
    "abm",
    "dop5",
    "bs",
    "ros4",
    "iem",
    "sem",
    "sb3a",
    "sb3am4",
    "vv",
    "mm",
    "em",
    "cvode",
    "trapz",
    "ssp3",
    "f32",
    "rk43",
    "dop54",
    "vern65",
    "vern76",
    "dop87",
    "vern98",
    "ros43",
    "ros6",
    "ros54p",
    "gpuT54",
    "gpuVern76",
    "gpuRos54p",
    "gpuT54+gpuRos54p",
    "gpuVern76+gpuRos54p",
    "backwardEuler",
    "gauss6",
    "iiic6",
    "radauiia5",
    "geng5",
    "sdirk43",
    "euler",
    "midpoint",
    "heun",
    "ssp22",
    "rk3",
    "ssp53",
    "s4",
    "r4",
    "ls44",
    "ls54",
    "ssp54",
    "s5",
    "rk5",
    "c5",
    "l5",
    "lk5a",
    "lk5b",
    "b6",
    "s7",
    "s8_10",
    "cv8",
    "s8_12",
    "s10",
    "z10",
    "o10",
    "h10",
    "dp54",
    "v65e",
    "v76e",
    "dp87",
    "v98e",
    "ssp33",
    "bs32",
    "ssp43",
    "f45",
    "t54",
    "s54",
    "pp54",
    "pp54b",
    "bs54",
    "ss54",
    "dp65",
    "c65",
    "tp64",
    "v65r",
    "v65",
    "dverk65",
    "tf65",
    "tp75",
    "tmy7",
    "tmy7s",
    "v76r",
    "ss76",
    "v78",
    "dverk78",
    "dp85",
    "tp86",
    "v87e",
    "v87r",
    "ev87",
    "k87",
    "f89",
    "v89",
    "t98a",
    "v98r",
    "s98",
    "f108",
    "c108",
    "b109",
    "s1110a",
    "f1210",
    "o129",
    "f1412",
    "lsode",
    "bdf",
    "rk4s",
    "eulers",
    "midpoints",
    "heuns",
    "dop5s",
    "dop853s",
    "ck54s",
    "bs32s",
    "vern65s",
    "vern76s",
    "dop87s",
    "f78s",
    "ros4s",
    "radauiia5s",
    "backwardEulers",
    "gauss6s",
    "sdirk43s",
    "iiic6s",
    "ros43s",
    "ros6s",
    "geng5s",
    "rk3s",
    "rk43s",
    "cvodesadj",
    "liblsodaadj",
    "abs",
    "dop54s",
    "dp54s",
    "vern98s",
    "f45s",
    "t54s",
    "pp54s",
    "pp54bs",
    "bs54s",
    "ss54s",
    "dp65s",
    "c65s",
    "tp64s",
    "v65rs",
    "dverk65s",
    "tf65s",
    "tp75s",
    "tmy7sadj",
    "tmy7adj",
    "v76rs",
    "ss76s",
    "v78s",
    "dverk78s",
    "dp85s",
    "tp86s",
    "v87es",
    "v87rs",
    "ev87s",
    "k87s",
    "v89s",
    "t98as",
    "v98rs",
    "s98s",
    "c108s",
    "b109s",
    "s1110as",
    "o129s"
  ),

  sigdig = NULL,
  atol = 1.0e-8,
  rtol = 1.0e-6,
  maxsteps = 70000L,
  hmin = 0,
  hmax = NA_real_,
  hmaxSd = 0,
  hini = 0,
  maxordn = 12L,
  maxords = 5L,
  order = 5L,
  ...,
  cores,
  covsInterpolation = c("locf", "linear", "nocb", "midpoint", "spline", "pchip"),
  naInterpolation = c("locf", "nocb"),
  keepInterpolation = c("na", "locf", "nocb"),
  addCov = TRUE,
  sigma = NULL,
  sigmaDf = NULL,
  sigmaLower = -Inf,
  sigmaUpper = Inf,
  nCoresRV = 1L,
  sigmaIsChol = FALSE,
  sigmaSeparation = c("auto", "lkj", "separation", "tnpri", "invchol"),
  sigmaXform = c("identity", "variance", "log", "nlmixrSqrt", "nlmixrLog", "nlmixrIdentity"),
  nDisplayProgress = 10000L,
  amountUnits = NA_character_,
  timeUnits = "hours",
  theta = NULL,
  thetaLower = -Inf,
  thetaUpper = Inf,
  eta = NULL,
  addDosing = FALSE,
  stateTrim = Inf,
  updateObject = FALSE,
  omega = NULL,
  omegaDf = NULL,
  omegaIsChol = FALSE,
  omegaSeparation = c("auto", "lkj", "separation", "tnpri", "invchol"),
  omegaXform = c("variance", "identity", "log", "nlmixrSqrt", "nlmixrLog", "nlmixrIdentity"),
  omegaLower = -Inf,
  omegaUpper = Inf,
  nSub = 1L,
  thetaMat = NULL,
  thetaDf = NULL,
  thetaIsChol = FALSE,
  nStud = 1L,
  dfSub = 0.0,
  dfObs = 0.0,
  returnType = c("rxSolve", "matrix", "data.frame", "data.frame.TBS", "data.table", "tbl", "tibble"),
  seed = NULL,
  nsim = NULL,
  minSS = 10L,
  maxSS = 10000L,
  infSSstep = 12,
  strictSS = TRUE,
  istateReset = TRUE,
  subsetNonmem = TRUE,
  maxAtolRtolFactor = 0.1,
  from = NULL,
  to = NULL,
  by = NULL,
  length.out = NULL,
  iCov = NULL,
  keep = NULL,
  indLinPhiTol = 1e-7,
  indLinPhiM = 0L,
  indLinMatExpType = c("Al-Mohy", "expokit", "arma", "taylor"),
  indLinMatExpOrder = 6L,
  drop = NULL,
  idFactor = TRUE,
  mxhnil = 0,
  hmxi = 0.0,
  warnIdSort = TRUE,
  warnDrop = TRUE,
  ssAtol = 1.0e-8,
  ssRtol = 1.0e-6,
  safeZero = TRUE,
  safeLog = TRUE,
  safePow = TRUE,
  sumType = c("pairwise", "fsum", "kahan", "neumaier", "c"),
  prodType = c("long double", "double", "logify"),
  resample = NULL,
  resampleID = TRUE,
  maxwhile = 100000,
  atolSens = 1.0e-8,
  rtolSens = 1.0e-6,
  ssAtolSens = 1.0e-8,
  ssRtolSens = 1.0e-6,
  simVariability = NA,
  nLlikAlloc = NULL,
  useStdPow = FALSE,
  naTimeHandle = c("ignore", "warn", "error"),
  addlKeepsCov = FALSE,
  addlDropSs = TRUE,
  ssAtDoseTime = TRUE,
  ss2cancelAllPending = FALSE,
  ssSolved = TRUE,
  linCmtSensType = c(
    "auto",
    "endpoint5",
    "endpoint5G",
    "forward3",
    "forward3G",
    "AD",
    "ADm",
    "ADr",
    "central",
    "forward",
    "forwardG",
    "forwardH",
    "centralH",
    "forward3H",
    "endpointH5",
    "forwardG"
  ),
  linCmtSensH = 0.0001,
  linCmtSensPhi = TRUE,
  nonmem = FALSE,
  tieOrder = NULL,
  rateAtDoseTime = FALSE,
  durAtDoseTime = NULL,
  doseAtRecord = NULL,
  addlCovAtTime = NULL,
  ssCmt = NULL,
  resetCancelsPending = TRUE,
  checkModeledRateDur = TRUE,
  addlDropPastObs = TRUE,
  ssMethod = c("anderson", "iterate"),
  gpuBackend = c("auto", "opencl", "cpu"),
  gpuDevice = NULL,
  gpuPrecision = c("double", "float"),
  gpuBatch = 16384L,
  linCmtGillFtol = 0,
  linCmtGillK = 20L,
  linCmtGillStep = 4,
  linCmtGillRtol = sqrt(.Machine$double.eps),
  linCmtShiErr = sqrt(.Machine$double.eps),
  linCmtShiMax = 20L,
  linCmtScale = FALSE,
  linCmtHcmt = NULL,
  linCmtHmeanI = c("geometric", "arithmetic", "harmonic"),
  linCmtHmeanO = c("geometric", "arithmetic", "harmonic"),
  linCmtSuspect = 1e-6,
  linCmtForwardMax = 2L,
  indOwnAlloc = NA,
  maxExtra = 1000L,
  tolFactor = NULL,
  serializeFile = NULL,
  dense = FALSE,
  cvodeLinSolver = c("dense", "band", "gmres", "bicgstab", "tfqmr"),
  autoSwitchNonstifftol = 9 / 10,
  autoSwitchStifftol = 9 / 10,
  autoSwitchDtfac = 2.0,
  autoSwitchMaxStiff = 10L,
  autoSwitchMaxNonstiff = 3L,
  autoSwitchStiffFirst = FALSE,
  autoSwitchSwitchMax = 5L,
  stiff2 = 0L,
  useLinCmt = getOption("rxode2.useLinCmt", FALSE),
  file = NULL,
  chunkSize = NULL,
  parallel = 0L,
  zeroVarParamHandle = c("warn", "ignore", "keep"),
  indLinStepSearch = c("secant", "exact", "none"),
  indLinMaxIter = 20L,
  indLinRichardson = c("auto", "always", "never", "always4", "always5"),
  indLinIteration = c("auto", "picard", "newton", "exprb", "exprb32"),
  indLinJac = c("auto", "symbolic", "fd"),
  indLinForcing = c("ramp", "constant"),
  usePrior = NA,
  priorPdRetry = 10L,
  priorOmega = NULL,
  priorOmegaEl = NULL,
  priorSigmaEl = NULL,
  compileCores = NULL,
  lsodaSensBlock = FALSE,
  band = "auto",
  ssReset = FALSE,
  envir = parent.frame()
) {
  .udfEnvLocal(list(envir, parent.frame(1))) # nolint
  if (is.null(object)) {
    .xtra <- list(...)
    ## The control this branch builds is a pure function of the arguments
    ## supplied to it and of three options, so a solve that repeats a control
    ## (a simulation loop, an optimizer calling rxSolve per iteration) returns
    ## the control built last time instead of defaulting and re-validating
    ## ~130 fields.  .rxControlMemoKey() returns NULL for a call whose result
    ## depends on anything else, and only a build that returns is stored, so a
    ## call that stops is never served from here.
    .memoKey <- .rxControlMemoKey(match.call(expand.dots = FALSE), environment(), .xtra)
    if (!is.null(.memoKey) && identical(.rxControlMemo$key, .memoKey)) {
      return(.rxControlMemo$value)
    }
    .nxtra <- names(.xtra)
    .w <- which(regexpr("^[Ss][0-9]+$", .nxtra) != -1)
    if (length(.w) > 0) {
      for (.arg in .w) {
        checkmate::assertNumeric(.xtra[[.arg]], lower = 0, finite = TRUE, len = 1, .var.name = .nxtra[.arg])
      }
      .bad <- .nxtra[-.w]
    } else {
      .bad <- .nxtra
    }
    .bad <- .bad[!(.bad %in% c(".setupOnly", "keepF", ".zeros", ".simNames"))]
    if (length(.bad) > 0) {
      if ("transitAbs" %in% .bad) {
        stop("'transitAbs' is no longer supported, use 'evid=7' instead", call. = FALSE)
      }
      stop("unused argument: ", paste(paste0("'", .bad, "'", sep = ""), collapse = ", "), call. = FALSE)
    }
    if (checkmate::testIntegerish(sigmaXform, len = 1L, lower = 1L, upper = 6L, any.missing = FALSE)) {
      .sigmaXform <- as.integer(sigmaXform)
    } else {
      .sigmaXform <- c(
        "variance" = 6L,
        "log" = 5L,
        "identity" = 4L,
        "nlmixrSqrt" = 1L,
        "nlmixrLog" = 2L,
        "nlmixrIdentity" = 3L
      )[match.arg(sigmaXform)]
    }

    if (checkmate::testIntegerish(linCmtHmeanI, len = 1L, lower = 1L, upper = 3L, any.missing = FALSE)) {} else if (
      checkmate::testCharacter(linCmtHmeanI, any.missing = FALSE)
    ) {
      linCmtHmeanI <- c("arithmetic" = 1L, "geometric" = 2L, "harmonic" = 3L)[match.arg(linCmtHmeanI)]
    } else {
      stop(
        "linCmtHmeanI must be a character vector of 'arithmetic', 'geometric', or 'harmonic' or an integer between 1 and 3", # nolint: line_length_linter.
        call. = FALSE
      )
    }

    if (checkmate::testIntegerish(linCmtHmeanO, len = 1L, lower = 1L, upper = 3L, any.missing = FALSE)) {} else if (
      checkmate::testCharacter(linCmtHmeanO, any.missing = FALSE)
    ) {
      linCmtHmeanO <- c("arithmetic" = 1L, "geometric" = 2L, "harmonic" = 3L)[match.arg(linCmtHmeanO)]
    } else {
      stop(
        "linCmtHmeanO must be a character vector of 'arithmetic', 'geometric', or 'harmonic' or an integer between 1 and 3", # nolint: line_length_linter.
        call. = FALSE
      )
    }

    checkmate::assertNumeric(linCmtSuspect, lower = 0, finite = TRUE, len = 1)
    checkmate::assertIntegerish(linCmtForwardMax, lower = 1, upper = 3, any.missing = FALSE)

    if (is.null(linCmtHcmt)) {
      linCmtHcmt <- 1L
    } else if (checkmate::testIntegerish(linCmtHcmt, len = 1L, lower = 1L, upper = 31L, any.missing = FALSE)) {
      # ok value
    } else if (checkmate::testCharacter(linCmtHcmt, any.missing = FALSE)) {
      .vars <- match.arg(
        linCmtHcmt,
        c("depot", "central", "peripheral1", "peripheral2", "concentration"),
        several.ok = TRUE
      )
      linCmtHcmt <- sum(vapply(
        .vars,
        function(x) {
          switch(x, depot = 8L, central = 1L, peripheral1 = 2L, peripheral2 = 4L, concentration = 16L)
        },
        integer(1)
      ))
    } else {
      stop(
        "linCmtHcmt must be a character vector of 'depot', 'central', 'peripheral1', 'peripheral2', or 'concentration' or an integer between 1 and 31", # nolint: line_length_linter.
        call. = FALSE
      )
    }

    if (checkmate::testIntegerish(omegaXform, len = 1L, lower = 1L, upper = 6L, any.missing = FALSE)) {
      .omegaXform <- as.integer(omegaXform)
    } else {
      .omegaXform <- c(
        "variance" = 6L,
        "log" = 5L,
        "identity" = 4L,
        "nlmixrSqrt" = 1L,
        "nlmixrLog" = 2L,
        "nlmixrIdentity" = 3L
      )[match.arg(omegaXform)]
    }
    ## the seed is only stored here; the solve applies it (#1550)
    if (checkmate::testIntegerish(nsim, len = 1, lower = 1, any.missing = FALSE)) {
      if (
        nSub == 1L &&
          (rxIs(params, "rxEt") || rxIs(events, "rxEt") || rxIs(params, "eventTable") || rxIs(events, "eventTable"))
      ) {
        nSub <- as.integer(nsim)
      } else if (nStud == 1L) {
        nStud <- as.integer(nsim)
      }
    }
    method <- odeMethodToInt(method)
    if (length(method) == 2L && !is.null(names(method)) && "primary" %in% names(method)) {
      stiff2 <- as.integer(unname(method["stiff"]))
      method <- as.integer(unname(method["primary"]))
    } else {
      stiff2 <- as.integer(stiff2)
    }
    checkmate::assertNumeric(as.numeric(autoSwitchNonstifftol), lower = 0, upper = 1, len = 1, any.missing = FALSE)
    checkmate::assertNumeric(as.numeric(autoSwitchStifftol), lower = 0, upper = 1, len = 1, any.missing = FALSE)
    checkmate::assertNumeric(as.numeric(autoSwitchDtfac), lower = 1, len = 1, any.missing = FALSE)
    checkmate::assertIntegerish(autoSwitchMaxStiff, lower = 1L, len = 1, any.missing = FALSE)
    checkmate::assertIntegerish(autoSwitchMaxNonstiff, lower = 1L, len = 1, any.missing = FALSE)
    checkmate::assertIntegerish(autoSwitchSwitchMax, lower = 0L, len = 1, any.missing = FALSE)
    if (is.logical(autoSwitchStiffFirst)) {
      checkmate::assertLogical(autoSwitchStiffFirst, len = 1, any.missing = FALSE)
    } else {
      checkmate::assertIntegerish(autoSwitchStiffFirst, lower = 0L, upper = 1L, len = 1, any.missing = FALSE)
    }
    if (checkmate::testIntegerish(cvodeLinSolver, len = 1, lower = 1L, upper = 5L, any.missing = FALSE)) {
      cvodeLinSolver <- as.integer(cvodeLinSolver)
    } else {
      cvodeLinSolver <- c("dense" = 1L, "band" = 2L, "gmres" = 3L, "bicgstab" = 4L, "tfqmr" = 5L)[match.arg(
        cvodeLinSolver
      )]
    }
    if (checkmate::testIntegerish(returnType, len = 1, lower = 0, upper = 5, any.missing = FALSE)) {
      returnType <- as.integer(returnType)
    } else {
      .matrixIdx <- c(
        "rxSolve" = 0L,
        "matrix" = 1L,
        "data.frame" = 2L,
        "data.frame.TBS" = 3L,
        "data.table" = 4L,
        "tbl" = 5L,
        "tibble" = 5L
      )
      returnType <- .matrixIdx[match.arg(returnType)]
    }
    if (checkmate::testIntegerish(covsInterpolation, len = 1, lower = 0, upper = 5, any.missing = FALSE)) {
      covsInterpolation <- as.integer(covsInterpolation)
    } else {
      covsInterpolation <- c(
        "linear" = 0L,
        "locf" = 1L,
        "nocb" = 2L,
        "midpoint" = 3L,
        "spline" = 4L,
        "pchip" = 5L
      )[match.arg(covsInterpolation)]
    }
    if (checkmate::testIntegerish(naInterpolation, len = 1, lower = 0, upper = 1, any.missing = FALSE)) {
      naInterpolation <- as.integer(naInterpolation)
    } else {
      naInterpolation <- c("locf" = 1L, "nocb" = 0L)[match.arg(naInterpolation)]
    }
    if (checkmate::testIntegerish(keepInterpolation, len = 1, lower = 0, upper = 2, any.missing = FALSE)) {
      keepInterpolation <- as.integer(keepInterpolation)
    } else {
      keepInterpolation <- c("locf" = 1L, "nocb" = 0L, "na" = 2L)[match.arg(keepInterpolation)]
    }
    if (missing(naTimeHandle) && !is.null(getOption("rxode2.naTimeHandle", NULL))) {
      naTimeHandle <- getOption("rxode2.naTimeHandle")
    }
    if (checkmate::testIntegerish(naTimeHandle, len = 1, lower = 1, upper = 3, any.missing = FALSE)) {
      naTimeHandle <- as.integer(naTimeHandle)
    } else {
      naTimeHandle <- c("ignore" = 1L, "warn" = 2L, "error" = 3L)[match.arg(naTimeHandle)]
    }
    if (
      missing(zeroVarParamHandle) &&
        !is.null(getOption("rxode2.zeroVarParamHandle", NULL))
    ) {
      zeroVarParamHandle <- getOption("rxode2.zeroVarParamHandle")
    }
    zeroVarParamHandle <- match.arg(zeroVarParamHandle)
    if (any(names(.xtra) == "covs")) {
      stop("covariates can no longer be specified by 'covs' include them in the event dataset", .call = FALSE)
    }
    if (missing(cores)) {
      cores <- 0L
    } else if (!missing(cores)) {
      checkmate::assertIntegerish(cores, lower = 0L, len = 1)
      cores <- as.integer(cores)
    }
    checkmate::assertLogical(lsodaSensBlock, any.missing = FALSE, len = 1)
    band <- .rxBandControl(band)
    checkmate::assertLogical(ssReset, any.missing = FALSE, len = 1)
    if (!is.null(compileCores)) {
      checkmate::assertIntegerish(compileCores, lower = 0L, len = 1, any.missing = FALSE)
      compileCores <- as.integer(compileCores)
    }
    if (inherits(sigma, "logical")) {
      .sigma <- sigma
    } else if (inherits(sigma, "character")) {
      .sigma <- sigma
      checkmate::assertNumeric(dfObs, lower = length(sigma), finite = TRUE, any.missing = FALSE, len = 1)
    } else {
      .sigma <- lotri(sigma)
    }
    if (inherits(omega, "logical")) {
      .omega <- omega
    } else if (inherits(omega, "character")) {
      .omega <- omega
      checkmate::testNumeric(dfSub, lower = length(omega), finite = TRUE, any.missing = FALSE, len = 1)
    } else if (inherits(omega, "lotri")) {
      .omega <- omega
    } else {
      .omega <- lotri(omega)
    }
    if (checkmate::testIntegerish(indLinMatExpType, len = 1, lower = 1, upper = 4, any.missing = FALSE)) {
      .indLinMatExpType <- as.integer(indLinMatExpType)
    } else {
      .indLinMatExpTypeIdx <- c("Al-Mohy" = 3L, "arma" = 1L, "expokit" = 2L, "taylor" = 4L)
      .indLinMatExpType <- .indLinMatExpTypeIdx[match.arg(indLinMatExpType)]
    }
    if (checkmate::testIntegerish(sumType, len = 1, lower = 1, upper = 5, any.missing = FALSE)) {
      .sum <- as.integer(sumType)
    } else {
      .sum <- c("pairwise" = 1L, "fsum" = 2L, "kahan" = 3L, "neumaier" = 4L, "c" = 5L)[match.arg(sumType)]
    }
    if (checkmate::testIntegerish(linCmtSensType)) {
      .linCmtSensType <- as.integer(linCmtSensType)
    } else {
      .linCmtSensType <- c(
        "AD" = 3L, # forward-mode AD (fvar), one pass per direction
        "ADm" = 32L, # forward-mode AD, all directions in one pass
        "ADr" = 31L, # reverse-mode AD (what "auto" resolves to)
        "forward" = 1L,
        "central" = 2L,
        "forward3" = 4L,
        "endpoint5" = 5L,
        # Gill differences
        "forwardG" = 6L,
        "forward3G" = 7L,
        "endpoint5G" = 8L,
        # Fixed step sizes
        "forward3H" = 40L,
        "endpoint5H" = 50L,
        "forwardH" = 10L,
        "centralH" = 20L,
        "auto" = 100L
      )[match.arg(linCmtSensType)]
    }
    if (is.logical(linCmtScale)) {
      checkmate::assertLogical(linCmtScale, len = 1, any.missing = FALSE)
      if (linCmtScale) {
        linCmtScale <- c(1, 1, 1, 1, 1, 1, 1)
      } else {
        linCmtScale <- c(0, 0, 0, 0, 0, 0, 0) # only first needs to be zero
      }
    }
    if (is.null(linCmtScale)) {
      linCmtScale <- c(1, 1, 1, 1, 1, 1, 1)
    }
    if (checkmate::testNumeric(linCmtScale, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)) {
      linCmtScale <- rep(linCmtScale, 7L)
    }
    # 7 is RX_LINCMT_SCALE_N in rxode2parseStruct.h, the entries the solve
    # copies and saves: one per linCmt() parameter
    checkmate::assertNumeric(linCmtScale, lower = 0, finite = TRUE, any.missing = FALSE, len = 7)
    checkmate::assertNumeric(linCmtSensH, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)
    # a control list built by an earlier rxControl() hands this back as the
    # integer it stores, so coerce before asserting rather than demanding
    # the user-facing logical here.  An integer selects WHICH transition
    # matrix: 0 off, 1 probe-built, 2 closed form; TRUE is the default one.
    if (is.logical(linCmtSensPhi)) {
      checkmate::assertLogical(linCmtSensPhi, any.missing = FALSE, len = 1)
      # TRUE selects the closed-form matrix (2); the probe-built one (1) is
      # kept but has to be named
      .linCmtSensPhi <- if (linCmtSensPhi) 2L else 0L
    } else {
      checkmate::assertIntegerish(linCmtSensPhi, lower = 0, upper = 2, any.missing = FALSE, len = 1)
      .linCmtSensPhi <- as.integer(linCmtSensPhi)
    }
    checkmate::assertLogical(nonmem, any.missing = FALSE, len = 1)
    if (is.null(tieOrder)) {
      tieOrder <- if (nonmem) "data" else "evid"
    }
    checkmate::assertChoice(tieOrder, c("evid", "data"))
    checkmate::assertLogical(rateAtDoseTime, any.missing = FALSE, len = 1)
    if (is.null(durAtDoseTime)) {
      # NONMEM fixes D1 at the dose
      durAtDoseTime <- nonmem
    }
    checkmate::assertLogical(durAtDoseTime, any.missing = FALSE, len = 1)
    if (is.null(doseAtRecord)) {
      # NONMEM reads a dose's F, ALAG, R and D from its one record
      doseAtRecord <- nonmem
    }
    checkmate::assertLogical(doseAtRecord, any.missing = FALSE, len = 1)
    if (is.null(addlCovAtTime)) {
      # NONMEM reads only the records before an addl repeat
      addlCovAtTime <- !nonmem
    }
    checkmate::assertLogical(addlCovAtTime, any.missing = FALSE, len = 1)
    .rxAssertSsCmt(ssCmt)
    checkmate::assertLogical(resetCancelsPending, any.missing = FALSE, len = 1)
    checkmate::assertLogical(checkModeledRateDur, any.missing = FALSE, len = 1)
    checkmate::assertLogical(addlDropPastObs, any.missing = FALSE, len = 1)
    if (checkmate::testIntegerish(ssMethod, len = 1, lower = 0, upper = 1, any.missing = FALSE)) {
      .ssMethod <- as.integer(ssMethod)
    } else {
      .ssMethod <- match(match.arg(ssMethod), c("iterate", "anderson")) - 1L
    }
    gpuBackend <- match.arg(gpuBackend)
    gpuPrecision <- match.arg(gpuPrecision)
    checkmate::assertIntegerish(gpuDevice, lower = 1, len = 1, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertIntegerish(gpuBatch, lower = 1, len = 1, any.missing = FALSE)
    if (nonmem && missing(addlKeepsCov)) {
      # NONMEM keeps a dose record's covariates with the dose
      addlKeepsCov <- TRUE
    }
    checkmate::assertNumeric(linCmtGillFtol, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertIntegerish(linCmtGillK, lower = 0, any.missing = FALSE, len = 1)
    checkmate::assertNumeric(linCmtGillStep, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertNumeric(linCmtGillRtol, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)

    checkmate::assertNumeric(linCmtShiErr, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertIntegerish(linCmtShiMax, lower = 0, any.missing = FALSE, len = 1)

    if (checkmate::testIntegerish(prodType, len = 1, lower = 1, upper = 3, any.missing = FALSE)) {
      .prod <- as.integer(prodType)
    } else {
      .prod <- c("long double" = 1L, "double" = 1L, "logify" = 1L)[match.arg(prodType)]
    }

    if (checkmate::testIntegerish(strictSS, len = 1, lower = 0, upper = 1, any.missing = FALSE)) {
      strictSS <- as.integer(strictSS)
    } else {
      checkmate::assertLogical(strictSS, any.missing = FALSE, len = 1)
      strictSS <- as.integer(strictSS)
    }
    checkmate::assertIntegerish(indLinMatExpOrder, len = 1, lower = 1, any.missing = FALSE)
    indLinMatExpOrder <- as.integer(indLinMatExpOrder)
    if (!checkmate::testIntegerish(safeZero, lower = 0, upper = 1, len = 1, any.missing = FALSE)) {
      checkmate::assertLogical(safeZero, len = 1, any.missing = FALSE)
    }
    safeZero <- as.integer(safeZero)
    if (!checkmate::testIntegerish(safeLog, lower = 0, upper = 2, len = 1, any.missing = FALSE)) {
      checkmate::assertLogical(safeLog, len = 1, any.missing = FALSE)
    }
    safeLog <- as.integer(safeLog)
    if (!checkmate::testIntegerish(safePow, lower = 0, upper = 1, len = 1, any.missing = FALSE)) {
      checkmate::assertLogical(safePow, len = 1, any.missing = FALSE)
    }
    if (!checkmate::testIntegerish(indOwnAlloc, lower = -1, upper = 1, len = 1, any.missing = FALSE)) {
      checkmate::assertLogical(indOwnAlloc, len = 1, any.missing = TRUE)
      if (is.na(indOwnAlloc)) {
        indOwnAlloc <- -1L
      } else {
        indOwnAlloc <- as.integer(indOwnAlloc)
      }
    }
    safePow <- as.integer(safePow)
    if (is.null(scale)) {} else if (is.list(scale)) {
      checkmate::assertList(scale, types = "double", any.missing = FALSE, names = "strict")
      lapply(names(scale), function(n) {
        checkmate::assertNumeric(scale[[n]], lower = 0, finite = TRUE, any.missing = FALSE, len = 1, .var.name = n)
      })
    } else {
      checkmate::assertNumeric(scale, lower = 0, finite = TRUE, any.missing = FALSE, names = "strict")
    }
    if (!is.null(sigdig)) {
      checkmate::assertNumeric(sigdig, lower = 2, finite = TRUE, any.missing = FALSE, len = 1)
      # `sigdig` sets the ODE solver tolerances with ONE simple, solver-independent
      # formula: the `rtol` exponent IS `sigdig`, and `atol` sits three orders below.
      # Keeping it uniform (same for stiff, non-stiff and auto-switch solvers) makes
      # it easy to document and lets an optimizer converge to exactly the precision
      # the solve supports (a caller keys its convergence tolerance to `10^-sigdig`
      # too).  Sensitivity solves match the main solve; steady-state runs looser.
      .sigRtol <- 10^(-sigdig)
      .sigAtol <- 10^(-sigdig - 3)
      if (missing(atol)) {
        atol <- .sigAtol
      }
      if (missing(rtol)) {
        rtol <- .sigRtol
      }
      # sensitivity solves match the main solve (gradients/covariances are built
      # from them); steady-state solves run one order looser than the main solve
      if (missing(atolSens)) {
        atolSens <- .sigAtol
      }
      if (missing(rtolSens)) {
        rtolSens <- .sigRtol
      }
      if (missing(ssAtol)) {
        ssAtol <- 10 * .sigAtol
      }
      if (missing(ssRtol)) {
        ssRtol <- 10 * .sigRtol
      }
      if (missing(ssAtolSens)) {
        ssAtolSens <- 10 * .sigAtol
      }
      if (missing(ssRtolSens)) {
        ssRtolSens <- 10 * .sigRtol
      }
    }
    .rxAssertPositiveTol(atol, min.len = 1)
    checkmate::assertNumeric(rtol, lower = 0, finite = TRUE, any.missing = FALSE, min.len = 1)
    .rxAssertPositiveTol(atolSens, len = 1)
    checkmate::assertNumeric(rtolSens, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)
    .rxAssertPositiveTol(ssAtol, min.len = 1)
    checkmate::assertNumeric(ssRtol, lower = 0, finite = TRUE, any.missing = FALSE, min.len = 1)
    .rxAssertPositiveTol(ssAtolSens, len = 1)
    checkmate::assertNumeric(ssRtolSens, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertIntegerish(maxsteps, lower = 1, any.missing = FALSE, len = 1)
    maxsteps <- as.integer(maxsteps)
    checkmate::assertNumeric(hmin, lower = 0, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertNumeric(hmax, lower = 0, any.missing = TRUE, null.ok = TRUE, finite = TRUE, len = 1)
    checkmate::assertNumeric(hmaxSd, lower = 0, any.missing = FALSE, null.ok = FALSE, finite = TRUE, len = 1)
    checkmate::assertNumeric(hini, lower = 0, any.missing = FALSE, null.ok = FALSE, finite = TRUE, len = 1)
    checkmate::assertIntegerish(maxordn, lower = 1, upper = 12, any.missing = FALSE, len = 1)
    maxordn <- as.integer(maxordn)
    if (method == 8L || method == 9L || method == 19L) {
      if (method == 19L) {
        checkmate::assertIntegerish(order, lower = 1, any.missing = FALSE, len = 1)
      } else {
        checkmate::assertIntegerish(order, lower = 1, upper = 8, any.missing = FALSE, len = 1)
      }
      maxordn <- as.integer(order)
    }
    checkmate::assertIntegerish(maxords, lower = 1, upper = 5, any.missing = FALSE, len = 1)
    maxords <- as.integer(maxords)
    checkmate::assertIntegerish(mxhnil, lower = 0, any.missing = FALSE, len = 1)
    mxhnil <- as.integer(mxhnil)
    checkmate::assertIntegerish(hmxi, lower = 0, any.missing = FALSE, len = 1)
    checkmate::assertLogical(istateReset, any.missing = TRUE, len = 1)
    if (isFALSE(istateReset)) {
      warning("'istateReset' is deprecated and ignored; the solver always restarts after an event", call. = FALSE)
    }
    istateReset <- TRUE
    checkmate::assertLogical(simVariability, len = 1)
    ## `usePrior=NA` is "auto" (use the priors when the model has them and
    ## variability is being simulated); the string spelling is accepted so
    ## `usePrior="auto"` reads the way the documentation does
    .usePrior <- usePrior
    if (is.character(.usePrior)) {
      .usePrior <- switch(match.arg(.usePrior, c("auto", "true", "false")), auto = NA, true = TRUE, false = FALSE)
    }
    checkmate::assertLogical(.usePrior, len = 1)
    checkmate::assertIntegerish(priorPdRetry, len = 1, lower = 1, any.missing = FALSE)
    priorPdRetry <- as.integer(priorPdRetry)
    checkmate::assertLogical(dense, len = 1, any.missing = FALSE)
    if (isTRUE(dense) && stiff2 > 0L && stiff2 != 13L) {
      warning(
        "dense output is not supported for the stiff method of this composite; ignoring dense=TRUE",
        call. = FALSE
      )
      dense <- FALSE
    }
    if (
      isTRUE(dense) && method %in% c(0L, 2L, 10L, 11L, 13L, 21L) && (stiff2 == 0L || stiff2 == 13L) && missing(hmax)
    ) {
      ## .minfo("dense=TRUE: setting hmax=NULL so the solver can take steps larger than the observation spacing")
      hmax <- NULL
    }
    if (isTRUE(dense) && method == 7L) {
      warning("dense output is not supported for ck54. Ignoring dense=TRUE", call. = FALSE)
      dense <- FALSE
    }
    if (checkmate::testIntegerish(indLinStepSearch, len = 1, lower = 0, upper = 2, any.missing = FALSE)) {
      .indLinStepSearch <- as.integer(indLinStepSearch)
    } else {
      .indLinStepSearch <- unname(c("none" = 0L, "secant" = 1L, "exact" = 2L)[match.arg(indLinStepSearch)])
    }
    checkmate::assertIntegerish(indLinMaxIter, len = 1, lower = 1, any.missing = FALSE)
    indLinMaxIter <- as.integer(indLinMaxIter)
    if (is.logical(indLinRichardson) && length(indLinRichardson) == 1L && !is.na(indLinRichardson)) {
      .indLinRichardson <- as.integer(indLinRichardson)
    } else if (checkmate::testIntegerish(indLinRichardson, len = 1, lower = 0, upper = 4, any.missing = FALSE)) {
      .indLinRichardson <- as.integer(indLinRichardson)
    } else {
      .indLinRichardson <- unname(c("never" = 0L, "always" = 1L, "auto" = 2L, "always4" = 3L, "always5" = 4L)[match.arg(
        indLinRichardson
      )])
    }
    if (checkmate::testIntegerish(indLinIteration, len = 1, lower = 0, upper = 4, any.missing = FALSE)) {
      .indLinIteration <- as.integer(indLinIteration)
    } else {
      .indLinIteration <- unname(c("picard" = 0L, "newton" = 1L, "exprb" = 2L, "auto" = 3L, "exprb32" = 4L)[match.arg(
        indLinIteration
      )])
    }
    if (checkmate::testIntegerish(indLinJac, len = 1, lower = 0, upper = 2, any.missing = FALSE)) {
      .indLinJac <- as.integer(indLinJac)
    } else {
      .indLinJac <- unname(c("auto" = 0L, "symbolic" = 1L, "fd" = 2L)[match.arg(indLinJac)])
    }
    if (checkmate::testIntegerish(indLinForcing, len = 1, lower = 0, upper = 1, any.missing = FALSE)) {
      .indLinForcing <- as.integer(indLinForcing)
    } else {
      .indLinForcing <- unname(c("constant" = 0L, "ramp" = 1L)[match.arg(indLinForcing)])
    }
    checkmate::assertNumeric(indLinPhiTol, lower = 0, any.missing = FALSE, len = 1)
    checkmate::assertIntegerish(indLinPhiM, lower = 0L, any.missing = FALSE, len = 1)
    indLinPhiM <- as.integer(indLinPhiM)
    checkmate::assertIntegerish(minSS, lower = 1L, any.missing = FALSE, len = 1)
    checkmate::assertIntegerish(maxSS, lower = 1L, any.missing = FALSE, len = 1)
    if (maxSS < minSS) {
      stop("'maxSS' must be at least 'minSS'", call. = FALSE)
    }
    checkmate::assertNumeric(infSSstep, lower = 6, any.missing = FALSE, len = 1)
    checkmate::assertNumeric(
      maxAtolRtolFactor,
      lower = 0.01,
      any.missing = FALSE,
      finite = TRUE,
      null.ok = FALSE,
      len = 1
    )
    if (!is.null(tolFactor)) {
      checkmate::assertNumeric(tolFactor, lower = 1.0, finite = TRUE, any.missing = FALSE, .var.name = "tolFactor")
    }
    checkmate::assertNumeric(from, null.ok = TRUE, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertNumeric(to, null.ok = TRUE, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertNumeric(by, null.ok = TRUE, finite = TRUE, any.missing = FALSE, len = 1)
    checkmate::assertIntegerish(length.out, lower = 0, any.missing = FALSE, null.ok = TRUE, len = 1)
    checkmate::assertLogical(addCov, len = 1, any.missing = FALSE)
    checkmate::assertIntegerish(nCoresRV, len = 1, lower = 1)
    checkmate::assertLogical(sigmaIsChol, len = 1, any.missing = FALSE)
    checkmate::assertIntegerish(nDisplayProgress, len = 1, lower = 100, any.missing = FALSE)
    checkmate::assertCharacter(amountUnits, any.missing = TRUE, len = 1)
    checkmate::assertCharacter(timeUnits, any.missing = TRUE, len = 1)
    checkmate::assertLogical(addDosing, any.missing = TRUE, null.ok = TRUE, len = 1)
    checkmate::assertLogical(subsetNonmem, any.missing = FALSE, null.ok = FALSE, len = 1)
    checkmate::assertNumeric(sigmaDf, any.missing = FALSE, lower = 0, len = 1, null.ok = TRUE)
    checkmate::assertNumeric(stateTrim, min.len = 1, max.len = 2)
    checkmate::assertLogical(updateObject, len = 1, any.missing = FALSE)
    checkmate::assertNumeric(omegaDf, any.missing = FALSE, lower = 0, len = 1, null.ok = TRUE)
    checkmate::assertLogical(omegaIsChol, len = 1, any.missing = FALSE)
    checkmate::assertIntegerish(nSub, len = 1, lower = 1)
    nSub <- as.integer(nSub)
    checkmate::assertMatrix(thetaMat, col.names = "strict", null.ok = TRUE, mode = "numeric")
    checkmate::assertNumeric(thetaDf, any.missing = FALSE, lower = 0, len = 1, null.ok = TRUE)
    checkmate::assertLogical(thetaIsChol, len = 1, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertIntegerish(nStud, len = 1, any.missing = FALSE, lower = 1)
    checkmate::assertNumeric(dfSub, len = 1, any.missing = FALSE, finite = TRUE, lower = 0.0)
    checkmate::assertNumeric(dfObs, len = 1, any.missing = FALSE, finite = TRUE, lower = 0.0)
    # iCov = data.frame
    checkmate::assertDataFrame(iCov, null.ok = TRUE)
    .invalidKeep <- c("id", "sim.id", "resetno", "time")
    .invalidKeep <- intersect(tolower(keep), tolower(.invalidKeep))
    if (length(.invalidKeep) > 0) {
      .w <- which(tolower(keep) %in% .invalidKeep)
      keep <- keep[-.w]
      warning(
        "'keep' contains ",
        paste(.invalidKeep, collapse = ", "),
        "\nwhich are output when needed, ignoring these items",
        call. = FALSE
      )
    }
    .invalidKeep <- c("evid", "ss", "amt", "rate", "dur", "ii")
    .invalidKeep <- intersect(tolower(keep), tolower(.invalidKeep))
    if (length(.invalidKeep) > 0) {
      stop(
        "'keep' cannot contain ",
        paste(.invalidKeep, collapse = ", "),
        "\nconsider using addDosing=TRUE or merging to original dataset",
        call. = FALSE
      )
    }
    .invalidKeep <- c("rxLambda", "rxYj", "rxLow", "rxHi")
    .invalidKeep <- intersect(tolower(keep), tolower(.invalidKeep))
    if (length(.invalidKeep) > 0) {
      stop(
        "'keep' cannot contain ",
        paste(.invalidKeep, collapse = ", "),
        "\nconsider using returnType=\"data.frame.TBS\"",
        call. = FALSE
      )
    }
    checkmate::assertCharacter(drop, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertLogical(warnDrop, len = 1, any.missing = FALSE)
    checkmate::assertNumeric(omegaLower, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertNumeric(omegaUpper, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertNumeric(sigmaLower, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertNumeric(sigmaUpper, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertNumeric(thetaLower, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertNumeric(thetaUpper, any.missing = FALSE, null.ok = TRUE)
    checkmate::assertLogical(idFactor, any.missing = FALSE)
    checkmate::assertLogical(warnIdSort, any.missing = FALSE)
    if (is.null(resample)) {} else if (checkmate::testLogical(resample)) {
      checkmate::assertLogical(resample, any.missing = FALSE, len = 1)
    } else {
      checkmate::assertCharacter(resample, min.len = 1, any.missing = FALSE, unique = TRUE)
    }
    checkmate::assertLogical(resampleID, null.ok = FALSE, any.missing = FALSE, len = 1)
    checkmate::assertIntegerish(maxwhile, lower = 20, len = 1)
    checkmate::assertIntegerish(maxExtra, lower = 0, len = 1)
    if (!is.null(serializeFile)) {
      if (isTRUE(serializeFile)) {} else if (
        checkmate::testCharacter(serializeFile, len = 1, any.missing = FALSE)
      ) {} else {
        stop("'serializeFile' must be TRUE or a single file path", call. = FALSE)
      }
    }
    if (!is.null(file)) {
      checkmate::assertCharacter(file, len = 1, any.missing = FALSE)
    }
    if (!is.null(chunkSize)) {
      checkmate::assertIntegerish(chunkSize, lower = 1, len = 1)
    }
    checkmate::assertIntegerish(parallel, lower = 0, len = 1)
    parallel <- as.integer(parallel)
    if (!is.null(nLlikAlloc)) {
      checkmate::assertIntegerish(nLlikAlloc, lower = 1, len = 1, any.missing = FALSE)
    }
    if (checkmate::testLogical(useStdPow)) {
      checkmate::assertLogical(useStdPow, len = 1, any.missing = FALSE)
    } else {
      checkmate::assertIntegerish(useStdPow, lower = 0, upper = 1, len = 1, any.missing = FALSE)
    }
    checkmate::assertLogical(addlKeepsCov, any.missing = FALSE, null.ok = FALSE, len = 1)
    checkmate::assertLogical(addlDropSs, any.missing = FALSE, null.ok = FALSE, len = 1)
    checkmate::assertLogical(ssAtDoseTime, any.missing = FALSE, null.ok = FALSE, len = 1)
    checkmate::assertLogical(ss2cancelAllPending, any.missing = FALSE, null.ok = FALSE, len = 1)
    checkmate::assertLogical(ssSolved, any.missing = FALSE, null.ok = FALSE, len = 1)
    useStdPow <- as.integer(useStdPow)
    maxwhile <- as.integer(maxwhile)
    maxExtra <- as.integer(maxExtra)
    .zeros <- .xtra$.zeros
    # the omega/sigma names simeta(n)/simeps(n) index, before any are dropped
    .simNames <- .rxSimNames(.xtra$.simNames, .omega, .sigma)
    if (inherits(.omega, "matrix")) {
      .w <- which(diag(.omega) == 0.0)
      if (length(.w) > 0) {
        # name boundaries if they are not named
        .dimnames <- dimnames(.omega)[[2]]
        if (length(omegaLower) == length(.dimnames) && is.null(names(omegaLower))) {
          names(omegaLower) <- .dimnames
        }
        if (length(omegaUpper) == length(.dimnames) && is.null(names(omegaUpper))) {
          names(omegaUpper) <- .dimnames
        }
        .zeros <- c(.zeros, .dimnames[.w])
        if (length(.w) == length(.dimnames)) {
          .omega <- NULL
        } else {
          .omega <- .omega[-.w, -.w, drop = FALSE]
        }
      }
    }
    if (inherits(.sigma, "matrix")) {
      .w <- which(diag(.sigma) == 0.0)
      if (length(.w) > 0) {
        # name boundaries if they are not named
        .dimnames <- dimnames(.sigma)[[2]]
        if (length(sigmaLower) == length(.dimnames) && is.null(names(sigmaLower))) {
          names(sigmaLower) <- .dimnames
        }
        if (length(sigmaUpper) == length(.dimnames) && is.null(names(sigmaUpper))) {
          names(sigmaUpper) <- .dimnames
        }
        .zeros <- c(.zeros, .dimnames[.w])
        if (length(.w) == length(.dimnames)) {
          .sigma <- NULL
        } else {
          .sigma <- .sigma[-.w, -.w, drop = FALSE]
        }
      }
    }
    .ret <- list(
      scale = scale, #
      method = method, #
      atol = atol, #
      rtol = rtol, #
      maxsteps = maxsteps, #
      hmin = hmin, #
      hmax = hmax, #
      hini = hini, #
      maxordn = maxordn, #
      maxords = maxords, #
      covsInterpolation = covsInterpolation, #
      addCov = addCov, #
      returnType = returnType, #
      sigma = .sigma, #
      sigmaDf = sigmaDf, #
      nCoresRV = nCoresRV, #
      sigmaIsChol = sigmaIsChol, #
      sigmaSeparation = match.arg(sigmaSeparation),
      sigmaXform = .sigmaXform, #
      nDisplayProgress = nDisplayProgress, #
      amountUnits = amountUnits, #
      timeUnits = timeUnits, #
      addDosing = addDosing, #
      stateTrim = stateTrim, #
      updateObject = updateObject, #
      omega = .omega, #
      omegaDf = omegaDf, #
      omegaIsChol = omegaIsChol, #
      omegaSeparation = match.arg(omegaSeparation),
      omegaXform = .omegaXform,
      nSub = nSub, #
      thetaMat = thetaMat, #
      thetaDf = thetaDf, #
      thetaIsChol = thetaIsChol, #
      nStud = nStud, #
      dfSub = dfSub, #
      dfObs = dfObs, #
      seed = seed, #
      nsim = nsim, #
      minSS = minSS,
      maxSS = maxSS, #
      strictSS = strictSS, #
      infSSstep = as.double(infSSstep), #
      istateReset = istateReset, #
      subsetNonmem = subsetNonmem, #
      hmaxSd = hmaxSd, #
      maxAtolRtolFactor = maxAtolRtolFactor, #
      from = from, #
      to = to, #
      by = by, #
      length.out = length.out, #
      iCov = iCov, #
      keep = keep, #
      keepF = character(0),
      drop = drop, #
      warnDrop = warnDrop, #
      omegaLower = omegaLower, #
      omegaUpper = omegaUpper, #
      sigmaLower = sigmaLower, #
      sigmaUpper = sigmaUpper, #
      thetaLower = thetaLower, #
      thetaUpper = thetaUpper, #
      indLinPhiM = indLinPhiM, #
      indLinPhiTol = indLinPhiTol, #
      indLinMatExpType = .indLinMatExpType, #
      indLinMatExpOrder = indLinMatExpOrder, #
      idFactor = idFactor, #
      mxhnil = mxhnil, #
      hmxi = hmxi, #
      warnIdSort = warnIdSort, #
      ssAtol = ssAtol, #
      ssRtol = ssRtol, #
      safeZero = safeZero,
      sumType = .sum,
      prodType = .prod,
      resample = resample, #
      resampleID = resampleID, #
      maxwhile = maxwhile,
      cores = cores,
      atolSens = atolSens,
      rtolSens = rtolSens,
      ssAtolSens = ssAtolSens,
      ssRtolSens = ssRtolSens,
      simVariability = simVariability,
      nLlikAlloc = nLlikAlloc,
      useStdPow = useStdPow,
      naTimeHandle = naTimeHandle,
      addlKeepsCov = addlKeepsCov,
      addlDropSs = addlDropSs,
      ssAtDoseTime = ssAtDoseTime,
      ss2cancelAllPending = ss2cancelAllPending,
      naInterpolation = naInterpolation,
      keepInterpolation = keepInterpolation,
      safeLog = safeLog,
      safePow = safePow,
      ssSolved = ssSolved,
      linCmtSensType = .linCmtSensType,
      linCmtSensH = linCmtSensH,
      linCmtGillFtol = linCmtGillFtol,
      linCmtGillK = linCmtGillK,
      linCmtGillStep = linCmtGillStep,
      linCmtGillRtol = linCmtGillRtol,
      linCmtShiErr = linCmtShiErr,
      linCmtShiMax = linCmtShiMax,
      linCmtScale = linCmtScale,
      linCmtHcmt = linCmtHcmt,
      linCmtHmeanI = linCmtHmeanI,
      linCmtHmeanO = linCmtHmeanO,
      linCmtSuspect = linCmtSuspect,
      linCmtForwardMax = linCmtForwardMax,
      indOwnAlloc = as.integer(indOwnAlloc),
      maxExtra = maxExtra,
      tolFactor = tolFactor,
      serializeFile = serializeFile,
      dense = dense,
      cvodeLinSolver = cvodeLinSolver,
      stiff2 = stiff2,
      autoSwitchMaxStiff = as.integer(autoSwitchMaxStiff),
      autoSwitchMaxNonstiff = as.integer(autoSwitchMaxNonstiff),
      autoSwitchStiffFirst = as.integer(autoSwitchStiffFirst),
      autoSwitchNonstifftol = as.double(autoSwitchNonstifftol),
      autoSwitchStifftol = as.double(autoSwitchStifftol),
      autoSwitchDtfac = as.double(autoSwitchDtfac),
      autoSwitchSwitchMax = as.integer(autoSwitchSwitchMax),
      useLinCmt = isTRUE(useLinCmt),
      file = file,
      chunkSize = chunkSize,
      parallel = parallel,
      .zeros = unique(.zeros),
      zeroVarParamHandle = zeroVarParamHandle,
      indLinStepSearch = .indLinStepSearch,
      indLinMaxIter = indLinMaxIter,
      indLinRichardson = .indLinRichardson,
      indLinIteration = .indLinIteration,
      indLinJac = .indLinJac,
      indLinForcing = .indLinForcing,
      ## appended at the end: the C++ side reads `rxControl` positionally
      ## through the generated `Rxc_*` defines, so a new field may only be
      ## added here, never inserted
      usePrior = .usePrior,
      priorPdRetry = priorPdRetry,
      priorOmega = priorOmega,
      priorOmegaEl = priorOmegaEl,
      priorSigmaEl = priorSigmaEl,
      linCmtSensPhi = .linCmtSensPhi,
      nonmem = nonmem,
      tieOrder = tieOrder,
      rateAtDoseTime = rateAtDoseTime,
      durAtDoseTime = durAtDoseTime,
      resetCancelsPending = resetCancelsPending,
      ssMethod = .ssMethod,
      doseAtRecord = doseAtRecord,
      addlCovAtTime = addlCovAtTime,
      gpuBackend = gpuBackend,
      gpuDevice = gpuDevice,
      gpuPrecision = gpuPrecision,
      gpuBatch = as.integer(gpuBatch),
      .simNames = .simNames,
      ssCmt = ssCmt,
      checkModeledRateDur = checkModeledRateDur,
      addlDropPastObs = addlDropPastObs,
      compileCores = compileCores,
      lsodaSensBlock = lsodaSensBlock,
      band = band,
      ssReset = ssReset
    )
    class(.ret) <- "rxControl"
    if (!is.null(.memoKey)) {
      .rxControlMemo$key <- .memoKey
      .rxControlMemo$value <- .ret
    }
    return(.ret)
  }
  ## event bus (see rxEvent.R): placed right before dispatch so the
  ## rxControl() early return above never emits; nested solves are silent
  .rxEventEnter()
  .rxEventCallSave <- sys.call()
  on.exit(.rxEventExitSolve(returnValue(), object, .rxEventCallSave), add = TRUE)
  if (!is.null(seed)) {
    .rxSeedRestore <- .rxSeedSuspend()
    on.exit(.rxSeedRestore(), add = TRUE)
  }
  UseMethod("rxSolve")
}

## seed= works through set.seed(), which an active rxSetSeed() stream would
## ignore; suspend that stream for the solve (#1507) and return the function
## that puts it and the caller's .Random.seed back afterwards (#1503)
.rxSeedSuspend <- function() {
  .rxSeedOrig <- rxGetSeed()
  .rSeedOrig <- .rxGetRandomSeed()
  rxSetSeed(-1L)
  function() {
    rxSetSeed(.rxSeedOrig)
    .rxRestoreRandomSeed(.rSeedOrig)
  }
}

## The caller's .Random.seed, or NULL when it has none
.rxGetRandomSeed <- function() {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
}

## Put back a .Random.seed saved by .rxGetRandomSeed()
.rxRestoreRandomSeed <- function(seed) {
  if (is.null(seed)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  } else {
    assign(".Random.seed", seed, envir = globalenv())
  }
  invisible(NULL)
}

#' @rdname rxSolve
#' @export
rxSolve.function <- function(
  object,
  params = NULL,
  events = NULL,
  inits = NULL,
  ...,
  theta = NULL,
  eta = NULL,
  envir = parent.frame()
) {
  if (.rxIsSerializedSolvePath(params)) {
    .xtra <- list(...)
    .rxAssertSerializedSolveArgs(
      eventsMissing = missing(events),
      events = events,
      initsMissing = missing(inits),
      inits = inits,
      dots = .xtra,
      thetaMissing = missing(theta),
      etaMissing = missing(eta),
      file = params
    )
    .object <- rxode2(object) # nolint
    return(rxSolve.default(.object, params = params, envir = envir))
  }
  rxUdfUiReset() # nolint
  .eventsChk <- .rxSolveUiEventData(events)
  .paramsChk <- .rxSolveUiEventData(params)
  if (is.data.frame(.eventsChk)) {
    rxUdfUiData(.eventsChk) # nolint
  } else if (is.data.frame(.paramsChk)) {
    rxUdfUiData(.paramsChk) # nolint
  } else {
    stop("Cannot detect an event data frame to use while re-parsing the model", call. = FALSE)
  }
  rxUdfUiEst("rxSolve") # nolint
  on.exit({
    rxUdfUiReset()
  })
  .udfEnvLocal(list(envir, parent.frame(1))) # nolint
  ## Cache the rxUi (function -> rxUi conversion) to avoid re-parsing on every
  ## call.  Key is digest of the whole function object (body + closure), so
  ## factory-pattern closures with different captured values get separate
  ## entries.  UDF models (uiUseData=TRUE) bypass the cache because their rxUi
  ## depends on data that can change between calls.
  .fkey <- digest::digest(object)
  .object <- .rxFunctionUiCache[[.fkey]]
  if (is.null(.object) || isTRUE(.object$uiUseData)) {
    .object <- rxode2(object) # nolint
    if (!isTRUE(.object$uiUseData)) {
      .rxFunctionUiCache[[.fkey]] <- .object
    }
  }
  do.call(
    "rxSolve",
    c(
      list(object = .object, params = params, events = events, inits = inits),
      list(...),
      list(theta = theta, eta = eta, envir = envir)
    )
  )
}

.rxSolveUiEventData <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.rxEt(x)) {
    .preview <- .etPreviewData(.rxEtEnv(x))
    if (is.null(.preview)) {
      return(.rxEtSyncData(x))
    }
    .meta <- attr(.preview, "rxEtPreviewGroups", exact = TRUE)
    if (!is.null(.meta)) {
      .preview$id <- rep.int(
        vapply(.meta, function(.g) as.integer(.g$ids[[1L]]), integer(1)),
        vapply(.meta, function(.g) as.integer(.g$nRow), integer(1))
      )
    }
    .preview
  } else if (inherits(x, "rxEtFile")) {
    .rxEtFileReadHead(x)
  } else if (rxIs(x, "event.data.frame")) {
    as.data.frame(x)
  } else {
    NULL
  }
}

#' Let a ui's `meta` block still fill in the control when re-dispatching
#'
#' `rxSolve.default()` hands a function or `rxUi` back to `rxSolve()` with the
#' whole `rxControl()` expanded into named arguments.  `.uiRxControl()` only
#' reads the model's `meta` block for options the caller did NOT name, so every
#' one of them would be named and the `meta` block ignored -- a model carrying,
#' say, a `sigma` there would solve without it and be rejected for the residual
#' parameters it needs.  Drop the entries that `meta` supplies and that are
#' still at their default, so the ui path fills them in as it does when it is
#' dispatched to directly.
#'
#' @param ctl control list about to be handed over as named arguments
#' @param ui the function or `rxUi` being re-dispatched to
#' @return `ctl` without the entries the model's `meta` block should supply
#' @noRd
.rxCtlUnnameMeta <- function(ctl, ui) {
  .meta <- try(ui$meta, silent = TRUE)
  if (!is.environment(.meta)) {
    return(ctl)
  }
  .nms <- intersect(names(ctl), ls(.meta, all.names = TRUE))
  if (length(.nms) == 0L) {
    return(ctl)
  }
  .d <- if (is.null(.rxControlDefault)) rxControl() else .rxControlDefault
  .keep <- vapply(.nms, function(x) !identical(ctl[[x]], .d[[x]]), logical(1), USE.NAMES = FALSE)
  .drop <- .nms[!.keep]
  if (length(.drop) == 0L) {
    return(ctl)
  }
  ctl[!(names(ctl) %in% .drop)]
}

## The last control built by the rxSolve(NULL) branch, with the key it was
## built from.  One slot: a solve repeats its own control, it does not cycle
## through several.
.rxControlMemo <- new.env(parent = emptyenv())
.rxControlMemo$key <- NULL
.rxControlMemo$value <- NULL

## `keep` items the control build drops with a warning (the second set stops,
## so that build never reaches the store)
.rxControlKeepNoMemo <- c("id", "sim.id", "resetno", "time", "evid", "ss", "amt", "rate", "dur", "ii")

## The key a built control is cached under: the names supplied to the build
## (the build asks `missing(hmax)`, so the names matter as well as the
## values), those arguments' values, the dots, and the options it reads.
## NULL when the build must not be cached: a call that names an argument
## positionally (which formal it fills cannot be read off the call), `nsim`
## (the build reads the class of `params`/`events`), or a build that warns --
## a hit would not warn again.
.rxControlMemoKey <- function(mc, env, dots) {
  .nms <- names(mc)
  if (is.null(.nms)) {
    return(NULL)
  }
  .nms <- .nms[-1]
  if (length(.nms) > 0L && !all(nzchar(.nms))) {
    return(NULL)
  }
  .sup <- .nms[!(.nms %in% c("object", "params", "events", "inits", "envir", "..."))]
  if ("nsim" %in% .sup) {
    return(NULL)
  }
  .vals <- mget(.sup, envir = env, ifnotfound = list(NULL))
  if (isFALSE(.vals$istateReset) || isTRUE(.vals$dense)) {
    return(NULL)
  }
  if (
    !is.null(.vals$keep) &&
      any(tolower(as.character(.vals$keep)) %in% .rxControlKeepNoMemo)
  ) {
    return(NULL)
  }
  list(
    .sup,
    .vals,
    dots,
    getOption("rxode2.useLinCmt", FALSE),
    getOption("rxode2.naTimeHandle", NULL),
    getOption("rxode2.zeroVarParamHandle", NULL)
  )
}

## Default rxControl object cached once; avoids rebuilding 125-field list each
## call.  Only used by .uiRxControl to probe field names and as a fast-path
## return when no overrides exist.
.rxControlDefault <- NULL
.rxControlNames <- NULL

.uiRxControl <- function(ui, params = NULL, events = NULL, inits = NULL, ..., theta = NULL, eta = NULL) {
  if (
    is.null(.rxControlDefault) ||
      !is.null(getOption("rxode2.naTimeHandle", NULL))
  ) {
    .d <- rxControl()
    if (is.null(getOption("rxode2.naTimeHandle", NULL))) {
      assignInMyNamespace(".rxControlDefault", .d)
    }
    if (is.null(.rxControlNames)) {
      assignInMyNamespace(".rxControlNames", names(.d))
    }
  }
  .meta <- try(ui$meta, silent = TRUE)
  if (!is.environment(.meta)) {
    .meta <- new.env(parent = emptyenv())
  }
  .lst <- list(...)
  .nlst <- names(.lst)
  .w <- which(vapply(
    .rxControlNames,
    function(x) {
      !(x %in% .nlst) && exists(x, envir = .meta)
    },
    logical(1),
    USE.NAMES = FALSE
  ))
  .extra <- NULL
  if (length(.w) > 0) {
    .v <- .rxControlNames[.w]
    .minfo(paste0("rxControl items read from fun: '", paste(.v, collapse = "', '"), "'"))
    .extra <- setNames(
      lapply(.v, function(x) {
        get(x, envir = .meta)
      }),
      .v
    )
  }
  ## Fast path: no per-model overrides and no caller-supplied options -- return
  ## the cached default control directly without a second rxSolve(NULL) round.
  if (
    !is.null(.rxControlDefault) &&
      is.null(.extra) &&
      length(.lst) == 0 &&
      is.null(theta) &&
      is.null(eta)
  ) {
    return(.rxControlDefault)
  }
  do.call(
    rxSolve,
    c(list(NULL, params = NULL, events = NULL, inits = NULL), .lst, .extra, list(theta = theta, eta = eta))
  )
}

.rxIsSerializedSolvePath <- function(params) {
  is.character(params) && length(params) == 1L && file.exists(params) && .rxIsSerializeFile(params)
}

.rxSerializedSolveArgNames <- function(
  eventsMissing = TRUE,
  events = NULL,
  initsMissing = TRUE,
  inits = NULL,
  dots = list(),
  allowedDots = character(0),
  thetaMissing = TRUE,
  etaMissing = TRUE,
  indOwnAllocMissing = TRUE,
  extras = NULL
) {
  .bad <- character(0)
  if (!eventsMissing && !is.null(events)) {
    .bad <- c(.bad, "events")
  }
  if (!initsMissing && !is.null(inits)) {
    .bad <- c(.bad, "inits")
  }
  if (!thetaMissing) {
    .bad <- c(.bad, "theta")
  }
  if (!etaMissing) {
    .bad <- c(.bad, "eta")
  }
  if (!indOwnAllocMissing) {
    .bad <- c(.bad, "indOwnAlloc")
  }
  if (length(dots) > 0) {
    .dotNames <- names(dots)
    if (is.null(.dotNames)) {
      .dotNames <- rep.int("", length(dots))
    }
    .dotNames[.dotNames == ""] <- "<unnamed>"
    if (length(allowedDots) > 0L) {
      .dotNames <- .dotNames[!(.dotNames %in% allowedDots)]
    }
    .bad <- c(.bad, .dotNames)
  }
  if (!is.null(extras) && length(extras) > 0) {
    .bad <- c(.bad, extras)
  }
  unique(.bad)
}

.rxAssertSerializedSolveArgs <- function(..., file) {
  .bad <- .rxSerializedSolveArgNames(...)
  if (length(.bad) > 0) {
    stop(
      sprintf(
        "Serialized solve '%s' only accepts the model and serialization file; disallowed inputs: %s",
        file,
        paste(sprintf("'%s'", .bad), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.rxAssertSerializeFileWritable <- function(file) {
  if (file.exists(file)) {
    stop(
      sprintf(
        "Serialization file '%s' already exists; either delete the serialization file or solve without the file specified", # nolint: line_length_linter.
        file
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.rxSerializedSolvePipeArgs <- function() {
  .bad <- character(0)
  .pipeChecks <- c("ThetaMat", "Omega", "Sigma", "DfObs", "DfSub", "NSub", "NStud")
  for (.nm in .pipeChecks) {
    .fn <- get(paste0(".pipe", .nm), envir = asNamespace("rxode2"))
    if (!is.null(.fn(NA))) {
      .bad <- c(.bad, substring(.nm, 1, 1) |> tolower() |> paste0(substring(.nm, 2)))
    }
  }
  .bad
}

#' An event-table column by name, matched without case
#'
#' Event data may spell its columns in upper case (NONMEM `RATE`, `DUR`), which
#' `$` does not match.
#'
#' @param df event table as a `data.frame`, or `NULL`
#' @param name lower-case column name
#' @return the first matching column, or `NULL` when there is none
#' @noRd
.rxEvCol <- function(df, name) {
  if (is.null(df)) {
    return(NULL)
  }
  .w <- which(tolower(names(df)) == name)
  if (length(.w) == 0L) NULL else df[[.w[1]]]
}

#' The parameter names a `params` carries, whatever shape it is
#'
#' `names()` of a `matrix` is `NULL` -- its names are the column names -- so a
#' matrix `params` looks to have no parameters at all when asked with `names()`.
#'
#' @param params parameter `data.frame`/`matrix` (one row per id) or named
#'   numeric vector
#' @return the parameter names, or `NULL` when there are none
#' @noRd
.rxParamsNms <- function(params) {
  if (is.matrix(params)) {
    colnames(params)
  } else {
    names(params)
  }
}

#' The error for a one-row `params` whose id column names one subject
#'
#' A one-row data frame or matrix is used for every subject, but one with an id
#' column names a single subject, so with more subjects in the data it is an
#' error.  rxSolve() asks this before simulation, and a chunked solve before it
#' splits the data, with every subject's label.
#'
#' @param params the `params` given to `rxSolve()`
#' @param subjects the data's subject labels, in data order
#' @return the message, or `NULL` when there is nothing to refuse
#' @noRd
.rxParamsOneRowIdMsg <- function(params, subjects) {
  if (!(is.data.frame(params) || is.matrix(params)) || NROW(params) != 1L || length(subjects) <= 1L) {
    return(NULL)
  }
  .w <- which(tolower(colnames(params)) == "id")
  if (length(.w) == 0L) {
    return(NULL)
  }
  .id <- if (is.data.frame(params)) params[[.w[1]]] else params[1, .w[1]]
  .n <- length(subjects)
  .list <- paste(utils::head(as.character(subjects), 10L), collapse = ", ")
  if (.n > 10L) {
    .list <- paste0(.list, ", ... (", .n - 10L, " more)")
  }
  paste0(
    "'params' has one row, for id ",
    as.character(.id),
    ", but the data has ",
    .n,
    " subjects\n",
    "subjects: ",
    .list,
    "\n",
    "give one row per subject, or drop the id column to use the row for all"
  )
}

#' The warning for a multi-row `params` whose id column is out of data order
#'
#' A multi-row data frame or matrix is matched to the subjects by position, so
#' an id column that does not list the data's subjects in data order (repeated
#' per simulation) is ignored.  One-subject data is exempt (a population
#' simulation from one event table).
#'
#' @param params the `params` given to `rxSolve()`
#' @param subjects the data's subject labels, in data order
#' @return the message, or `NULL` when the ids line up
#' @noRd
.rxParamsIdOrderMsg <- function(params, subjects) {
  .n <- length(subjects)
  if (!(is.data.frame(params) || is.matrix(params)) || NROW(params) <= 1L || .n <= 1L) {
    return(NULL)
  }
  .w <- which(tolower(colnames(params)) == "id")
  if (length(.w) == 0L) {
    return(NULL)
  }
  .id <- if (is.data.frame(params)) params[[.w[1]]] else params[, .w[1]]
  .want <- rep_len(as.character(subjects), length(.id))
  # numeric ids compare by value (1e5 is the label "100000")
  .wantN <- if (is.numeric(.id)) suppressWarnings(as.numeric(.want)) else NA_real_
  if (is.numeric(.id) && !anyNA(.wantN)) {
    .bad <- which(is.na(.id) | .id != .wantN)
    .id <- format(.id, scientific = FALSE, trim = TRUE, digits = 15)
  } else {
    .id <- as.character(.id)
    .bad <- which(is.na(.id) | .id != .want)
  }
  if (length(.bad) == 0L) {
    return(NULL)
  }
  .b <- .bad[1]
  paste0(
    "the 'params' id column does not match the data's subjects in order; ",
    "rows are used by position, not by id\n",
    "row ",
    .b,
    " has id ",
    .id[.b],
    " but is used for subject ",
    .want[.b],
    "\n",
    "reorder 'params' to the data's subjects, or use 'warnIdSort=FALSE' to silence this"
  )
}

#' Names of the omega/sigma items `simeta(n)`/`simeps(n)` index
#'
#' @param simNames the names already recorded (`list(eta, eps)`) or `NULL`
#' @param omega,sigma the matrices to take the names from when not recorded
#' @return `list(eta, eps)` of the names in the order the index counts
#' @noRd
.rxSimNames <- function(simNames, omega = NULL, sigma = NULL) {
  if (!is.list(simNames) || length(simNames) != 2L) {
    simNames <- list(NULL, NULL)
  }
  if (is.null(simNames[[1]]) && inherits(omega, "matrix")) {
    simNames[1] <- list(dimnames(omega)[[2]])
  }
  if (is.null(simNames[[2]]) && inherits(sigma, "matrix")) {
    simNames[2] <- list(dimnames(sigma)[[2]])
  }
  simNames
}

#' Which zero variance omega/sigma items to fix at zero in `params`
#'
#' An omega/sigma item whose variance is zero is dropped from the matrix that is
#' simulated from and supplied to the model as a literal zero instead.  When
#' `params` already carries a value for one, `handle` decides what happens to
#' it: `"warn"` and `"ignore"` replace it with zero (`"warn"` says so),
#' `"keep"` leaves the supplied value alone.
#'
#' @param zeros names of the omega/sigma items with zero variance
#' @param params the `params` given to `rxSolve()`
#' @param handle one of `"warn"`, `"ignore"`, `"keep"`; `NULL` (a control from
#'   an older rxode2) is treated as `"warn"`
#' @return the subset of `zeros` to set to zero in `params`
#' @noRd
.rxZeroVarParams <- function(zeros, params, handle) {
  if (is.null(handle)) {
    handle <- "warn"
  }
  .have <- intersect(zeros, .rxParamsNms(params))
  if (length(.have) == 0L) {
    return(zeros)
  }
  if (handle == "keep") {
    return(setdiff(zeros, .have))
  }
  if (handle == "warn") {
    warning(
      "'params' value(s) replaced by zero for the zero variance omega/sigma item(s): '",
      paste(.have, collapse = "', '"),
      "'\nuse zeroVarParamHandle=\"keep\" to use the supplied value(s), ",
      "or \"ignore\" to silence this",
      call. = FALSE
    )
  }
  zeros
}

#' Fix the parameters named by an omega/sigma matrix at zero
#'
#' Used for `omega=NA`/`sigma=NA`, which request that the corresponding random
#' effects be set to zero.  `c()` on a `data.frame` drops the `data.frame` class
#' and returns a ragged list -- the per-id columns keep length `nid` while the
#' appended zeros have length one -- which is then read out of bounds while
#' solving, so a multi-row `params` must be given a real column instead.
#'
#' A `matrix` (one row per id) is the same story: `c()` drops its `dim`, so the
#' zeros are added as extra columns instead.
#'
#' @param params parameter `data.frame`/`matrix` (one row per id) or named
#'   numeric vector
#' @param mat the omega/sigma matrix naming the parameters to zero, a nested
#'   omega (`lotri` list) whose blocks name them, or the names themselves; when
#'   `NULL` the model has no such random effects and
#'   `params` is returned unchanged
#' @return `params` with each parameter named by `mat` set to zero
#' @noRd
.rxParamsZero <- function(params, mat) {
  if (is.null(mat)) {
    return(params)
  }
  .nms <- if (is.character(mat)) {
    mat
  } else if (is.list(mat) && !is.data.frame(mat)) {
    # a nested omega (a lotri list, one block per level): the etas of every
    # level; a data frame keys off its names below, as a matrix does
    dimnames(lotri::lotriMat(mat))[[2]]
  } else {
    # the rest of .rxSolveFromUi() keys off the row names, so fall back to them
    .matNms <- dimnames(mat)[[2]]
    if (length(.matNms) == 0L) {
      .matNms <- dimnames(mat)[[1]]
    }
    .matNms
  }
  if (length(.nms) == 0L) {
    return(params)
  }
  if (inherits(params, "data.frame")) {
    for (.n in .nms) {
      # rep() rather than a scalar so a zero row params stays a zero row frame
      params[[.n]] <- rep(0.0, nrow(params))
    }
    params
  } else if (is.matrix(params)) {
    .have <- intersect(.nms, colnames(params))
    if (length(.have) > 0L) {
      params[, .have] <- 0.0
    }
    .add <- setdiff(.nms, .have)
    if (length(.add) > 0L) {
      params <- cbind(params, matrix(0.0, nrow(params), length(.add), dimnames = list(NULL, .add)))
    }
    params
  } else {
    c(params, setNames(rep(0.0, length(.nms)), .nms))
  }
}

.rxSolveFromUi <- function(object, params = NULL, events = NULL, inits = NULL, ..., theta = NULL, eta = NULL) {
  ## a declared non-normal random effect becomes an ordinary model here,
  ## so simulation needs no special case of its own: the latent etas are a
  ## fixed identity omega and the transform is model code
  object <- rxEtaDistExpand(object)
  .rxControl <- .uiRxControl(object, params = params, events = events, inits = inits, ..., theta = theta, eta = eta)
  if (rxIs(params, "rx.event") || inherits(params, "rxEtFile")) {
    if (!is.null(events)) {
      .tmp <- events
      events <- params
      params <- .tmp
    } else {
      events <- params
      params <- NULL
    }
  }
  if (is.null(params)) {
    params <- object$theta
  } else if (inherits(params, "data.frame")) {
    .theta <- object$theta
    params <- as.data.frame(params)
    for (.t in names(.theta)) {
      if (!any(names(params) == .t)) {
        params[[.t]] <- .theta[.t]
      }
    }
  } else if (inherits(params, "numeric")) {
    .theta <- object$theta
    .n <- names(.theta)
    .theta <- .theta[!(.n %in% names(params))]
    params <- c(params, .theta)
  }

  if (is.null(.rxControl$thetaLower)) {
    .rxControl$thetaLower <- object$thetaLower
  }
  if (is.null(.rxControl$thetaUpper)) {
    .rxControl$thetaUpper <- object$thetaUpper
  }
  if (is.null(.rxControl$omega)) {
    .omega <- object$omega
    .rxControl$omega <- .omega
  } else if (is.logical(.rxControl$omega)) {
    if (is.na(.rxControl$omega)) {
      .omega <- object$omega
      params <- .rxParamsZero(params, .omega)
      .rxControl$omega <- NULL
    }
  }
  .rxControl$.simNames <- .rxSimNames(
    .rxControl$.simNames,
    .rxControl$omega,
    if (inherits(.rxControl$sigma, "matrix")) {
      .rxControl$sigma
    } else {
      object$simulationSigma
    }
  )
  if (inherits(.rxControl$omega, "matrix")) {
    .omega <- .rxControl$omega
    .v <- vapply(
      dimnames(.omega)[[1]],
      function(v) {
        !(v %in% .rxParamsNms(params))
      },
      logical(1),
      USE.NAMES = FALSE
    )
    if (length(.v) == 1L) {
      if (!.v) .rxControl$omega <- NULL
    } else {
      # drop=FALSE or selecting a single remaining eta gives a scalar, whose
      # dim is NULL, and all(NULL == c(0L, 0L)) is TRUE -- so the whole omega
      # went away and that eta stopped being simulated
      .omega <- .omega[.v, .v, drop = FALSE]
      if (all(dim(.omega) == c(0L, 0L))) {
        .rxControl$omega <- NULL
      } else {
        .rxControl$omega <- .omega
      }
    }
  }
  if (
    inherits(.rxControl$omega, "matrix") &&
      all(dim(.rxControl$omega) == c(0, 0))
  ) {
    .rxControl$omega <- NULL
  }
  if (is.null(.rxControl$sigma)) {
    .rxControl$sigma <- object$simulationSigma
  } else if (length(.rxControl$sigma) == 0) {
    .rxControl$sigma <- object$simulationSigma
  } else if (is.logical(.rxControl$sigma)) {
    if (is.na(.rxControl$sigma)) {
      .sigma <- object$simulationSigma
      params <- .rxParamsZero(params, .sigma)
      .rxControl$sigma <- NULL
    }
  }
  if (inherits(.rxControl$sigma, "matrix")) {
    .sigma <- .rxControl$sigma
    .v <- vapply(
      dimnames(.sigma)[[1]],
      function(v) {
        !(v %in% .rxParamsNms(params))
      },
      logical(1),
      USE.NAMES = FALSE
    )
    if (length(.v) == 1L) {
      if (!.v) .rxControl$sigma <- NULL
    } else {
      .sigma <- .sigma[.v, .v, drop = FALSE]
      if (all(dim(.sigma) == c(0L, 0L))) {
        .rxControl$sigma <- NULL
      } else {
        .rxControl$sigma <- .sigma
      }
    }
  }
  if (
    inherits(.rxControl$sigma, "matrix") &&
      all(dim(.rxControl$sigma) == c(0, 0))
  ) {
    .rxControl$sigma <- NULL
  }
  ## the prior distributions the model's `ini({})` block specifies drive
  ## the uncertainty simulation
  .rxControl <- .rxPriorApplyControl(object, .rxControl)
  if (inherits(object, "rxode2tos")) {
    .rx <- object
  } else {
    .rx <- object$simulationModel
  }
  list(list(object = .rx, params = params, events = events, inits = inits), .rxControl, list(theta = theta, eta = eta))
}

#' Does this model actually carry `d/dt()` equations?
#'
#' `rxModelVars(x)$state` also counts `linCmt()` pseudo-compartments, so it is
#' non-empty for models that have no differential equations at all.
#'
#' @param x model to test
#' @return logical, `TRUE` when the normalized model has at least one `d/dt()`
#' @noRd
.rxHasOde <- function(x) {
  .norm <- try(rxNorm(x), silent = TRUE)
  if (inherits(.norm, "try-error") || is.null(.norm)) {
    return(TRUE)
  }
  any(grepl("d/dt(", .norm, fixed = TRUE))
}

#' Was `method="indLin"` asked for in these `rxSolve()` dots?
#'
#' @param ... the `rxSolve()` dots to inspect
#' @return logical, `TRUE` when the dots select the inductive-linearization method
#' @noRd
.rxIndLinRequested <- function(...) {
  .dots <- list(...)
  .m <- .dots$method
  if (is.null(.m)) {
    for (.d in .dots) {
      if (inherits(.d, "rxControl") && !is.null(.d$method)) {
        .m <- .d$method
        break
      }
    }
  }
  if (is.null(.m) || length(.m) != 1L) {
    return(FALSE)
  }
  if (is.numeric(.m)) {
    return(isTRUE(.m == 3L))
  }
  isTRUE(as.character(.m) == "indLin")
}

#' @rdname rxSolve
#' @export
rxSolve.rxUi <- function(
  object,
  params = NULL,
  events = NULL,
  inits = NULL,
  ...,
  useLinCmt = getOption("rxode2.useLinCmt", FALSE),
  theta = NULL,
  eta = NULL,
  envir = parent.frame()
) {
  if (.rxIsSerializedSolvePath(params)) {
    .xtra <- list(...)
    if (!missing(useLinCmt)) {
      .xtra$useLinCmt <- useLinCmt
    }
    .rxAssertSerializedSolveArgs(
      eventsMissing = missing(events),
      events = events,
      initsMissing = missing(inits),
      inits = inits,
      dots = .xtra,
      thetaMissing = missing(theta),
      etaMissing = missing(eta),
      file = params
    )
    if (inherits(object, "rxUi")) {
      object <- rxUiDecompress(object)
    }
    return(rxSolve.default(object$simulationModel, params = params, envir = envir))
  }
  rxUdfUiReset()
  if (isTRUE(object$uiUseData)) {
    # this needs to be re-parsed
    .eventsChk2 <- .rxSolveUiEventData(events)
    .paramsChk2 <- .rxSolveUiEventData(params)
    if (is.data.frame(.eventsChk2)) {
      rxUdfUiData(.eventsChk2)
      rxUdfUiMv(rxModelVars(object))
    } else if (is.data.frame(.paramsChk2)) {
      rxUdfUiData(.paramsChk2)
      rxUdfUiMv(rxModelVars(object))
    } else {
      stop("Cannot detect an event data frame to use while re-parsing the model", call. = FALSE)
    }
    rxUdfUiEst("rxSolve")
    on.exit({
      rxUdfUiReset()
    })
    # Now re-parse
    object <- as.function(object)
    object <- suppressMessages(rxode2(object))
  }
  .udfEnvLocal(list(object$meta, envir, parent.frame(1)))
  if (inherits(object, "rxUi")) {
    object <- rxUiDecompress(object)
  }
  .udfModelLocal(.udfModelMeta(object))
  # an unnamed useLinCmt is taken from the model's meta block, as other
  # control options are, before falling back to the option
  if (missing(useLinCmt)) {
    .meta <- try(object$meta, silent = TRUE)
    if (is.environment(.meta) && exists("useLinCmt", envir = .meta, inherits = FALSE)) {
      useLinCmt <- get("useLinCmt", envir = .meta)
    }
  }
  # `method="indLin"` asks for the matrix exponential of this model's own rate
  # matrix, so the ODE-to-linCmt() auto-conversion must not fire: it leaves a
  # model with linCmt() pseudo-compartments and no d/dt() lines at all, which
  # rxToIndLin() cannot convert.
  if (isTRUE(useLinCmt) && !.rxIndLinRequested(...)) {
    .linInfo <- .odeToLinDetect(object) # nolint
    if (!is.null(.linInfo)) {
      .cacheKey <- .odeToLinCacheKey(object) # nolint
      if (exists(.cacheKey, envir = .odeToLinCache, inherits = FALSE)) {
        .converted <- .odeToLinCache[[.cacheKey]] # nolint
      } else {
        .linExpr <- .odeToLinBuildExpr(object$lstExpr, .linInfo) # nolint
        # fall back to the original ODE model
        .converted <- tryCatch(
          rxUiDecompress(suppressMessages(.rebuildRxUiFromExpr(object, .linExpr))), # nolint
          error = function(e) NULL
        )
        if (is.null(.converted)) {
          .converted <- object
        }
        assign(.cacheKey, .converted, envir = .odeToLinCache) # nolint
      }
      # Only adopt the converted linCmt() model when the solve data addresses
      # every compartment the same way in both models -- by a name the
      # conversion keeps, and by an index it does not renumber.  How the two
      # models' compartments line up is derived once per model and cached.
      .cmtInfo <- .odeToLinCmtInfo(
        .cacheKey,
        object,
        .converted, # nolint
        .odeToLinCmtMap(.linInfo)
      ) # nolint
      if (.odeToLinCmtAlwaysOk(.cmtInfo)) {
        object <- .converted
      } else {
        .solveData <- .rxSolveUiEventData(events) # nolint
        if (is.null(.solveData)) {
          .solveData <- .rxSolveUiEventData(params) # nolint
        }
        if (.odeToLinCmtCompatible(.cmtInfo, .solveData)) {
          object <- .converted
        }
      }
    }
  }
  .lst <- .rxSolveFromUi(
    object,
    params = params,
    events = events,
    inits = inits,
    ...,
    useLinCmt = useLinCmt,
    theta = theta,
    eta = eta
  )
  .lst <- do.call("c", .lst)
  if (.rxTteHas(object)) {
    .lst <- .rxTtePrepareSolve(object, .lst)
    on.exit(.Call(`_rxode2_rxTteSetup`, NULL), add = TRUE)
  }
  .pred <- FALSE
  .mv <- rxModelVars(object)
  .hasIpred <- FALSE
  if (any(.mv$lhs == "ipredSim")) {
    .hasIpred <- TRUE
  }
  .hasSim <- FALSE
  # a simulated tte() endpoint is random even without omega/sigma
  if (any(.mv$lhs == "sim") || .rxTteHas(object)) {
    .hasSim <- TRUE
  }
  if (is.null(.lst$omega) && is.null(.lst$sigma)) {
    .pred <- TRUE
    if (!.hasIpred && any(rxModelVars(.lst[[1]])$lhs == "ipredSim")) {
      .lst$drop <- c(.lst$drop, "ipredSim")
    }
  }
  ## let packages rehydrate transient C state from the ui's serializable slots
  ## (e.g. NN shapes) before parameters are loaded -- keeps a reloaded ui solvable.
  ## `.lst[[1L]]` is the model actually solved, whose parameter order the gpars
  ## layout uses; a hook resolving parameter positions by name needs it.
  .rxRunUiPrepHooks(object, .lst[[1L]])
  ## a forced parameter is SUPPLIED, not merely overridden: without this the
  ## parameter-resolution ladder rejects the solve ("required for solving")
  ## before the forced values are ever written, so a model whose parameters are
  ## owned externally (e.g. neural-network weights carried on the ui) would need
  ## a placeholder data column purely to get past the check.
  .lst$params <- .rxForcedParsAsSupplied(object, .lst[[1L]], .lst$params)
  ## forced (externally-owned) parameters carried on the ui -- injected into every
  ## solve column at setup (rxCallParLoaders), overriding params/data/inits.
  if (.rxApplyForcedPars(object, .lst[[1L]])) {
    on.exit(.rxClearForcedParsC(), add = TRUE)
  }
  ## flag this model's parameter injector (if any) so only its loader runs
  if (.rxApplyParLoader(object)) {
    on.exit(.rxClearActiveParLoaderC(), add = TRUE)
  }
  .ret <- do.call("rxSolve.default", .lst)
  if (.pred) {
    .e <- attr(class(.ret), ".rxode2.env")
    .w <- which(names(.ret) == "sim")
    if (!.hasSim && length(.w) == 1L) {
      names(.ret)[.w] <- "pred"
      # don't break rxSolve, though maybe it should...
      if (is.environment(.e)) {
        .n2 <- .e$.check.names
        .n2[.w] <- "pred"
        .e$.check.names <- .n2
      }
    }
  }
  .ret
}
#' @rdname rxSolve
#' @export
rxSolve.rxode2tos <- rxSolve.rxUi


#nlmixr2.nlmixr2FitData <- nlmixr2.nlmixr2FitCore
#' @rdname rxSolve
#' @export
rxSolve.nlmixr2FitData <- function(
  object,
  params = NULL,
  events = NULL,
  inits = NULL,
  ...,
  theta = NULL,
  eta = NULL,
  envir = parent.frame()
) {
  if (.rxIsSerializedSolvePath(params)) {
    .xtra <- list(...)
    .rxAssertSerializedSolveArgs(
      eventsMissing = missing(events),
      events = events,
      initsMissing = missing(inits),
      inits = inits,
      dots = .xtra,
      thetaMissing = missing(theta),
      etaMissing = missing(eta),
      file = params
    )
    return(rxSolve.default(object$simulationModel, params = params, envir = envir))
  }
  rxUdfUiReset()
  .udfEnvLocal(list(envir, parent.frame(1)))
  .lst <- .rxSolveFromUi(object, params = params, events = events, inits = inits, ..., theta = theta, eta = eta)
  .rxControl <- .lst[[2]]
  .env <- object$env
  # assign current control to object for expanded thetaMat
  if (exists("control", envir = .env)) {
    .oldControl <- get("control", envir = .env)
    assign("control", .rxControl, envir = .env)
    on.exit(
      {
        rxUdfUiReset()
        assign("control", .oldControl, envir = .env)
      },
      add = TRUE
    )
  } else {
    assign("control", .rxControl, envir = .env)
    on.exit(
      {
        rxUdfUiReset()
        rm(list = "control", envir = .env)
      },
      add = TRUE
    )
  }
  .rxControl <- object$rxControlWithVar
  .lst[[2]] <- .rxControl
  .lst <- do.call("c", .lst)
  if (is.null(.lst$events)) {
    .lst$events <- object$origData
    .minfo("using original fit data for simulation")
  }
  # the ui keeps the tte() options the compiled simulation model lacks
  .ui <- object$finalUi
  if (.rxTteHas(.ui)) {
    .lst <- .rxTtePrepareSolve(rxUiDecompress(.ui), .lst)
    on.exit(.Call(`_rxode2_rxTteSetup`, NULL), add = TRUE)
  }
  do.call("rxSolve", .lst)
}

#' @rdname rxSolve
#' @export
rxSolve.nlmixr2FitCore <- rxSolve.nlmixr2FitData

rxSolveCacheEnv <- new.env(parent = emptyenv())
rxSolveCacheLimit <- 64L
rxSolveCacheEnv$.order <- character()

.rxSolveCacheTouch <- function(key) {
  .order <- rxSolveCacheEnv$.order
  rxSolveCacheEnv$.order <- c(key, .order[.order != key])
}

.rxSolveCacheGet <- function(key) {
  if (!exists(key, envir = rxSolveCacheEnv, inherits = FALSE)) {
    return(NULL)
  }
  .rxSolveCacheTouch(key)
  get(key, envir = rxSolveCacheEnv, inherits = FALSE)
}

.rxSolveCacheSet <- function(key, value) {
  assign(key, value, envir = rxSolveCacheEnv)
  .rxSolveCacheTouch(key)
  .order <- rxSolveCacheEnv$.order
  if (length(.order) > rxSolveCacheLimit) {
    .drop <- .order[-seq_len(rxSolveCacheLimit)]
    rm(list = .drop, envir = rxSolveCacheEnv)
    rxSolveCacheEnv$.order <- .order[seq_len(rxSolveCacheLimit)]
  }
  invisible(value)
}

#' Replace linCmtB() amount reads by the linCmt() compartment names
#'
#' Re-parsing a linCmt() model with `calcJac = TRUE` writes a read of a
#' linCmt() amount in a Jacobian entry as `linCmtB(..., which1, -2, ...)`.  The
#' solved model calls only `linCmtA()`, which does not build the linCmtB()
#' state, so that call crashed.  The amounts are already the current ones in
#' calc_jac()/calc_lhs() (they are refreshed as in dydt()), so the compartment
#' name stands for the read.
#'
#' @param line one Jacobian line
#' @return the line with every amount read replaced; `NULL` when another
#'   linCmtB() call (a sensitivity read) remains
#' @noRd
.rxJacLinCmtReads <- function(line) {
  .key <- "linCmtB("
  while (!is.na(.p <- regexpr(.key, line, fixed = TRUE)) && .p > 0L) {
    .ch <- strsplit(substring(line, .p), "")[[1]]
    .depth <- cumsum((.ch == "(") - (.ch == ")"))
    .end <- which(.depth == 0L & seq_along(.depth) > nchar(.key))[1]
    .args <- strsplit(substr(line, .p + nchar(.key), .p + .end - 2L), ",", fixed = TRUE)[[1]]
    .which1 <- suppressWarnings(as.integer(.args[6]))
    .nc <- suppressWarnings(as.integer(.args[4]))
    .oral <- suppressWarnings(as.integer(.args[5]))
    if (
      length(.args) < 7L || .args[7] != "-2" || anyNA(c(.which1, .nc, .oral)) || .which1 < 0L || .which1 >= .nc + .oral
    ) {
      return(NULL)
    }
    line <- paste0(
      substr(line, 1L, .p - 1L),
      .rxLinCmtBrowName(.which1, .oral),
      substring(line, .p + .end)
    )
  }
  line
}

#' Jacobian lines with their common subexpressions written once
#'
#' The derivatives come out of symengine with every intermediate variable
#' substituted, so entries repeat long texts and the C compiler's time grows
#' much faster than the model.  rxOptExpr() reads the entries as ordinary
#' assignments; its temporaries are renamed so they cannot meet the model's
#' (they stay `rx_expr_...`: with `nonmem = TRUE` those keep the solver's time).
#'
#' @param df `df()/dy()` lines
#' @param code text of the model the lines are appended to
#' @return the temporaries and the `df()/dy()` lines, in evaluation order
#' @noRd
.rxJacShare <- function(df, code) {
  if (length(df) == 0L) {
    return(df)
  }
  .lhs <- sub("=.*", "", df)
  .base <- "rxJacShare"
  while (grepl(.base, code, fixed = TRUE)) {
    .base <- paste0(.base, "X")
  }
  .rhs <- sub("^[^=]*=", "", df)
  # delay(state, ), tad(state) and the like parse only beside the state's d/dt(): plain names stand for them
  .re <- paste0(
    "(?<![A-Za-z0-9_.])(?:delay|",
    paste(.rxToSEDualVarFunction, collapse = "|"),
    ")(\\((?:[^()]|(?1))*\\))"
  )
  .m <- gregexpr(.re, .rhs, perl = TRUE)
  .call <- unique(unlist(regmatches(.rhs, .m)))
  regmatches(.rhs, .m) <- lapply(regmatches(.rhs, .m), function(x) {
    paste0(.base, "Call", match(x, .call), recycle0 = TRUE)
  })
  .text <- paste0(.base, "Line", seq_along(df), "=", .rhs, collapse = "\n")
  .opt <- tryCatch(strsplit(suppressMessages(rxOptExpr(.text, "Jacobian")), "\n")[[1]], error = function(e) NULL)
  if (is.null(.opt)) {
    return(df)
  }
  # only the temporaries rxOptExpr() wrote: the model can have such names too
  .tmp <- unique(sub("^(rx_expr_[^~=]*)[~=].*", "\\1", grep("^rx_expr_[^~=]*[~=]", .opt, value = TRUE)))
  .m <- gregexpr("(?<![A-Za-z0-9_.])rx_expr_[A-Za-z0-9_.]*", .opt, perl = TRUE)
  regmatches(.opt, .m) <- lapply(regmatches(.opt, .m), function(x) {
    ifelse(x %in% .tmp, sub("^rx_expr_", paste0("rx_expr_", .base, "_"), x), x)
  })
  .w <- grepl(paste0("^", .base, "Line[0-9]+="), .opt)
  .i <- as.integer(sub(paste0("^", .base, "Line([0-9]+)=.*"), "\\1", .opt[.w]))
  .opt[.w] <- paste0(.lhs[.i], "=", sub("^[^=]*=", "", .opt[.w]))
  .m <- gregexpr(paste0("\\b", .base, "Call[0-9]+\\b"), .opt, perl = TRUE)
  regmatches(.opt, .m) <- lapply(regmatches(.opt, .m), function(x) .call[as.integer(sub("^.*Call", "", x))])
  # rxOptExpr() ends its lines with ";" only for some texts
  paste0(sub(";$", "", .opt), ";")
}

#' A model with its analytic state Jacobian (`df(state)/dy(state)` lines)
#'
#' Adds the symbolic Jacobian of the d/dt() lines (`calcJac = TRUE`), keeping
#' only the state-by-state entries, as every Rosenbrock/implicit method needs.
#'
#' For a forward-sensitivity model the solvers need only the columns of the
#' plain states (src/sensBlock.h): the rows of the plain states are the
#' diagonal block of every sensitivity block, the rows of the sensitivity
#' states its couplings to the plain ones.
#'
#' @param object rxode2 model
#' @param full the lines of the sensitivity states too (device code)
#' @return list with the model `code` and the compiled model `obj`
#' @noRd
#' @author Matthew L. Fidler
.rxJacStateModel <- function(object, full = FALSE) {
  .mvCur <- rxModelVars(object)
  .origText <- rxNorm(.mvCur)
  .plain <- !full && .rxJacPlainOnly(object)
  # "plain": the model's own df()/dy() lines of the plain states.  A block model
  # keeps them and gets the couplings only.
  .own <- .plain && .mvCur$trans[["jac"]] == "plain"
  .keptText <- .origText
  if (.mvCur$trans[["jac"]] %in% c("plain", "coupled")) {
    # its lines are not the ones wanted, or the caller would not ask
    .origText <- .rxJacDropLines(.origText)
    if (!.own) .keptText <- .origText
  }
  # calcJac drops the d/dt() of rx__sens_* states (calcSens regenerates them),
  # but a solve integrates them: differentiate them under plain names
  .sens <- .mvCur$sens
  # temporary names that occur nowhere in the model
  .base <- "rxJacSensState"
  while (length(.sens) > 0L && grepl(.base, .origText, fixed = TRUE)) {
    .base <- paste0(.base, "X")
  }
  .tmp <- paste0(.base, seq_along(.sens))
  .ord <- order(-nchar(.sens))
  .jacText <- .origText
  for (.i in .ord) {
    .jacText <- gsub(.sens[.i], .tmp[.i], .jacText, fixed = TRUE)
  }
  # the df()/dy() lines straight from symengine: calcJac = TRUE would parse
  # them unshared, which runs out of memory for large models
  # quiet like rxode2() under suppressMessages(): the progress bar is printed from C
  .silent <- .rxGetSilent()
  on.exit(rxSetSilentErr(.silent), add = TRUE)
  rxSetSilentErr(1L)
  .mv <- suppressMessages(rxModelVars(.jacText))
  .s <- suppressMessages(.rxLoadPrune(.mv, FALSE, pkTime = TRUE))
  .states <- .mvCur$state
  .by <- if (.plain) setdiff(.states, .sens) else .states
  suppressMessages(.rxJacobian(.s, FALSE, by = if (.plain) .by, sens = if (.plain) .tmp))
  .normCode <- .rxRestoreLiteralThetaEta(
    c(paste0(grep("^rx_time_pk~", .s$..lhs0, value = TRUE), ";", recycle0 = TRUE), .s$..jacobian),
    .mv$params
  )
  .normCode <- unlist(strsplit(.normCode, "\n"))
  for (.i in rev(seq_along(.sens))) {
    .normCode <- gsub(paste0("\\b", .tmp[.i], "\\b"), .sens[.i], .normCode, perl = TRUE)
  }
  .origCode <- strsplit(.keptText, "\n")[[1]]
  # the Jacobian may read the PK record time (rx_time_pk~t)
  .fc <- c(.origCode, setdiff(grep("^rx_time_pk~", .normCode, value = TRUE), .origCode))
  .df <- character(0)

  for (.line in .normCode) {
    if (grepl("^df\\(", .line)) {
      .parts <- regmatches(.line, regexec("^df\\(([^)]+)\\)/dy\\(([^)]+)\\)", .line))[[1]]
      if (length(.parts) == 3) {
        # (a zero in a sensitivity state's row is what the block system starts from)
        if (
          .parts[2] %in%
            .states &&
            .parts[3] %in% .by &&
            !(.plain && .parts[2] %in% .sens && endsWith(.line, "=0")) &&
            !(.own && !(.parts[2] %in% .sens))
        ) {
          if (grepl("linCmtB(", .line, fixed = TRUE)) {
            .line <- .rxJacLinCmtReads(.line)
            if (is.null(.line)) {
              stop("the Jacobian reads a linCmt() sensitivity", call. = FALSE)
            }
          }
          if (!(.line %in% .origCode)) {
            .df <- c(.df, .line)
          }
        }
      }
    }
  }
  if (.plain && !any(startsWith(.df, "df(rx__sens_"))) {
    # couplings that are all zero still make the block Jacobian
    .df <- c(.df, paste0("df(", .sens[1], ")/dy(", .by[1], ")=0"))
  }
  # the mark of a block Jacobian with couplings (genModelVars.c)
  .fc <- paste(c(.fc, if (.plain) "rx__jacBlock__~1;", .rxJacShare(unique(.df), .keptText)), collapse = "\n")
  .obj <- rxode2(.fc)
  # the caller binds it at once (a background build would read as not loaded)
  .rxCompileAsyncJoinModel(.obj)
  list(code = .fc, obj = .obj)
}

#' The cached Jacobian-augmented model of a model
#'
#' The cache holds the compiled model, not just its text: re-parsing it on
#' every solve costs O(nStates^2) (nlmixr2/rxode2#1307).
#'
#' @param object rxode2 model
#' @param errEnv environment that receives `errMsg` when generation fails
#' @return the cache entry (list with `code`, `obj` and `md5`), or
#'   `NA_character_` when the Jacobian cannot be generated
#' @noRd
#' @author Matthew L. Fidler
.rxJacCached <- function(object, errEnv = NULL) {
  .key <- paste0(rxModelVars(object)$md5["parsed_md5"], "_jac")
  tryCatch(
    {
      .cached <- .rxSolveCacheGet(.key)
      if (!is.null(.cached) && .rxJacCacheOk(.cached)) {
        .cached
      } else {
        .entry <- .rxJacStateModel(object)
        .entry$md5 <- rxModelVars(.entry$obj)$md5["parsed_md5"]
        .rxSolveCacheSet(.key, .entry)
        .entry
      }
    },
    error = function(e) {
      if (!is.null(errEnv)) {
        assign("errMsg", conditionMessage(e), envir = errEnv)
      }
      .rxSolveCacheSet(.key, NA_character_)
      NA_character_
    }
  )
}

#' The Jacobian-augmented model for a solve set up from C
#'
#' rxSolve() swaps in the model with its analytic Jacobian before an implicit
#' method solves; rxSolve_() calls this, once at setup, when a solve set up
#' from C (nlmixr2est) reaches it without one.
#'
#' @param object the model being solved
#' @return the model with its Jacobian when it keeps the parameter, state and
#'   lhs order of `object`; otherwise `NULL`
#' @noRd
#' @author Matthew L. Fidler
.rxJacSolveModelC <- function(object) {
  tryCatch(
    {
      if (.rxJacReady(object)) {
        return(NULL)
      }
      .c <- .rxJacCached(object)
      if (identical(.c, NA_character_)) {
        return(NULL)
      }
      .a <- rxModelVars(object)
      .b <- rxModelVars(.c$obj)
      if (
        !identical(.a$params, .b$params) ||
          !identical(.a$state, .b$state) ||
          !identical(.a$lhs, .b$lhs) ||
          !identical(.a$stateProp, .b$stateProp)
      ) {
        return(NULL)
      }
      .c$obj
    },
    error = function(e) NULL
  )
}

# A model derived from `from` with the same parameters and states (its Jacobian
# or device model) has the same data columns: a table etTrans() translated for
# `from` is marked as a table of `to`, so it is not translated again, which
# would lose the constant covariates it holds apart from its columns.
.rxEtTranRetarget <- function(x, from, to) {
  .cls <- class(x)
  .lst <- attr(.cls, ".rxode2.lst")
  .a <- rxModelVars(from)
  .b <- rxModelVars(to)
  if (
    !inherits(x, "rxEtTran") ||
      !identical(unname(.lst$lib_name), unname(.a$trans["lib.name"])) ||
      !identical(.a$params, .b$params) ||
      !identical(.a$state, .b$state) ||
      !identical(.a$stateProp, .b$stateProp)
  ) {
    return(x)
  }
  .lst$lib_name <- .b$trans["lib.name"]
  attr(.cls, ".rxode2.lst") <- .lst
  attr(x, "class") <- .cls
  x
}

## Is a cached Jacobian-augmented model entry still usable?  `NA_character_`
## marks a model whose Jacobian generation failed (kept so the failure is not
## retried); anything else must be an entry whose compiled model is still
## loaded, since the cache outlives an rxUnload().
.rxJacCacheOk <- function(cached) {
  if (identical(cached, NA_character_)) {
    return(TRUE)
  }
  if (!is.list(cached) || is.null(cached$obj)) {
    return(FALSE)
  }
  isTRUE(tryCatch(rxIsLoaded(cached$obj), error = function(e) FALSE))
}

# Does a model have linCmt() compartments and ODE states beside them?  Its
# linCmt() part reads ss = 3 as ss = 1 (getCmtNum() in src/etTran.cpp).
.rxLinCmtWithOde <- function(object) {
  .mv <- rxModelVars(object)
  .f <- .mv$flags
  .flg <- .f[["linCmtFlg"]]
  if (is.null(.flg) || .flg == 0L) {
    return(FALSE)
  }
  .carry <- if ("linCmtCarry" %in% names(.f)) .f[["linCmtCarry"]] else 0L
  .numLin <- (.flg %/% 10L) %% 10L
  length(.mv$state) - .numLin - length(.mv$sens) - .carry > 0L
}

# Does an event table have an ss = 3 dose (an ss column of 3, or a classic
# rxode2 EVID ending in 11, 12 or 13)?
.rxEventsHaveSs3 <- function(events) {
  .d <- tryCatch(as.data.frame(events), error = function(e) NULL)
  if (is.null(.d) || nrow(.d) == 0L) {
    return(FALSE)
  }
  .n <- tolower(names(.d))
  .ss <- if ("ss" %in% .n) suppressWarnings(as.numeric(.d[[match("ss", .n)]]))
  .ev <- if ("evid" %in% .n) suppressWarnings(as.numeric(.d[[match("evid", .n)]]))
  any(.ss == 3, na.rm = TRUE) ||
    any(.ev >= 100 & (.ev %% 100) %in% c(11, 12, 13), na.rm = TRUE)
}

# Does an event table have a steady-state dose (an ss column, or a classic
# rxode2 EVID whose last two digits code one)?
.rxEventsHaveSs <- function(events) {
  .d <- tryCatch(as.data.frame(events), error = function(e) NULL)
  if (is.null(.d) || nrow(.d) == 0L) {
    return(FALSE)
  }
  .n <- tolower(names(.d))
  .ss <- if ("ss" %in% .n) .d[[match("ss", .n)]]
  if (!is.null(.ss) && any(suppressWarnings(as.numeric(.ss)) != 0, na.rm = TRUE)) {
    return(TRUE)
  }
  .ev <- if ("evid" %in% .n) suppressWarnings(as.numeric(.d[[match("evid", .n)]]))
  length(.ev) > 0L && any(.ev >= 100 & (.ev %% 100) %in% c(9, 10, 11, 12, 13, 19, 20, 40), na.rm = TRUE)
}

# Stops a solve whose event table has no rows, with the error the event
# translation gives, before the memory estimate (the max() of no subjects) and
# the nesting expansion (a model with no levels for an occasion) read it.
# `events` is the prepared event table, never an `et()`; `params` is read
# instead when it holds the event table, as `rxSolve_()` takes it.  An `et()`
# is left in `params` only when `events` is an event table too (a lone one is
# moved into `events`), and then `events` is checked.
.rxSolveStopEmptyEvents <- function(params, events) {
  .ev <- if (!is.rxEt(params) && rxIs(params, "rx.event")) params else events
  if ((is.data.frame(.ev) || is.matrix(.ev)) && NROW(.ev) == 0L) {
    stop("no rows in event table or input data", call. = FALSE)
  }
  invisible(NULL)
}

#' @rdname rxSolve
#' @export
rxSolve.default <- function(
  object,
  params = NULL,
  events = NULL,
  inits = NULL,
  ...,
  indOwnAlloc = NA,
  theta = NULL,
  eta = NULL,
  envir = parent.frame()
) {
  rxUdfUiReset()
  .udfEnvLocal(list(envir, parent.frame(1)))
  on.exit(
    {
      rxUdfUiReset()
      .clearPipe()
      .asFunctionEnv$rx <- NULL
      # a solve that stopped before moving its draws into its result would
      # leave them for the next solve to read as its own residuals and thetas
      .rxOomClearDrawn(.rxSolveDrawn)
    },
    add = TRUE
  )
  .applyParams <- FALSE
  .rxParams <- NULL
  if (is.rxEt(object)) {
    if (!is.null(events)) {
      stop("events can be pipeline or solving arguments not both", call. = FALSE)
    }
    if (is.null(rxode2::.pipeRx(NA))) {
      stop("need an rxode2 compiled model as the start of the pipeline", call. = FALSE)
    } else {
      events <- object
      object <- rxode2::.pipeRx(NA)
    }
  } else if (inherits(object, "rxParams")) {
    .applyParams <- TRUE
    if (is.null(params) && !is.null(object$params)) {
      params <- object$params
    }
    if (is.null(rxode2::.pipeRx(NA))) {
      stop("need an rxode2 compiled model as the start of the pipeline", call. = FALSE)
    } else {
      .rxParams <- object
      object <- rxode2::.pipeRx(NA)
    }
    if (is.null(rxode2::.pipeEvents(NA))) {
      stop("need an rxode2 events as a part of the pipeline", call. = FALSE)
    } else {
      events <- rxode2::.pipeEvents(NA)
      rxode2::.pipeEvents(NULL)
    }
  }
  if (!is.null(rxode2::.pipeEvents(NA)) && is.null(events) && is.null(params)) {
    events <- rxode2::.pipeEvents(NA)
  } else if (!is.null(rxode2::.pipeEvents(NA)) && !is.null(events)) {
    stop("'events' in pipeline AND in solving arguments, please provide just one", call. = FALSE)
  } else if (!is.null(rxode2::.pipeEvents(NA)) && !is.null(params) && rxIs(params, "event.data.frame")) {
    stop("'events' in pipeline AND in solving arguments, please provide just one", call. = FALSE)
  }

  if (!is.null(rxode2::.pipeParams(NA)) && is.null(params)) {
    params <- rxode2::.pipeParams(NA)
  } else if (!is.null(rxode2::.pipeParams(NA)) && !is.null(params)) {
    stop("'params' in pipeline AND in solving arguments, please provide just one", call. = FALSE)
  }

  if (!is.null(rxode2::.pipeInits(NA)) && is.null(inits)) {
    inits <- rxode2::.pipeInits(NA)
  } else if (!is.null(rxode2::.pipeInits(NA)) && !is.null(inits)) {
    stop("'inits' in pipeline AND in solving arguments, please provide just one", call. = FALSE)
  }

  if (.applyParams) {
    if (!is.null(.rxParams$inits)) {
      inits <- .rxParams$inits
    }
  }
  .xtra <- list(...)
  .serializeInput <- .rxIsSerializedSolvePath(params)
  .preloadedSerializedBundle <- NULL
  if (.serializeInput) {
    .rxAssertSerializedSolveArgs(
      eventsMissing = missing(events),
      events = events,
      initsMissing = missing(inits),
      inits = inits,
      dots = .xtra,
      allowedDots = c("iCov", "keep"),
      thetaMissing = missing(theta),
      etaMissing = missing(eta),
      indOwnAllocMissing = missing(indOwnAlloc),
      file = params
    )
  }
  if (any(duplicated(names(.xtra)))) {
    stop("duplicate arguments do not make sense", call. = FALSE)
  }
  if (any(names(.xtra) == "covs")) {
    stop(
      "covariates can no longer be specified by 'covs'\n  include them in the event dataset\n\nindividual covariates: Can be specified by a 'iCov' dataset\n each each individual covariate has a value\n\ntime varying covariates: modify input event data-frame or\n  'eventTable' to include covariates(https://tinyurl.com/y52wfc2y)\n\nEach approach needs the covariates named to match the variable in the model", # nolint: line_length_linter.
      call. = FALSE
    )
  }
  .nms <- names(as.list(match.call())[-1])
  .lst <- list(...)
  .setupOnly <- 0L
  if (any(names(.lst) == ".setupOnly")) {
    .setupOnly <- .lst$.setupOnly
  }
  if (is.rxEt(params) && !is.rxEt(events)) {
    .tmp <- events
    events <- params
    params <- .tmp
  }
  # The Jacobian recursion gets the events from before the delay() sensitivity
  # jump doses are mirrored onto them, so it mirrors them once itself.
  .eventsUnmirrored <- events
  if (inherits(inits, "rxControl")) {
    stop(
      "'rxControl()' cannot be passed as 'inits'; pass control options as named arguments instead, e.g. rxSolve(object, params, events, method='dop853+ros4')", # nolint: line_length_linter.
      call. = FALSE
    )
  }
  if (inherits(params, "rxControl") || inherits(events, "rxControl")) {
    stop(
      "'rxControl()' cannot be passed as 'params' or 'events'; pass control options as named arguments instead, e.g. rxSolve(object, params, events, method='dop853+ros4')", # nolint: line_length_linter.
      call. = FALSE
    )
  }
  .ctl <- rxControl(..., indOwnAlloc = indOwnAlloc, events = events, params = params)
  ## rxModelVars() of the same object was fetched a dozen times down this
  ## function; fetch it once here and again wherever `object` is replaced
  .mvSolve <- rxModelVars(object)
  if (length(.mvSolve$indLin) > 0L) {
    if (.ctl$method != 3L) {
      .ctl$method <- 3L
      .ctl <- do.call(rxControl, c(.ctl, list(events = events, params = params)))
    }
  } else if (.ctl$method == 3L) {
    # `$state` also counts linCmt() pseudo-compartments, which have no d/dt()
    # line behind them; converting such a model would look for derivatives that
    # do not exist.  There is nothing to convert when no d/dt() is present, and
    # the model solves as it stands.
    #
    # A function or rxUi is handed back to `rxSolve()` further down, and only
    # that path knows the model's parameter values (the ini block).  Converting
    # here would replace it with a plain matExp() model built from the ui's
    # equations, so the theta values would never be supplied and the solve
    # would fail asking for them; convert the simulation model on re-entry
    # instead.
    if (
      !inherits(object, "function") &&
        !inherits(object, "rxUi") &&
        length(.mvSolve$state) > 0L &&
        .rxHasOde(object)
    ) {
      .calcSens <- NULL
      .modelEnv <- NULL
      if (rxIs(object, "rxode2")) {
        .e <- attr(class(object), ".rxode2.env")
        if (is.environment(.e)) {
          .calcSens <- .e$calcSens
        }
        # An rxode2 object is itself an environment; the attribute above is a
        # legacy handle that no longer matches one built from text or a file.
        # Cache against whichever is actually there.
        .modelEnv <- if (is.environment(.e)) {
          .e
        } else if (is.environment(object)) {
          object
        } else {
          NULL
        }
      }
      # Converting an ODE model to matExp() form runs symengine and then builds
      # the generated model, which together cost several times more than the
      # solve they are preparing for.  Both are a pure function of this model,
      # so cache the result on the model's own environment: an rxode2 object is
      # immutable once built and `calcSens` is read from that same environment,
      # so nothing can invalidate it.  A text or function `object` has no such
      # environment and still converts per call.
      .useCache <- isTRUE(getOption("rxode2.indLinConvCache", TRUE))
      .converted <- if (.useCache && is.environment(.modelEnv)) {
        .modelEnv$.rxIndLinModel
      } else {
        NULL
      }
      if (is.null(.converted)) {
        .mexpCode <- rxToIndLin(object, calcSens = .calcSens)
        .converted <- .rxReadFirstSet(rxode2(.mexpCode), object)
        if (.useCache && is.environment(.modelEnv)) {
          assign(".rxIndLinModel", .converted, envir = .modelEnv)
        }
      }
      object <- .converted
      .mvSolve <- rxModelVars(object)
    }
  }
  if (.ctl$method == 3L && !inherits(object, c("function", "rxUi"))) {
    .mvSink <- .mvSolve
    .sink <- .rxIndLinSinkState(.mvSink)
    if (length(.sink) > 0L) {
      .ctl$ssAtol <- .rxIndLinSsAtol(.ctl$ssAtol, .mvSink$state, .sink)
    }
  }
  # Adjoint-sensitivity auto-switch (base method -> adjoint variant).  A model
  # built for adjoint sensitivities carries the rx__adjFX_* transpose-Jacobian
  # lhs; its rx__sens_* compartments have d/dt=0, so a plain (base) method just
  # integrates them to zero and silently returns all-zero sensitivities.  The
  # real dy/dp comes only from an in-engine discrete-adjoint method, whose code
  # is base + 200 (rk4->rk4s, dop853->dop853s, cvode->cvodesadj, ...).  Upgrade
  # the requested base method to its adjoint variant; methods without a direct
  # variant fall back to the general-purpose adaptive adjoint (dop853s).
  if (
    .ctl$method < 200L &&
      (is.null(.ctl$stiff2) || .ctl$stiff2 == 0L) &&
      any(.mvSolve$lhs == "rx__adjFX_0_0__")
  ) {
    .adjCodes <- c(
      200L,
      202L,
      205L,
      226L,
      230L,
      208L,
      282L,
      300L,
      301L,
      302L,
      304L,
      267L,
      268L,
      270L,
      271L,
      272L,
      273L,
      274L,
      275L,
      276L,
      277L,
      279L,
      280L,
      281L,
      283L,
      284L,
      285L,
      286L,
      287L,
      288L,
      289L,
      290L,
      291L,
      292L,
      293L,
      295L,
      296L,
      297L,
      298L,
      206L,
      207L,
      210L,
      213L,
      221L,
      225L,
      227L,
      228L,
      229L,
      231L,
      232L,
      233L,
      234L,
      235L,
      236L,
      237L,
      238L,
      239L,
      240L,
      241L,
      243L,
      265L
    )
    .up <- .ctl$method + 200L
    if (!(.up %in% .adjCodes)) {
      .up <- 200L
    } # no direct variant -> dop853s
    .ctl$method <- .up
    .ctl <- do.call(rxControl, c(.ctl, list(events = events, params = params)))
  }
  # abs (Adams-Bashforth) carries the f() and alag() duals of a bolus only, so
  # its sensitivities would leave out the rate()/dur() terms, and the f()/alag()
  # terms of an infusion, of a modifier that depends on a sensitivity parameter.
  if (.ctl$method == 208L && any(.mvSolve$lhs == "rx__adjFX_0_0__")) {
    .bad <- .rxAdjointDoseDuals(object)
    .evAbs <- tryCatch(as.data.frame(events), error = function(e) NULL)
    .absRate <- .rxEvCol(.evAbs, "rate")
    .absDur <- .rxEvCol(.evAbs, "dur")
    .absInf <- is.null(.evAbs) ||
      (!is.null(.absRate) && any(.absRate != 0, na.rm = TRUE)) ||
      (!is.null(.absDur) && any(.absDur > 0, na.rm = TRUE))
    if (!.absInf) {
      .bad <- setdiff(.bad, c("f()", "alag()"))
    }
    if (length(.bad) > 0L) {
      stop(
        sprintf(
          gettext(
            "method='abs' cannot calculate sensitivities through %s that depend on sensitivity parameters; use %s"
          ),
          paste(.bad, collapse = ", "),
          "method='rk4s' or method='liblsodaadj'"
        ),
        call. = FALSE
      )
    }
  }
  # cvodesadj and abs reverse the dose history of the event records, not one the
  # model changes itself (a dose it pushes, or an alag()).
  if (.ctl$method %in% c(208L, 221L)) {
    .mvDh <- .mvSolve
    .dh <- .rxAdjointDoseHist(.mvDh)
    if (any(.mvDh$lhs == "rx__adjFX_0_0__") && .dh$reads && .dh$moves) {
      stop(
        "method='",
        if (.ctl$method == 208L) "abs" else "cvodesadj",
        "' cannot calculate sensitivities of a model that reads the dose history (tad(), tlast(), dosenum(), ...) ",
        "when the model changes it (alag() or a dose from the model); use method='dop853s' or forward sensitivities",
        call. = FALSE
      )
    }
  }
  # The one-step methods reverse a modeled lag with the dose history of the dose's record, not of its landing:
  # a model that reads that history (tad(), tlast(), podo(), ...) with an alag() that depends on a sensitivity
  # parameter gets wrong sensitivities.
  if (
    .ctl$method >= 200L &&
      !(.ctl$method %in% c(202L, 208L, 221L)) &&
      any(.mvSolve$lhs == "rx__adjFX_0_0__") &&
      grepl("(^|[^A-Za-z0-9_.])(tad0?|tlast0?|dose0?|podo0?)\\s*\\(", rxNorm(object)) &&
      "alag()" %in% .rxAdjointDoseDuals(object)
  ) {
    stop(
      "the one-step adjoint methods cannot calculate sensitivities of a model that reads the dose history ",
      "(tad(), tlast(), podo(), ...) together with an alag() that depends on a sensitivity parameter; ",
      "use forward sensitivities",
      call. = FALSE
    )
  }
  # The ss solve of a delay() model records the steady-state history that
  # delay() reads after the dose; no adjoint driver carries its sensitivity
  # (#2386).  An event table given as params is swapped into events later.
  if (
    .ctl$method >= 200L &&
      isTRUE(.mvSolve$flags[["hasDelay"]] == 1L) &&
      any(.mvSolve$lhs == "rx__adjFX_0_0__") &&
      .rxEventsHaveSs(if (!is.rxEt(params) && rxIs(params, "rx.event")) params else events)
  ) {
    stop(
      "adjoint sensitivities do not yet support a steady-state (ss) dose ",
      "into a delay() model; for forward sensitivities build the model with ",
      "rxode2(model, calcSens = <parameters>) and solve it with a ",
      "non-adjoint method",
      call. = FALSE
    )
  }
  # The discrete-adjoint forward primal now solves steady-state (ss) dosing
  # correctly (the ss pre-solve reuses the base method's stepper), but the
  # backward sweep does not yet propagate the steady-state initial condition's
  # parameter dependence (dY_ss/dp) -- so an EXPANDED adjoint model (one that
  # actually carries the rx__adjFX_* transpose-Jacobian and rx__sens_* outputs)
  # solved with ss dosing would return a correct primal but WRONG rx__sens_*
  # columns.  Guard it rather than return silently-wrong sensitivities.  Plain
  # (forward-only) adjoint solves -- no rx__adjFX_* -- are unaffected: their ss
  # primal is exact and they carry no sensitivity columns.
  if (
    .ctl$method >= 200L &&
      (any(.mvSolve$lhs == "rx__adjFX_0_0__") || any(startsWith(.mvSolve$lhs, "rx__adjVjp_")))
  ) {
    .evDf <- tryCatch(as.data.frame(events), error = function(e) NULL)
    if (!is.null(.evDf) && !is.null(.evDf$ss) && any(.evDf$ss != 0, na.rm = TRUE)) {
      # The ss IC term is the derivative of the converged steady state, not of
      # the state after exactly minSS = maxSS doses.
      if (.ctl$minSS == .ctl$maxSS) {
        stop(
          "adjoint sensitivities differentiate the converged steady state, not ",
          "the state after a fixed number of doses (minSS = maxSS); set maxSS ",
          "above minSS, or for forward sensitivities build the model with ",
          "rxode2(model, calcSens = <parameters>) and solve it with a ",
          "non-adjoint method",
          call. = FALSE
        )
      }
      # Which ss cases carry the steady-state initial-condition sensitivity
      # (dY_ss/dp) depends on the adjoint driver.  The rk4s framework (explicit
      # AND the composite/AutoSwitch fill) covers, for both ss==1 and ss==2:
      # bolus, fixed-rate infusion at any duration (periodic dur<ii and large-
      # duration dur>ii via a two-phase monodromy; full-interval dur==ii via a
      # -J^{-1} df/dp linear solve), continuous infusion (rate, amt 0), and
      # interior ss==1 resets / multiple ss==2 superposition events.
      # Still guarded (fall back to forward sensitivities): modeled-rate/dur
      # infusion ss (dR/dp != 0, a moving period boundary) outside the explicit
      # non-composite fill; several ss==1 events in one subject on liblsodaadj;
      # and the abs / cvodesadj drivers (no ss IC term at all).
      .r <- if (is.null(.evDf$rate)) rep(0, nrow(.evDf)) else .evDf$rate
      .iiv <- if (is.null(.evDf$ii)) rep(0, nrow(.evDf)) else .evDf$ii
      .amv <- if (is.null(.evDf$amt)) rep(0, nrow(.evDf)) else .evDf$amt
      .durv <- ifelse(.r > 0, .amv / .r, Inf)
      .cont <- .evDf$ss == 1 & .r > 0 & .amv == 0 # continuous SSINF
      .stiffCodes <- c(213L, 231L, 232L, 233L, 234L, 235L, 236L, 237L, 238L)
      .rk4sFw <- !(.ctl$method %in% c(202L, 208L, 221L, .stiffCodes))
      .rk4sStiff <- .ctl$method %in% .stiffCodes
      .noComposite <- is.null(.ctl$stiff2) || .ctl$stiff2 == 0L
      if (.rk4sFw) {
        # ss==1 bolus, continuous infusion, and any fixed-rate infusion with a
        # dosing interval -- periodic (dur<ii), full-interval (dur==ii) and
        # large-duration (dur>ii, overlapping) all reach a periodic/constant
        # steady state handled by the two-phase monodromy / linear-solve IC term.
        # ss==2 (superposition) is handled on the non-composite explicit path for
        # BOLUS doses and ANY fixed-rate infusion with a dosing interval: periodic
        # (dur<ii) and large-duration (dur>ii) via a two-phase monodromy, and
        # full-interval (dur==ii) / continuous (amt==0) via a -J^{-1} df/dp linear
        # solve at the added regimen's constant steady state.
        # All ss IC terms (monodromy / continuous linear solve / ss2 / interior
        # ss1) are carried by the explicit backward fill AND the composite
        # (AutoSwitch) fill (via the shared rk4sSsIc, recorded with the composite's
        # primary explicit tableau).  Both cover bolus, any fixed-rate infusion
        # with a dosing interval, and ss=2 superposition.
        # A MODELED rate()/dur() infusion (rate < 0 in the data) reaches steady
        # state with a moving period boundary; the explicit and composite fills
        # carry the extra dR/dp forcing + transversality B terms.
        # A modeled ss=2 infusion records its own period with the same terms (#2330).
        .supported <- (.evDf$ss == 1 & (.r == 0 | .cont | (.r > 0 & .iiv > 0) | (.r < 0 & .iiv > 0))) |
          (.evDf$ss == 2 & (.r == 0 | (.r > 0 & .iiv > 0) | (.r < 0 & .iiv > 0)))
      } else if (.ctl$method == 202L) {
        # liblsodaadj: one ss==1 event per subject (all durations), at the window
        # start or later.  Bolus and any fixed-rate infusion with an interval reach
        # a periodic/constant steady state; the multistep driver re-records ONE ss
        # period (recording-paused pre-solve) for the monodromy IC, or a -J^{-1}
        # df/dp linear solve for the continuous/full-interval (kind-2) case.  ss==2
        # (superposition: the costate goes on through the state and picks up the added
        # regimen's steady-state term) is carried for a bolus, a fixed-rate infusion and a
        # periodic modeled rate()/dur() infusion; several ss==1 events in one subject stay guarded (below).
        # (a MODELED rate()/dur() with an interval: the period's moving ON->OFF boundary and dR/dp forcing are
        # carried by the same period transpose; large-duration / full-interval / continuous modeled cases are
        # refused by the engine)
        .supported <- (.evDf$ss == 1 & (.r == 0 | .cont | (.r > 0 & .iiv > 0) | (.r < 0 & .iiv > 0))) |
          (.evDf$ss == 2 & (.r == 0 | (.r > 0 & .iiv > 0) | (.r < 0 & .iiv > 0)))
      } else if (.rk4sStiff) {
        # pure stiff (Rosenbrock / implicit RK)
        # The stiff backward fills (radau/ros) carry the same ss IC terms as the
        # composite via the shared rk4sSsIc (ss period recorded with a fixed
        # explicit tableau, dop853): bolus, any fixed-rate infusion with an
        # interval, continuous, ss=2 superposition, interior/multiple ss=1 resets.
        # A modeled rate()/dur() ss = 1 or ss = 2 (moving boundary, dR/dp) is carried the same way.
        .supported <- (.evDf$ss == 1 & (.r == 0 | .cont | (.r > 0 & .iiv > 0) | (.r < 0 & .iiv > 0))) |
          (.evDf$ss == 2 & (.r == 0 | (.r > 0 & .iiv > 0) | (.r < 0 & .iiv > 0)))
      } else {
        # abs / cvodesadj: none
        .supported <- rep(FALSE, nrow(.evDf))
      }
      # Several ss==1 events in one subject are handled by the rk4s family (each
      # from its own regimen); liblsodaadj carries one per subject.
      .idCol <- which(tolower(names(.evDf)) == "id")[1]
      .ssId <- if (is.na(.idCol)) rep(1L, nrow(.evDf)) else .evDf[[.idCol]]
      .ss1 <- which(.evDf$ss == 1 & .evDf$evid != 0)
      .multiSs1 <- any(vapply(split(.evDf$time[.ss1], .ssId[.ss1]), function(.t) length(unique(.t)) > 1L, logical(1)))
      # a subject with every record at one time takes no step, so the backward
      # fill never reaches the steady state of its ss dose
      .oneTime <- tapply(.evDf$time, .ssId, function(x) length(unique(x)) == 1L)
      .ssOneTime <- any(.evDf$ss != 0 & .oneTime[as.character(.ssId)], na.rm = TRUE)
      .badSs <- (.multiSs1 && !(.rk4sFw || .rk4sStiff)) || .ssOneTime || any(.evDf$ss != 0 & !.supported, na.rm = TRUE)
      if (.badSs) {
        stop(
          "adjoint sensitivities do not yet support this steady-state (ss) ",
          "case; for forward sensitivities build the model with ",
          "rxode2(model, calcSens = <parameters>) and solve it with a ",
          "non-adjoint method",
          call. = FALSE
        )
      }
    }
  }
  # the adjoint reads a modeled dur()/rate() at the dose only; refuse one the
  # solve re-reads at later records and that can change
  if (
    .ctl$method >= 200L &&
      any(.mvSolve$lhs == "rx__adjFX_0_0__")
  ) {
    .rxAdjointAssertReread(object, events, .ctl)
  }
  # liblsodaadj (202) is the exact discrete adjoint of liblsoda's Nordsieck
  # multistep map (variable order/step, Adams<->BDF switch, and interior events --
  # multi-dose / reset / replace / multiply / modeled F / alag / const + modeled
  # rate()/dur() infusions -- all validated).  It is the direct adjoint variant of
  # the default liblsoda method, so an adjoint model solved with liblsoda auto-
  # switches to it above (rather than the generic dop853s).
  # Delay differential equations (models using delay()) require a dense ODE
  # solver so delay() can interpolate past states.  When delays are present,
  # default to the dense AutoSwitch composite "dop853+ros4" and turn on dense
  # output; a non-dense method requested explicitly is an error.
  # GPU methods: the device code of the model (with its Jacobian for the
  # ros54p methods), set up once here; src/gpu_solve.cpp runs the rounds
  if (isTRUE(.ctl$method %in% 110:114)) {
    # an event data frame given as params is swapped into events later
    .gpuEv <- if (is.null(events) && rxIs(params, "event.data.frame")) params else events
    .gpuWhy <- .rxGpuSolveUnsupported(object, .ctl, .gpuEv)
    if (!is.null(.gpuWhy)) {
      if (.ctl$gpuBackend != "auto") {
        stop("the GPU methods do not support ", .gpuWhy, call. = FALSE)
      }
      # the default solver of the model
      .minfo(paste0("the GPU methods do not support ", .gpuWhy, "; solving with the default method"))
      .hd <- isTRUE(.mvSolve$flags[["hasDelay"]] == 1L)
      .ctl$method <- if (.hd) 0L else 2L
      .ctl$stiff2 <- if (.hd) 13L else 0L
    } else if (!.rxGpuSafe(object) && .ctl$gpuBackend == "auto") {
      # a model that cannot run as device code solves with the host
      # counterpart of the method
      .host <- .rxGpuHostMethod[[as.character(.ctl$method)]]
      .minfo(paste0("the model cannot run as device code; solving with the host method \"", names(.host)[1], "\""))
      .ctl$method <- .host[[1]]
      .ctl$stiff2 <- .host[[2]]
    }
  }
  if (isTRUE(.ctl$method %in% 110:114)) {
    .gpuModel <- .rxGpuSolveModel(object, .ctl$method)
    if (rxModelVars(.gpuModel)$md5["parsed_md5"] != .mvSolve$md5["parsed_md5"]) {
      params <- .rxEtTranRetarget(params, object, .gpuModel)
      .eventsUnmirrored <- .rxEtTranRetarget(.eventsUnmirrored, object, .gpuModel)
      object <- .gpuModel
      force(params)
      force(inits)
      force(indOwnAlloc)
      force(theta)
      force(eta)
      force(envir)
      return(rxSolve.default(
        object,
        params = params,
        events = .eventsUnmirrored,
        inits = inits,
        ...,
        indOwnAlloc = indOwnAlloc,
        theta = theta,
        eta = eta,
        envir = envir
      ))
    }
    # serves this solve's setup (and its ind_solve() re-solves); a solve set up
    # without it, from C or for another model, uses the host counterpart.  A
    # chunked solve (file=) installs per chunk, for that chunk's subjects
    if (is.null(.ctl$file)) {
      .ctl <- .rxGpuSolveInstall(object, .ctl, .rxGpuSolveCount(params, events, .ctl))
    }
  }
  # the dose-time sensitivities of a modeled alag() (rx__tls_*) are not
  # carried through a steady-state dose (the solver also fails such a subject,
  # for callers that do not come through here)
  # an event data frame given as params is swapped into events later
  .tlEv <- if (is.null(events) && rxIs(params, "event.data.frame")) params else events
  if (
    !is.null(.tlEv) &&
      any(startsWith(rxModelVars(object)$state, "rx__sens_")) &&
      any(grepl("rx__tls_", rxNorm(object), fixed = TRUE)) &&
      .rxEventsHaveSs(.tlEv)
  ) {
    stop(
      "forward sensitivities of tad()/tlast()/tafd()/tfirst() of a dose with a modeled alag() ",
      "do not support steady-state doses",
      call. = FALSE
    )
  }
  if (isTRUE(.ctl$ssReset) && !is.null(.tlEv) && .rxLinCmtWithOde(object) && .rxEventsHaveSs3(.tlEv)) {
    warning(
      "'ss' 3 in a linCmt() model with ODEs is solved as 'ss' 1, which 'ssReset' starts from the initial conditions",
      call. = FALSE
    )
  }
  .hasDelay <- isTRUE(rxModelVars(object)$flags[["hasDelay"]] == 1L)
  if (.hasDelay) {
    # delay() and evid_() pull the solver in opposite directions and cannot both
    # be honoured: delay() needs dense output (a non-dense method records no
    # history and silently returns wrong lagged values), while a dense segment
    # integrates across every observation between two key events at once and so
    # cannot apply an event the model decides on at one of those observations
    # (rxode2#1214).  Refuse rather than silently return one of the two wrong
    # answers.
    # tte() models set the evid_() flag but solve in the per-record loop,
    # whose dense steps record the delay() history
    .tte <- any(startsWith(rxModelVars(object)$state, "rx_tteH_"))
    if (!.tte && isTRUE(rxModelVars(object)$flags[["evid_"]] == 1L)) {
      stop(
        "a model cannot combine delay() with evid_() event pushing ",
        "(bolus(), infuse(), replace(), multiply(), reset(), phantom(), obs()):
",
        "  delay() requires dense output, which cannot apply an event pushed ",
        "at an observation",
        call. = FALSE
      )
    }
    # Validate any non-constant past(state, tau) <- expr history lines (state is
    # a delayed ODE state, tau matches a delay(), history references no states).
    .rxValidatePast(object)
    # Forward-sensitivity param-dependent delay: reproduce the dose-induced
    # breaking-point jump by mirroring each delayed-state dose onto its
    # sensitivity compartment (the alag()/f() model lines are already emitted by
    # .rxDelaySensAugment; here we add the doses that activate them).  Gated on the
    # model actually carrying rx__sens_* compartments, and a no-op unless a delay
    # duration depends on a sensitivity parameter (.rxDelaySensJump returns NULL).
    if (!is.null(events)) {
      # cheap gate: the jump alag() lines exist only for a param-dependent delay
      # forward-sens model, so skip the (symengine) analysis for every other solve.
      .sensCmts <- grep("^rx__sens_", rxModelVars(object)$state, value = TRUE)
      if (length(.sensCmts) > 0L) {
        .norm <- rxNorm(object)
        if (any(grepl("alag(rx__sens_", .norm, fixed = TRUE))) {
          .cs <- unique(sub("^rx__sens_.+?_BY_(.+)__$", "\\1", .sensCmts))
          # the (symengine) jump map depends only on the model -> cached by the
          # normalized text; only the cheap event rbind runs per solve.
          .map <- tryCatch(.rxDelaySensJumpMapCached(object, .cs, .norm), error = function(e) NULL)
          if (!is.null(.map)) {
            events <- tryCatch(.rxDelaySensJumpEvents(.map$jumpMap, .map$st, events), error = function(e) events)
          }
        }
        # Second-order breaking-point jump (parameter-dependent delay): inject the
        # history bolus (amount f_j(IC)) at t0 and mirror each user dose on a
        # coupled state onto the 2nd-order sens compartment; the modeled
        # alag(=T)/f(=JD*dTa*dTb) lines land each at xi = t_break + T.  Gated on the
        # alag() lines existing on a two-`_BY_` sens compartment.
        if (!exists(".norm", inherits = FALSE)) {
          .norm <- rxNorm(object)
        }
        if (length(.rxDelaySensJump2Cmts(.norm)) > 0L) {
          .map2 <- tryCatch(.rxDelaySensJump2Map(object), error = function(e) NULL)
          if (!is.null(.map2)) {
            events <- tryCatch(.rxDelaySensJump2Events(.map2, events, params), error = function(e) events)
          }
        }
      }
    }
    # delay() history is recorded on the dense dop853 path (default, and the
    # dop853 leg of "dop853+ros4"), on the dense dop5, bs, ros4 and cvode
    # paths, and by liblsoda when dense = TRUE asks for it.
    # Other solvers cannot record dense history and are rejected.
    .stiff2 <- if (is.null(.ctl$stiff2)) 0L else as.integer(.ctl$stiff2)
    if (.ctl$method %in% 110:114) {
      # the device integrators keep each subject's delay() history themselves
    } else if (.ctl$method == 8L) {
      # ab records a cubic-Hermite history of each step itself
    } else if (.ctl$method == 202L) {
      # liblsodaadj records no delay() history and its backward pass has no
      # delayed-Jacobian term
      stop(
        "'liblsodaadj' does not support delay(); use 'cvodesadj', 'abs' or a one-step adjoint method ('dop853s', 'ros4s', 'radauiia5s', 'rk4s')", # nolint: line_length_linter.
        call. = FALSE
      )
    } else if (.ctl$method >= 200L) {
      # discrete-adjoint rk4s methods record their own cubic-Hermite dense
      # history per accepted step and carry the backward anticipating term
      # (delayed Jacobian) in every backward fill -- explicit, stiff (ros4s,
      # radauiia5s) and the dop853s+ros4s composite -- cvodesadj records
      # the history from CVODE's interpolant and abs (208) the history of its
      # own steps, each with the same backward term, so all support delay().
    } else if (.ctl$method == 2L && !isTRUE(.ctl$dense)) {
      # liblsoda is the overall default; switch DDE models to dop853 + ros4
      # (an explicit dense = TRUE keeps liblsoda)
      .ctl$method <- 0L
      .ctl$stiff2 <- 13L
      .ctl$dense <- !.tte
      .ctl <- do.call(rxControl, c(.ctl, list(events = events, params = params)))
    } else if (
      (.ctl$method == 0L && (.stiff2 == 0L || .stiff2 == 13L)) ||
        (.ctl$method %in% c(2L, 10L, 11L, 13L, 21L) && .stiff2 == 0L)
    ) {
      # dop853 (optionally + ros4 secondary), or pure liblsoda (dense), dop5,
      # bs, ros4 or cvode
      if (!.tte && !isTRUE(.ctl$dense)) {
        .ctl$dense <- TRUE
        .ctl <- do.call(rxControl, c(.ctl, list(events = events, params = params)))
      }
    } else {
      stop(
        "delay differential equations require a dense solver; use method='dop853+ros4' (the default for delay models), 'dop853', 'dop5', 'bs', 'ros4', 'ab', 'cvode' (stiff) or 'liblsoda' with dense = TRUE", # nolint: line_length_linter.
        call. = FALSE
      )
    }
  }
  # Generate the analytical Jacobian whenever the solve uses an implicit method
  # that needs one -- either as the primary method or as the stiff secondary of
  # an AutoSwitch composite ("primary+stiff").  rxIsImplicit() flags exactly the
  # methods the C solver consumes a Jacobian for (its `_jacAvailable` check):
  # ros4(13), iem(14), and ros43/ros6/backwardEuler/gauss6/iiic6/radauiia5/
  # geng5/sdirk43 (31-38).  Solvers that build their own Jacobian internally
  # (lsoda, liblsoda, cvode, bdf) are not flagged and need no generation here.
  .ddeNoJac <- .hasDelay && .ctl$method == 0L && (is.null(.ctl$stiff2) || isTRUE(.ctl$stiff2 == 0L))
  if (
    !.ddeNoJac &&
      (rxIsImplicit(.ctl$method) ||
        (!is.null(.ctl$stiff2) && isTRUE(.ctl$stiff2 > 0L) && rxIsImplicit(.ctl$stiff2)))
  ) {
    # A pure dop853 delay model (method 0, no stiff secondary) does not use a
    # Jacobian, so generation is skipped there.  The ros4 stiff path and the
    # dop853+ros4 dense composite (which switches to ros4 mid-solve) both need
    # the Jacobian; it is generated normally (delay() differentiates to zero).
    .mvCur <- rxModelVars(object)
    if (!.rxJacReady(object)) {
      .jacEnv <- new.env(parent = emptyenv())
      .jacEnv$errMsg <- NULL
      .jacCache <- .rxJacCached(object, .jacEnv)
      if (!identical(.jacCache, NA_character_)) {
        .jacObject <- .jacCache$obj
        .jacMd5 <- .jacCache$md5
        if (.jacMd5 != .mvCur$md5["parsed_md5"]) {
          # Model changed (Jacobian equations were added); recurse with new model.
          params <- .rxEtTranRetarget(params, object, .jacObject)
          .eventsUnmirrored <- .rxEtTranRetarget(.eventsUnmirrored, object, .jacObject)
          object <- .jacObject
          force(params)
          force(inits)
          force(indOwnAlloc)
          force(theta)
          force(eta)
          force(envir)
          return(rxSolve.default(
            object,
            params = params,
            events = .eventsUnmirrored,
            inits = inits,
            ...,
            indOwnAlloc = indOwnAlloc,
            theta = theta,
            eta = eta,
            envir = envir
          ))
        }
        # Model md5 unchanged: Jacobian equations were already present; calc_jac is now
        # loaded with the real Jacobian function. Fall through to solve directly.
      } else {
        .jacDetail <- if (!is.null(.jacEnv$errMsg)) {
          .jacEnv$errMsg
        } else {
          "model previously failed Jacobian generation (cached)"
        }
        if (.hasDelay) {
          # Delay models require a dense solver: liblsoda is non-dense and
          # records no delay() history, so it silently returns wrong lagged
          # values.  dop853 dense needs no Jacobian, so fall back to it.
          warning(
            "method requires an analytical Jacobian, but automatic ",
            "Jacobian generation failed for this model:\n  ",
            .jacDetail,
            "\n  Falling back to dop853 (dense, required for delays).",
            call. = FALSE
          )
          .ctl$method <- 0L
          .ctl$stiff2 <- 0L
        } else {
          warning(
            "method requires an analytical Jacobian, but automatic ",
            "Jacobian generation failed for this model:\n  ",
            .jacDetail,
            "\n  Falling back to liblsoda.",
            call. = FALSE
          )
          .ctl$method <- 2L
          .ctl$stiff2 <- 0L
        }
      }
    }
  }
  if (.ctl$addCov && length(.ctl$keep) > 0) {
    .mv <- rxModelVars(object)
    .both <- intersect(.mv$params, .ctl$keep)
    if (length(.both) > 0) {
      .keep <- .ctl$keep[!(.ctl$keep %in% .both)]
      if (length(.keep) == 0L) {
        .keep <- NULL
      }
      .w <- which(names(.ctl) == "keep")
      .ctl[[.w]] <- .keep
      .ctl <- do.call(rxControl, c(.ctl, list(events = events, params = params)))
    }
  }
  .n1 <- setdiff(intersect(tolower(names(params)), tolower(names(.ctl$iCov))), "id")
  .n2 <- c(.n1, setdiff(intersect(tolower(names(events)), tolower(names(.ctl$iCov))), "id"))
  .n1 <- unique(c(.n1, .n2))
  if (length(.n1) > 0) {
    stop(
      sprintf(
        gettext("'iCov' has information contained in parameters/event data\nduplicate columns: '%s'"),
        paste(.n1, collapse = "', '")
      ),
      call = FALSE
    )
  }
  if (!is.null(rxode2::.pipeThetaMat(NA)) && is.null(.ctl$thetaMat)) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "thetaMat", file = params)
    }
    .ctl$thetaMat <- rxode2::.pipeThetaMat(NA)
  }
  if (!is.null(rxode2::.pipeOmega(NA)) && is.null(.ctl$omega)) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "omega", file = params)
    }
    .ctl$omega <- rxode2::.pipeOmega(NA)
  }
  if (!is.null(rxode2::.pipeSigma(NA)) && is.null(.ctl$sigma)) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "sigma", file = params)
    }
    .ctl$sigma <- rxode2::.pipeSigma(NA)
  }
  if (!is.null(rxode2::.pipeSigma(NA)) && is.null(.ctl$sigma)) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "sigma", file = params)
    }
    .ctl$sigma <- rxode2::.pipeSigma(NA)
  }
  if (!is.null(rxode2::.pipeDfObs(NA)) && .ctl$dfObs == 0) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "dfObs", file = params)
    }
    .ctl$dfObs <- rxode2::.pipeDfObs(NA)
  }
  if (!is.null(rxode2::.pipeDfSub(NA)) && .ctl$dfSub == 0) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "dfSub", file = params)
    }
    .ctl$dfSub <- rxode2::.pipeDfSub(NA)
  }
  if (!is.null(rxode2::.pipeNSub(NA)) && .ctl$nSub == 1) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "nSub", file = params)
    }
    .ctl$nSub <- rxode2::.pipeNSub(NA)
  }
  if (!is.null(rxode2::.pipeNStud(NA)) && .ctl$nStud == 1) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "nStud", file = params)
    }
    .ctl$nStud <- rxode2::.pipeNStud(NA)
  }
  if (!is.null(rxode2::.pipeKeep(NA)) && is.null(.ctl$keep)) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "keep", file = params)
    }
    .ctl$keep <- rxode2::.pipeKeep(NA)
  }
  if (.applyParams) {
    if (.serializeInput) {
      .rxAssertSerializedSolveArgs(extras = "rxParams", file = params)
    }
    if (!is.null(.rxParams$thetaMat) && is.null(.ctl$thetaMat)) {
      .ctl$thetaMat <- .rxParams$thetaMat
    }
    if (!is.null(.rxParams$omega) && is.null(.ctl$omega)) {
      .ctl$omega <- .rxParams$omega
    }
    if (!is.null(.rxParams$sigma) && is.null(.ctl$sigma)) {
      .ctl$sigma <- .rxParams$sigma
    }
    if (!is.null(.rxParams$dfSub)) {
      if (.ctl$dfSub == 0) {
        .ctl$dfSub <- .rxParams$dfSub
      }
    }
    if (!is.null(.rxParams$nSub)) {
      if (.ctl$nSub == 1) {
        .ctl$nSub <- .rxParams$nSub
      }
    }
    if (!is.null(.rxParams$nStud)) {
      if (.ctl$nStud == 1) {
        .ctl$nStud <- .rxParams$nStud
      }
    }
    if (!is.null(.rxParams$dfObs)) {
      if (.ctl$dfObs == 0) {
        .ctl$dfObs <- .rxParams$dfObs
      }
    }
    if (!is.null(.rxParams$keep)) {
      if (is.null(.ctl$keep)) {
        .ctl$keep <- .rxParams$keep
      }
    }
  }

  ## Prefers individual keep over keeping from the input data
  .keepF <- character(0)
  if (!is.null(.ctl$keep)) {
    .mv <- rxModelVars(object)
    .vars <- c(.mv$lhs, .mv$state)
    .keepF <- setdiff(.ctl$keep, .vars)
  }
  .ctl$keepF <- .keepF
  rxSolveFree()

  if (!is.null(theta) || !is.null(eta)) {
    .theta <- theta
    .eta <- eta
    if (!is.null(.theta)) {
      if (inherits(.theta, "data.frame")) {
        stop("'theta' cannot be a data.frame", call. = FALSE)
      } else if (inherits(.theta, "matrix")) {
        .dn <- dim(.theta)
        if (.dn[1] != 1) {
          stop("'theta' can only have 1 row", call. = FALSE)
        }
        .theta <- as.vector(theta)
      }
      if (is.null(attr(theta, "names"))) {
        .theta <- setNames(theta, paste0("THETA[", seq_along(theta), "]"))
      } else {
        warning("name specification for 'theta' is ignored", call. = FALSE)
        .theta <- setNames(theta, paste0("THETA[", seq_along(theta), "]"))
      }
    }
    if (!is.null(.eta)) {
      if (inherits(.eta, "data.frame")) {
        stop("'eta' cannot be a data.frame", call. = FALSE)
      } else if (inherits(.eta, "matrix")) {
        .dn <- dim(.eta)
        if (.dn[1] != 1) {
          stop("'eta' can only have 1 row", call. = FALSE)
        }
        .eta <- as.vector(eta)
      }
      if (is.null(attr(eta, "names"))) {
        .eta <- setNames(eta, paste0("ETA[", seq_along(eta), "]"))
      } else {
        warning("name specification for 'eta' is ignored", call. = FALSE)
        .eta <- setNames(eta, paste0("ETA[", seq_along(eta), "]"))
      }
    }
    if (is.null(params)) {
      params <- c(.theta, .eta)
    } else if (is.null(events)) {
      events <- c(.theta, .eta)
    } else {
      stop("cannot specify 'params' and 'theta'/'eta' at the same time", call. = FALSE)
    }
  }
  if (.serializeInput) {
    .rxAssertSerializedSolveArgs(
      eventsMissing = is.null(events),
      events = events,
      initsMissing = is.null(inits),
      inits = inits,
      extras = c(.rxSerializedSolvePipeArgs(), if (.applyParams) "rxParams"),
      file = params
    )
  }
  .origEvents <- events
  if (!is.null(.ctl$iCov)) {
    if (inherits(.ctl$iCov, "data.frame")) {
      .icovId <- which(tolower(names(.ctl$iCov)) == "id")
      .useEvents <- FALSE
      .replaceSolveInput <- TRUE
      .eventsChk3 <- events
      .paramsChk3 <- params
      if (rxIs(.eventsChk3, "event.data.frame")) {
        .events <- .eventsChk3
        .useEvents <- TRUE
      } else if (rxIs(.paramsChk3, "event.data.frame")) {
        .events <- .paramsChk3
      } else if (is.rxEt(.eventsChk3)) {
        .events <- .eventsChk3
        .useEvents <- TRUE
      } else if (is.rxEt(.paramsChk3)) {
        .events <- .paramsChk3
      } else if (.serializeInput) {
        if (is.null(.preloadedSerializedBundle)) {
          .preloadedSerializedBundle <- .rxReadStateBundle(params)
        }
        .events <- .preloadedSerializedBundle$events
        .replaceSolveInput <- FALSE
        if (is.null(.events) || !(is.data.frame(.events) || is.rxEt(.events))) {
          stop("Cannot detect an event data frame to merge 'iCov'")
        }
      } else {
        stop("Cannot detect an event data frame to merge 'iCov'")
      }
      if (is.rxEt(.events)) {
        .by <- "id"
        .id <- .etPresentIds(.rxEtEnv(.events))
      } else {
        if (!inherits(.events, "data.frame")) {
          .events <- as.data.frame(.events)
        }
        .eventId <- which(tolower(names(.events)) == "id")
        if (length(.eventId) != 1) {
          stop("to use 'iCov' you must have an id in your event table")
        }
        .by <- names(.events)[.eventId]
        .groups <- attr(.events, "rxHomGroups", exact = TRUE)
        .idLevels <- attr(.events, "rxHomIdLevels", exact = TRUE)
        if (!is.null(.idLevels) && length(.idLevels) > 0L) {
          .id <- .idLevels
        } else if (!is.null(.groups) && length(.groups) > 0L) {
          .id <- unlist(.groups, use.names = FALSE)
        } else {
          .id <- unique(.events[[.by]])
        }
      }
      if (length(.id) == 0L) {
        stop("to use 'iCov' you must have an id in your event table")
      }
      if (length(.icovId) == 0) {
        if (length(.ctl$iCov[, 1]) != length(.id)) {
          stop("'iCov' and 'id' mismatch")
        }
        .ctl$iCov$id <- .id
      } else if (length(.icovId) > 1) {
        stop("iCov has duplicate ids, cannot continue")
      }
      names(.ctl$iCov)[.icovId] <- .by
      if (.replaceSolveInput) {
        if (.useEvents) {
          events <- .events
        } else {
          params <- .events
        }
      }
    } else {
      stop("'iCov' must be an input dataset")
    }
  }
  if (
    is.rxEt(.origEvents) &&
      !is.null(.ctl$iCov) &&
      length(.etGroups(.rxEtEnv(.origEvents))) > 0L &&
      .ctl$nSub == 1L &&
      .ctl$nStud == 1L
  ) {
    .mv <- rxModelVars(object)
    .groupedSolve <- .etGroupedSolveDataICov(
      .origEvents,
      .ctl$iCov,
      keep = .ctl$keep,
      modelParams = .rxGroupSolveParams(.mv)
    )
    if (!is.null(.groupedSolve)) {
      events <- .groupedSolve$events
      .ctl$iCov <- .groupedSolve$iCov
    }
  } else if (
    inherits(events, "data.frame") &&
      !is.null(attr(events, "rxHomGroups", exact = TRUE)) &&
      !is.null(.ctl$iCov)
  ) {
    .mv <- rxModelVars(object)
    .groupedSolve <- .etGroupedSolveDataFrameICov(
      events,
      .ctl$iCov,
      keep = .ctl$keep,
      modelParams = .rxGroupSolveParams(.mv)
    )
    if (!is.null(.groupedSolve)) {
      events <- .groupedSolve$events
      .ctl$iCov <- .groupedSolve$iCov
    }
  }
  if (getOption("rxode2.debug", FALSE)) {
    .rx <- rxNorm(object)
    saveRDS(list(.rx, .ctl, .nms, .xtra, params, events, inits, .setupOnly), file.path(rxTempDir(), "last-rxode2.rds"))
  }
  if (
    inherits(object, "function") ||
      inherits(object, "rxUi")
  ) {
    .lst <- c(list(object, params = params, events = events, inits = inits), .rxCtlUnnameMeta(.ctl, object))
    # the pipeline values are now in `.lst`; left set, the re-entry would see
    # them twice
    .clearPipe()
    .asFunctionEnv$rx <- NULL
    return(do.call(rxSolve, .lst))
  }
  if (!any(class(object) %in% c("rxSolve", "rxode2", "character", "rxModelVars", "rxDll"))) {
    stop("Unsupported type of model trying to be solved")
  }
  .envReset <- new.env(parent = emptyenv())
  .envReset$ret <- NULL
  .envReset$reset <- TRUE
  .envReset$cacheReset <- FALSE
  .envReset$unload <- FALSE
  # take care of too many DLLs or not provided simulation errors
  .names <- NULL

  .extraNames <- character(0)

  if (inherits(.ctl$omega, "matrix")) {
    .mv <- rxModelVars(object)
    .col <- colnames(.ctl$omega)
    .w <- .col %in% .mv$params
    .ignore <- .col[!.w]
    if (length(.ignore) > 0) {
      .minfo(paste0("omega has too many items, ignored: '", paste(.ignore, collapse = "', '"), "'"))
    }
    .ctl$omega <- .ctl$omega[.w, .w, drop = FALSE]
    if (dim(.ctl$omega)[1] == 0) {
      .ctl$omega <- NULL
      .ctl <- do.call(rxControl, .ctl)
    }
    .names <- c(.names, .col[.w])
  } else if (inherits(.ctl$omega, "character")) {
    .extraNames <- c(.extraNames, .ctl$omega)
    .mv <- rxModelVars(object)
    .col <- .ctl$omega
    .w <- .col %in% .mv$params
    .ignore <- .col[!.w]
    if (length(.ignore) > 0) {
      .minfo(paste0("omega has too many items, ignored: '", paste(.ignore, collapse = "', '"), "'"))
    }
    .names <- c(.names, .col[.w])
  }
  if (inherits(.ctl$sigma, "matrix")) {
    .mv <- rxModelVars(object)
    .col <- colnames(.ctl$sigma)
    .w <- .col %in% .mv$params
    .ignore <- .col[!.w]
    if (length(.ignore) > 0) {
      .minfo(paste0("sigma has too many items, ignored: '", paste(.ignore, collapse = "', '"), "'"))
    }
    .ctl$sigma <- .ctl$sigma[.w, .w, drop = FALSE]
    if (dim(.ctl$sigma)[1] == 0) {
      .ctl$sigma <- NULL
      .ctl <- do.call(rxControl, .ctl)
    }
    .names <- c(.names, .col[.w])
  } else if (inherits(.ctl$sigma, "character")) {
    .extraNames <- c(.extraNames, .ctl$sigma)
    .mv <- rxModelVars(object)
    .col <- .ctl$sigma
    .w <- .col %in% .mv$params
    .ignore <- .col[!.w]
    if (length(.ignore) > 0) {
      .minfo(paste0("sigma has too many items, ignored: '", paste(.ignore, collapse = "', '"), "'"))
    }
    .names <- c(.names, .col[.w])
  }

  ## `omegaSeparation="tnpri"` says the omega (and `sigmaSeparation` the
  ## sigma) entries are carried in the thetaMat and should be drawn from
  ## it jointly with the thetas.  Resolved before the pruning below, which
  ## would otherwise drop those columns as "too many items".
  .ctl <- .rxTnpriApplyControl(.ctl)

  if (inherits(.ctl$thetaMat, "matrix")) {
    .mv <- rxModelVars(object)
    .col <- colnames(.ctl$thetaMat)
    ## a joint (TNPRI) prior puts the omega elements in the thetaMat as
    ## well, named `om.<eta>`.  They are not model parameters, so without
    ## this they would be pruned as "too many items" and the prior on them
    ## would vanish.
    if (!is.null(.ctl$priorOmegaEl)) {
      .extraNames <- c(.extraNames, rownames(.ctl$priorOmegaEl))
    }
    if (!is.null(.ctl$priorSigmaEl)) {
      .extraNames <- c(.extraNames, rownames(.ctl$priorSigmaEl))
    }
    .w <- .col %in% c(.mv$params, .extraNames)
    .ignore <- .col[!.w]
    if (length(.ignore) > 0) {
      .minfo(paste0(
        "thetaMat has too many items, ignored: '",
        paste(.ignore, collapse = "', '"),
        "'",
        .rxTnpriIgnoredHint(.ctl, .ignore)
      ))
    }
    .ctl$thetaMat <- .ctl$thetaMat[.w, .w, drop = FALSE]
    if (dim(.ctl$thetaMat)[1] == 0) {
      .ctl$thetaMat <- NULL
      .ctl <- do.call(rxControl, .ctl)
    }
    .names <- c(.names, .col[.w])

    # now look for zero diagonals
    .col <- colnames(.ctl$thetaMat)
    .d <- diag(.ctl$thetaMat)
    .w <- which(.d == 0)
    if (length(.w) > 0) {
      .minfo(paste0("thetaMat has zero diagonal items, ignored: '", paste(.col[.w], collapse = "', '"), "'"))
      .ctl$thetaMat <- .ctl$thetaMat[-.w, -.w, drop = FALSE]
      if (dim(.ctl$thetaMat)[1] == 0) {
        .ctl$thetaMat <- NULL
        .ctl <- do.call(rxControl, .ctl)
      }
      .names <- c(.names, .col[-.w])
    }
  }
  rxSetCovariateNamesForPiping(NULL)
  if (length(.ctl$.zeros) > 0) {
    if (rxIs(params, "rx.event")) {
      .tmp <- events
      events <- params
      params <- .tmp
    }
    .zeros <- .rxZeroVarParams(.ctl$.zeros, params, .ctl$zeroVarParamHandle)
    if (inherits(params, "data.frame") || is.matrix(params)) {
      params <- .rxParamsZero(params, .zeros)
    } else if (
      inherits(params, "numeric") ||
        inherits(params, "integer")
    ) {
      params <- c(params, setNames(rep(0.0, length(.zeros)), .zeros))
    }
    .minfo(sprintf("omega/sigma items treated as zero: '%s'", paste(.ctl$.zeros, collapse = "', '")))
  }
  .eventsForSolve <- if (is.rxEt(events) || inherits(events, "data.frame")) {
    .etPrepareSolveEvents(events, .ctl)
  } else {
    events
  }

  if (!is.null(.ctl$seed)) {
    ## a seed carried in the control (eg spread from an rxControl() list)
    ## takes effect here, the way rxSolve(seed=) does (#1550)
    .rxSeedRestore <- .rxSeedSuspend()
    on.exit(.rxSeedRestore(), add = TRUE)
    set.seed(.ctl$seed)
  }
  if (!is.null(.ctl$file)) {
    return(.rxSolveOom(object, params = params, events = events, inits = inits, .ctl = .ctl, .envir = envir))
  }
  # after the chunked solve, which gives an empty result for an empty table
  .rxSolveStopEmptyEvents(params, .eventsForSolve)

  if (is.null(.ctl$file) && !.serializeInput && .setupOnly == 0L) {
    .nStud <- if (is.null(.ctl$nStud)) 1 else as.numeric(.ctl$nStud)
    .nSub <- if (is.null(.ctl$nSub)) 1 else as.numeric(.ctl$nSub)
    .nrowEv <- as.numeric(NROW(.eventsForSolve))
    # Out-of-memory chunking (file=) only makes sense for solves whose
    # dimensions are valid (within INT_MAX). When the subject*study or output
    # row counts overflow INT_MAX, the dedicated "too large" guards in the C
    # solver give the correct diagnostic, so don't pre-empt them with a file=
    # suggestion (chunking would not make an INT_MAX-overflowing solve fit).
    .dimOverflow <- (.nSub * .nStud > .Machine$integer.max) ||
      (.nStud * .nrowEv > .Machine$integer.max)
    ## A small solve on a machine with room to spare cannot be refused by the
    ## estimate below, so do not spend a per-solve estimate deciding that: a
    ## solve of at most 1000 individuals and 10000 records needs orders of
    ## magnitude less than 90% of 2 GB.  nSub/nStud replace and replicate the
    ## data's subjects, so the record bound is on their product with the event
    ## rows (which over-counts, hence estimates more often, when the data
    ## already carries the subjects).  Any larger solve, and any machine short
    ## of memory (where the free figure is what the refusal turns on), is
    ## estimated as before.  The record bound alone would let a many-state
    ## model through on few records, so the subjects also carry a bound on the
    ## square of the state count, which is how the per-subject work of the
    ## matrix-exponential methods grows.
    .neqSmall <- length(.mvSolve$state) + length(.mvSolve$stateExtra)
    ## nSub/nStud alone do not count the subjects a `params` data frame or
    ## matrix carries, so a 5000-row `params` with nSub = 1 would read as one
    ## individual; count its rows too.
    .nParRow <- if (is.data.frame(params) || is.matrix(params)) {
      as.numeric(NROW(params))
    } else {
      1
    }
    .effSubSmall <- max(1, .nSub) * max(1, .nStud) * max(1, .nParRow)
    .tooSmallToRefuse <- !.dimOverflow &&
      .effSubSmall <= 1000 &&
      .effSubSmall * .nrowEv <= 10000 &&
      .effSubSmall * (.neqSmall * .neqSmall + 1) * 8 <= 2e7 &&
      isTRUE(.getFreeRamBytes() > 2e9)
    if (!.dimOverflow && !.tooSmallToRefuse) {
      .oomEst <- tryCatch(
        rxMemoryEstimate(.eventsForSolve, model = object, control = .ctl),
        error = function(e) NULL
      )
      if (!is.null(.oomEst) && !is.na(.oomEst$freeRamBytes) && .oomEst$freeRamBytes > 0) {
        if (as.numeric(.oomEst$total) > .oomEst$freeRamBytes * 0.90) {
          stop(
            sprintf(
              "Solve requires %.1f GB but only %.1f GB appears free.\n",
              as.numeric(.oomEst$total) / 1e9,
              .oomEst$freeRamBytes / 1e9
            ),
            "Re-run with rxSolve(..., file = 'path/prefix') to solve in chunks.",
            call. = FALSE
          )
        }
      }
    }
  }

  .replayFallbackParams <- params
  .replayFallbackEvents <- .eventsForSolve
  .replayFallbackInits <- inits
  .isSer <- .serializeInput
  .serializeMode <- if (isTRUE(.ctl$serializeFile)) {
    "temp"
  } else if (is.character(.ctl$serializeFile) && length(.ctl$serializeFile) == 1L) {
    "file"
  } else {
    "none"
  }
  .tempSerializedReplay <- FALSE
  if (.isSer && .serializeMode == "file") {
    .rxAssertSerializedSolveArgs(extras = "serializeFile", file = params)
  } else if (.isSer && .serializeMode == "temp") {
    .serializeMode <- "none"
    .ctl["serializeFile"] <- list(NULL)
  }

  .callSolve <- function() {
    ## Event ("jump") sensitivities: push the model's runtime dims to the solver
    ## (active flag + nState/nParam) so handle_evid can inject the dosing-parameter
    ## jumps.  No-op (active=0) for fd / models without jump info.
    ## rxSolve(model, events) passes the events as `params`
    .guardEv <- if (inherits(.eventsForSolve, "data.frame")) {
      .eventsForSolve
    } else if (is.matrix(.eventsForSolve)) {
      as.data.frame(.eventsForSolve)
    } else if (is.rxEt(params)) {
      as.data.frame(params)
    } else if (inherits(params, "data.frame")) {
      params
    }
    .rxSensSymmetricGuard(object)
    .rxSensPruneGuard(object, .guardEv)
    .rxSetEventSensDims(object)
    .band <- .rxSetBand(object, .ctl)
    on.exit(.rxRestoreBand(.band), add = TRUE)
    if (.isSer) {
      .bundle <- if (is.null(.preloadedSerializedBundle)) {
        .rxReadStateBundle(params)
      } else {
        .preloadedSerializedBundle
      }
      if (!.tempSerializedReplay) {
        .rxValidateStateBundleModel(object, .bundle, params)
      }
      .rxRestoreStateBundle(.bundle)
      .bundleParams <- if (!is.null(.bundle$params)) .bundle$params else .replayFallbackParams
      .bundleEvents <- if (!is.null(.bundle$events)) .bundle$events else .replayFallbackEvents
      .bundleInits <- if (!is.null(.bundle$inits)) .bundle$inits else .replayFallbackInits
      if (
        inherits(.bundleEvents, "data.frame") &&
          !is.null(attr(.bundleEvents, "rxHomGroups", exact = TRUE)) &&
          !is.null(.ctl$iCov)
      ) {
        .mv <- rxModelVars(object)
        .groupedSolve <- .etGroupedSolveDataFrameICov(
          .bundleEvents,
          .ctl$iCov,
          keep = .ctl$keep,
          modelParams = .mv$params
        )
        if (!is.null(.groupedSolve)) {
          .bundleEvents <- .groupedSolve$events
          .ctl$iCov <- .groupedSolve$iCov
        }
      }
      .bundleEventsForSolve <- if (is.rxEt(.bundleEvents) || inherits(.bundleEvents, "data.frame")) {
        .etPrepareSolveEvents(.bundleEvents, .ctl)
      } else {
        .bundleEvents
      }

      if (!is.null(.bundle$params) || !is.null(.bundle$events) || !is.null(.bundle$inits)) {
        rxSolveSEXP(
          object,
          .ctl,
          .nms,
          .xtra,
          .bundleParams,
          .bundleEventsForSolve,
          .bundleInits,
          setupOnlyS = .setupOnly
        )
      } else {
        rxSolveFromRaw_(
          object,
          .bundle$cState,
          .bundle$solveState,
          .ctl,
          .nms,
          .xtra,
          .bundleParams,
          .bundleEventsForSolve,
          .bundleInits
        )
      }
    } else {
      rxSolveSEXP(object, .ctl, .nms, .xtra, params, .eventsForSolve, inits, setupOnlyS = .setupOnly)
    }
  }

  .callSerializeOnly <- function(file) {
    .rxAssertSerializeFileWritable(file)
    .saveCtl <- .ctl
    .saveCtl$serializeFile <- file
    # releases the lock the setup-only solve took
    on.exit(rxSolveFree(), add = TRUE)
    .collectWarnings(
      rxSolveSEXP(object, .saveCtl, .nms, .xtra, params, .eventsForSolve, inits, setupOnlyS = 1L)
    )
    invisible(file)
  }

  if (.serializeMode == "file") {
    return(.callSerializeOnly(.ctl$serializeFile))
  } else if (.serializeMode == "temp") {
    .tmpSerializeFile <- tempfile(fileext = ".rxbin")
    on.exit(unlink(.tmpSerializeFile), add = TRUE)
    .callSerializeOnly(.tmpSerializeFile)
    params <- .tmpSerializeFile
    .isSer <- TRUE
    .tempSerializedReplay <- TRUE
    .ctl["serializeFile"] <- list(NULL)
  }

  if (getOption("rxode2.debug", FALSE)) {
    .envReset$ret <- .collectWarnings(.callSolve(), lst = TRUE)
  } else {
    while (.envReset$reset) {
      .envReset$reset <- FALSE
      tryCatch(
        {
          .envReset$ret <- .collectWarnings(.callSolve(), lst = TRUE)
        },
        error = function(e) {
          if (regexpr("not provided by package", e$message) != -1) {
            if (.envReset$cacheReset) {
              .malert("unsuccessful cache reset; try manual reset with 'rxClean()'")
              stop(e)
            } else {
              # reset
              gc()
              .minfo("try resetting cache")
              rxode2::rxClean()
              .envReset$cacheReset <- TRUE
              .envReset$reset <- TRUE
              .msuccess("done")
            }
          } else if (regexpr("maximal number of DLLs reached", e$message) != -1) {
            if (.envReset$unload) {
              .malert("Could not unload rxode2 models, try restarting R")
              stop(e)
            } else {
              # reset
              gc()
              .minfo("try resetting cache and unloading all rxode2 models")
              try(rxode2::rxUnloadAll(), silent = TRUE)
              rxode2::rxClean()
              .envReset$unload <- TRUE
              .envReset$reset <- TRUE
              .msuccess("done")
            }
          } else {
            stop(e)
          }
        }
      )
    }
  }
  .ret <- .envReset$ret
  .ws <- .ret[[2]]
  if (
    length(.ws) > 0L &&
      inherits(.ctl$iCov, "data.frame") &&
      length(names(.ctl$iCov)) > 0L
  ) {
    .iCovNames <- tolower(names(.ctl$iCov))
    .ws <- vapply(
      .ws,
      function(.w) {
        if (!startsWith(.w, "Cannot keep missing columns:")) {
          return(.w)
        }
        .miss <- sub("^Cannot keep missing columns:\\s*", "", .w)
        .miss <- strsplit(.miss, "[[:space:],]+")[[1]]
        .miss <- .miss[nzchar(.miss)]
        if (length(.miss) == 0L) {
          return(.w)
        }
        .missKeep <- .miss[!(tolower(.miss) %in% .iCovNames)]
        if (length(.missKeep) == 0L) {
          return(NA_character_)
        }
        paste("Cannot keep missing columns:", paste(.missKeep, collapse = " "))
      },
      character(1),
      USE.NAMES = FALSE
    )
    .ws <- unique(.ws[!is.na(.ws)])
  }
  .rxModels$.ws <- .ws
  lapply(.ws, function(x) warning(x, call. = FALSE))
  .ret <- .ret[[1]]
  if (.ctl$returnType == 4L) {
    data.table::setDT(.ret)
  } else if (.ctl$returnType == 5L) {
    .ret <- tibble::as_tibble(.ret)
  }
  return(.ret)
}

#' @rdname rxSolve
#' @export
update.rxSolve <- function(object, ...) {
  rxSolve(object, ...)
}

#' @rdname rxSolve
#' @export
rxSolve.rxSolve <- function(
  object,
  params = NULL,
  events = NULL,
  inits = NULL,
  ...,
  theta = NULL,
  eta = NULL,
  envir = parent.frame()
) {
  if (is.rxEt(params) && !is.rxEt(events)) {
    .tmp <- events
    events <- params
    params <- .tmp
  }
  if (is.null(events)) {
    return(rxSolve.default(
      object,
      params = params,
      events = events,
      inits = inits,
      ...,
      theta = theta,
      eta = eta,
      envir = envir
    ))
  }
  .model <- object$model
  if (is.null(.model)) {
    return(rxSolve.default(
      object,
      params = params,
      events = events,
      inits = inits,
      ...,
      theta = theta,
      eta = eta,
      envir = envir
    ))
  }
  .dots <- list(...)
  if (isTRUE(.dots$updateObject)) {
    # Pass the rxSolve object directly so C++ updates the correct object
    # rather than the global rxCurObj, which may point to a different rxSolve.
    if (is.null(params)) {
      params <- object$.params.single
    }
    params <- .rxApplyInjectedPars(params, object)
    if (is.null(inits)) {
      inits <- object$inits
    }
    return(rxSolve.default(
      object,
      params = params,
      events = events,
      inits = inits,
      ...,
      theta = theta,
      eta = eta,
      envir = envir
    ))
  }
  # Re-solve the model that produced this solve, not its text, which would be
  # re-parsed on every call (posologyr MAP estimation, levenc/posologyr#70).
  # The model object keeps its DLL handle and event-sensitivity information.
  .model <- object$env$.args.object
  if (!inherits(.model, "rxode2")) {
    .model <- rxModelVars(object)
  }
  if (is.null(params)) {
    params <- object$.params.single
  }
  params <- .rxApplyInjectedPars(params, object)
  if (is.null(inits)) {
    inits <- object$inits
  }
  rxSolve(.model, params = params, events = events, inits = inits, ..., theta = theta, eta = eta, envir = envir)
}

## Restore par-loader-injected parameters (e.g. trained NN weights) onto the
## params for a re-solve, so re-solving from a solved object reproduces them
## even without the injecting package.  Injected values override for their names
## (and are appended if absent).  Handles a single named vector, a parameter
## data.frame, or a matrix; when no params are supplied it falls back to the
## solved object's stored parameter data.frame (multi-subject/multi-sim solves
## have no single named vector).
.rxApplyInjectedPars <- function(params, object) {
  .inj <- rxInjectedPars(object)
  if (is.null(.inj) || length(.inj) == 0L) {
    return(params)
  }
  if (is.null(params)) {
    params <- object$.params.dat
  }
  if (is.null(params)) {
    return(params)
  }
  if (is.data.frame(params)) {
    for (.n in names(.inj)) {
      params[[.n]] <- .inj[[.n]]
    }
    return(params)
  }
  if (is.matrix(params)) {
    for (.n in names(.inj)) {
      if (!is.null(colnames(params)) && .n %in% colnames(params)) {
        params[, .n] <- .inj[[.n]]
      } else {
        params <- cbind(params, matrix(.inj[[.n]], nrow = nrow(params), ncol = 1L, dimnames = list(NULL, .n)))
      }
    }
    return(params)
  }
  if (is.numeric(params) && is.null(dim(params)) && !is.null(names(params))) {
    params[names(.inj)] <- .inj
  }
  params
}

#' @rdname rxSolve
#' @export
predict.rxode2 <- function(object, ...) {
  rxSolve(object, ...)
}

#' @rdname rxSolve
#' @export
predict.function <- function(object, ...) {
  rxSolve(object, ...)
}

#' @rdname rxSolve
#' @export
predict.rxUi <- function(object, ...) {
  .udfEnvLocal(list(object$meta, parent.frame(1)))
  rxSolve(object, ...)
}

#' @rdname rxSolve
#' @export
predict.rxSolve <- predict.rxode2

#' @rdname rxSolve
#' @export
predict.rxEt <- predict.rxode2

#' @rdname rxSolve
#' @export
predict.rxParams <- predict.rxode2

#' @importFrom stats simulate

#' @rdname rxSolve
#' @export
simulate.rxode2 <- function(object, nsim = 1L, seed = NULL, ...) {
  rxSolve(object, ..., seed = seed, nsim = nsim)
}
#' @rdname rxSolve
#' @export
simulate.rxSolve <- simulate.rxode2


#' @rdname rxSolve
#' @export
simulate.rxParams <- simulate.rxode2

#' @rdname rxSolve
#' @export
solve.rxSolve <- function(a, b, ...) {
  lst <- as.list(match.call()[-1])
  n <- names(lst)
  if (!missing(a)) {
    n[n == "a"] <- ""
  }
  if (!missing(b)) {
    n[n == "b"] <- ""
  }
  names(lst) <- n
  do.call("rxSolve", lst, envir = parent.frame(1))
}

#' @rdname rxSolve
#' @export
solve.rxUi <- solve.rxSolve

#' @rdname rxSolve
#' @export
solve.function <- solve.rxSolve

#' @rdname rxSolve
#' @export
solve.rxode2 <- solve.rxSolve

#' @rdname rxSolve
#' @export
solve.rxParams <- solve.rxSolve

#' @rdname rxSolve
#' @export
solve.rxEt <- solve.rxSolve

#' @export
`$.rxSolveParams` <- function(obj, arg, exact = FALSE) {
  return(.Call(`_rxode2_rxSolveGet`, obj, arg, exact))
}


#' @export
`$.rxSolveCovs` <- function(obj, arg, exact = FALSE) {
  return(.Call(`_rxode2_rxSolveGet`, obj, arg, exact))
}

#' @export
`$.rxSolveSimType` <- function(obj, arg, exact = FALSE) {
  return(.Call(`_rxode2_rxSolveGet`, obj, arg, exact))
}

.rxSolveUpdateParNames <- function(parNames, .env) {
  .ret <- parNames
  for (.what in c(".nestTheta", ".nestEta")) {
    if (exists(.what, envir = .env, inherits = FALSE)) {
      .map <- get(.what, envir = .env, inherits = FALSE)
      .mapNames <- names(.map)
      if (!is.null(.mapNames)) {
        .w <- match(.ret, .mapNames)
        .ok <- !is.na(.w)
        .ret[.ok] <- .map[.w[.ok]]
      }
    }
  }
  .ret
}

.rxSolveMaterializeParams <- function(obj, .env) {
  if (exists(".params.dat", envir = .env, inherits = FALSE)) {
    return(invisible(TRUE))
  }
  .mv <- rxModelVars(obj)
  .mvIni <- .mv$ini
  .pars <- .mv$params
  .parso <- get(".args.params", envir = .env, inherits = FALSE)
  .ppos <- get(".par.pos", envir = .env, inherits = FALSE)
  .isIni <- isTRUE(get(".par.pos.ini", envir = .env, inherits = FALSE))
  if (.rxSolveParamsIsVector(.parso)) {
    .parNumeric <- if (is.null(.parso)) numeric(0) else as.numeric(.parso)
    # a positive position is in the params (or the model's ini), a negative
    # one in the model's ini, and 0 is a covariate or simulated parameter
    .keep <- .ppos != 0
    .pos <- .ppos[.keep]
    .user <- .pos > 0
    .vals <- numeric(length(.pos))
    .vals[.user] <- unname((if (.isIni) .mvIni else .parNumeric)[.pos[.user]])
    .vals[!.user] <- unname(.mvIni[-.pos[!.user]])
    .nms <- .rxSolveUpdateParNames(.pars[.keep], .env)
    .single <- stats::setNames(.vals, .nms)
    # as.data.frame() of thousands of parameters takes most of a first `$`;
    # this is the same one-row frame
    .dat <- if (length(.single) > 0L) {
      structure(as.list(.single), class = "data.frame", row.names = c(NA_integer_, -1L))
    } else {
      as.data.frame(as.list(.single), check.names = FALSE)
    }
    assign(".params.single", .single, envir = .env)
    assign(".params.dat", .dat, envir = .env)
  } else {
    .parsDf <- as.data.frame(.parso, check.names = FALSE)
    .n <- nrow(.parsDf)
    .lead <- .rxSolveParamsIdCols(.env, .n)
    .keep <- .ppos != 0
    .pos <- .ppos[.keep]
    .user <- .pos > 0
    .cols <- vector("list", length(.pos))
    .cols[.user] <- unname(as.list(.parsDf)[.pos[.user]])
    .cols[!.user] <- lapply(unname(.mvIni[-.pos[!.user]]), rep, .n)
    names(.cols) <- .rxSolveUpdateParNames(.pars[.keep], .env)
    # adding thousands of columns one at a time takes most of a first access
    .dat <- structure(c(.lead, .cols), class = "data.frame", row.names = .set_row_names(.n))
    assign(".params.dat", .dat, envir = .env)
    if (nrow(.dat) == 1L) {
      .single <- stats::setNames(as.numeric(.dat[1, , drop = TRUE]), names(.dat))
      assign(".params.single", .single, envir = .env)
    } else {
      assign(".params.single", NULL, envir = .env)
    }
  }
  invisible(TRUE)
}

# Whether a solve's params are a named vector (or none), not a data frame or
# matrix with a row per subject
.rxSolveParamsIsVector <- function(.parso) {
  is.null(.parso) || ((is.numeric(.parso) || is.integer(.parso)) && is.null(dim(.parso)))
}

# The sim.id and id columns that lead a multi-row params' $params and $counts
.rxSolveParamsIdCols <- function(.env, .n) {
  .nsub <- get(".nsub", envir = .env, inherits = FALSE)
  .nsim <- get(".nsim", envir = .env, inherits = FALSE)
  .ret <- list()
  if (.nsim > 1) {
    .ret[["sim.id"]] <- (seq_len(.n) - 1L) %/% .nsub + 1L
  }
  # a one-row params is one set for every subject and has no id column
  if (.nsub > 1 && .n > 1L) {
    .id <- (seq_len(.n) - 1L) %% .nsub + 1L
    .idLevels <- get(".idLevels", envir = .env, inherits = FALSE)
    if (length(.idLevels) > 0) {
      .id <- factor(.id, levels = seq_along(.idLevels), labels = .idLevels)
    }
    .ret[["id"]] <- .id
  }
  .ret
}

# $counts, built on its first access: one row per solve, led by a multi-row
# params' sim.id and id columns
.rxSolveMaterializeCounts <- function(.env) {
  if (exists("counts", envir = .env, inherits = FALSE)) {
    return(invisible(TRUE))
  }
  .slvr <- get(".slvr.counter", envir = .env, inherits = FALSE)
  .parso <- get(".args.params", envir = .env, inherits = FALSE)
  .lead <- if (.rxSolveParamsIsVector(.parso)) list() else .rxSolveParamsIdCols(.env, NROW(.parso))
  .counts <- c(
    .lead,
    list(
      slvr = .slvr,
      dadt = get(".dadt.counter", envir = .env, inherits = FALSE),
      jac = get(".jac.counter", envir = .env, inherits = FALSE)
    )
  )
  assign("counts", structure(.counts, class = "data.frame", row.names = .set_row_names(length(.slvr))), envir = .env)
  invisible(TRUE)
}

#' Parameters injected into a solve by a par-loader hook
#'
#' Returns the parameters (e.g. trained neural-network weights) that a
#' registered par-loader wrote into the solve parameter vector, saved on the
#' solved object so re-solving from it restores them.
#'
#' @param obj a solved rxode2 object.
#' @return a named numeric vector, or `NULL` if nothing was injected.
#' @export
#' @family Solving
#' @inherit rxForcedPars examples
rxInjectedPars <- function(obj) {
  .cls <- attr(obj, "class")
  .env <- attr(.cls, ".rxode2.env")
  if (is.null(.env)) {
    return(NULL)
  }
  # list(index0 = <0-based model parameter indices>, value = <values>), kept on
  # the solve's environment when the solve finished and something was injected
  .inj <- get0(".injectedPars.raw", envir = .env, inherits = FALSE)
  if (is.null(.inj)) {
    # nothing injected, or an object solved by an rxode2 that read them when
    # $params was first built
    return(get0(".injectedPars", envir = .env, inherits = FALSE))
  }
  if (length(.inj[[1L]]) == 0L) {
    return(NULL)
  }
  stats::setNames(.inj[[2L]], rxModelVars(.env)$params[.inj[[1L]] + 1L])
}

#' Forced parameters carried by a model / ui
#'
#' Get or set a named-numeric vector of *forced* parameters stored in a hidden
#' slot of an rxode2 ui.  Forced parameters override the values supplied in
#' `params`/data and the model initial estimates on **every** solve of that ui
#' (they are written into every subject/simulation column at solve setup, the
#' same injection point used by par-loader hooks).  Because the values live on
#' the ui they travel with it -- through model piping and into any `nlmixr2` fit
#' built from it -- so the model stays self-contained and portable (e.g. a fit
#' that carries trained neural-network weights re-solves, predicts and simulates
#' with those weights with no external state).
#'
#' The value is stored directly in the ui environment (not in the printed `meta`
#' block, so it stays hidden) and registered as a `sticky` model item so it
#' survives model piping.  Names must be model parameters; names that are not
#' model parameters are ignored at solve time.  Set to `NULL` (or an empty
#' vector) to clear.
#'
#' @param ui an rxode2 ui / model function.
#' @param value named numeric vector of forced parameter values, or `NULL`.
#' @return the getter returns the named numeric vector (or `NULL`); the setter
#'   returns the (modified) ui.
#' @export
#' @author Matthew L. Fidler
#' @family Solving
#' @examples
#' \donttest{
#' f <- function() {
#'   ini({
#'     tcl <- -2
#'   })
#'   model({
#'     cl <- exp(tcl) * WT
#'     d/dt(depot) <- -cl * depot
#'   })
#' }
#' u <- rxode2(f)
#' rxForcedPars(u) <- c(WT = 2)
#' rxForcedPars(u)
#' ev <- et(amt = 100) |> et(1:8)
#' ev$WT <- 1
#' # the forced WT = 2 overrides the data WT = 1
#' s <- rxSolve(u, ev)
#' rxInjectedPars(s)
#' rxForcedPars(u) <- NULL
#' }
rxForcedPars <- function(ui) {
  .ui <- rxUiDecompress(ui)
  if (!inherits(.ui, "rxUi")) {
    return(NULL)
  }
  if (!exists("forcedPars", envir = .ui, inherits = FALSE)) {
    return(NULL)
  }
  get("forcedPars", envir = .ui, inherits = FALSE)
}

#' @rdname rxForcedPars
#' @export
`rxForcedPars<-` <- function(ui, value) {
  .ui <- rxUiDecompress(ui)
  if (!inherits(.ui, "rxUi")) {
    stop("'ui' must be an rxode2 ui/model to set forcedPars", call. = FALSE)
  }
  .sticky <- if (exists("sticky", envir = .ui, inherits = FALSE)) {
    get("sticky", envir = .ui, inherits = FALSE)
  } else {
    character(0)
  }
  if (is.null(value) || length(value) == 0L) {
    if (exists("forcedPars", envir = .ui, inherits = FALSE)) {
      rm("forcedPars", envir = .ui)
    }
    assign("sticky", setdiff(.sticky, "forcedPars"), envir = .ui)
    return(invisible(.ui))
  }
  if (is.null(names(value)) || any(names(value) == "")) {
    stop("forcedPars must be a fully-named numeric vector", call. = FALSE)
  }
  # reject non-numeric input up front; as.numeric() would otherwise coerce
  # characters/factors to NA and silently force parameters to NA_real_.
  if (!is.numeric(value)) {
    stop("forcedPars must be numeric (got '", class(value)[1], "')", call. = FALSE)
  }
  ## store on the ui env (hidden -- not the printed `meta` block) and mark sticky
  ## so it survives model piping.
  assign("forcedPars", stats::setNames(as.numeric(value), names(value)), envir = .ui)
  assign("sticky", unique(c(.sticky, "forcedPars")), envir = .ui)
  invisible(.ui)
}

## low-level: set/clear the rxode2 forced-parameter buffer honored at solve setup
.rxSetForcedParsC <- function(idx, val) {
  invisible(.Call(`_rxode2_rxSetForcedPars`, as.integer(idx), as.double(val)))
}
.rxClearForcedParsC <- function() {
  invisible(.Call(`_rxode2_rxClearForcedPars`))
}

## resolve a ui's forcedPars names to 0-based solve-param indices and load the C
## buffer for the next solve; returns TRUE if anything was set (so the caller
## clears afterward).  No-op (and clears) when the model carries no forcedPars.
## `forcedSrc` supplies the values (the ui); `solveModel` supplies the definitive
## solve-parameter order the gpars layout uses (default: forcedSrc itself).
.rxApplyForcedPars <- function(forcedSrc, solveModel = forcedSrc) {
  .fp <- tryCatch(rxForcedPars(forcedSrc), error = function(e) NULL)
  if (is.null(.fp) || length(.fp) == 0L) {
    .rxClearForcedParsC()
    return(FALSE)
  }
  .pars <- rxModelVars(solveModel)$params
  .idx <- match(names(.fp), .pars) - 1L
  .keep <- !is.na(.idx)
  if (!any(.keep)) {
    .rxClearForcedParsC()
    return(FALSE)
  }
  .rxSetForcedParsC(.idx[.keep], unname(.fp)[.keep])
  TRUE
}

## Make a ui's forcedPars count as SUPPLIED parameters for the next solve.
##
## `.rxApplyForcedPars()` writes the forced values into the gpars matrix at solve
## setup, which is AFTER parameter resolution has already decided whether every
## required parameter has a source.  A parameter that exists only as a forcedPar
## therefore fails with "the following parameter(s) are required for solving"
## before its value is ever applied.  This adds the missing forced names to the
## `params` passed to `rxSolve.default` so resolution succeeds; the value written
## here is provisional -- `.rxApplyForcedPars()` overwrites it in every column.
##
## Names the caller already supplied are left alone (their forced value still
## wins later), and names absent from the solved model's parameters are ignored,
## matching `.rxApplyForcedPars()`.
.rxForcedParsAsSupplied <- function(forcedSrc, solveModel, params) {
  .fp <- tryCatch(rxForcedPars(forcedSrc), error = function(e) NULL)
  if (is.null(.fp) || length(.fp) == 0L) {
    return(params)
  }
  .fp <- .fp[!is.na(names(.fp)) & nzchar(names(.fp))]
  .fp <- .fp[names(.fp) %in% rxModelVars(solveModel)$params]
  if (length(.fp) == 0L) {
    return(params)
  }
  if (is.null(params)) {
    return(.fp)
  } else if (is.data.frame(params)) {
    .add <- setdiff(names(.fp), names(params))
    for (.n in .add) {
      params[[.n]] <- unname(.fp[[.n]])
    }
    return(params)
  } else if (is.numeric(params) && !is.null(names(params))) {
    .add <- setdiff(names(.fp), names(params))
    if (length(.add) == 0L) {
      return(params)
    }
    return(c(params, .fp[.add]))
  }
  ## anything else (unnamed numeric, matrix, ...) is a form this cannot safely
  ## extend; leave it untouched rather than corrupt the caller's parameters.
  params
}

#' Parameter-loader flag on a model
#'
#' A model that needs an externally-owned parameter injector -- a registered
#' par-loader, e.g. a package's neural-network weight loader -- flags that
#' injector's `"<package>:<function>"` name here.  At solve setup only the loader
#' with that name runs, so an injector never overwrites an unrelated model's
#' `par_ptr` merely because it happens to be registered.  The flag is stored on the
#' ui (a sticky item, so it survives model piping) like [rxForcedPars()]; set it to
#' `NULL` to clear.
#'
#' @param ui an rxode2 ui / model function.
#' @param value a single loader name (`"<package>:<function>"`), or `NULL`.
#' @return the getter returns the name (or `NULL`); the setter returns the ui.
#' @export
#' @author Matthew L. Fidler
#' @family Solving
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' u <- rxode2(mod)
#' rxParLoader(u) <- "myPkg:myLoader"
#' rxParLoader(u)
#' rxParLoader(u) <- NULL
#' }
rxParLoader <- function(ui) {
  .ui <- rxUiDecompress(ui)
  if (!inherits(.ui, "rxUi")) {
    return(NULL)
  }
  if (!exists("parLoader", envir = .ui, inherits = FALSE)) {
    return(NULL)
  }
  get("parLoader", envir = .ui, inherits = FALSE)
}

#' @rdname rxParLoader
#' @export
`rxParLoader<-` <- function(ui, value) {
  .ui <- rxUiDecompress(ui)
  if (!inherits(.ui, "rxUi")) {
    stop("'ui' must be an rxode2 ui/model to set rxParLoader", call. = FALSE)
  }
  .sticky <- if (exists("sticky", envir = .ui, inherits = FALSE)) {
    get("sticky", envir = .ui, inherits = FALSE)
  } else {
    character(0)
  }
  if (is.null(value) || length(value) == 0L || !nzchar(value[1L])) {
    if (exists("parLoader", envir = .ui, inherits = FALSE)) {
      rm("parLoader", envir = .ui)
    }
    assign("sticky", setdiff(.sticky, "parLoader"), envir = .ui)
    return(invisible(.ui))
  }
  assign("parLoader", as.character(value[1L]), envir = .ui)
  assign("sticky", unique(c(.sticky, "parLoader")), envir = .ui)
  invisible(.ui)
}

## low-level: set/clear the active par-loader name honored at the next solve setup.
.rxSetActiveParLoaderC <- function(name) {
  invisible(.Call(`_rxode2_rxSetActiveParLoader`, as.character(name)))
}
.rxClearActiveParLoaderC <- function() {
  invisible(.Call(`_rxode2_rxClearActiveParLoader`))
}

#' Activate a registered parameter loader for solves
#'
#' `rxParLoader()` flags the loader a MODEL owns, which `rxSolve()` applies for
#' that model's solve.  These activate a loader directly, for solves that do not
#' go through `rxSolve.rxUi()` -- an estimation method's internal solves, for
#' example, where the model being solved is assembled by the method rather than
#' handed to it.
#'
#' Only the registered loader whose name is active runs, so a package can inject
#' its own parameters without touching an unrelated model's `par_ptr`.  Activate
#' for as short a span as possible and clear afterwards (`on.exit()`), because
#' the flag is global to the session, not attached to a model.
#'
#' @param name Loader name, `"<package>:<function>"`, as registered from C with
#'   `rxRegisterParLoaderNamed()`.
#' @return Invisibly `NULL`; called for the side effect.
#' @seealso [rxParLoader()], [rxForcedPars()]
#' @export
#' @author Matthew L. Fidler
#' @family Solving
#' @examples
#' rxSetActiveParLoader("myPkg:myLoader")
#' # ... internal solves here ...
#' rxClearActiveParLoader()
rxSetActiveParLoader <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("'name' must be a single loader name", call. = FALSE)
  }
  .rxSetActiveParLoaderC(name)
}

#' @rdname rxSetActiveParLoader
#' @export
rxClearActiveParLoader <- function() {
  .rxClearActiveParLoaderC()
}

## bridge: flag the active par-loader from a ui's parLoader item before a solve.
## Returns TRUE if a flag was set (so the caller clears afterward).
.rxApplyParLoader <- function(ui) {
  .pl <- tryCatch(rxParLoader(ui), error = function(e) NULL)
  if (is.null(.pl) || length(.pl) == 0L || !nzchar(.pl[1L])) {
    ## clear, like .rxApplyForcedPars() does on its no-op paths: a model with no
    ## flag must never inherit a flag an earlier solve left set (a nested ui solve,
    ## or a name set directly by a package whose own clean-up did not run).
    ## Otherwise that loader would fire for this unrelated model -- exactly what
    ## naming the loader is supposed to prevent.
    .rxClearActiveParLoaderC()
    return(FALSE)
  }
  .rxSetActiveParLoaderC(.pl[1L])
  TRUE
}

## ---- ui-solve preparation hooks -------------------------------------------
## Registry of functions called with the ui at the start of a ui solve (before
## parameter loaders run).  A package uses this to rehydrate transient C-side
## state from serializable ui slots after a ui has been saved to disk and
## reloaded in a fresh session (e.g. re-registering neural-network shapes so the
## weight values carried in `rxForcedPars()` land in a network that can stride
## them).  Each hook must be cheap and a no-op for models it does not own.
.rxUiPrepHooks <- new.env(parent = emptyenv())

#' Register or remove a solve-time ui preparation hook
#'
#' Package developers register a function called with the ui at the start of a
#' ui solve, before parameter loaders run.  Use it to rehydrate transient C-side
#' state from serializable ui slots (so a ui saved to disk and reloaded in a
#' fresh session solves correctly).  The hook must be cheap and a no-op for
#' models it does not own.
#'
#' @param name Unique hook name; re-registering the same name replaces it.
#' @param fn Function of one argument (the rxUi being solved).  Return value is
#'   ignored; errors are downgraded to a warning so a buggy hook cannot break
#'   unrelated solves.
#' @return Invisibly, the hook name (register) or `NULL` (remove).
#' @export
#' @family Solving
#' @examples
#' \donttest{
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' seen <- new.env()
#' seen$n <- 0L
#' rxRegisterUiPrep("myPkg:count", function(ui) seen$n <- seen$n + 1L)
#' s <- rxSolve(mod, et(amt = 100) |> et(0:4))
#' seen$n
#' rxRemoveUiPrep("myPkg:count")
#' }
rxRegisterUiPrep <- function(name, fn) {
  if (!is.character(name) || length(name) != 1L) {
    stop("'name' must be a single string", call. = FALSE)
  }
  if (!is.function(fn)) {
    stop("'fn' must be a function of one argument (the ui)", call. = FALSE)
  }
  assign(name, fn, envir = .rxUiPrepHooks)
  invisible(name)
}

#' @rdname rxRegisterUiPrep
#' @export
rxRemoveUiPrep <- function(name) {
  if (exists(name, envir = .rxUiPrepHooks, inherits = FALSE)) {
    rm(list = name, envir = .rxUiPrepHooks)
  }
  invisible(NULL)
}

.rxRunUiPrepHooks <- function(object, solveModel = NULL) {
  .nm <- ls(envir = .rxUiPrepHooks, all.names = TRUE)
  if (length(.nm) == 0L) {
    return(invisible())
  }
  for (.n in .nm) {
    .fn <- get(.n, envir = .rxUiPrepHooks)
    tryCatch(
      {
        ## a hook may take (ui) or (ui, solveModel); the second argument is the
        ## model whose parameter order the gpars layout actually uses, which a
        ## hook that resolves parameter positions by name needs.
        if (length(formals(.fn)) >= 2L) .fn(object, solveModel) else .fn(object)
      },
      error = function(e) {
        warning("rxode2 ui-prep hook '", .n, "' failed: ", conditionMessage(e), call. = FALSE)
      }
    )
  }
  invisible()
}

## ---- ui-assembly hooks ----------------------------------------------------
## Registry of functions called with a freshly assembled ui, before it is
## compressed.  A package uses this to attach parse-time state to the model
## (e.g. values a user-defined function generated while the model was parsed,
## which the `rxUdfUi()` return list has no field to carry).  This is
## deliberately the last point at which the ui is still an environment the
## caller shares: after `rxUiCompress()` the ui is a list, and
## `rxUiDecompress()` hands back a fresh environment on each call, so any later
## in-place assignment is invisible to the caller.
.rxUiAssembledHooks <- new.env(parent = emptyenv())

#' Register or remove a ui assembly hook
#'
#' Package developers register a function called with a freshly assembled `rxUi`
#' before it is compressed.  Use it to attach parse-time state to the model --
#' for example values that a user-defined function (see [rxUdfUi()]) generated
#' while the model was being parsed, which the `rxUdfUi()` return list has no
#' field to carry.
#'
#' The hook receives the ui **environment** and may assign into it in place;
#' pair that with the `sticky` mechanism (see [rxForcedPars()]) so the slot
#' survives model piping and `saveRDS()`.  A hook must not reorder
#' `rxModelVars(ui)$params`, must be cheap, and must be a no-op for models it
#' does not own.
#'
#' @param name Unique hook name; re-registering the same name replaces it.
#' @param fn Function of one argument (the freshly assembled ui environment).
#'   The return value is ignored; errors are downgraded to a warning so a buggy
#'   hook cannot break unrelated model builds.
#' @return Invisibly, the hook name (register) or `NULL` (remove).
#' @export
#' @author Matthew L. Fidler
#' @family Solving
#' @examples
#' \donttest{
#' rxRegisterUiAssembled("myPkg:tag", function(ui) {
#'   assign("myTag", "built", envir = ui)
#'   assign("sticky", unique(c(ui$sticky, "myTag")), envir = ui)
#' })
#' mod <- function() {
#'   ini({
#'     k <- 0.1
#'   })
#'   model({
#'     d/dt(A) <- -k * A
#'   })
#' }
#' u <- rxode2(mod)
#' rxUiDecompress(u)$myTag
#' rxRemoveUiAssembled("myPkg:tag")
#' }
rxRegisterUiAssembled <- function(name, fn) {
  if (!is.character(name) || length(name) != 1L) {
    stop("'name' must be a single string", call. = FALSE)
  }
  if (!is.function(fn)) {
    stop("'fn' must be a function of one argument (the ui)", call. = FALSE)
  }
  assign(name, fn, envir = .rxUiAssembledHooks)
  invisible(name)
}

#' @rdname rxRegisterUiAssembled
#' @export
rxRemoveUiAssembled <- function(name) {
  if (exists(name, envir = .rxUiAssembledHooks, inherits = FALSE)) {
    rm(list = name, envir = .rxUiAssembledHooks)
  }
  invisible(NULL)
}

.rxRunUiAssembledHooks <- function(ui) {
  .nm <- ls(envir = .rxUiAssembledHooks, all.names = TRUE)
  if (length(.nm) == 0L) {
    return(invisible())
  }
  for (.n in .nm) {
    .fn <- get(.n, envir = .rxUiAssembledHooks)
    tryCatch(.fn(ui), error = function(e) {
      warning("rxode2 ui-assembled hook '", .n, "' failed: ", conditionMessage(e), call. = FALSE)
    })
  }
  invisible()
}

.rxSolveGetInit <- function(.env, arg) {
  .ini <- get(".init.dat", envir = .env, inherits = FALSE)
  if (arg %in% c("inits", "init")) {
    return(.ini)
  }
  for (.nm in names(.ini)) {
    if (
      arg %in%
        c(
          paste0(.nm, "0"),
          paste0(.nm, ".0"),
          paste0(.nm, "_0"),
          paste0(.nm, "(0)"),
          paste0(.nm, "[0]"),
          paste0(.nm, "{0}")
        )
    ) {
      return(unname(.ini[[.nm]]))
    }
  }
  NULL
}

#' @export
`$.rxSolve` <- function(obj, arg, exact = FALSE) {
  if (arg == "rxModelVars") {
    return(rxModelVars(obj))
  }
  .cls <- attr(obj, "class")
  .env <- attr(.cls, ".rxode2.env")
  if (is.environment(.env) && exists(arg, envir = .env, inherits = FALSE)) {
    .val <- get(arg, envir = .env, inherits = FALSE)
    if (is.function(.val)) {
      rxSolveSetCurObj_(obj)
      return(.val)
    }
    return(.val)
  }
  if (is.environment(.env)) {
    if (arg %in% c("params", "par", "pars", "param")) {
      .rxSolveMaterializeParams(obj, .env)
      return(get(".params.dat", envir = .env, inherits = FALSE))
    }
    if (arg == "counts") {
      .rxSolveMaterializeCounts(.env)
      return(get("counts", envir = .env, inherits = FALSE))
    }
    .init <- .rxSolveGetInit(.env, arg)
    if (!is.null(.init)) {
      return(.init)
    }
  }
  return(.Call(`_rxode2_rxSolveGet`, obj, arg, exact))
}

#' Check to see if this is an rxSolve object.
#'
#' @param x object to check to see if it is rxSolve
#'
#' If this is an rxSolve object that has expired strip all rxSolve
#' information.
#'
#' @return boolean indicating if this is a `rxSolve` object
#'
#' @author Matthew L.Fidler
#' @export
#' @keywords internal
is.rxSolve <- function(x) {
  .Call(`_rxode2_rxIs`, x, "rxSolve")
}

#' @export
`[.rxSolve` <- function(x, i, j, drop) {
  class(x) <- "data.frame"
  NextMethod("[")
}

#' @export
"[[.rxSolve" <- function(obj, arg, exact = TRUE) {
  return(.Call(`_rxode2_rxSolveGet`, obj, arg, exact))
}

#' @export
t.rxSolve <- function(x) {
  x <- as.matrix(x)
  NextMethod("t", x)
}

#' @export
dimnames.rxSolve <- function(x) {
  list(row.names(x), names(x))
}

#' @export
"dimnames<-.rxSolve" <- function(x, value) {
  class(x) <- "data.frame"
  "dimnames<-.data.frame"(x, value)
}

#' @export
"dimnames<-.rxSolve" <- function(x, value) {
  class(x) <- "data.frame"
  "dimnames<-.data.frame"(x, value)
}

#' @export
"[<-.rxSolve" <- function(x, i, j, value) {
  if (missing(i) && !missing(j)) {
    if (rxIs(j, "character")) {
      ret <- .rxSolveUpdateSeed(x, j, value)
      if (is.null(ret)) {
        class(x) <- "data.frame"
        return(`[<-.data.frame`(x, , j, value = value))
      } else {
        return(ret)
      }
    }
  }
  class(x) <- "data.frame"
  if (nargs() < 4) {
    if (missing(j)) {
      return(`[<-.data.frame`(x, i, value = value))
    } else {
      return(`[<-.data.frame`(x, , j, value = value))
    }
  } else {
    return(`[<-.data.frame`(x, i, j, value))
  }
  class(x) <- "data.frame"
  if (nargs() < 4) {
    if (missing(j)) {
      return(`[<-.data.frame`(x, i, value = value))
    } else {
      return(`[<-.data.frame`(x, , j, value = value))
    }
  } else {
    return(`[<-.data.frame`(x, i, j, value))
  }
}
## Re-solve an rxSolve object for an assigned `name`; it reuses the solve's
## control, so its seed is reapplied and the draws are reproducible (#1550)
.rxSolveUpdateSeed <- function(x, name, value) {
  .env <- attr(attr(x, "class"), ".rxode2.env")
  .seed <- NULL
  if (is.environment(.env) && exists(".args", envir = .env, inherits = FALSE)) {
    .seed <- get(".args", envir = .env, inherits = FALSE)$seed
  }
  if (!is.null(.seed)) {
    .rxSeedRestore <- .rxSeedSuspend()
    on.exit(.rxSeedRestore(), add = TRUE)
    set.seed(.seed)
  }
  .Call(`_rxode2_rxSolveUpdate`, x, name, value)
}

#' @export
`$<-.rxSolve` <- function(x, name, value) {
  if (is.null(value)) {
    class(x) <- "data.frame"
    return(`$<-.data.frame`(x, name, value))
  }
  ret <- .rxSolveUpdateSeed(x, name, value)
  if (is.null(ret)) {
    class(x) <- "data.frame"
    return(`$<-.data.frame`(x, name, value))
  } else {
    return(ret)
  }
}
#' @export
"[[<-.rxSolve" <- function(x, i, j, value) {
  if (is.null(value)) {
    class(x) <- "data.frame"
    if (missing(j)) {
      return("[[<-.data.frame"(x, i, value = value))
    } else {
      return("[[<-.data.frame"(x, i, j, value))
    }
  }
  if (missing(j) && rxIs(i, "character")) {
    ret <- .rxSolveUpdateSeed(x, i, value)
    if (!is.null(ret)) {
      return(ret)
    } else {
      class(x) <- "data.frame"
      if (missing(j)) {
        return("[[<-.data.frame"(x, i, value = value))
      } else {
        return("[[<-.data.frame"(x, i, j, value))
      }
    }
  } else {
    class(x) <- "data.frame"
    if (missing(j)) {
      return("[[<-.data.frame"(x, i, value = value))
    } else {
      return("[[<-.data.frame"(x, i, j, value))
    }
  }
}

#' Update Solved object with '+'
#'
#' @param solved Solved object
#' @param new New information added to the table.
#' @return new solved object
#' @author Matthew L. Fidler
#' @export
#' @keywords internal
`+.rxSolve` <- function(solved, new) {
  if (rxIs(new, "rx.event")) {
    return(update(solved, events = new))
  } else {
    return(as.data.frame(solved) + new)
  }
}

drop_units.rxSolve <- function(x) {
  dropUnitsRxSolve(x)
}

## dim (gets you nrow and ncol), t, dimnames
##
## [1] $<-           [             [[<-          [<-           all.equal
## [6] anyDuplicated as.data.frame as.data.table as.list       as.matrix
## [11] coerce        coerce<-      dcast         dim           dimnames
## [16] dimnames<-    duplicated    format        head          initialize
## [21] is.na         melt          merge         na.omit       names<-
## [26] Ops           print         show          slotsFromS3   split
## [31] subset        tail          transform     unique        within

#' @rdname rxSolve
#' @export
rxControl <- function(..., params = NULL, events = NULL, inits = NULL, envir = parent.frame()) {
  rxSolve(object = NULL, params = params, events = events, inits = inits, ..., envir = envir)
}

#' @export
rxEtDispatchSolve.rxode2et <- function(x, ...) {
  .lst <- x
  class(.lst) <- NULL
  do.call(rxSolve, .lst)
}

#' Conversion between character and integer ODE integration methods for rxode2
#'
#' If \code{NULL} is given as the method, all choices are returned as a named
#' vector.
#'
#' @param method The method for solving ODEs.  Currently this supports:
#'
#' * `"liblsoda"` thread safe lsoda.  This supports parallel
#'            thread-based solving, and ignores user Jacobian specification.
#'
#' * `"lsoda"` -- LSODA solver.  Does not support parallel thread-based
#'       solving, but allows user Jacobian specification.
#'
#' * `"dop853"` -- DOP853 solver.  Supports parallel thread-based solving;
#'         does not support user Jacobian specification.
#'
#' * `"indLin"` -- Solving through inductive linearization.  The rxode2 dll
#'         must be setup specially to use this solving routine.  Supports
#'         parallel thread-based solving and honors `cores`.
#'
#' * `"f78"` -- Runge-Kutta Fehlberg 78 solver using Boost's odeint library.
#'
#' * `"rk4"` -- Runge-Kutta 4 solver using Boost's odeint library.
#'
#' * `"ck54"` -- Cash-Karp 5(4) solver using Boost's odeint library.
#'
#' * `"ab"` -- Adams-Bashforth multi-step solver with a direct implementation
#'   (order 1-8, default 5). Uses RK4 to initialize the derivative history and
#'   then applies the Adams-Bashforth extrapolation formula. Is a fixed-step
#'   method (step size controlled by `hmin`).  Supports `delay()`.
#'
#' * `"abm"` -- Adams-Bashforth-Moulton solver using Boost's odeint library.
#'
#' * `"dop5"` -- DOPRI5 solver using Boost's odeint library (supports dense output).
#'
#' * `"bs"` -- Bulirsch-Stoer solver using Boost's odeint library (supports dense output).
#'
#' * `"ros4"` **(implicit)** -- Rosenbrock 4 solver using Boost's odeint library (supports dense output).
#'   Requires an analytical Jacobian (auto-computed from the model when not provided);
#'   falls back to `liblsoda` if Jacobian generation fails.
#'
#' * `"ros43"` **(implicit)** -- Kaps-Rentrop 4th-order A-stable Rosenbrock method (GRK4A) from libode.
#'   Adaptive step size via embedded 3rd-order error estimate.
#'   Requires an analytical Jacobian (auto-computed from the model when not provided);
#'   falls back to `liblsoda` if Jacobian generation fails.
#'
#' * `"ros6"` **(implicit)** -- Kaps-Wanner 6th-order A-stable Rosenbrock method (ROW6A) from libode.
#'   Fixed step size (set with `hmin`). Requires Jacobian; falls back to `liblsoda` if unavailable.
#'
#' * `"ros54p"` **(implicit)** -- Steinebach's 8-stage L-stable Rosenbrock 5(4) method (Rodas5P).
#'   Adaptive step size via its embedded 4th-order solution.  Requires an analytical
#'   Jacobian (auto-computed from the model when not provided); falls back to
#'   `liblsoda` if Jacobian generation fails.  `"t54+ros54p"` and `"vern76+ros54p"`
#'   are its AutoSwitch composites.
#'
#' * `"gpuT54"`, `"gpuVern76"`, `"gpuRos54p"`, `"gpuT54+gpuRos54p"`,
#'   `"gpuVern76+gpuRos54p"` -- the same integrators (Tsitouras 5(4) as
#'   `"t54"`, Verner 7(6) as `"vern76"`, Rodas5P as `"ros54p"` with the
#'   analytical Jacobian, and their AutoSwitch composites) as device code: each
#'   round integrates every waiting subject at once, one subject per OpenCL
#'   work-item, or on `cores` threads with the CPU build (`gpuBackend`).
#'   Events stay on the host.  The model's `d/dt()` must be able to run as
#'   device code; otherwise `gpuBackend = "auto"` solves with the host method
#'   named above.  Supports `delay()`.
#'
#' * `"backwardEuler"` **(implicit)** -- Backward Euler (BDF-1), 1st-order L-stable fully implicit method from libode.
#'   Fixed step size (set with `hmin`). Requires Jacobian; falls back to `liblsoda` if unavailable.
#'
#' * `"gauss6"` **(implicit)** -- Gauss-Legendre 6th-order A-stable fully-implicit method (3 stages) from libode.
#'   Fixed step size. Requires Jacobian; falls back to `liblsoda` if unavailable.
#'
#' * `"iiic6"` **(implicit)** -- Lobatto IIIC 6th-order L-stable fully-implicit method (4 stages) from libode.
#'   Fixed step size. Requires Jacobian; falls back to `liblsoda` if unavailable.
#'
#' * `"radauiia5"` **(implicit)** -- Radau IIA 5th-order L-stable fully-implicit method (3 stages) from libode.
#'   Fixed step size (set with `hmin`). Requires Jacobian; falls back to `liblsoda` if unavailable.
#'
#' * `"geng5"` **(implicit)** -- Geng 5th-order symplectic fully-implicit method (3 stages) from libode.
#'   Fixed step size. Requires Jacobian; falls back to `liblsoda` if unavailable.
#'
#' * `"sdirk43"` **(implicit)** -- L-stable SDIRK 4(3) pair from libode.
#'   Adaptive step size via embedded 3rd-order error estimate.
#'   Requires Jacobian; falls back to `liblsoda` if unavailable.
#'
#' * `"iem"` **(implicit)** -- Implicit Euler solver using Boost's odeint library.
#'   Requires an explicit Jacobian (auto-generated via `calcJac=TRUE` when not provided).
#'   Uses Boost.uBLAS vectors and is a fixed-step method (step size controlled by `hmin`).
#'
#' * `"sem"` -- Symplectic Euler solver using Boost's odeint library.
#'   Requires splitting the state into coordinate-momentum pairs (and
#'   automatically pads odd-dimensional systems).  Is a fixed-step
#'   method (step size controlled by `hmin`).
#'
#' * `"sb3a"` -- Symplectic Runge-Kutta-Nystrom SB3A McLachlan stepper
#'   using Boost's odeint library.  Requires splitting the state into
#'   coordinate-momentum pairs (and automatically pads odd-dimensional
#'   systems).  Is a fixed-step method (step size controlled by
#'   `hmin`).
#'
#' * `"sb3am4"` -- Symplectic Runge-Kutta-Nystrom SB3A M4 McLachlan
#'   stepper using Boost's odeint library.  Requires splitting the
#'   state into coordinate-momentum pairs (and automatically pads
#'   odd-dimensional systems).  Is a fixed-step method (step size
#'   controlled by `hmin`).
#'
#' * `"vv"` -- Velocity Verlet stepper using Boost's odeint library.
#'   Requires the ODE states to be coordinate-momentum pairs: with
#'   `N = ceiling(nstates/2)`, `d/dt(state i)` must equal `state N+i`
#'   (an odd last coordinate must have a zero derivative).  Other models,
#'   or an infusion or turning off of a coordinate that breaks this, are
#'   refused with an error.  Is a fixed-step method (step size controlled
#'   by `hmin`).
#'
#' * `"mm"` -- Modified Midpoint stepper using Boost's odeint library.
#'   Is a fixed-step method (step size controlled by `hmin`) and uses
#'   the `order` parameter to configure the number of intermediate
#'   steps.
#'
#' * `"em"` -- Explicit Euler stepper using Boost's odeint library.
#'   Is a fixed-step method (step size controlled by `hmin`).
#'
#' * `"cvode"` -- CVODE BDF stiff solver from the SUNDIALS library (sources
#'    and headers vendored into rxode2).  Supports thread-parallel solving and
#'    per-compartment absolute tolerances.
#'
#' * `"trapz"` -- Explicit trapezoidal rule (Heun's method), a 2nd-order
#'   fixed-step Runge-Kutta method implemented via the libode library.
#'   Each inter-event interval is integrated with fixed steps of size
#'   `hmin` (default `0.01` when `hmin=0`).  If `hmin` would require
#'   more than `maxsteps` steps to span the interval, the step size is
#'   automatically enlarged to stay within that limit.  When an
#'   inter-event interval is shorter than the nominal step size (e.g.,
#'   two doses very close together), the step is silently clamped to the
#'   interval length so that short intervals are always handled correctly.
#'   Supports parallel thread-based solving and steady-state (`ss=1`)
#'   dosing.  The method does not use `atol` or `rtol` (fixed-step; no
#'   error control).  Steady-state convergence is governed by `ssAtol`,
#'   `ssRtol`, `minSS`, `maxSS`, and `strictSS`.
#'
#' * `"ssp3"` -- Strong Stability-Preserving Runge-Kutta of order 3 (SSP-RK3,
#'   Shu-Osher method), implemented via the libode library.  A 3-stage,
#'   3rd-order explicit fixed-step method with superior non-oscillatory
#'   properties for problems with discontinuities or sharp fronts.  Uses
#'   the Butcher tableau c2=1, a21=1; c3=1/2, a31=1/4, a32=1/4;
#'   b1=1/6, b2=1/6, b3=2/3.  The step-size behavior, clamping, and
#'   steady-state options (`hmin`, `maxsteps`, `ssAtol`, `ssRtol`,
#'   `minSS`, `maxSS`, `strictSS`) are identical to `"trapz"`.  Does
#'   not use `atol` or `rtol` (fixed-step; no error control).  Supports
#'   parallel thread-based solving and steady-state (`ss=1`) dosing.
#'
#' * `"f32"` -- Fehlberg 3(2) embedded pair from libode (class `OdeRKF32`).
#'   A 3-stage, 3rd-order adaptive method with a built-in 2nd-order error
#'   estimate for automatic step-size control.  Tableau: c2=1, a21=1;
#'   c3=1/2, a31=1/4, a32=1/4; primary (3rd-order) weights d1=1/6, d2=1/6,
#'   d3=4/6; embedded (2nd-order) weights b1=1/2, b2=1/2.  Uses `atol` and `rtol`
#'   for error control.  The `hmin`
#'   parameter sets the initial step size (default `0.01`); subsequent steps
#'   are chosen adaptively.  The total number of accepted and rejected steps
#'   is bounded by `maxsteps`.  Supports parallel thread-based solving and
#'   steady-state (`ss=1`) dosing with convergence governed by `ssAtol`,
#'   `ssRtol`, `minSS`, `maxSS`, and `strictSS`.
#'
#' * `"rk43"` -- Runge-Kutta 4(3) pair from libode.  A 5-stage, 4th-order
#'   adaptive method with a built-in 3rd-order embedded error estimate for
#'   automatic step-size control.  Tableau: c2=1/3, a21=1/3; c3=2/3,
#'   a31=-1/3, a32=1; c4=1, a41=1, a42=-1, a43=1; a5j=bj (FSAL).
#'   Primary (4th-order) weights b1=b4=1/8, b2=b3=3/8; embedded (3rd-order)
#'   weights d1=1/12, d2=1/2, d3=1/4, d5=1/6.  Since a5j=bj the 5th stage
#'   evaluation is reused as the 1st stage of the next step (FSAL).
#'   Uses `atol` and `rtol` for error control.  The `hmin` parameter sets
#'   the initial step size (default `0.01`); subsequent steps are chosen
#'   adaptively.  The
#'   total number of steps is bounded by `maxsteps`.  Supports parallel
#'   thread-based solving and steady-state (`ss=1`) dosing with convergence
#'   governed by `ssAtol`, `ssRtol`, `minSS`, `maxSS`, and `strictSS`.
#'
#' * `"dop54"` -- Dormand-Prince 5(4) FSAL method (Dormand & Prince 1980),
#'   implemented via the libode library.  The same algorithm as MATLAB's
#'   `ode45`.  A 7-stage, 5th-order adaptive method with an embedded
#'   4th-order error estimate for automatic step-size control (FSAL: the
#'   7th stage evaluation is reused as the 1st stage of the next step,
#'   giving effectively 6 function evaluations per accepted step).  Uses
#'   `atol` and `rtol` for error control.  The `hmin` parameter sets the
#'   initial step size (default `0.01`); subsequent steps are chosen
#'   adaptively.  The total number of steps is bounded by `maxsteps`.
#'   Supports parallel thread-based solving and steady-state (`ss=1`)
#'   dosing with convergence governed by `ssAtol`, `ssRtol`, `minSS`,
#'   `maxSS`, and `strictSS`.  NaN/Inf in derivatives (e.g. from NA
#'   parameters) is detected immediately and the solve exits with NA
#'   output for the affected subject.
#'
#' * `"vern65"` -- Jim Verner's "most efficient" 6(5) FSAL pair (9 stages),
#'   implemented via the libode library using coefficients from Verner's own
#'   website (RKV65.IIIXb.Efficient).  A 6th-order adaptive method with an
#'   embedded 5th-order error estimate.  The sparse tableau (many zero
#'   a-coefficients) reduces function evaluations; the FSAL property means the
#'   9th stage evaluation is reused as the 1st stage of the next step, giving
#'   effectively 8 function evaluations per accepted step.  Uses `atol` and
#'   `rtol` for error control.  The `hmin` parameter sets the initial step
#'   size (default `0.01`); subsequent steps are chosen adaptively.  The total
#'   number of steps is bounded by `maxsteps`.  Supports parallel thread-based
#'   solving and steady-state (`ss=1`) dosing with convergence governed by
#'   `ssAtol`, `ssRtol`, `minSS`, `maxSS`, and `strictSS`.  NaN/Inf in
#'   derivatives is detected immediately and the solve exits with NA output.
#'
#' * `"vern76"` -- Jim Verner's "most efficient" 7(6) pair (10 stages),
#'   implemented via the libode library using coefficients from Verner's own
#'   website (RKV76.IIa.Efficient).  A 7th-order adaptive method with an
#'   embedded 6th-order error estimate.  The sparse tableau reduces function
#'   evaluations per step.  Uses `atol` and `rtol` for error control.  The
#'   `hmin` parameter sets the initial step size (default `0.01`); subsequent
#'   steps are chosen adaptively.  The total number of steps is bounded by
#'   `maxsteps`.  Supports parallel thread-based solving and steady-state
#'   (`ss=1`) dosing with convergence governed by `ssAtol`, `ssRtol`,
#'   `minSS`, `maxSS`, and `strictSS`.  NaN/Inf in derivatives is detected
#'   immediately and the solve exits with NA output.
#'
#' * `"dop87"` -- Dormand-Prince 8(7) pair (13 stages), implemented via the
#'   libode library using coefficients from Hairer, Norsett and Wanner (1993)
#'   "Solving ODEs I" (2nd ed.).  An 8th-order adaptive method with an
#'   embedded 7th-order error estimate.  Both solutions are computed from the
#'   original state in the final step loop.  Uses `atol` and `rtol` for error
#'   control.  The `hmin` parameter sets the initial step size (default
#'   `0.01`); subsequent steps are chosen adaptively.  The total number of
#'   steps is bounded by `maxsteps`.  Supports parallel thread-based solving
#'   and steady-state (`ss=1`) dosing with convergence governed by `ssAtol`,
#'   `ssRtol`, `minSS`, `maxSS`, and `strictSS`.  NaN/Inf in derivatives is
#'   detected immediately and the solve exits with NA output.
#'
#' * `"vern98"` -- Jim Verner's "most efficient" 9(8) pair (16 stages),
#'   implemented via the libode library using coefficients from Verner's own
#'   website (RKV98.IIa.Efficient).  A 9th-order adaptive method with an
#'   embedded 8th-order error estimate.  The highly sparse tableau (stages
#'   8-16 use only \eqn{k_{0}}{x_0} and \eqn{k_{5..}}{k_5..}) minimizes function evaluations per
#'   step.  Both solutions are computed from the original state in the final
#'   step loop.  Uses `atol` and `rtol` for error control.  The `hmin`
#'   parameter sets the initial step size (default `0.01`); subsequent steps
#'   are chosen adaptively.  The total number of steps is bounded by
#'   `maxsteps`.  Supports parallel thread-based solving and steady-state
#'   (`ss=1`) dosing with convergence governed by `ssAtol`, `ssRtol`,
#'   `minSS`, `maxSS`, and `strictSS`.  NaN/Inf in derivatives is detected
#'   immediately and the solve exits with NA output.
#'
#' **Aliases for existing methods** (no additional C++ code; `hmin`, `atol`,
#' `rtol`, and `maxsteps` follow the aliased method):
#'
#' * `"dp54"` -- alias for `"dop54"` (Dormand-Prince 5(4) FSAL, libode).
#'
#' * `"v65e"` -- alias for `"vern65"` (Verner 6(5) efficient, libode).
#'
#' * `"v76e"` -- alias for `"vern76"` (Verner 7(6) efficient, libode).
#'
#' * `"dp87"` -- alias for `"dop87"` (Dormand-Prince 8(7), libode).
#'
#' * `"v98e"` -- alias for `"vern98"` (Verner 9(8) efficient, libode).
#'
#' * `"ssp33"` -- alias for `"ssp3"` (Strong Stability-Preserving RK3, libode).
#'
#' **libode fixed-step explicit methods**.  All use `hmin` as the fixed step
#' size (default `0.01` when `hmin=0`); `atol` and `rtol` are ignored (no
#' error control); `maxsteps` bounds the total number of steps; NaN/Inf in
#' derivatives sets `ind$err` and the subject exits with NA output.  All
#' support parallel thread-based solving.
#'
#' * `"euler"` -- Forward (explicit) Euler, 1st-order, 1 stage.  Requires a
#'   very small step size for accuracy (e.g., `hmin=1e-4`); intended for
#'   pedagogical use or method-comparison baselines.
#'
#' * `"midpoint"` -- Explicit midpoint rule, 2nd-order, 2 stages.
#'
#' * `"heun"` -- Heun's method (explicit trapezoid), 2nd-order, 2 stages.
#'   Identical in structure to `"trapz"` but uses the libode fixed-step driver.
#'
#' * `"ssp22"` -- Strong Stability-Preserving 2-stage 2nd-order method
#'   (SSP-RK22), 2 stages.  Superior non-oscillatory properties near
#'   discontinuities.
#'
#' * `"rk3"` -- Classical 3rd-order Runge-Kutta (Kutta 1901), 3 stages.
#'
#' * `"ssp53"` -- Strong Stability-Preserving 5-stage 3rd-order method
#'   (SSP-RK53), 5 stages.  High SSP coefficient for hyperbolic PDEs or
#'   event-heavy ODE systems.
#'
#' * `"s4"` -- Shanks 4th-order method, 4 stages.
#'
#' * `"r4"` -- Ralston's 4th-order method, 4 stages.  Minimizes local
#'   truncation error among classical 4-stage 4th-order methods.
#'
#' * `"ls44"` -- Low-storage 4th-order method, 4 stages.  Uses a 2-register
#'   update scheme that minimizes memory bandwidth at the cost of a less
#'   general tableau structure.
#'
#' * `"ls54"` -- Low-storage 4th-order method, 5 stages.  Five-stage
#'   variant of the 2-register low-storage scheme.
#'
#' * `"ssp54"` -- Strong Stability-Preserving 5-stage 4th-order method
#'   (SSP-RK54), 5 stages.
#'
#' * `"s5"` -- Shanks 5th-order method, 5 stages.
#'
#' * `"rk5"` -- Classical 5th-order Runge-Kutta, 6 stages.
#'
#' * `"c5"` -- Cassity 5th-order method, 6 stages.
#'
#' * `"l5"` -- Lawson 5th-order method, 6 stages.
#'
#' * `"lk5a"` -- Luther-Konen 5th-order method, variant A, 6 stages.
#'
#' * `"lk5b"` -- Luther-Konen 5th-order method, variant B, 6 stages.
#'
#' * `"b6"` -- Butcher 6th-order method, 7 stages.
#'
#' * `"s7"` -- Shanks 7th-order method, 9 stages.
#'
#' * `"s8_10"` -- Shanks 8th-order method, 10 stages.
#'
#' * `"cv8"` -- Cooper-Verner 8th-order method, 11 stages.
#'
#' * `"s8_12"` -- Shanks 8th-order method, 12 stages.
#'
#' * `"s10"` -- Stepanov 10th-order method, 15 stages.  Requires a moderate
#'   step size (e.g., `hmin=1.0`) because a single step is accurate to very
#'   high order.
#'
#' * `"z10"` -- Zhang 10th-order method, 16 stages.
#'
#' * `"o10"` -- Ono 10th-order method, 17 stages.
#'
#' * `"h10"` -- Hairer 10th-order method, 17 stages.
#'
#' **libode adaptive (variable-step) explicit methods**.  All use `atol` and
#' `rtol` for error control;
#' `hmin` sets the initial step size (default `0.01` when `hmin=0`); `hmax`
#' sets the maximum step size; `maxsteps` bounds total steps; NaN/Inf in
#' derivatives sets `ind$err` and the subject exits with NA output.  All
#' support parallel thread-based solving and steady-state (`ss=1`) dosing
#' (convergence governed by `ssAtol`, `ssRtol`, `minSS`, `maxSS`, `strictSS`).
#'
#' * `"bs32"` -- Bogacki-Shampine 3(2) FSAL pair, 4 stages (Bogacki &
#'   Shampine 1989).  3rd-order primary with 2nd-order embedded error estimate.
#'   FSAL: the 4th-stage evaluation is reused as the 1st stage of the next
#'   step.  The same algorithm as Julia `BS3()` and MATLAB `ode23`.
#'
#' * `"ssp43"` -- Strong Stability-Preserving 4(3) pair, 4 stages.
#'   Adaptive SSP method with a 3rd-order embedded error estimate.
#'
#' * `"f45"` -- Fehlberg 4(5) pair, 6 stages (Fehlberg 1970).  4th-order
#'   primary solution with a 5th-order embedded estimate used for error
#'   control.
#'
#' * `"t54"` -- Tsitouras 5(4) FSAL pair, 7 stages (Tsitouras 2011).
#'   5th-order primary with 4th-order embedded error estimate.  FSAL: the
#'   7th stage is reused as the 1st stage of the next step.  The same
#'   Butcher tableau as Julia's `Tsit5()`.
#'
#' * `"s54"` -- Stepanov 5(4) FSAL pair, 7 stages.  5th-order primary
#'   with 4th-order embedded error estimate.
#'
#' * `"pp54"` -- Papakostas-Papageorgiou 5(4) FSAL pair, 7 stages.
#'
#' * `"pp54b"` -- Papakostas-Papageorgiou 5(4) variant B FSAL pair,
#'   7 stages.
#'
#' * `"bs54"` -- Bogacki-Shampine 5(4) pair, 8 stages.  5th-order primary
#'   with 4th-order embedded error estimate (non-FSAL).
#'
#' * `"ss54"` -- Sharp-Smart 5(4) pair, 7 stages.
#'
#' * `"dp65"` -- Dormand-Prince 6(5) pair, 8 stages.  6th-order primary
#'   with 5th-order embedded error estimate.
#'
#' * `"c65"` -- Calvo 6(5) pair, 9 stages.
#'
#' * `"tp64"` -- Tsitouras-Papakostas 6(4) pair, 7 stages.  6th-order
#'   primary with 4th-order embedded error estimate.
#'
#' * `"v65r"` -- Verner "robust" 6(5) FSAL pair, 9 stages.  Robust
#'   variant of Verner's 6(5) family with wider stability region.
#'
#' * `"v65"` -- Verner 6(5) pair, 8 stages (non-FSAL).
#'
#' * `"dverk65"` -- Verner DVERK 6(5) pair, 8 stages.  Coefficients from
#'   the classic DVERK Fortran code distributed by Hull and Enright.
#'
#' * `"tf65"` -- Tsitouras-Famelis 6(5) FSAL pair, 9 stages.
#'
#' * `"tp75"` -- Tsitouras-Papakostas 7(5) pair, 9 stages.  7th-order
#'   primary with 5th-order embedded error estimate.
#'
#' * `"tmy7"` -- Tanaka-Muramatsu-Yamashita 7th-order pair, 10 stages.
#'   The same family as Julia's `TanYam7()`.
#'
#' * `"tmy7s"` -- Tanaka-Muramatsu-Yamashita 7th-order stable variant,
#'   10 stages.  Alternative coefficient set with wider stability region.
#'
#' * `"v76r"` -- Verner "robust" 7(6) pair, 10 stages.
#'
#' * `"ss76"` -- Sharp-Smart 7(6) pair, 11 stages.
#'
#' * `"v78"` -- Verner 7(8) pair, 13 stages.  7th-order primary with
#'   8th-order embedded error estimate.  Closest rxode2 analog to Julia
#'   `Vern8()`.
#'
#' * `"dverk78"` -- Verner DVERK 7(8) pair, 13 stages.  Coefficients from
#'   the classic DVERK Fortran code; companion to `"dverk65"`.  Also close
#'   to Julia `Vern8()`.
#'
#' * `"dp85"` -- Dormand-Prince 8(5) pair, 12 stages.  8th-order primary
#'   with 5th-order embedded error estimate.
#'
#' * `"tp86"` -- Tsitouras-Papakostas 8(6) pair, 12 stages.  The same
#'   family as Julia's `TsitPap8()`.
#'
#' * `"v87e"` -- Verner "efficient" 8(7) pair, 13 stages.
#'
#' * `"v87r"` -- Verner "robust" 8(7) pair, 13 stages.
#'
#' * `"ev87"` -- Enright-Verner 8(7) pair, 13 stages.
#'
#' * `"k87"` -- Kovalnogov-Fedorov-Karpukhina-Simos 8(7) pair, 13 stages.
#'
#' * `"f89"` -- Fehlberg 8(9) pair, 17 stages.  8th-order primary with
#'   9th-order embedded estimate.  Same family as MATLAB `ode89`.
#'
#' * `"v89"` -- Verner 8(9) pair, 16 stages.  Alternative to `"f89"`
#'   in the same order bracket.  Also close to MATLAB `ode89`.
#'
#' * `"t98a"` -- Tsitouras 9(8) variant A pair, 16 stages.
#'
#' * `"v98r"` -- Verner "robust" 9(8) pair, 16 stages.
#'
#' * `"s98"` -- Sharp 9(8) pair, 16 stages.
#'
#' * `"f108"` -- Feagin 10(8) pair, 17 stages (Feagin 2007).  10th-order
#'   primary with 8th-order embedded error estimate.  The same method as
#'   Julia's `Feagin10()`.  The large number of stages carries elevated
#'   transcription-error risk; verified against Williams' libode canonical order test.
#'
#' * `"c108"` -- Curtis 10(8) pair, 21 stages.
#'
#' * `"b109"` -- Baker 10(9) pair, 21 stages.
#'
#' * `"s1110a"` -- Stone 11(10) variant A pair, 26 stages.  11th-order
#'   primary; very few published references.
#'
#' * `"f1210"` -- Feagin 12(10) pair, 25 stages (Feagin 2007).  12th-order
#'   primary with 10th-order embedded error estimate.  The same method as
#'   Julia's `Feagin12()`.  Elevated transcription-error risk due to many
#'   stages; verified against Williams' libode canonical order test.
#'
#' * `"o129"` -- Ono 12(9) pair, 29 stages.
#'
#' * `"f1412"` -- Feagin 14(12) pair, 35 stages (Feagin 2007).  14th-order
#'   primary with 12th-order embedded error estimate.  The same method as
#'   Julia's `Feagin14()`.  The highest-order method in rxode2; elevated
#'   transcription-error risk due to 35 stages; verified against
#'   Williams' libode canonical order test.
#'
#' **deSolve-derived Fortran solvers** (from the deSolve R package).  Both
#' use non-reentrant Fortran COMMON blocks and therefore run single-threaded
#' only, regardless of the `cores` setting.  They are BDF (Backward
#' Differentiation Formula) stiff solvers and are most useful when you want
#' behavior comparable to deSolve's `lsode()` or `bdf()`/`vode()` functions.
#'
#' * `"lsode"` -- DLSODE (Hindmarsh 1983, ODEPACK) in Adams (non-stiff) mode,
#'   MF=10.  Variable-order Adams method, order 1-12; no Jacobian evaluation.
#'   Corresponds to deSolve's `lsode(method="adams")`.  Adaptive step-size;
#'   error controlled by `atol` and `rtol`.
#'   **Not thread-safe** -- always runs on a single core.
#'
#' * `"bdf"` -- DLSODE (Hindmarsh 1983, ODEPACK) in BDF (stiff) mode, MF=22.
#'   Variable-order BDF method, order 1-5; internally generated dense Jacobian.
#'   Corresponds to deSolve's `bdf()` / `vode(method="bdf")`.  Adaptive
#'   step-size; error controlled by `atol` and `rtol`.
#'   **Not thread-safe** -- always runs on a single core.
#'
#' @keywords Internal
#'
#' @return An integer for the method (unless the input is NULL, in which case,
#'   see the details)
#'
#' @export
#' @family Solver options and performance
#' @examples
#' odeMethodToInt("liblsoda")
#' odeMethodToInt("dop853")
odeMethodToInt <- function(
  method = c(
    "liblsoda",
    "lsoda",
    "dop853",
    "indLin",
    "f78",
    "rk4",
    "ck54",
    "ab",
    "abm",
    "dop5",
    "bs",
    "ros4",
    "iem",
    "sem",
    "sb3a",
    "sb3am4",
    "vv",
    "mm",
    "em",
    "cvode",
    "trapz",
    "ssp3",
    "f32",
    "rk43",
    "dop54",
    "vern65",
    "vern76",
    "dop87",
    "vern98",
    "ros43",
    "ros6",
    "ros54p",
    "gpuT54",
    "gpuVern76",
    "gpuRos54p",
    "gpuT54+gpuRos54p",
    "gpuVern76+gpuRos54p",
    "backwardEuler",
    "gauss6",
    "iiic6",
    "radauiia5",
    "geng5",
    "sdirk43",
    "euler",
    "midpoint",
    "heun",
    "ssp22",
    "rk3",
    "ssp53",
    "s4",
    "r4",
    "ls44",
    "ls54",
    "ssp54",
    "s5",
    "rk5",
    "c5",
    "l5",
    "lk5a",
    "lk5b",
    "b6",
    "s7",
    "s8_10",
    "cv8",
    "s8_12",
    "s10",
    "z10",
    "o10",
    "h10",
    "dp54",
    "v65e",
    "v76e",
    "dp87",
    "v98e",
    "ssp33",
    "bs32",
    "ssp43",
    "f45",
    "t54",
    "s54",
    "pp54",
    "pp54b",
    "bs54",
    "ss54",
    "dp65",
    "c65",
    "tp64",
    "v65r",
    "v65",
    "dverk65",
    "tf65",
    "tp75",
    "tmy7",
    "tmy7s",
    "v76r",
    "ss76",
    "v78",
    "dverk78",
    "dp85",
    "tp86",
    "v87e",
    "v87r",
    "ev87",
    "k87",
    "f89",
    "v89",
    "t98a",
    "v98r",
    "s98",
    "f108",
    "c108",
    "b109",
    "s1110a",
    "f1210",
    "o129",
    "f1412",
    "lsode",
    "bdf",
    "rk4s",
    "eulers",
    "midpoints",
    "heuns",
    "dop5s",
    "dop853s",
    "ck54s",
    "bs32s",
    "vern65s",
    "vern76s",
    "dop87s",
    "f78s",
    "ros4s",
    "radauiia5s",
    "backwardEulers",
    "gauss6s",
    "sdirk43s",
    "iiic6s",
    "ros43s",
    "ros6s",
    "geng5s",
    "rk3s",
    "rk43s",
    "cvodesadj",
    "liblsodaadj",
    "abs",
    "dop54s",
    "dp54s",
    "vern98s",
    "f45s",
    "t54s",
    "pp54s",
    "pp54bs",
    "bs54s",
    "ss54s",
    "dp65s",
    "c65s",
    "tp64s",
    "v65rs",
    "dverk65s",
    "tf65s",
    "tp75s",
    "tmy7sadj",
    "tmy7adj",
    "v76rs",
    "ss76s",
    "v78s",
    "dverk78s",
    "dp85s",
    "tp86s",
    "v87es",
    "v87rs",
    "ev87s",
    "k87s",
    "v89s",
    "t98as",
    "v98rs",
    "s98s",
    "c108s",
    "b109s",
    "s1110as",
    "o129s"
  )
) {
  .methodIdx <- c(
    "lsoda" = 1L,
    "dop853" = 0L,
    "liblsoda" = 2L,
    "indLin" = 3L,
    "f78" = 5L,
    "rk4" = 6L,
    "ck54" = 7L,
    "ab" = 8L,
    "abm" = 9L,
    "dop5" = 10L,
    "bs" = 11L,
    "ros4" = 13L,
    "iem" = 14L,
    "sem" = 15L,
    "sb3a" = 16L,
    "sb3am4" = 17L,
    "vv" = 18L,
    "mm" = 19L,
    "em" = 20L,
    "cvode" = 21L,
    "trapz" = 22L,
    "ssp3" = 23L,
    "f32" = 24L,
    "rk43" = 25L,
    "dop54" = 26L,
    "vern65" = 27L,
    "vern76" = 28L,
    "dop87" = 29L,
    "vern98" = 30L,
    "ros43" = 31L,
    "ros6" = 32L,
    "ros54p" = 108L,
    "gpuT54" = 110L,
    "gpuVern76" = 111L,
    "gpuRos54p" = 112L,
    "gpuT54+gpuRos54p" = 113L,
    "gpuVern76+gpuRos54p" = 114L,
    "backwardEuler" = 33L,
    "gauss6" = 34L,
    "iiic6" = 35L,
    "radauiia5" = 36L,
    "geng5" = 37L,
    "sdirk43" = 38L,
    "euler" = 39L,
    "midpoint" = 40L,
    "heun" = 41L,
    "ssp22" = 42L,
    "rk3" = 43L,
    "ssp53" = 44L,
    "s4" = 45L,
    "r4" = 46L,
    "ls44" = 47L,
    "ls54" = 48L,
    "ssp54" = 49L,
    "s5" = 50L,
    "rk5" = 51L,
    "c5" = 52L,
    "l5" = 53L,
    "lk5a" = 54L,
    "lk5b" = 55L,
    "b6" = 56L,
    "s7" = 57L,
    "s8_10" = 58L,
    "cv8" = 59L,
    "s8_12" = 60L,
    "s10" = 61L,
    "z10" = 62L,
    "o10" = 63L,
    "h10" = 64L,
    "dp54" = 26L,
    "v65e" = 27L,
    "v76e" = 28L,
    "dp87" = 29L,
    "v98e" = 30L,
    "ssp33" = 23L,
    "bs32" = 65L,
    "ssp43" = 66L,
    "f45" = 67L,
    "t54" = 68L,
    "s54" = 69L,
    "pp54" = 70L,
    "pp54b" = 71L,
    "bs54" = 72L,
    "ss54" = 73L,
    "dp65" = 74L,
    "c65" = 75L,
    "tp64" = 76L,
    "v65r" = 77L,
    "v65" = 78L,
    "dverk65" = 79L,
    "tf65" = 80L,
    "tp75" = 81L,
    "tmy7" = 82L,
    "tmy7s" = 83L,
    "v76r" = 84L,
    "ss76" = 85L,
    "v78" = 86L,
    "dverk78" = 87L,
    "dp85" = 88L,
    "tp86" = 89L,
    "v87e" = 90L,
    "v87r" = 91L,
    "ev87" = 92L,
    "k87" = 93L,
    "f89" = 94L,
    "v89" = 95L,
    "t98a" = 96L,
    "v98r" = 97L,
    "s98" = 98L,
    "f108" = 99L,
    "c108" = 100L,
    "b109" = 101L,
    "s1110a" = 102L,
    "f1210" = 103L,
    "o129" = 104L,
    "f1412" = 105L,
    "lsode" = 106L,
    "bdf" = 107L,
    "rk4s" = 206L,
    "eulers" = 239L,
    "midpoints" = 240L,
    "heuns" = 241L,
    "dop5s" = 210L,
    "dop853s" = 200L,
    "ck54s" = 207L,
    "bs32s" = 265L,
    "vern65s" = 227L,
    "vern76s" = 228L,
    "dop87s" = 229L,
    "f78s" = 205L,
    "ros4s" = 213L,
    "radauiia5s" = 236L,
    "backwardEulers" = 233L,
    "gauss6s" = 234L,
    "sdirk43s" = 238L,
    "iiic6s" = 235L,
    "ros43s" = 231L,
    "ros6s" = 232L,
    "geng5s" = 237L,
    "rk3s" = 243L,
    "rk43s" = 225L,
    "cvodesadj" = 221L,
    "liblsodaadj" = 202L,
    "abs" = 208L,
    "dop54s" = 226L,
    "dp54s" = 226L,
    "vern98s" = 230L,
    "c108s" = 300L,
    "b109s" = 301L,
    "s1110as" = 302L,
    "o129s" = 304L,
    "f45s" = 267L,
    "t54s" = 268L,
    "pp54s" = 270L,
    "pp54bs" = 271L,
    "bs54s" = 272L,
    "ss54s" = 273L,
    "dp65s" = 274L,
    "c65s" = 275L,
    "tp64s" = 276L,
    "v65rs" = 277L,
    "dverk65s" = 279L,
    "tf65s" = 280L,
    "tp75s" = 281L,
    "tmy7sadj" = 283L,
    "tmy7adj" = 282L,
    "v76rs" = 284L,
    "ss76s" = 285L,
    "v78s" = 286L,
    "dverk78s" = 287L,
    "dp85s" = 288L,
    "tp86s" = 289L,
    "v87es" = 290L,
    "v87rs" = 291L,
    "ev87s" = 292L,
    "k87s" = 293L,
    "v89s" = 295L,
    "t98as" = 296L,
    "v98rs" = 297L,
    "s98s" = 298L
  )

  if (missing(method) && grepl("SunOS", Sys.info()["sysname"])) {
    method <- 1L
  } else if (is.null(method)) {
    method <- .methodIdx
  } else if (checkmate::testIntegerish(method)) {
    method <- as.integer(method)
  } else if (
    is.character(method) &&
      length(method) == 1L &&
      grepl("+", method, fixed = TRUE) &&
      !(method %in% .rxGpuSolveComposites)
  ) {
    method <- .parseAutoSwitchMethod(method)
  } else {
    if (is.character(method) && length(method) > 1L) {
      ## Downstream/legacy callers (e.g. saved models and rxSolve() methods in
      ## nonmem2rx/monolix2rx) pass the historical multi-value method default
      ## c("liblsoda", "lsoda", "dop853", "indLin"); match.arg() only accepts a
      ## length>1 arg identical to the current choices, which the expanded choice
      ## list broke, so collapse to the first entry (the intended default).
      method <- method[[1L]]
    }
    method <- .methodIdx[match.arg(method)]
  }
  method
}

#' Check whether an ODE solving method requires a Jacobian (is implicit)
#'
#' Implicit ODE solvers linearise the system at each step and therefore
#' require the Jacobian df/dy.  rxode2 auto-computes a symbolic Jacobian
#' when one of these methods is requested and falls back to `"liblsoda"` if
#' symbolic differentiation fails.  Use this function to test whether a
#' method string or integer code corresponds to an implicit solver.
#'
#' Implicit methods are:
#' `"ros4"` (13), `"iem"` (14), `"ros43"` (31), `"ros6"` (32),
#' `"backwardEuler"` (33), `"gauss6"` (34), `"iiic6"` (35), `"radauiia5"` (36),
#' `"geng5"` (37), `"sdirk43"` (38).
#'
#' @param method A character vector of method names or an integerish vector of
#'   method codes (as returned by [odeMethodToInt()]).  Vectorised.
#'
#' @return A logical vector the same length as `method`.  `TRUE` if the
#'   corresponding method is implicit and requires a Jacobian.
#'
#' @examples
#' rxIsImplicit("ros4")              # TRUE
#' rxIsImplicit("liblsoda")          # FALSE
#' rxIsImplicit(c("ros43", "dop853", "iem"))  # TRUE FALSE TRUE
#' rxIsImplicit(13L)                 # TRUE  (ros4)
#' rxIsImplicit(0L)                  # FALSE (dop853)
#'
#' @seealso [odeMethodToInt()]
#' @export
#' @family Solver options and performance
rxIsImplicit <- function(method) {
  .implicitCodes <- c(13L, 14L, 31L, 32L, 33L, 34L, 35L, 36L, 37L, 38L, 108L)
  .methodIdx <- c(
    "lsoda" = 1L,
    "dop853" = 0L,
    "liblsoda" = 2L,
    "indLin" = 3L,
    "f78" = 5L,
    "rk4" = 6L,
    "ck54" = 7L,
    "ab" = 8L,
    "abm" = 9L,
    "dop5" = 10L,
    "bs" = 11L,
    "ros4" = 13L,
    "iem" = 14L,
    "sem" = 15L,
    "sb3a" = 16L,
    "sb3am4" = 17L,
    "vv" = 18L,
    "mm" = 19L,
    "em" = 20L,
    "cvode" = 21L,
    "trapz" = 22L,
    "ssp3" = 23L,
    "f32" = 24L,
    "rk43" = 25L,
    "dop54" = 26L,
    "vern65" = 27L,
    "vern76" = 28L,
    "dop87" = 29L,
    "vern98" = 30L,
    "ros43" = 31L,
    "ros6" = 32L,
    "ros54p" = 108L,
    "gpuT54" = 110L,
    "gpuVern76" = 111L,
    "gpuRos54p" = 112L,
    "gpuT54+gpuRos54p" = 113L,
    "gpuVern76+gpuRos54p" = 114L,
    "backwardEuler" = 33L,
    "gauss6" = 34L,
    "iiic6" = 35L,
    "radauiia5" = 36L,
    "geng5" = 37L,
    "sdirk43" = 38L,
    "euler" = 39L,
    "midpoint" = 40L,
    "heun" = 41L,
    "ssp22" = 42L,
    "rk3" = 43L,
    "ssp53" = 44L,
    "s4" = 45L,
    "r4" = 46L,
    "ls44" = 47L,
    "ls54" = 48L,
    "ssp54" = 49L,
    "s5" = 50L,
    "rk5" = 51L,
    "c5" = 52L,
    "l5" = 53L,
    "lk5a" = 54L,
    "lk5b" = 55L,
    "b6" = 56L,
    "s7" = 57L,
    "s8_10" = 58L,
    "cv8" = 59L,
    "s8_12" = 60L,
    "s10" = 61L,
    "z10" = 62L,
    "o10" = 63L,
    "h10" = 64L,
    "dp54" = 26L,
    "v65e" = 27L,
    "v76e" = 28L,
    "dp87" = 29L,
    "v98e" = 30L,
    "ssp33" = 23L,
    "bs32" = 65L,
    "ssp43" = 66L,
    "f45" = 67L,
    "t54" = 68L,
    "s54" = 69L,
    "pp54" = 70L,
    "pp54b" = 71L,
    "bs54" = 72L,
    "ss54" = 73L,
    "dp65" = 74L,
    "c65" = 75L,
    "tp64" = 76L,
    "v65r" = 77L,
    "v65" = 78L,
    "dverk65" = 79L,
    "tf65" = 80L,
    "tp75" = 81L,
    "tmy7" = 82L,
    "tmy7s" = 83L,
    "v76r" = 84L,
    "ss76" = 85L,
    "v78" = 86L,
    "dverk78" = 87L,
    "dp85" = 88L,
    "tp86" = 89L,
    "v87e" = 90L,
    "v87r" = 91L,
    "ev87" = 92L,
    "k87" = 93L,
    "f89" = 94L,
    "v89" = 95L,
    "t98a" = 96L,
    "v98r" = 97L,
    "s98" = 98L,
    "f108" = 99L,
    "c108" = 100L,
    "b109" = 101L,
    "s1110a" = 102L,
    "f1210" = 103L,
    "o129" = 104L,
    "f1412" = 105L,
    "lsode" = 106L,
    "bdf" = 107L,
    "rk4s" = 206L,
    "eulers" = 239L,
    "midpoints" = 240L,
    "heuns" = 241L,
    "dop5s" = 210L,
    "dop853s" = 200L,
    "ck54s" = 207L,
    "bs32s" = 265L,
    "vern65s" = 227L,
    "vern76s" = 228L,
    "dop87s" = 229L,
    "f78s" = 205L,
    "ros4s" = 213L,
    "radauiia5s" = 236L,
    "backwardEulers" = 233L,
    "gauss6s" = 234L,
    "sdirk43s" = 238L,
    "iiic6s" = 235L,
    "ros43s" = 231L,
    "ros6s" = 232L,
    "geng5s" = 237L,
    "rk3s" = 243L,
    "rk43s" = 225L,
    "cvodesadj" = 221L,
    "liblsodaadj" = 202L,
    "abs" = 208L,
    "dop54s" = 226L,
    "dp54s" = 226L,
    "vern98s" = 230L,
    "c108s" = 300L,
    "b109s" = 301L,
    "s1110as" = 302L,
    "o129s" = 304L,
    "f45s" = 267L,
    "t54s" = 268L,
    "pp54s" = 270L,
    "pp54bs" = 271L,
    "bs54s" = 272L,
    "ss54s" = 273L,
    "dp65s" = 274L,
    "c65s" = 275L,
    "tp64s" = 276L,
    "v65rs" = 277L,
    "dverk65s" = 279L,
    "tf65s" = 280L,
    "tp75s" = 281L,
    "tmy7sadj" = 283L,
    "tmy7adj" = 282L,
    "v76rs" = 284L,
    "ss76s" = 285L,
    "v78s" = 286L,
    "dverk78s" = 287L,
    "dp85s" = 288L,
    "tp86s" = 289L,
    "v87es" = 290L,
    "v87rs" = 291L,
    "ev87s" = 292L,
    "k87s" = 293L,
    "v89s" = 295L,
    "t98as" = 296L,
    "v98rs" = 297L,
    "s98s" = 298L
  )
  if (is.character(method)) {
    .composite <- rxIsAutoSwitch(method)
    .codes <- ifelse(.composite, NA_integer_, .methodIdx[method])
    .unknown <- is.na(.codes) & !.composite
    if (any(.unknown)) {
      stop("unknown method(s): ", paste(method[.unknown], collapse = ", "), call. = FALSE)
    }
    return(ifelse(.composite, FALSE, .codes %in% .implicitCodes))
  } else {
    method <- as.integer(method)
  }
  method %in% .implicitCodes
}

#' Check whether an ODE solving method is a purely stiff solver
#'
#' Returns `TRUE` for methods that are designed exclusively for stiff systems
#' and will never switch to a non-stiff algorithm.  Solvers like `"lsoda"` and
#' `"liblsoda"` that automatically switch between stiff and non-stiff algorithms
#' return `FALSE`.
#'
#' Stiff-only methods are:
#' `"ros4"` (13), `"iem"` (14), `"cvode"` (21), `"ros43"` (31), `"ros6"` (32),
#' `"backwardEuler"` (33), `"gauss6"` (34), `"iiic6"` (35), `"radauiia5"` (36),
#' `"geng5"` (37), `"sdirk43"` (38), `"bdf"` (107).
#'
#' @param method A character vector of method names or an integerish vector of
#'   method codes (as returned by [odeMethodToInt()]).  Vectorised.
#'
#' @return A logical vector the same length as `method`.  `TRUE` if the
#'   corresponding method is a purely stiff solver.
#'
#' @examples
#' rxIsStiff("bdf")                           # TRUE
#' rxIsStiff("lsoda")                         # FALSE (switches)
#' rxIsStiff("liblsoda")                      # FALSE (switches)
#' rxIsStiff(c("cvode", "dop853", "ros43"))   # TRUE FALSE TRUE
#'
#' @seealso [rxIsNonStiff()], [rxIsImplicit()], [odeMethodToInt()]
#' @export
#' @family Solver options and performance
rxIsStiff <- function(method) {
  .stiffCodes <- c(
    13L,
    14L,
    21L,
    108L,
    112L,
    31L,
    32L,
    33L,
    34L,
    35L,
    36L,
    37L,
    38L,
    107L,
    213L,
    236L,
    233L,
    234L,
    238L,
    235L,
    231L,
    232L,
    237L,
    221L
  )
  .methodIdx <- c(
    "lsoda" = 1L,
    "dop853" = 0L,
    "liblsoda" = 2L,
    "indLin" = 3L,
    "f78" = 5L,
    "rk4" = 6L,
    "ck54" = 7L,
    "ab" = 8L,
    "abm" = 9L,
    "dop5" = 10L,
    "bs" = 11L,
    "ros4" = 13L,
    "iem" = 14L,
    "sem" = 15L,
    "sb3a" = 16L,
    "sb3am4" = 17L,
    "vv" = 18L,
    "mm" = 19L,
    "em" = 20L,
    "cvode" = 21L,
    "trapz" = 22L,
    "ssp3" = 23L,
    "f32" = 24L,
    "rk43" = 25L,
    "dop54" = 26L,
    "vern65" = 27L,
    "vern76" = 28L,
    "dop87" = 29L,
    "vern98" = 30L,
    "ros43" = 31L,
    "ros6" = 32L,
    "ros54p" = 108L,
    "gpuT54" = 110L,
    "gpuVern76" = 111L,
    "gpuRos54p" = 112L,
    "gpuT54+gpuRos54p" = 113L,
    "gpuVern76+gpuRos54p" = 114L,
    "backwardEuler" = 33L,
    "gauss6" = 34L,
    "iiic6" = 35L,
    "radauiia5" = 36L,
    "geng5" = 37L,
    "sdirk43" = 38L,
    "euler" = 39L,
    "midpoint" = 40L,
    "heun" = 41L,
    "ssp22" = 42L,
    "rk3" = 43L,
    "ssp53" = 44L,
    "s4" = 45L,
    "r4" = 46L,
    "ls44" = 47L,
    "ls54" = 48L,
    "ssp54" = 49L,
    "s5" = 50L,
    "rk5" = 51L,
    "c5" = 52L,
    "l5" = 53L,
    "lk5a" = 54L,
    "lk5b" = 55L,
    "b6" = 56L,
    "s7" = 57L,
    "s8_10" = 58L,
    "cv8" = 59L,
    "s8_12" = 60L,
    "s10" = 61L,
    "z10" = 62L,
    "o10" = 63L,
    "h10" = 64L,
    "dp54" = 26L,
    "v65e" = 27L,
    "v76e" = 28L,
    "dp87" = 29L,
    "v98e" = 30L,
    "ssp33" = 23L,
    "bs32" = 65L,
    "ssp43" = 66L,
    "f45" = 67L,
    "t54" = 68L,
    "s54" = 69L,
    "pp54" = 70L,
    "pp54b" = 71L,
    "bs54" = 72L,
    "ss54" = 73L,
    "dp65" = 74L,
    "c65" = 75L,
    "tp64" = 76L,
    "v65r" = 77L,
    "v65" = 78L,
    "dverk65" = 79L,
    "tf65" = 80L,
    "tp75" = 81L,
    "tmy7" = 82L,
    "tmy7s" = 83L,
    "v76r" = 84L,
    "ss76" = 85L,
    "v78" = 86L,
    "dverk78" = 87L,
    "dp85" = 88L,
    "tp86" = 89L,
    "v87e" = 90L,
    "v87r" = 91L,
    "ev87" = 92L,
    "k87" = 93L,
    "f89" = 94L,
    "v89" = 95L,
    "t98a" = 96L,
    "v98r" = 97L,
    "s98" = 98L,
    "f108" = 99L,
    "c108" = 100L,
    "b109" = 101L,
    "s1110a" = 102L,
    "f1210" = 103L,
    "o129" = 104L,
    "f1412" = 105L,
    "lsode" = 106L,
    "bdf" = 107L,
    "rk4s" = 206L,
    "eulers" = 239L,
    "midpoints" = 240L,
    "heuns" = 241L,
    "dop5s" = 210L,
    "dop853s" = 200L,
    "ck54s" = 207L,
    "bs32s" = 265L,
    "vern65s" = 227L,
    "vern76s" = 228L,
    "dop87s" = 229L,
    "f78s" = 205L,
    "ros4s" = 213L,
    "radauiia5s" = 236L,
    "backwardEulers" = 233L,
    "gauss6s" = 234L,
    "sdirk43s" = 238L,
    "iiic6s" = 235L,
    "ros43s" = 231L,
    "ros6s" = 232L,
    "geng5s" = 237L,
    "rk3s" = 243L,
    "rk43s" = 225L,
    "cvodesadj" = 221L,
    "liblsodaadj" = 202L,
    "abs" = 208L,
    "dop54s" = 226L,
    "dp54s" = 226L,
    "vern98s" = 230L,
    "c108s" = 300L,
    "b109s" = 301L,
    "s1110as" = 302L,
    "o129s" = 304L,
    "f45s" = 267L,
    "t54s" = 268L,
    "pp54s" = 270L,
    "pp54bs" = 271L,
    "bs54s" = 272L,
    "ss54s" = 273L,
    "dp65s" = 274L,
    "c65s" = 275L,
    "tp64s" = 276L,
    "v65rs" = 277L,
    "dverk65s" = 279L,
    "tf65s" = 280L,
    "tp75s" = 281L,
    "tmy7sadj" = 283L,
    "tmy7adj" = 282L,
    "v76rs" = 284L,
    "ss76s" = 285L,
    "v78s" = 286L,
    "dverk78s" = 287L,
    "dp85s" = 288L,
    "tp86s" = 289L,
    "v87es" = 290L,
    "v87rs" = 291L,
    "ev87s" = 292L,
    "k87s" = 293L,
    "v89s" = 295L,
    "t98as" = 296L,
    "v98rs" = 297L,
    "s98s" = 298L
  )
  if (is.character(method)) {
    .composite <- rxIsAutoSwitch(method)
    .codes <- ifelse(.composite, NA_integer_, .methodIdx[method])
    .unknown <- is.na(.codes) & !.composite
    if (any(.unknown)) {
      stop("unknown method(s): ", paste(method[.unknown], collapse = ", "), call. = FALSE)
    }
    return(ifelse(.composite, FALSE, .codes %in% .stiffCodes))
  } else {
    method <- as.integer(method)
  }
  method %in% .stiffCodes
}

#' Check whether an ODE solving method is a purely non-stiff solver
#'
#' Returns `TRUE` for methods that are designed exclusively for non-stiff
#' systems.  Solvers like `"lsoda"` and `"liblsoda"` that automatically switch
#' between stiff and non-stiff algorithms return `FALSE`, as do all stiff-only
#' methods.
#'
#' Switchers (`"lsoda"` = 1, `"liblsoda"` = 2) and the inductive linearisation
#' solver (`"indLin"` = 3) are excluded from both [rxIsStiff()] and
#' `rxIsNonStiff()`.
#'
#' @param method A character vector of method names or an integerish vector of
#'   method codes (as returned by [odeMethodToInt()]).  Vectorised.
#'
#' @return A logical vector the same length as `method`.  `TRUE` if the
#'   corresponding method is a purely non-stiff solver.
#'
#' @examples
#' rxIsNonStiff("dop853")                        # TRUE
#' rxIsNonStiff("lsoda")                         # FALSE (switches)
#' rxIsNonStiff("bdf")                           # FALSE (stiff-only)
#' rxIsNonStiff(c("lsode", "cvode", "bs32"))     # TRUE FALSE TRUE
#'
#' @seealso [rxIsStiff()], [rxIsImplicit()], [odeMethodToInt()]
#' @export
#' @family Solver options and performance
rxIsNonStiff <- function(method) {
  .switcherCodes <- c(1L, 2L, 3L, 113L, 114L)
  .stiffCodes <- c(
    13L,
    14L,
    21L,
    108L,
    112L,
    31L,
    32L,
    33L,
    34L,
    35L,
    36L,
    37L,
    38L,
    107L,
    213L,
    236L,
    233L,
    234L,
    238L,
    235L,
    231L,
    232L,
    237L,
    221L
  )
  .methodIdx <- c(
    "lsoda" = 1L,
    "dop853" = 0L,
    "liblsoda" = 2L,
    "indLin" = 3L,
    "f78" = 5L,
    "rk4" = 6L,
    "ck54" = 7L,
    "ab" = 8L,
    "abm" = 9L,
    "dop5" = 10L,
    "bs" = 11L,
    "ros4" = 13L,
    "iem" = 14L,
    "sem" = 15L,
    "sb3a" = 16L,
    "sb3am4" = 17L,
    "vv" = 18L,
    "mm" = 19L,
    "em" = 20L,
    "cvode" = 21L,
    "trapz" = 22L,
    "ssp3" = 23L,
    "f32" = 24L,
    "rk43" = 25L,
    "dop54" = 26L,
    "vern65" = 27L,
    "vern76" = 28L,
    "dop87" = 29L,
    "vern98" = 30L,
    "ros43" = 31L,
    "ros6" = 32L,
    "ros54p" = 108L,
    "gpuT54" = 110L,
    "gpuVern76" = 111L,
    "gpuRos54p" = 112L,
    "gpuT54+gpuRos54p" = 113L,
    "gpuVern76+gpuRos54p" = 114L,
    "backwardEuler" = 33L,
    "gauss6" = 34L,
    "iiic6" = 35L,
    "radauiia5" = 36L,
    "geng5" = 37L,
    "sdirk43" = 38L,
    "euler" = 39L,
    "midpoint" = 40L,
    "heun" = 41L,
    "ssp22" = 42L,
    "rk3" = 43L,
    "ssp53" = 44L,
    "s4" = 45L,
    "r4" = 46L,
    "ls44" = 47L,
    "ls54" = 48L,
    "ssp54" = 49L,
    "s5" = 50L,
    "rk5" = 51L,
    "c5" = 52L,
    "l5" = 53L,
    "lk5a" = 54L,
    "lk5b" = 55L,
    "b6" = 56L,
    "s7" = 57L,
    "s8_10" = 58L,
    "cv8" = 59L,
    "s8_12" = 60L,
    "s10" = 61L,
    "z10" = 62L,
    "o10" = 63L,
    "h10" = 64L,
    "dp54" = 26L,
    "v65e" = 27L,
    "v76e" = 28L,
    "dp87" = 29L,
    "v98e" = 30L,
    "ssp33" = 23L,
    "bs32" = 65L,
    "ssp43" = 66L,
    "f45" = 67L,
    "t54" = 68L,
    "s54" = 69L,
    "pp54" = 70L,
    "pp54b" = 71L,
    "bs54" = 72L,
    "ss54" = 73L,
    "dp65" = 74L,
    "c65" = 75L,
    "tp64" = 76L,
    "v65r" = 77L,
    "v65" = 78L,
    "dverk65" = 79L,
    "tf65" = 80L,
    "tp75" = 81L,
    "tmy7" = 82L,
    "tmy7s" = 83L,
    "v76r" = 84L,
    "ss76" = 85L,
    "v78" = 86L,
    "dverk78" = 87L,
    "dp85" = 88L,
    "tp86" = 89L,
    "v87e" = 90L,
    "v87r" = 91L,
    "ev87" = 92L,
    "k87" = 93L,
    "f89" = 94L,
    "v89" = 95L,
    "t98a" = 96L,
    "v98r" = 97L,
    "s98" = 98L,
    "f108" = 99L,
    "c108" = 100L,
    "b109" = 101L,
    "s1110a" = 102L,
    "f1210" = 103L,
    "o129" = 104L,
    "f1412" = 105L,
    "lsode" = 106L,
    "bdf" = 107L,
    "rk4s" = 206L,
    "eulers" = 239L,
    "midpoints" = 240L,
    "heuns" = 241L,
    "dop5s" = 210L,
    "dop853s" = 200L,
    "ck54s" = 207L,
    "bs32s" = 265L,
    "vern65s" = 227L,
    "vern76s" = 228L,
    "dop87s" = 229L,
    "f78s" = 205L,
    "ros4s" = 213L,
    "radauiia5s" = 236L,
    "backwardEulers" = 233L,
    "gauss6s" = 234L,
    "sdirk43s" = 238L,
    "iiic6s" = 235L,
    "ros43s" = 231L,
    "ros6s" = 232L,
    "geng5s" = 237L,
    "rk3s" = 243L,
    "rk43s" = 225L,
    "cvodesadj" = 221L,
    "liblsodaadj" = 202L,
    "abs" = 208L,
    "dop54s" = 226L,
    "dp54s" = 226L,
    "vern98s" = 230L,
    "c108s" = 300L,
    "b109s" = 301L,
    "s1110as" = 302L,
    "o129s" = 304L,
    "f45s" = 267L,
    "t54s" = 268L,
    "pp54s" = 270L,
    "pp54bs" = 271L,
    "bs54s" = 272L,
    "ss54s" = 273L,
    "dp65s" = 274L,
    "c65s" = 275L,
    "tp64s" = 276L,
    "v65rs" = 277L,
    "dverk65s" = 279L,
    "tf65s" = 280L,
    "tp75s" = 281L,
    "tmy7sadj" = 283L,
    "tmy7adj" = 282L,
    "v76rs" = 284L,
    "ss76s" = 285L,
    "v78s" = 286L,
    "dverk78s" = 287L,
    "dp85s" = 288L,
    "tp86s" = 289L,
    "v87es" = 290L,
    "v87rs" = 291L,
    "ev87s" = 292L,
    "k87s" = 293L,
    "v89s" = 295L,
    "t98as" = 296L,
    "v98rs" = 297L,
    "s98s" = 298L
  )
  if (is.character(method)) {
    .composite <- rxIsAutoSwitch(method)
    .codes <- ifelse(.composite, NA_integer_, .methodIdx[method])
    .unknown <- is.na(.codes) & !.composite
    if (any(.unknown)) {
      stop("unknown method(s): ", paste(method[.unknown], collapse = ", "), call. = FALSE)
    }
    return(ifelse(.composite, FALSE, !.codes %in% c(.switcherCodes, .stiffCodes)))
  } else {
    method <- as.integer(method)
  }
  !method %in% c(.switcherCodes, .stiffCodes)
}

#' Check whether an ODE solving method supports dense output
#'
#' Dense output (continuous interpolation) allows the solver to reconstruct
#' the solution at any point within a completed step without extra function
#' evaluations.  This lets the solver take large internal steps that span many
#' requested output times, then interpolate cheaply -- improving both speed and
#' accuracy on densely sampled grids.
#'
#' Dense-capable single methods are:
#' `"dop853"` (0), `"liblsoda"` (2), `"dop5"` (10), `"bs"` (11), `"ros4"` (13),
#' `"cvode"` (21).
#'
#' For composite AutoSwitch methods (e.g. `"dop5+ros4"`), `TRUE` is returned
#' only when **both** the primary and stiff secondary are dense-capable.
#' `"ros4"` is the only stiff method with dense support, so the valid dense
#' composites are `"dop853+ros4"`, `"dop5+ros4"`, and `"bs+ros4"`.
#'
#' @param method A character vector of method names or an integerish vector of
#'   method codes (as returned by [odeMethodToInt()]).  Vectorised.
#'
#' @return A logical vector the same length as `method`.  `TRUE` if the
#'   corresponding method supports dense output.
#'
#' @examples
#' rxIsDense("dop853")                       # TRUE
#' rxIsDense("ros4")                         # TRUE
#' rxIsDense("liblsoda")                     # TRUE
#' rxIsDense("lsoda")                        # FALSE
#' rxIsDense(c("dop5", "bs", "cvode"))       # TRUE TRUE TRUE
#' rxIsDense("dop5+ros4")                    # TRUE  (both dense)
#' rxIsDense("dop5+ros43")                   # FALSE (ros43 not dense)
#'
#' @seealso [rxIsStiff()], [rxIsNonStiff()], [odeMethodToInt()]
#' @export
#' @family Solver options and performance
rxIsDense <- function(method) {
  .denseCodes <- c(0L, 2L, 10L, 11L, 13L, 21L)
  # ros4 is the only dense stiff secondary of a composite
  .denseStiff <- 13L
  .methodIdx <- c(
    "lsoda" = 1L,
    "dop853" = 0L,
    "liblsoda" = 2L,
    "indLin" = 3L,
    "f78" = 5L,
    "rk4" = 6L,
    "ck54" = 7L,
    "ab" = 8L,
    "abm" = 9L,
    "dop5" = 10L,
    "bs" = 11L,
    "ros4" = 13L,
    "iem" = 14L,
    "sem" = 15L,
    "sb3a" = 16L,
    "sb3am4" = 17L,
    "vv" = 18L,
    "mm" = 19L,
    "em" = 20L,
    "cvode" = 21L,
    "trapz" = 22L,
    "ssp3" = 23L,
    "f32" = 24L,
    "rk43" = 25L,
    "dop54" = 26L,
    "vern65" = 27L,
    "vern76" = 28L,
    "dop87" = 29L,
    "vern98" = 30L,
    "ros43" = 31L,
    "ros6" = 32L,
    "ros54p" = 108L,
    "gpuT54" = 110L,
    "gpuVern76" = 111L,
    "gpuRos54p" = 112L,
    "gpuT54+gpuRos54p" = 113L,
    "gpuVern76+gpuRos54p" = 114L,
    "backwardEuler" = 33L,
    "gauss6" = 34L,
    "iiic6" = 35L,
    "radauiia5" = 36L,
    "geng5" = 37L,
    "sdirk43" = 38L,
    "euler" = 39L,
    "midpoint" = 40L,
    "heun" = 41L,
    "ssp22" = 42L,
    "rk3" = 43L,
    "ssp53" = 44L,
    "s4" = 45L,
    "r4" = 46L,
    "ls44" = 47L,
    "ls54" = 48L,
    "ssp54" = 49L,
    "s5" = 50L,
    "rk5" = 51L,
    "c5" = 52L,
    "l5" = 53L,
    "lk5a" = 54L,
    "lk5b" = 55L,
    "b6" = 56L,
    "s7" = 57L,
    "s8_10" = 58L,
    "cv8" = 59L,
    "s8_12" = 60L,
    "s10" = 61L,
    "z10" = 62L,
    "o10" = 63L,
    "h10" = 64L,
    "dp54" = 26L,
    "v65e" = 27L,
    "v76e" = 28L,
    "dp87" = 29L,
    "v98e" = 30L,
    "ssp33" = 23L,
    "bs32" = 65L,
    "ssp43" = 66L,
    "f45" = 67L,
    "t54" = 68L,
    "s54" = 69L,
    "pp54" = 70L,
    "pp54b" = 71L,
    "bs54" = 72L,
    "ss54" = 73L,
    "dp65" = 74L,
    "c65" = 75L,
    "tp64" = 76L,
    "v65r" = 77L,
    "v65" = 78L,
    "dverk65" = 79L,
    "tf65" = 80L,
    "tp75" = 81L,
    "tmy7" = 82L,
    "tmy7s" = 83L,
    "v76r" = 84L,
    "ss76" = 85L,
    "v78" = 86L,
    "dverk78" = 87L,
    "dp85" = 88L,
    "tp86" = 89L,
    "v87e" = 90L,
    "v87r" = 91L,
    "ev87" = 92L,
    "k87" = 93L,
    "f89" = 94L,
    "v89" = 95L,
    "t98a" = 96L,
    "v98r" = 97L,
    "s98" = 98L,
    "f108" = 99L,
    "c108" = 100L,
    "b109" = 101L,
    "s1110a" = 102L,
    "f1210" = 103L,
    "o129" = 104L,
    "f1412" = 105L,
    "lsode" = 106L,
    "bdf" = 107L,
    "rk4s" = 206L,
    "eulers" = 239L,
    "midpoints" = 240L,
    "heuns" = 241L,
    "dop5s" = 210L,
    "dop853s" = 200L,
    "ck54s" = 207L,
    "bs32s" = 265L,
    "vern65s" = 227L,
    "vern76s" = 228L,
    "dop87s" = 229L,
    "f78s" = 205L,
    "ros4s" = 213L,
    "radauiia5s" = 236L,
    "backwardEulers" = 233L,
    "gauss6s" = 234L,
    "sdirk43s" = 238L,
    "iiic6s" = 235L,
    "ros43s" = 231L,
    "ros6s" = 232L,
    "geng5s" = 237L,
    "rk3s" = 243L,
    "rk43s" = 225L,
    "cvodesadj" = 221L,
    "liblsodaadj" = 202L,
    "abs" = 208L,
    "dop54s" = 226L,
    "dp54s" = 226L,
    "vern98s" = 230L,
    "c108s" = 300L,
    "b109s" = 301L,
    "s1110as" = 302L,
    "o129s" = 304L,
    "f45s" = 267L,
    "t54s" = 268L,
    "pp54s" = 270L,
    "pp54bs" = 271L,
    "bs54s" = 272L,
    "ss54s" = 273L,
    "dp65s" = 274L,
    "c65s" = 275L,
    "tp64s" = 276L,
    "v65rs" = 277L,
    "dverk65s" = 279L,
    "tf65s" = 280L,
    "tp75s" = 281L,
    "tmy7sadj" = 283L,
    "tmy7adj" = 282L,
    "v76rs" = 284L,
    "ss76s" = 285L,
    "v78s" = 286L,
    "dverk78s" = 287L,
    "dp85s" = 288L,
    "tp86s" = 289L,
    "v87es" = 290L,
    "v87rs" = 291L,
    "ev87s" = 292L,
    "k87s" = 293L,
    "v89s" = 295L,
    "t98as" = 296L,
    "v98rs" = 297L,
    "s98s" = 298L
  )
  if (is.character(method)) {
    .composite <- rxIsAutoSwitch(method)
    .codes <- ifelse(.composite, NA_integer_, .methodIdx[method])
    .unknown <- is.na(.codes) & !.composite
    if (any(.unknown)) {
      stop("unknown method(s): ", paste(method[.unknown], collapse = ", "), call. = FALSE)
    }
    .isDense <- ifelse(.composite, FALSE, .codes %in% .denseCodes)
    if (any(.composite)) {
      .isDense[.composite] <- vapply(
        method[.composite],
        function(.m) {
          .parts <- .parseAutoSwitchMethod(.m)
          !is.null(.parts) &&
            as.integer(.parts["primary"]) %in% .denseCodes &&
            as.integer(.parts["stiff"]) %in% .denseStiff
        },
        logical(1)
      )
    }
    return(.isDense)
  } else {
    method <- as.integer(method)
  }
  method %in% .denseCodes
}

#' Check whether an ODE method code is thread-safe for parallel solving
#'
#' Deliberately stricter than the C gate `solveMethodThreadSafe()`
#' (`src/rxData.cpp`), which excludes only the non-reentrant Fortran COMMON
#' block solvers `lsoda` (1), `lsode` (106) and `bdf` (107).  This predicate
#' additionally lists `liblsoda` (2), which IS thread safe in C.
#'
#' The extra entries are unreachable rather than wrong: the only caller is
#' `.parseAutoSwitchMethod()`, and `lsoda`/`liblsoda` are switchers that
#' [rxIsStiff()] and [rxIsNonStiff()] both return `FALSE` for, so a composite
#' naming either is rejected as "must be a non-stiff method" / "must be a stiff
#' method" before it gets here.  Only 106 and 107 are load bearing.  Left as is
#' so the two predicates keep the same shape; do not "fix" the divergence by
#' dropping 2L without checking every caller, since widening this predicate
#' would admit composites the C AutoSwitch driver does not implement.
#'
#' @param code Integer method code as returned by [odeMethodToInt()].
#' @return `TRUE` if safe to use in parallel OpenMP loops.
#' @noRd
.rxIsThreadSafeMethod <- function(code) {
  code <- as.integer(code)
  !(code %in% c(1L, 2L, 106L, 107L))
}

#' Parse a composite AutoSwitch method string of the form "primary+stiff"
#'
#' @param method Character scalar like `"dop853+ros43"`.
#' @return Named integer vector `c(primary=..., stiff=...)` or `NULL` if not composite.
#' @noRd
.parseAutoSwitchMethod <- function(method) {
  if (!grepl("+", method, fixed = TRUE)) {
    return(NULL)
  }
  .parts <- trimws(strsplit(method, "+", fixed = TRUE)[[1]])
  if (length(.parts) != 2L) {
    stop("AutoSwitch method must be 'primary+stiff', got: '", method, "'", call. = FALSE)
  }
  .code1 <- tryCatch(odeMethodToInt(.parts[1]), error = function(e) {
    stop("AutoSwitch: unknown primary method '", .parts[1], "'", call. = FALSE)
  })
  .code2 <- tryCatch(odeMethodToInt(.parts[2]), error = function(e) {
    stop("AutoSwitch: unknown stiff method '", .parts[2], "'", call. = FALSE)
  })
  if (!rxIsNonStiff(.code1)) {
    stop("AutoSwitch primary '", .parts[1], "' must be a non-stiff method", call. = FALSE)
  }
  if (!.rxIsThreadSafeMethod(.code1)) {
    stop("AutoSwitch primary '", .parts[1], "' is not thread-safe", call. = FALSE)
  }
  if (!rxIsStiff(.code2)) {
    stop("AutoSwitch stiff secondary '", .parts[2], "' must be a stiff method", call. = FALSE)
  }
  if (!.rxIsThreadSafeMethod(.code2)) {
    stop("AutoSwitch stiff secondary '", .parts[2], "' is not thread-safe", call. = FALSE)
  }
  if (.code2 == 21L) {
    stop("AutoSwitch: CVODE ('cvode') as stiff secondary is not yet supported in composite methods", call. = FALSE)
  }
  c(primary = as.integer(.code1), stiff = as.integer(.code2))
}

#' Check whether an ODE method string is an AutoSwitch composite pair
#'
#' Returns `TRUE` for strings containing `"+"`, such as `"dop853+ros43"`.
#'
#' @param method Character vector of method names.
#' @return Logical vector the same length as `method`.
#'
#' @examples
#' rxIsAutoSwitch("dop853+ros43")  # TRUE
#' rxIsAutoSwitch("dop853")        # FALSE
#' rxIsAutoSwitch(c("dop853+ros43", "liblsoda"))  # TRUE FALSE
#'
#' @seealso [odeMethodToInt()], [rxIsNonStiff()], [rxIsStiff()]
#' @export
#' @family Solver options and performance
rxIsAutoSwitch <- function(method) {
  if (is.character(method)) {
    ## the GPU composites are single methods (they switch on the device)
    return(grepl("+", method, fixed = TRUE) & !(method %in% .rxGpuSolveComposites))
  }
  rep(FALSE, length(method))
}

#' This updates the tolerances based on the sensitivity equations
#'
#' This assumes the normal ODE equations are the first equations and
#' the ODE is expanded by the forward sensitivities or other type of
#' sensitivity (like adjoint)
#'
#' @param rxControl Input list or rxControl type of list
#' @param sensCmt Number of sensitivity compartments
#' @param ncmt Number of compartments
#' @return Updated rxControl where `$atol`, `$rtol`, `$ssAtol`
#'   `$ssRtol` are updated with different sensitivities for the normal
#'   ODEs (first) and a different sensitivity for the larger
#'   compartments (sensitivities).
#' @author Matthew L. Fidler
#' @export
#' @examples
#'
#' tmp <- rxControl()
#'
#' tmp2 <- rxControlUpdateSens(tmp, 3, 6)
#'
#' tmp2$atol
#' tmp2$rtol
#' tmp2$ssAtol
#' tmp2$ssRtol
#' @family Sensitivities
rxControlUpdateSens <- function(rxControl, sensCmt = NULL, ncmt = NULL) {
  checkmate::assertIntegerish(sensCmt, lower = 1, len = 1)
  checkmate::assertIntegerish(ncmt, lower = 2, len = 1)
  if (sensCmt >= ncmt) {
    stop("'sensCmt' must be lower than the number of compartments 'ncmt'", call. = FALSE)
  }
  if (is.list(rxControl) && !inherits(rxControl, "rxControl")) {
    rxControl <- do.call(rxode2::rxControl, rxControl)
  }
  if (!inherits(rxControl, "rxControl")) {
    stop("'rxControl' must be a rxode2 control options list", call. = FALSE)
  }
  rxControl$atol <- c(rep(rxControl$atol[1], ncmt - sensCmt), rep(rxControl$atolSens, sensCmt))
  rxControl$rtol <- c(rep(rxControl$rtol[1], ncmt - sensCmt), rep(rxControl$rtolSens, sensCmt))
  rxControl$ssAtol <- c(rep(rxControl$ssAtol[1], ncmt - sensCmt), rep(rxControl$ssAtolSens, sensCmt))
  rxControl$ssRtol <- c(rep(rxControl$ssRtol[1], ncmt - sensCmt), rep(rxControl$ssRtolSens, sensCmt))
  rxControl
}


#' rxUiDeparse.rxControl(rxControl(covsInterpolation="linear", method="dop853",
#'  naInterpolation="nocb", keepInterpolation="nocb", sigmaXform="variance",
#'  omegaXform="variance", returnType="data.frame", sumType="fsum", prodType="logify"),
#' "ctl")

#' @rdname rxUiDeparse
#' @export
rxUiDeparse.rxControl <- function(object, var) {
  .ret <- rxControl()

  .w <- which(vapply(
    names(.ret),
    function(x) {
      if (is.integer(.ret[[x]]) && is.integer(object[[x]])) {
        .ret[[x]] != object[[x]]
      } else {
        !identical(.ret[[x]], object[[x]])
      }
    },
    logical(1)
  ))

  .retD <- vapply(
    names(.ret)[.w],
    function(x) {
      if (x == "covsInterpolation") {
        .covsInterpolation <- c("linear" = 0L, "locf" = 1L, "nocb" = 2L, "midpoint" = 3L, "spline" = 4L, "pchip" = 5L)
        paste0(x, " =", deparse1(names(.covsInterpolation)[which(object[[x]] == .covsInterpolation)]))
      } else if (x == "method") {
        .methodIdx <- c(
          "lsoda" = 1L,
          "dop853" = 0L,
          "liblsoda" = 2L,
          "indLin" = 3L,
          "f78" = 5L,
          "rk4" = 6L,
          "ros4" = 13L,
          "iem" = 14L,
          "trapz" = 22L,
          "ssp3" = 23L,
          "f32" = 24L,
          "rk43" = 25L,
          "dop54" = 26L,
          "vern65" = 27L,
          "vern76" = 28L,
          "dop87" = 29L,
          "vern98" = 30L,
          "ros43" = 31L,
          "ros6" = 32L,
          "ros54p" = 108L,
          "gpuT54" = 110L,
          "gpuVern76" = 111L,
          "gpuRos54p" = 112L,
          "gpuT54+gpuRos54p" = 113L,
          "gpuVern76+gpuRos54p" = 114L,
          "backwardEuler" = 33L,
          "gauss6" = 34L,
          "iiic6" = 35L,
          "radauiia5" = 36L,
          "geng5" = 37L,
          "sdirk43" = 38L
        )
        paste0(x, " =", deparse1(names(.methodIdx)[which(object[[x]] == .methodIdx)]))
      } else if (x == "naInterpolation") {
        .naInterpolation <- c("locf" = 1L, "nocb" = 0L)
        paste0(x, " =", deparse1(names(.naInterpolation)[which(object[[x]] == .naInterpolation)]))
      } else if (x == "keepInterpolation") {
        .keepInterpolation <- c("locf" = 1L, "nocb" = 0L, "na" = 2L)
        paste0(x, " =", deparse1(names(.keepInterpolation)[which(object[[x]] == .keepInterpolation)]))
      } else if (x %in% c("sigmaXform", "omegaXform")) {
        .sigmaXform <- c(
          "variance" = 6L,
          "log" = 5L,
          "identity" = 4L,
          "nlmixrSqrt" = 1L,
          "nlmixrLog" = 2L,
          "nlmixrIdentity" = 3L
        )
        paste0(x, " =", deparse1(names(.sigmaXform)[which(object[[x]] == .sigmaXform)]))
      } else if (x == "returnType") {
        .matrixIdx <- c(
          "rxSolve" = 0L,
          "matrix" = 1L,
          "data.frame" = 2L,
          "data.frame.TBS" = 3L,
          "data.table" = 4L,
          "tbl" = 5L,
          "tibble" = 5L
        )
        paste0(x, " =", deparse1(names(.matrixIdx)[which(object[[x]] == .matrixIdx)]))
      } else if (x == "sumType") {
        .sum <- c("pairwise" = 1L, "fsum" = 2L, "kahan" = 3L, "neumaier" = 4L, "c" = 5L)
        paste0(x, " = ", deparse1(names(.sum)[which(object[[x]] == .sum)]))
      } else if (x == "prodType") {
        .prod <- c("long double" = 1L, "double" = 1L, "logify" = 1L)
        paste0(x, " = ", deparse1(names(.prod)[which(object[[x]] == .prod)]))
      } else if (x == "naTimeHandle") {
        .naTimeHandle <- c("ignore" = 1L, "warn" = 2L, "error" = 3L)
        paste0(x, " = ", deparse1(names(.naTimeHandle)[which(object[[x]] == .naTimeHandle)]))
      } else {
        paste0(x, "=", deparse1(object[[x]]))
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
  str2lang(paste(var, " <- rxControl(", paste(.retD, collapse = ","), ")"))
}

#' Test-only accessor for the linCmt() sensitivity control values
#'
#' Returns `sensType`/`sensH` as they landed in the C-level `rx_solve` struct
#' after the last solve, so a test can confirm `linCmtSensH` was read from its
#' own `rxControl` slot instead of `linCmtSensType`'s (nlmixr2/rxode2#1276).
#'
#' @return A list with `sensType` and `sensH`
#' @noRd
.rxLinCmtSensDebug <- function() {
  rxLinCmtSensDebug_()
}

#' Set the smallest system dop853 forms its stages for two elements a pass
#'
#' Returns the previous value.  Internal: the test that compares the paired
#' stage updates with the plain loop forces the plain one with it.
#' @param n smallest number of states taken two elements a pass
#' @noRd
.rxDop853PairsMin <- function(n) {
  .Call(`_rxode2_dop853PairsMin`, as.integer(n))
}
