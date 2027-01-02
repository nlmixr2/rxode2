# rxode2 (development version)

## Bug fixes

- `method = "cvodesadj"` and `"abs"` now refuse a model with eta tangent states (`rx_as_*`) and an eta in
  `alag()`, `f()`, `rate()` or `dur()`: they have no jump for those tangents and returned wrong gradients (an eta only in `rate()` / `dur()`: only for a
  subject with a modeled infusion).

- A model with a condition such as `ifelse(sin(2*pi*(t - exp(tlag))/24) > 0, ...)` is no longer refused with "the
  model's pruned sensitivities were built for other modeled ...", which stopped an `nlmixr2` fit of it: the
  comparison of its expressions failed where the condition overflows at one of the numbers it tries.

- `liblsodaadj`: with the adjoints of the Hessian rows formed as combinations of the log-determinant's
  (`rxode2AdjXComb()`, as `nlmixr2est` asks for in the gradient of `est = "laplace"`), the parameter sums of a
  steady-state dose (`ss = 1`, `ss = 2`, boluses and infusions) left out what the contracted state adds to these
  adjoints within the dosing interval.  `nlmixr2est` noticed the difference and used the forward gradient.

- `method = "cvodesadj"` now gives the terms of a dose that `alag()` moves as
  `liblsodaadj` does.  The columns of the parameters were wrong, without a
  message, when `f()` read `t` or a covariate (the amount landed moves with the
  lag), when `alag()` read a covariate (its derivative is now taken where the
  solve read it), and for the `f()`, `rate()` and `dur()` of an infusion, which
  are now differentiated at the time the solve read them.  A lagged dose that
  lands where `f()` is not smooth in time is now declined.  An infusion reads
  `f()` at its data time unless it has a fixed duration: where it lands is then
  no reason to decline, and dose times that its `f()` reads there (`tafd()`,
  ...) move with their lags.  An `f()` of 0 keeps its column for a data rate or
  duration.  Doses that reach a `delay()` together keep their own `alag()`
  derivative.  An infusion whose stop lands before its start (`alag()` read
  with other covariates at the two records) is declined.

- `method = "cvodesadj"` no longer takes a term of a dose that the solve did not
  apply (a lagged dose that a reset cancels), and ends at a reset a modeled
  `rate()` / `dur()` infusion that was running.  The stop of a cancelled one no
  longer closes a later infusion.  The columns after the reset were wrong,
  without a message.

- `method = "cvodesadj"` no longer reads a modeled infusion's `rate()`, `dur()`
  or `f()` forcing beyond the infusion's stop in the backward pass, which now
  ends a piece and restarts at each start and stop.  The sensitivities were less
  accurate than the tolerances asked for, by how much depending on the
  solver's steps (#3274).

- `rxSolveAdjoint()` differentiates `f()` and `alag()` at every dose of an
  `addl` record, not only at the first.

- `rxSolveAdjoint()` no longer returns 0 for the sensitivity to an `alag()`
  parameter when the arrival time is within round-off of a point of its grid (a
  dose at 0 with `alag = 3 * 0.1`), and reads the model just before an arrival
  there and not `denseBy` earlier (#3269).

- The shared-expression writer of the sensitivity equations keeps
  `log1pexp()` and `log1p()` when the model writes the 1 as `1.0`; it wrote
  the naive `log(1.0 + exp(x))`, which is 0 for a very negative `x` and `Inf`
  for a large one.

- `dop853`, `lsoda`, `bdf`, `lsode`, the steady-state search and the `dop853s`, `ros4s`, `radauiia5s` methods
  now use the loosened tolerance of a subject (`tolFactor`).  They read the tolerance of the solve, so solving a
  failed subject again with a looser one (as `nlmixr2est` does) gave exactly the same solve.  Solves without a
  loosened subject are unchanged.
- `ss = 2` no longer counts the amount of a compartment turned off by
  `evid = 2` twice (#3108).

- `liblsoda` (the default), `lsoda`, `bdf`, `liblsodaadj` and `dense = TRUE` no
  longer step over a covariate that changes between records. A short change (an
  infusion rate given as a covariate, a dialysis flag, a weight followed closely
  by another record) was missed or taken from the next record. These solvers now
  stop where a covariate changes course, and restart after a jump, as at a dose
  (`liblsoda` then starts with 0.03 of its last step, so that the errors of many
  restarts do not add up).
  Solutions of models with such covariates change within the tolerances or, where
  a change was missed, by the size of that error. With a `"linear"` covariate
  that changes at every record a `liblsoda` solve takes about 35% more instructions.
  Only covariates that `d/dt()`, `rate()`, `dur()`, `f()` or `past()` read,
  directly or through other variables and `if` blocks, stop the solver; one used
  only in the output does not.  A covariate resampled from another subject also
  stops the lsoda family at that subject's data times.
  With `dense = TRUE`, a subject with such a change is solved record to record.
  Where a ramp (`"linear"`, spline) starts, these solvers also stop in the middle
  of its first interval.  A change at the last data time is found too, as the
  solve goes past it to a lagged dose.
- With `delay()`, the default solver and `dop853`, `dop5`, `bs` and `ros4` now keep
  the history up to an `evid = 3` reset (#3262).

## Deprecations

- The whole steady-state cycle now reads the covariates of the dose's own
  record, also `cmt(0)` at that record. Before, `cmt(0)` read them as the
  record before left them, and a record at the dose's time with another value
  could supply part of a steady-state infusion. An `evid_()` pushed dose,
  which has no record, reads the values at its own time for the whole cycle.

- The discrete adjoint of a model with ODE states beside `linCmt()` returns the
  sensitivities of the ODE states; before it returned zeros (or garbage) without a
  message, because the `linCmt()` compartments were counted as states of the ODE
  system.  An ODE system that reads `linCmt()`, and (with the one-step methods) a
  steady-state dose into a `linCmt()` compartment, stop with an error.
- `rxSymInvCholCreate()`, `rxSymInvChol()`, `rxSymInvCholN()` and `rxBlockZeros()` (the Omega^-1 handle,
  its `rxSymInvCholEnv` class and the C entries `_rxode2_rxSymInvChol` and `_rxode2_rxSymInvCholEnvCalculate`)
  are deprecated and warn once per session when called directly (calls from nlmixr2est stay silent,
  so a released nlmixr2est fit does not warn).  nlmixr2est builds its own omega parameter map; the released
  nlmixr2est still calls these, so they are removed after the next nlmixr2est release.  `rxInv()` stays.

## Sensitivity models

- `calcSens` no longer reads `podo0()` without a compartment as the last
  compartment's `podo0()`, which changed the prediction (#3131).
- A line assigning `m` before `mtime(m) <- expr` no longer follows it in a
  generated model and moves the model time.
- `rxOptExpr()` writes `if`/`else` and `while` as blocks (before, `rxode2()` could
  not read the result, #3133) and reads models with `mtime()`.  In a model with
  blocks only what reads unchanging values is shared.
- `rxOptExpr()` no longer gives a repeated `d/dt()` read a temporary that cannot
  be parsed.
- The adjoint builds differentiate through a variable that `lag()` reads, also in
  an initial condition; before, the derivative was 0 or wrong without a message,
  or the call failed (#3223).
- Third-order sensitivities of a right-hand side using `dosenum()`, `podo()` or
  `dose()` with an estimated `alag()` stop with a message instead of returning
  wrong numbers (#3225).

## Internal

- `rxSolve()` no longer hashes a whole character `cmt` column when one of its
  first 2048 records names a compartment.

- `rxMemoryEstimate()` summarizes a data set's observations and doses from its
  id and `evid` columns rather than copying every column into a data.table.

- `convertId_()` finds a repeated integer id with a hash rather than a
  red-black tree, so finding a data set's distinct ids costs one hash lookup
  per record.  The levels still follow the order the ids appear in.  The other
  column types are unchanged, a double's NA included.

- `etTrans()` no longer zero-fills its event columns (`ID`, `TIME`, `EVID`,
  `AMT`, `II`, `DV`, `CMT`, `CENS` and `LIMIT`) before its fill loop writes
  every row of each of them.
- `rxSolve()` decides whether a character `cmt` column holds compartment
  numbers from the distinct names rather than every record.  A model with
  named compartments ran `as.integer()` over the whole column, discarded the
  result and left the column alone, at least twice per solve.

- The adjoints of `dop853` and `ros4` (`dop853s`, `ros4s`) are faster.
  `rxode2AdjKeepCtl()` also keeps the steps of a plain `dop853` or `ros4` solve,
  and the adjoint at the same point reverses those instead of solving again; all
  kept steps together take at most 1 GB. `ros4s` sweeps all seed sets in one pass
  on the declared blocks, also when some tangents are left out. A steady-state
  period is reversed once per state, not once per period and seed set. Where a
  model has eta tangents, the sensitivity in the error test of `dop853s` is that
  of the plain states.

- `etTrans()` reads a character `cmt` column once per compartment rather than
  once per record.  Each record built a `std::string` of its compartment name
  and compared it against a freshly built string per model state; R interns a
  character vector's strings, so the name is now resolved once per distinct
  compartment.

- `etTrans()` runs the reset pre-pass of `resetCancelsPending` only when the
  data holds a reset record.  Only a reset caps an `addl` repeat, so data with
  an `addl` column and no `evid` 3 or 4 no longer builds the five
  record-length vectors and four hash containers that pass needs.

- `etTrans()` builds the row-link attributes from the rows that need them.  A
  single infusion anywhere in the data made every record 2.3 times more
  expensive to translate: `etTransRowLinkAttr()` keyed a hash map and a
  `std::map` by every output record, twice, where only the records a link names
  are ever looked up.  Those are now the only records inserted.
- `rxSolve()` tests for a modeled dose without decoding every record.  The
  memory estimate has to know whether the data carries a modeled rate or
  duration before it can size the arenas; it asked by decoding the `evid` of
  every record, which built a record-length temporary per operation and hashed
  one of them.  Only a hand-encoded internal evid can carry the flag, so the
  decode now runs on those records alone, and ordinary data stops at the first
  pass.

- `etTrans()` orders its translated records itself rather than through
  `data.table` in R.  A record carries its subject's level of the `id` factor,
  so the first key is a counting sort over the levels and each subject's block
  is then ordered on its own, over rxode2's own thread count: a subject's
  records come out as a few already-ordered runs, which the sort merges without
  re-comparing them.  This also drops the three key vectors it used to build for
  the call and the two full-length logical vectors `.order3()` passed as
  columns.  Translating a 2000-subject event table of 2.42 million records takes
  0.24 s rather than 0.35 s, and the whole single-core solve of it 1.11 s rather
  than 1.22 s.  `setRxThreads()` now governs this sort; it had no effect on it
  before, since `data.table` orders on its own thread count.

- `etTrans()` sizes its output buffers once instead of growing thirteen vectors,
  tests first-appearance of a subject with a flag indexed by the `id` level
  rather than a hash lookup per record, and skips the three passes that rewrite
  adjoint tangent infusion records for models that have no tangent state.

- The walk that counts a solve's output rows runs on the solve's threads.  The
  running total is still taken in subject order, so the count does not depend on
  the thread count.

- `linCmt()` models are solved by the one-kernel rxode2lincmt (>= 0.1.1.9002); install both together.  Second-order `linCmtB()` reads (`which1 = -20/-21`) are served by an inline function from the record block rxode2lincmt publishes.  With an rxode2lincmt of another layout these reads are calls, as before.  `rxSolve(linCmtSensPhi=)` has no effect with it.  `linCmtDeltaMemo()` is removed and the counters `linCmtSeqStats()` reports are those of the kernel.

## New features

- New `etTransEvid()` gives the `EVID` that `etTrans()` reads each record of a data set as, so which records are
  observations and which are doses can be asked instead of copied.  `etTrans()` decides with the same code.
- `.rxModelDoseLines()`, `.rxModelDoseRecords()`, `.rxModelDoseData()`, `.rxModelDoseSplit()` and
  `.rxModelDoseHas()` are exported for packages that generate models from `rxS()`: they put back the doses a model
  gives itself (`bolus()`, `evid_()`, `reset()`, ...), which the symengine load drops, and list them as event records.
- A power with a positive base and a fractional exponent, such as `cp^gamma` or
  `(WT/70)^0.75`, calls the C library's `pow()` directly in a generated model
  instead of going through R's `R_pow()`.  Results are bitwise the same.  The
  right-hand side of a sigmoid effect model takes about a fifth less time.
  Windows is unchanged.

- The values a model computes once per subject are checked per call against the
  time-varying covariates only, instead of testing every parameter those values
  read.  Results are bitwise the same.  The right-hand side of a model with 30
  parameters and time-varying covariates takes about a fifth less time; a model
  with few parameters is about unchanged.

- `rxSolve()` warns once when a supplied value and an assignment of the same
  variable do not both count.  In `if (WT > 70) WT <- 70`, or when `WT` is
  assigned twice, `WT` keeps its value from record to record, like the maximum
  in `if (cp > peak) peak <- cp`, so a `WT` in the data, `params`, `iCov` or
  `omega`, or the assignment, was ignored without a message (#3212).  A
  sensitivity, Jacobian or adjoint model could also apply `WT <- WT/70` twice
  (#3210).  Assign to a new variable instead.  No result changes;
  `rxModelVars()$readFirst` lists these variables.

- `rxSolve()` keeps the translation of an event table and reuses it when the
  table, the model and the flags of the translation repeat, instead of
  translating on every call.  A repeated solve of the same table is a few
  percent faster, more as the table grows (about 10% at 8000 records); a solve
  whose time is in the solver is unchanged.  Tables of more than 10,000
  records, `rxEt` objects, already translated tables and any translation that
  warns are not kept, and `options(rxode2.etTransCache = FALSE)` turns the
  cache off.  The cache holds at most four tables and their translations for
  the life of the session (a few MB at the largest table it keeps), which
  `rxMemoryEstimate()` does not count.

- `rxSolve(..., returnType = "matrix")` fills the matrix from the solved
  columns directly instead of converting each one into a vector first.  It no
  longer zero-fills the matrix before writing every element of it, and no
  longer allocates a whole extra column for each integer, logical or compact
  column on the way.  A 2.4 million record matrix solve takes about 5% less
  wall time on one core and about a tenth less on four.  The data frame it is
  built from is unchanged, and so is every value in the matrix.

- A solve's output columns are no longer zeroed before the solve fills them.
  Every column of the returned data frame was allocated zero-filled, serially,
  and then overwritten in full by the parallel fill, and the `id` column was
  allocated and thrown away whenever a compact sequence replaced it.  A large
  simulation spends less time building its output: 2000 subjects over 1200
  times (2.4 million records) takes about 10% less wall time on four cores, and
  about a third less when the output is wide (20-odd columns).  A single
  threaded solve is unchanged, since the fill faults the same pages in either
  way.  The returned object is unchanged.

- `rxSolve()` spends much less time before the solve starts.  `rxControl()`
  returns the control it built last when a call repeats its arguments, the
  per-solve `rxMemoryEstimate()` is skipped for a solve too small to be
  refused on a machine with memory to spare, and `rxModelVars()` is read once
  instead of fourteen times.  A 1-subject, 2-observation solve costs 1.9 ms a
  call instead of 3.3 ms; larger solves, where the time is in the solver, are
  unchanged.  Results are identical.

- Each subject's solver counters (`rc`, and the counts of solver steps, right-hand side
  calls and Jacobian evaluations) sit one cache line apart instead of in four arrays
  indexed by subject, so threads solving neighbouring subjects no longer share a cache
  line through the right-hand side counter that every `dydt()` call increments.  A
  parallel solve of many small subjects is much faster: 20,000 one-compartment subjects
  on 4 cores 1.69 s to 0.59 s, 1,000 TMDD subjects 0.39 s to 0.23 s, and a warm warfarin
  `focei` fit 7.45 s to 5.96 s.  Results, the reported `$counts` and one-core times are
  unchanged.  The counters cost 64 bytes a subject instead of 16, which
  `rxMemoryEstimate()` counts.

- liblsoda's integrator coefficients are now the precomputed tables that have been in the sources
  unused (`CFODE_STATIC`), instead of being recomputed for every solver context.  `lsoda_common_t`
  shrinks from 2328 to 472 bytes, so a solve of many subjects touches far less per-context memory;
  a one-core solve of 20,000 one-compartment subjects and a warfarin `focei` fit are slightly
  faster.  Every coefficient is bitwise identical to the computed ones, and so is every solve.

- `.rxAdjointExpand(contract = )` and `.rxAdjointSeeded(pairs = list(contract = ))`: `liblsodaadj` forms the pair rows
  of a contracted second-order set (the trace term of an exact Laplace outer Hessian) from the products that the pair
  rows of the first-order sets form anyway.  The solve then needs no tangents of the contracted state, and the
  companion has its fourth derivatives over the model states and parameters only.
  Every dosing record has its terms, also one whose `f()`, `alag()`, `rate()` or `dur()` reads the contracted
  directions, in a steady state too.

- The jumps of the event sensitivities find a symmetric second-order block that other states separate from the
  first-order one.

- `method = "liblsodaadj"`: tangent states `rx_as_<state>_<eta>` of a seeded adjoint's model are now moved at the dosing
  records by the event sensitivities (`eventSens = "jump"`), as `rx__sens_` states are, and the backward sweep transposes
  those jumps.  A model with etas in `f()`, `alag()`, `rate()` or `dur()` then needs no dosed copies of its tangents, any
  mix of dose kinds into one compartment is served, and infusion stops, replace, multiply, compartment-off and reset
  records at one time, or at the last observation, are taken in record order.  An `f()` or a right-hand side that
  changes in time (time itself, a covariate) next to a lag is served too.  What the jumps do not cover yet is declined
  with a reason: with an eta in a modifier, an ODE that reads the dose history (`tad()`, `tlast()`,
  ...) with an eta in the lag, and two lagged infusions whose forward sensitivities are not right.

- The second-order rows of the seeded adjoint (`pairs` of `.rxAdjointSeeded()`, the sweep Hessian of nlmixr2est) take
  the dosing records from the same list as the gradient and have one rule for all of them, the derivative of the
  first-order jump.  New are rows for steady-state doses (`ss = 1`, `2`, `3`, bolus or infusion) and for multiply
  records whose `f()`, `alag()`, `rate()` or `dur()` reads a direction, for any mix of records at one time, for
  equations and an `f()` that read the time or an interpolated covariate under such a lag (written derivatives, no
  differences in time), for an `f()` that reads the times of other doses (`tad()`, `tafd()`, `tlast()`, `tfirst()`,
  also of a named compartment), for a lagged dose that switches on a compartment with inflow, and with parameters in
  the layout.  The one-step methods (`"dop853s"`, `"radauiia5s"`,
  `"ros4s"`, ...) form the rows too.  A set whose rows cannot be formed has `NA`
  with a warning that says why; the other sets and the gradient keep theirs.

- The one-step adjoints give the gradient at a classic steady-state record (`evid` 110, 210) that lands later as a
  whole when a state keeps its value from before it (`d/dt(x) = 0`, a conserved total) and an eta is in the lag; they
  returned `NaN`.

- An `f()`, `alag()`, `rate()` or `dur()` with `tad(<compartment>)` and the like is no longer taken for one that depends
  on that compartment's state: the adjoints refused it, and a model with tangent states did not compile.
- The adjoint methods solved a lagged steady-state infusion in classic form with a modeled `rate()` or `dur()`
  (`evid` 90210 or 80210) with a duration that was too long by the lag; the period did not close and was refused.

- Steady-state doses go through the same rule in every adjoint method: one interval of the regimen is a list of ordinary
  starts, stops and boluses, and the lag is one term of the state that the record leaves.  An eta in `f()`, `alag()`,
  `rate()` or `dur()` of an `ss = 1`, `2` or `3` dose is served, also for a lagged infusion that overlaps itself, and in
  the one-step methods for a dose that is given while a compartment is off, for an `ss = 2` record in classic `EVID`
  form and for an infusion that lasts exactly `ii` and whose end moves.  Declined with a reason: such an infusion when
  the equations read the time.

- A solve with sensitivities no longer changes the solution of a steady-state infusion that lasts exactly `ii` when the
  equations read the time.  Whether they do is taken from the model (`rxModelVars()$flags["timeDep"]` and, new,
  `"clockDep"`): the `d/dt()` lines and the variables they read count, an output line or a dosing modifier does not.

- Adjoint gradients with a covariate that changes while an infusion runs whose stop a parameter moves: the terms of the
  stop have the covariates of the steps next to it, not those of the stop's own row (up to 18 % off).

- `method = "liblsodaadj"`: a state that is at an equilibrium for the first part of an interval only (until a covariate
  or a switch in time moves it), or that starts close to one, has accurate sensitivities too (up to 26 % off).

- The seeded adjoints: the derivative to an eta of an `f()` or `alag()` that reads the time of an earlier dose
  (`tafd0()`, `tlast()`, ...) now follows a parameter that moves that dose, also at eta = 0; an `ifelse()` in `f()` or in
  a right-hand side no longer gives `NaN` when the branch that is not taken has no value.  `method = "ros4s"` solves with
  `rtol = 0`, and `method = "abs"` counts the later arrival of a dose in an expansion without `f()` derivatives.

- A solve with sensitivities no longer changes the solution of an `ss = 2` bolus into a compartment that is off when the
  model has initial conditions: the state before the dose is added back, not the initial conditions.

- The seeded adjoints serve an `f()` that reads a covariate the model assigns again (`wt <- wt / 70`; the model did not
  parse) or that compares a covariate which does not change with its own value (`sex == 1`; declined).  The memory
  estimate counts the adjoint of an expansion whose Jacobian is a companion model also when `f()` changes in time.

- A `delay()` model solved with `"liblsoda"` read the times of the second and later pushed doses outside their buffer.

- `method = "liblsodaadj"`: second-order (pair) rows of a lagged `ss = 1` infusion that lasts longer than its interval
  are formed; they were wrong unless the duration was a multiple of the interval.  A lagged steady-state infusion of a
  fixed duration whose `f()` changes between its record and its landing is declined instead of wrong.

- `method = "dop853s"`, `"ros4s"` and `"radauiia5s"`: a seeded adjoint reverses the dosing records with the same rule as
  `"liblsodaadj"`, so tangent states `rx_as_<state>_<eta>` move at the doses with the event sensitivities there too and
  need no dosed copies.  Records these methods refused or got wrong are served for the states' own gradients as well: a
  compartment-off record with a modeled `f()`, `alag()`, `rate()` or `dur()`, and an infusion that a reset cancels.

- The seeded adjoints read each derivative where the solve read the value.  After a time reset (`evid = 3`) the
  backward pass evaluates the model on the clock of that part of the solve, and `"liblsodaadj"` places the segment
  after the reset where the reset record is; gradients of models that read time there were wrong, and so were those
  after two resets in a row, and in the one-step methods those with an infusion before a reset that restarts time.  Two
  records of one time with different values of a linear covariate are read as the solve read them.  The `f()`
  derivative of a dose uses the covariates of its own record, a comparison in `f()`, `alag()`, `rate()` or `dur()` has
  a derivative of 0 as in the forward event sensitivities, and a lagged dose that lands on a midpoint or tied-record
  jump of its `f()` is declined.  `"abs"` and `"cvodesadj"` decline a model whose tangent states move at its doses.

- Adjoint gradients: doses of one time, or a dose at the time of an observation, with different covariates each read
  their own record in `f()` (`"abs"`, `"cvodesadj"`, models with `delay()`, a subject whose records are all at one time,
  and a multiply record with `"liblsodaadj"` were wrong), an `evid = 7` record with a modeled lag that switches on a
  compartment has the jump of its landing, and a lagged steady-state dose reads an `f()` with `tad()` as the solve
  does.  In a model with `delay()` the lag of a replace or multiply also moves its delayed arrival.
  `"liblsodaadj"` no longer returns 0 for an observation at a steady-state dose that a reset follows directly.

- Every adjoint method read an `mtime()` variable in the equations as it was at the call before; the gradients of a model
  with such a variable and a steady-state dose were wrong without a message.  `"liblsodaadj"` gave a record before the
  first dose the gradient of a later steady-state dose (#3091).  A multiply at the time of an `ss = 2` dose, and a
  lagged steady-state infusion at the time of an observation with another covariate, had wrong `f()` gradients.
  So had a multiply or replace at the time of an `ss = 2` dose when that is the first time of the solve
  (`"liblsodaadj"`).  Sensitivities (all methods, forward too) of a compartment that is switched off stay 0 at a
  steady-state dose; they took the derivative of its initial value.
  The tangents of an eta in the `alag()` of a steady-state infusion are right when a covariate that it reads changes
  before the infusion lands (up to 1.5 % off).

- The second-order sensitivities to the lag of a constant steady-state infusion are right when the equations move in time.
  A dosed tangent copy (`splitInfusion()`) of a fixed-rate infusion that a reset or a steady-state dose cancels no
  longer gives its amount at the cancelled stop.

- Forward sensitivities of a lagged steady-state infusion with a modeled `rate()`, `dur()` or `f()` are right after its
  compartment was switched off between the steady-state record and the start of the infusion; those along `rate()`,
  `dur()` and `f()` were 0 from there on.

- The adjoint gradients of a compartment with both a modeled `rate()` and a modeled `dur()` are right: every dose reads
  the derivatives of its own kind.  The expansion kept one of the two, and the other kind's gradient was wrong in every
  engine.

- A lagged dose whose `f()` reads time has its `alag()` gradient include the change of `f()` at the landing time.

- Forward event sensitivities of all orders now follow a modeled `rate()` /
  `dur()` that changes while its infusion runs (a covariate, the time or the
  state), as the plain solve does since #1586; before, a solve with sensitivities
  (and so a fit) kept the rate of the dose.  Where the rate changes in a
  steady-state regimen, in a `linCmt()` compartment or, with `nonmem = TRUE`,
  where another infusion stops, the solve stops with an error.

- The one-step adjoints (`dop853s`, ...) reverse a
  step on the model's own small Jacobian also when some eta tangents were left
  out of the model because they are zero; the blocks are declared with
  `rxode2AdjPairSet(hess = 3)`, as for `liblsodaadj`. Steps of a modeled
  infusion stay in that form too. Results agree to rounding.

- Fits with `ros4`, `ros43`, `ros6`, `radauiia5` and the other implicit methods are set up about as fast as with
  `liblsoda` (#3134), and models with hundreds of sensitivity states now work.  The symbolic Jacobian of a model with
  sensitivities has the lines of the model's own states only; every sensitivity block has that same diagonal block, so
  one small factorization per step solves them all.  The couplings between the blocks are exact: they are the columns
  of the model's own states in the same symbolic Jacobian (a term with a zero sensitivity is 0, also where its
  derivative is infinite).  The `df()/dy()` lines a model has for its own states stay in use.  A model with sensitivity states whose equations do not have this form, or
  with a state in a comparison, `if`, `abs()`, `max()` or the like, keeps the whole Jacobian.
  `rxModelVars()$trans["jac"]` is `"coupled"` for a model with such a block Jacobian.  Models without sensitivities solve as before, bit for bit.
- Shorter C compile of generated models: the subject-level constants function tests its lines' parameters in one loop over
  a table instead of one written-out condition per line.  The values are the same.
- `rxOptExpr()`: a model with a number of 15 significant digits that ends in 1 or 9 (`0.892198252055701`, common after a
  constant such as `(WT/70)^0.75` is folded) is optimized by the C pass; it fell back to the much slower R pass.  The
  optimized text is unchanged.
- `rxode2EventSensThreadShape()` (C): one thread solves under its own event-sensitivity shape (saved with
  `rxode2EventSensShapeSave()`) while the other threads keep the installed one, so a package can solve two models with
  different dose-event sensitivities inside one parallel loop.  The shape carries its model's analytic Jacobian, so
  `matExp()`/`indLin()` dose-event jumps no longer read the Jacobian of whichever model was loaded last.
- The liblsoda adjoint keeps its steps in the step record that is meant for every solver, and a solve that keeps its
  record for the gradient does so in that record's slots; its own store is gone.  A solve that keeps its record needs
  fewer instructions.  The test for unstable Adams steps in the backward sweep is a threshold found once per order,
  which makes the gradient of a stiff model faster.  Results are bit-identical.

- `.rxAdjointDoseFixes()` reports `sweepLagSs` (the sweep's pair rows of a lagged `ss = 1` or `ss = 3` dose, #2420;
  not of an infusion longer than `ii`), so nlmixr2est can tell this build from an older one with the same version number.

- The backward sweep of the exact outer Hessian (`liblsoda`) sums each second-derivative entry once, for
  one of its two variables, instead of twice.  Several seed sets (a Laplace fit) are summed the same way, one after the
  other, instead of through a table of all pairs of directions per equation.  Values agree to round-off.
- The pure `linCmt()` solve can record the tape of rxode2lincmt's costate sweep and hand each solved subject to a
  registered callback after its last record: `rxode2LinCmtAdjArm()` (pointer table entry 149, header
  `rxode2LinCmtAdj.h`) arms it.  Nothing is armed by default and the solve is unchanged.  Needs an rxode2lincmt with
  the sweep's entry points.  `rxode2LinCmtDoseRec()` (entry 150) gives the sweep the `f()` a bolus, replace or
  multiply record got, the start of the infusion it stops, and whether the solve skipped it.  An armed solve takes a
  steady state in closed form, never from the iterated doses that `ssAtol`/`ssRtol` would accept.
  `rxode2LinCmtAdjArmThread()` (entry 154) arms it for the solves of the calling thread only.

- `linCmt()` models accept records that turn the depot or central compartment off (`EVID = 2`, negative `cmt`);
  before, this was the error "compartment cannot be turned off".  It needs an rxode2lincmt that holds the amount of
  such a compartment (a newer one than before); with an older one such a record, the classic event ids included, gives
  the same error, "compartment cannot be turned off" (the classic ids were solved as if the compartment stayed on).

- Pointer-table slot 152, `rxode2IndIi()`, tells rxode2lincmt the dose interval of a record, and the solve tells it
  which of `f()`, `alag()`, `rate()` and `dur()` a `linCmt()` compartment models.  With an rxode2lincmt that uses them,
  and `rxode2LinCmtDoseRec()` (nlmixr2/rxode2#2674), `linCmtB(which1 = -16)` is the sensitivity to each of these.
  Slot 156, `rxode2IndSolveNo()`, numbers a subject's solves, so nothing kept from one is read in the next.

- Model libraries are built by calling `make` with the makefiles `R CMD SHLIB` would use, instead of through `R CMD SHLIB`
  (Unix only; same flags and the same library, one R start-up less per model, about 0.2 s).
  `R CMD SHLIB` is still used when the two could differ, and builds the model again if `make` fails.
  `options(rxode2.compile.direct = FALSE)` always uses `R CMD SHLIB`.
- Speed: the liblsoda adjoint sweep multiplies the step-matrix inverse with all vectors of a level in one call, with
  loops of compile-time size for up to 8 states.  Gradients are bit-identical for up to 4 states; for 5 and more they
  may differ in the last digits.

- Speed: the liblsoda adjoint sweep inverts the step matrix in place and stores the inverse by columns, with loops of
  compile-time size for up to 8 states (an 8-state FOCEi gradient takes about 20 % less time).  Gradients are the same
  up to rounding (bit-identical for up to 4 states).

- Time-varying covariates: the value a right-hand-side call reads strictly inside a record interval (locf, nocb, midpoint
  constant; linear from the two end records) is kept per thread for the subject's current interval instead of searched
  and filtered on every call, in the forward solve and in the backward sweep of the adjoint.  Results are bit-identical.

- Pointer-table slots 147-148, `rxLhsStoreSet()` and `rxLhsStoreGet()`, keep the lhs row that each record's
  `calc_lhs()` computes during the solve, so a package reading a solve's outputs (nlmixr2est's SAEM) need not
  evaluate the model again (#1713).
- The lhs store also keeps the rows of a peer model's solve, with each record's `rx_yj_`, `rx_lambda_`,
  `rx_hi_` and `rx_low_` after them, only when asked with `rxLhsStoreSet(rx, 2)` (which returns minus the
  row width to say so).
- `rxLhsStoreGet()` gives no rows for a subject whose `tteTime()`/`tteCount()` was read at one of its event
  times while solving: there the solve counts the event and the output does not.

- `method = "liblsoda"` solves a model with forward sensitivities (`calcSens`, `calcSens2`, or the tangent
  states of the adjoint sweep) with the same iteration matrix as before, but by its block lower-triangular
  structure: one LU of the Jacobian of the original states, block forward substitution, and the Jacobian
  columns perturbed in groups.  The structure is recognised from the state names; any other model is solved
  dense as before.  Results agree to the solver tolerance (the matrix is the same).  A peer model solved
  with `ind_solve_peer()` now uses its own state layout; with `lsodaSensBlock = TRUE` a peer of the same
  width as the pool model used to be solved with the pool model's blocks and did not converge.
- Internal `.rxSensTangent()` builds the model of `z = (x, S_eta)` plus the tangent blocks along every eta and swept theta (first- and second-order sensitivities, symmetric pairs once, structurally zero ones pruned) from `.rxSens()`, so event jumps reach the tangent rows.
- `addSecondAbsorption(type = "zero", delay = "transit", n = )` builds a
  zero-order second absorption path behind a transit delay: the second path's
  share of the dose infuses over `tk0` into `depot2`, which empties through the
  `transitB1..n` chain into `central` at the rate `ktrB`.  This combination
  used to be refused (#2374).
- `.rxAdjointDoseTangents()` also writes the second-order dose jump of the
  contracted states `sigma = sum_kl W_kl d2x/deta_k deta_l` of the seeded
  adjoint sweep for a bolus with an eta in a modeled `f()` or `alag()`
  (`contracted =`, `weight =`), so the Laplace adjoint gradient of nlmixr2est
  can cover these models (#2219).  The same holds for a fixed infusion with an
  eta in its lag: the contracted states (named `rx_sg_*`) get a bolus at the
  start and the opposite one at the stop.
- A very long generated `dydt()`, `calc_lhs()` or subject-level function (240 KB of statements or more) is cut into
  several smaller C functions, so that the compile time grows with the size of the model instead of faster than it
  (the forward outer sensitivity model of a large FOCEI fit: 307 to 100 s).  The values are bitwise the same;
  `options(rxode2.chunk.bytes = 0)` turns it off; the option is part of the model cache key.  With gcc on a build
  that fuses multiply-add (`__FP_FAST_FMA`, e.g. aarch64) a cut could change the last bit, so there it is only
  done when `rxode2.chunk.bytes` is set.
- `rxOptExpr()` is faster with the same result: the last pass, which shares nothing, stops at once, and each statement is
  parsed once for counting and rewriting instead of twice (a 381 KB model 11.6 to 10.0 s, small models 15 to 40 % less).
- NONMEM `ss = 3` is supported in event tables and `evid_()`: a steady-state
  dose like `ss = 1` whose steady-state search starts from the current
  compartment amounts.  The new `rxControl(ssReset = TRUE)` starts `ss = 1`
  from the initial conditions instead, as NONMEM does; by default `ss = 1`
  keeps starting from the current state, as before.  The two differ only for a
  nonlinear model whose steady state depends on the start.  A `linCmt()` model
  solves `ss = 3` as `ss = 1`, and `rxSolve()` warns when that model also has
  ODEs and `ssReset = TRUE` (#1728).
- The one-step adjoints (`rk4s`, `dop853s`, `ros4s`, `radauiia5s` and the
  composite) and `liblsodaadj` support an `ss = 2`
  (steady-state superposition) infusion whose rate or duration is modeled
  (`rate()`/`dur()`, a periodic infusion shorter than `ii`), which used to stop
  with an unsupported steady-state error (#2330).
- The one-step adjoints (`rk4s`, `dop853s`, `ros4s`, `radauiia5s` and the
  composite) support an `ss = 1` or `ss = 2` infusion whose rate or duration is
  modeled (`rate()`/`dur()`) and that lasts as long as `ii` or longer: the
  earlier periods' infusions still running at the dose each carry their
  `dR/dp` forcing and moving stop.  It used to stop with an unsupported
  steady-state error.  `liblsodaadj` supports it too; one lasting (nearly)
  a multiple of `ii` starts at an equilibrium its steps do not resolve, so it
  is declined unless `hmax` is at most `1e-4*ii` (#2371, #2388).  It also
  ends a modeled `rate()`/`dur()` ss infusion's window at a later reset (`evid =
  3`) that cancels it, which it used to keep forcing until the infusion's end.
  Dosed copies of the adjoint's tangents (an eta in `rate()`/`dur()`) are
  declined for such an infusion.
- The `liblsodaadj` adjoint supports `ss = 2` (steady-state superposition)
  bolus and fixed-rate infusion doses, which used to stop with an unsupported
  steady-state error.  A subject with `ss = 2` doses of different regimens is
  declined (`NA` sensitivities and a warning) (#1869).
- `rxControl(band=)` gives the stiff solvers a banded Jacobian.  The default
  `"auto"` takes the band from the model's state dependencies and uses it for
  models of at least 20 states with a narrow band, such as method-of-lines
  PDEs: `method = "liblsoda"` (the default), `"lsoda"`, `"bdf"` and `"cvode"`
  then difference the Jacobian in `ml + mu + 1` right-hand side calls and
  factor it as a band matrix (#1860).
- `rxSetModelBand()` registers a model's own Jacobian band, so a model that
  an estimation pool (nlmixr2est) swaps in for another through the
  per-subject solver uses its band instead of falling back to the dense
  Jacobian (#2240).
- `rxControl(lsodaSensBlock = TRUE)` (default `FALSE`, no change to existing
  solves) lets `method = "liblsoda"` solve a forward-sensitivity model with a
  block iteration matrix: one `n` x `n` finite-difference Jacobian and LU of the
  original states serve every sensitivity block (also the blocks `sensPrune`
  shortens), instead of a dense `(n (1 + m))^2` one.  The right-hand side keeps
  every coupling, so solutions agree within the solver tolerance; only the
  corrector work changes (fewer right-hand side calls and a much smaller
  factorization, more steps on small stiff systems).
- `etTrans()` records the mean and standard deviation of the observations per
  subject, overall and per endpoint (computed by Welford's method while the
  dataset is built), and the new developer function `rxSparseRich()` uses them
  to label the dataset and each endpoint as `"sparse"`, `"mixed"` or `"rich"`
  so estimation methods such as SAEM can choose their defaults from the
  sampling design.
- The generated C file no longer declares, silences and loads every model variable in every helper function (`dydt()`, the dose-modifier and event-sensitivity functions, `mtime()`, the subject-constant fill, ...).  A function now keeps only the variables its body names, so a model with many `lhs` variables gives a much smaller C file (a 1,000-lhs model: 57,000 to 8,500 lines) and compiles up to 2.4 times faster; solutions are unchanged.
- Internal `.rxSens(symmetric = TRUE)` now also accepts `vars2` a subset of `vars` (second-order
  sensitivities for a subset of the first-order directions, each unordered pair stored once),
  including models with modeled `alag()`/`f()`/`rate()`/`dur()` or `mtime()`.
- Internal `.rxSens(prune = TRUE)` and `.rxSensTangent()` now prune the second-order
  sensitivities of models with a modeled `alag()`/`f()`/`rate()`/`dur()` or `mtime()`,
  keeping the first order dense and every second-order state a dose or switch can move;
  these models used to skip pruning altogether (#2164).  The pruned model text carries a
  fingerprint (`rx__sensEvFp__`) of the modeled dose quantities, `mtime()` values and
  the parameters moving them, and compiling a model whose text no longer matches it (edited
  after pruning) stops with an error instead of reading pruned states as 0 (#2479).  So
  does a model whose states show that it was pruned but that has no fingerprint (built
  earlier), once it has a modeled dose quantity or `mtime()`; the contracted `rx_sg_*` /
  `rx_as_*` copies of a seeded sweep model do not count as pruned.
  The fingerprint also covers the `d/dt()` right-hand sides, initial conditions and dose
  quantity expressions the sensitivities were built from, so a hand edit to one of them
  that keeps its parameters is refused too instead of solving stale sensitivities (#2512).
- The discrete adjoint's forward model z = (x, dx/deta) now covers a random effect in a modeled bioavailability `f()` or lag time `alag()`: `.rxAdjointDoseTangents()` writes the dose jump of the tangent states `dx_j/deta_k` (`dF/deta_k * amt`, and for a lag `-(f(x+) - f(x-)) dalag/deta_k`) as a `splitBolus()` / `splitInfusion()` dose of the tangent state with its own `f()`, so the engine's modeled-`f()` terms give the transposed jumps and the engine itself is unchanged.  Boluses and infusions (a data duration, a fixed rate, a modeled `rate()` or `dur()` including `RATE = -2`) are covered, and so are steady-state boluses (`ss = 1` and `ss = 2`) and steady-state infusions of a data or modeled rate or duration; the lag term of a bolus is exact also for a right-hand side that is not linear in the states.  Steady-state fixed-rate infusions with an eta in `f()`, an eta in `alag()` together with a modeled `f()`, `rate()` or `dur()` of an infusion, and several dosed compartments with such an eta stay with the forward sensitivities.
- The discrete adjoint of `liblsodaadj` is now exact for steady-state doses the engine used to differentiate wrongly without saying so: a steady-state bolus or infusion into a compartment with a modeled `alag()` (the record's state is the periodic solution before the lagged dose: the period is recorded as flow lag, dose, flow `ii - lag`, and the lag enters at the dose boundary as `-(f(after) - f(before)) dlag/dp`), `ss = 2` superposition doses, and a steady-state infusion with a modeled `rate()` or `dur()`.  A random effect in a modeled `rate()` or `dur()` of an infusion (without steady state) is exact in the eta-tangent block: the tangent gets an infusion of the moving window plus the opposite bolus at its stop; with an eta in `f()` / `alag()` of a steady-state bolus the copies of the record are dosed in the same steady-state cycle.  `.rxAdjointDoseFixes()` reports what the engine gets right.  The one-step adjoint methods handle a window-start lagged steady-state bolus; the other lagged steady-state records stop with an error instead of a wrong gradient.
- A dose record into a sensitivity compartment of an active event-sensitivity shape is ignored like a dose into a compartment the model does not have, in a model without `delay()` (a `delay()` model's translated event table carries its own records into its sensitivity compartments), so the records that dose the adjoint's tangent states (`.rxAdjointDoseTangents()`) do not reach the sensitivity states of a model solved on the same event table.
- Internal `.rxSens(symmetric = TRUE)` with `vars3` (`vars2` and `vars3` the same subset of `vars`) now stores each unordered third-order triple once.
- New model function `tend()` gives the largest time among the current
  subject's records as given (doses, observations, `addl` repeats, the stops of
  fixed-rate/duration infusions and `evid` 2/3 records; not modeled infusion
  stops or `mtime()` times), so a model can read the end of the subject's timeline
  without a covariate column.  It is constant for the subject and has zero
  derivative with respect to the parameters (#2136).
- Background model compiles (`options(rxode2.compile.async)`) are now on by default.  They only run inside a caller's scope (a nlmixr2est fit's setup), and at most `min(3, cores)` builds run at once, `cores` being what the caller passes from its control (`getRxThreads()` when none), so a fit limited to one core runs one background build at a time.  `rxControl(compileCores=)` sets the compile cores apart from the solving `cores` (by default it follows `cores`).  `options(rxode2.compile.jobs)` still overrides the count and `options(rxode2.compile.async = FALSE)` restores the old behaviour.
- `rxJacobianEval()` evaluates the symbolic ODE Jacobian of a model at a
  parameter set, state and time (#2137).
- `rxStiffness()` solves a model and reports the Jacobian eigenvalues, the
  stiffness ratio and the fastest time scale along the trajectory, a
  non-stiff / moderately stiff / stiff classification with a solver
  recommendation, and the solve's `$counts` (#2137).
- `method = "ros4"` factors and solves its stage matrix with a small
  in-place LU in place of ublas' expression-template LU, for every model
  (the same operations in the same order, so solutions are bitwise
  unchanged).  A plain tmdd solve at tolerance 1e-10 runs about 1.6x
  faster.
- `options(rxode2.cache.directory = dir)` set after rxode2 was loaded now moves the model cache to `dir` (it was ignored, so every session compiled into its own temporary directory).  A later R session with the same directory finds the compiled models by their md5 and skips the compile.  A non-empty directory that is not an rxode2 cache is left untouched (with a warning) rather than emptied, and a newly created cache no longer reports a spurious "new version of rxode2" clean.
- `linCmt()` models take initial amounts on the depot, central and peripheral
  compartments (`cmt(0)`), fixed (`central(0) <- 50`) or depending on the
  parameters (`central(0) <- c0*v`), and match their ODE twins (#1843).  Each
  subject's evaluated amounts reach rxode2lincmt (`ind->linCmtIni`), which keeps
  them out of the per-origin dose reads (`linCmtB()` `which1 = -9`/`-10`) and
  gives their sensitivity (`which1 = -11`, d(output)/d(initial amount)).
- Discrete adjoint, one seeded backward sweep: every `s` method (`dop853s`, `rk4s`, `dop5s`, `ros4s`, `radauiia5s`, the composite, `liblsodaadj`) can carry several sets of observation weights through a single backward pass (`rxSolveAdjointSeeded()`, `.rxAdjointSeeded(passes = , method = )`), where the per-observation interface does one sweep per observation.  Existing entry points and results are unchanged.
- `cvodesadj` has the seeded sweep (`.rxAdjointSeeded()`, `rxSolveAdjointSeeded()`): an expansion without output slots (`.rxAdjointExpand(slots = FALSE)`) is no longer refused, and each observation's backward starts from the caller's covector instead of one sweep per base state (#1933).
- `liblsodaadj` seeded reversal on small blocks (`.rxAdjointSeeded(method = "liblsodaadj", jac = )`): one call of a Jacobian companion per recorded step (`.rxAdjointExpand()$jacComp`) replaces the dense evaluation, and the step's transpose runs over the diagonal blocks of the Jacobian's pattern, each cover set carrying only its nonzero states.  The transpose is corrected for steps on which liblsoda's corrector was converged only in a norm that ignores an unresolved fast mode: such a step is transposed as the corrector passes liblsoda executed (recorded through two small hooks in the bundled solver, inactive unless a seeded `liblsodaadj` solve records), every other step by the implicit step equation.  A seeded `liblsodaadj` solve always reverses liblsoda's own steps; it no longer substitutes `dop853s` for a subject with unstable Adams steps (the per-observation interface keeps that fallback).  `check = list(tan, par)` verifies a subject against the forward tangents of the same solve; a subject that fails comes back with `NA` gradients (`ok = 0`) and a warning, so the caller uses the forward sensitivities.  Without `check` (the default, also for `rxSolveAdjointSeeded()`) a subject whose reversal needs the check (steps transposed as executed with `h J_cc` below -100) cannot be verified and is returned the same way, with one warning; `check = FALSE` returns the unverified values (info flag 2).  Subjects without such steps are unaffected.  `.rxAdjointSeeded()` returns per-subject `info` for `liblsodaadj`.  The pointer table of `rxode2Ptr()` gains one entry at the end (`rxode2AdjJacSet`).  `RX_LSADJ_SELFCHECK` is the one debugging switch.
- `liblsodaadj` pair quadratures (`.rxAdjointSeeded(pairs = list(tan, par, all, outSeed, seedCover))`): the second-order terms `sum_o cover_o . d2 x(t_o) / da db` of a seeded sweep as quadratures of the same recorded steps, formed from the second derivatives of the model's equations (extra states of the Jacobian companion, `.rxAdjointExpand(hvp = , hess = )`, `jacComp$h2`) at the tangents the solve carries, with no other integrator; the pair rows are returned in `pairK[[pass]][[set]]`.  Later passes over the same recorded steps reuse each step's Jacobian values and block inverses, and a set whose rows are combinations of the previous pass's sets reads them back (`rxode2AdjKnownRows`).  A companion-only expansion (`.rxAdjointExpand(jac = FALSE)`) has no dense `F_X` / `F_p` lines; every step, steady-state doses included, takes them from the companion, also with `vjp = TRUE` (#2225).  A parameter that only an output reads is declared in the expansion, and a companion that reads a parameter the model does not declare stops.  Output rows of the companion are evaluated with the observation's record (its covariates, `CMT` of an endpoint among them) and read `CMT` as the solve model does when it carries sensitivity states.  Subject-constant `exp()` / `log()` / `^` terms of the expansion are statements (cached per subject) and the seeded expansion model is compiled at `-O1`.  The pointer table of `rxode2Ptr()` gains two entries at the end (`rxode2AdjJac2Set`, `rxode2AdjKnownRows`).  Existing entry points and results are unchanged.
- `liblsodaadj` pair quadratures across event records (nlmixr2/rxode2#2180).  The pair rows of a seeded sweep (`.rxAdjointSeeded(pairs = )`) are now formed for subjects with steady-state doses (`ss = 1` bolus, infusion, continuous infusion, any number per subject: the pair quadrature of one transposed period started from the fixed point's costate), `ss = 2` doses in a layout without parameters (the added regimen's own steady state gives the same term and the costate is unchanged), replace and multiply records (the costates of the compartment's recorded tangents jump with it), `EVID = 2` records, and dosing modifiers that read a direction: a bioavailability on a bolus (also a steady-state bolus, and a replace record), a lag time on a bolus, and infusions whose rate, duration, bioavailability or lag time reads a direction (the forcing of the window and the terms of a moving start or stop time).  The modifiers' derivatives are rows of the Jacobian companion (`jacComp$h2$depBolus`, `depMove`, `depKinds`).  Pair rows stay `NA` for a switched-off compartment (the reversal has no transpose of it), `ss = 2` doses when the layout has parameters or a dosing modifier reads a direction, dosing modifiers that read a direction together with a steady-state infusion or lagged steady-state bolus or with multiply records, two events at one moving event time, and lag times, rates or durations that read a direction in a model whose equations read time.  `.rxAdjointSeeded(allBase = TRUE)` solves a plain sensitivity model with every state a recorded base state (the layout a C caller registers), so the pair tangents can be the solve's own sensitivity states.  First-order results are unchanged.
- `liblsodaadj` pair rows (`.rxAdjointSeeded(pairs = )`) are now formed for a subject with a reset (`evid = 3`) record when a lag time reads a direction; they were `NA`.  A reset at the landing time of a lagged bolus still gives `NA` rows (#2417).
- `liblsodaadj` reverses compartment-off records and the dose history, in first order and in the pair rows (nlmixr2/rxode2#2191).  A compartment switched off (a negative compartment number, `evid = 2` with `cmt < 0`) has `d/dt = 0` and is read as 0 until a dose or an `evid = 2` record switches it on; the reversal now evaluates every recorded step with the on flags that interval was integrated with (rows of the Jacobian, the parameter derivatives and the second derivatives of an off compartment and of its recorded tangents are zero), and the record's transpose cuts the costate (and its tangents') of the compartment; an infusion into a compartment that is switched off ends there (its modeled bioavailability, lag, rate and duration terms stop at the record).  The dose history that `podo()`, `tad()`, `tafd()`, `tlast()`, `dose()` and `dosenum()` read (`evid = 7` transit-compartment records, or several ordinary doses) is kept per recorded interval and restored for the backward evaluation, instead of the end-of-solve state.  An `evid = 7` record has no state map: its transpose is the identity (the pair rows included, if no lag time reads a direction).  A modeled `alag()` moves the off, on and phantom records with the parameters and the times `tad()`, `tlast()` and `transit()` read: both terms are formed in first order (the pair rows of a lag time that reads a direction and such a record stay `NA`).
- `liblsodaadj`: the lag term of a dose whose equation reads the dose history of its own compartment (`tad()`, `podo()`, `tlast()` of the dosed compartment multiplying its own amount) is the exact difference of the right-hand side, `f(x-, history before) - f(x+, history after)`, for boluses, phantom doses, doses landing together and the start of every kind of infusion (fixed rate or duration, modeled rate or duration); the old sum of a state jump and a history jump at the state after the dose missed their cross term, and an infusion start had no history term.  `dlag/dp` of off records, phantom doses and the dose history is read at the dose's own record (its covariates).  A dose that switches its compartment back on is counted once.  The pair rows of such doses are unchanged.
- `liblsodaadj` pair quadratures: a bolus whose lag time reads a direction now has its pair rows when an event of another kind lands at the same time (a bolus or replace record into another compartment, an infusion that starts or stops there); the moving-time term reads the states right before and after the bolus among the records at that time (nlmixr2/rxode2#2224).  Another event that moves at the same time, a multiply record and a reset still give `NA` pair rows.  A bolus whose bioavailability reads a covariate interpolated in time (linear, spline) under such a lag time also has its pair rows: the amount's derivatives are composed along the moving landing time from the time derivatives of its rows.  A steady-state dose into a compartment with a lag time has its pair rows from the period the first-order reversal records: from the state before the dose lands, the bolus at its landing time and the infusion on `[lag, lag + dur)` of the period; they were wrong for a lagged steady-state bolus or infusion (`ss = 1`), and a lagged `ss = 2` dose stays `NA`.
- Minimal text of the `liblsodaadj` adjoint model: an expansion without `vjp` (`.rxAdjointExpand(jac = FALSE)`, reversed through the Jacobian companion) no longer carries the derivative tables (`F_X`, `F_p`, the dose, lag, rate and initial-condition blocks) as output lines.  They are rows of the companion (`jacComp$h2`, nonzero entries only), the one marker line is `rx__adjVjp_<np>_<spMask>__`, the rows only the observations read (outputs, initial values) sit in an `if` block of the companion that is switched on by the engine at the observations, and the engine fills the dense blocks its readers expect into a local buffer after each evaluation (a new layout, `adjoint = 2`, which only `liblsodaadj` accepts), so steady-state doses run on the same text.  Output seeds without pairs form a set's cover from the companion's output gradients (`rxode2AdjPairSet(nDir = 0, hess = 2)`).  Results are unchanged; the generated C is smaller and compiles faster.
- One-step discrete-adjoint methods (`dop853s`, `dop5s`, `rk4s`, ... and the stiff `ros4s`, `radauiia5s`) take the same minimal text: `.rxAdjointExpand(jac = FALSE)` (stiff methods: `stiffSp = TRUE`) reversed through the Jacobian companion (layout `adjoint = 2`).  The derivative tables are rows of the companion (for the stiff methods the second-derivative rows dJ/dtheta and dJ/dy) and the engine fills the dense blocks its readers expect into a local buffer, with the reader `liblsodaadj` uses; the output lines of a 3-state / 2-eta stiff expansion drop from 1107 to 1, and a 5-state / 4-eta one from 19625 to 1 (about 67 MB of C is no longer generated).  Results are unchanged.
- `radauiia5s` reads df/dy for a moving infusion stop at stage 1 instead of at the
  step's start state, a moving stop at the last record has its own Jacobian column, and an ignored modeled stop with an
  open window fails with `rc = -2020`.

- `ros4s` reverses error-controlled steps of `ros4` instead of fixed steps of 0.01 (`hmin`): its gradients follow
  `atol` and `rtol`, a stiff lagged bolus is right, and a solve whose first record is late (time 1000) takes as long as
  one that starts at 0.  `delay()` models keep the fixed step.
- `.rxOneStepCtl()` is removed: each one-step method has one step control.  `dop853s` keeps its stability cap, which
  dop853's own steps do not have and a reversal needs.
- The reversal of the one-step methods always runs on the small blocks of `z = (x, dx/deta)` where the model has them:
  one n x n factorisation per step for all blocks and cover sets, and entries that are zero at every step are skipped
  (results equal to rounding).
- The one-step discrete-adjoint methods (`dop853s`, `ros4s`, `radauiia5s`, ...) take the K sets of a seeded sweep as output seeds, as `liblsodaadj` does (`rxode2AdjPairSet(NULL, NULL, NULL, 0, nBase, nBase, 0, nOut, 2)`): the cover and the explicit parameter terms of each set come from the Jacobian companion's output gradients at the observations (an expansion that carries its dense lhs, e.g. the stiff ones, reads only those rows from the companion).  `.rxAdjointSeeded(pairs = list(all = TRUE, seedCover = TRUE, outSeed = ))` without directions runs it; `.rxAdjointOneStepOutputSeeds()` reports the capability.  This lets nlmixr2est's `adjointGrad = TRUE` run the solver the user chose (dop853, ros4, radauiia5) forward and backward.
- A modeled `alag()` alone (no modeled `f()`) now reaches the gradient of the one-step methods on a companion-only expansion: the bolus was recorded for the reversal only when the expansion had a bioavailability block, so the lag term of `dop853s`, `ros4s` and `radauiia5s` was silently zero (the dense expansion and `liblsodaadj` were right).
- Faster seeded reversal of the one-step methods on a companion-only expansion (results unchanged to round-off).  The stage Jacobians, dJ/dtheta and dJ/dy are the companion's value vectors read through its sparse entry lists: no dense `n(q+1) x n(q+1)` fill and no per-step block check (the block structure is checked once per subject from the entry list), a step's cover sets share one pass per stage (the explicit step reads each stage's Jacobian once for all sets, the Rosenbrock step solves the blocks of all sets together), a Rosenbrock step takes its df/dt transpose only where the forward carried the term, and the small block solves run inline instead of through four-by-four BLAS calls.  The seeded call on 20 subjects (tolerance 1e-6, one thread, CPU time) takes `dop853s` 34 / 54 / 56 ms (oral / warfarin / 5 states, 4 etas; it was 40 / 80 / 108) and `ros4s` 88 / 188 / 257 ms (168 / 682 / 1026), against 20 / 26 / 30 ms and 43 / 83 / 116 ms for one forward solve of the z model with the same plain method (about 20 ms of each of those is the `rxSolve` call itself).
- The small-block reversal of the one-step methods also covers an infusion whose stop moves with a parameter (an eta in `f()` or `rate()`), which used the dense reversal before (#2734).
- Shared core of the seeded adjoint (`.rxAdjointSeeded()`): a callback hands each
  subject's observation covectors to an engine (`rxode2AdjSeedSet()`), an adjoint
  expansion can be built without the `rx__sens_*` output slots
  (`.rxAdjointExpand(slots = FALSE)`), and the callback and layout can be kept per
  thread (`rxode2AdjTlsBegin()` / `rxode2AdjTlsEnd()`, a fixed table of heap slots, no
  thread-local storage).  Nothing reverses a solve with these yet; they are the entry
  points the engines register on, so default solves are unchanged.
- Seeded adjoint core, K-set driver: several cover sets per pass over one forward solve
  (`rxode2AdjSeedKSet()`, `.rxAdjointSeeded(passes = )`), the vector-Jacobian-product
  companion of an expansion as the reverse stages' right-hand side
  (`.rxAdjointExpand(jac = FALSE)` leaves out the dense Jacobian lhs), and plain host-C
  kernels of the companions with their parameter-only terms hoisted
  (`rxode2AdjVjpKernelSet()`).  Pair-row bookkeeping for the pair quadratures is part of
  the driver.  No engine uses these yet; default solves are unchanged.
- Seeded adjoint core, event jump records: the layout of what the forward pass records at
  a dosing event (states and model right-hand side just before and after it, infusion
  window parameters) and the forward tangent maps of a bolus and of an infusion window
  (`rk4sSJump`); no solve applies them yet.
- `.rxAdjointExpand()` gains `vjp`, `hvp`, `outputs` and `hess`: the
  vector-Jacobian-product companion of an adjoint expansion (`vjpText`) and
  its second-order block (Hessian- and Jacobian-vector products of the
  right-hand side and of output expressions), compiled by the new
  `.rxAdjointVjpModel()`.  Derivatives that are a literal zero skip
  `rxFromSE()`, which also makes `rxFromSE()` itself cheaper on them.
- `rxS()` folds an `ifelse()` whose two branches are identical, such as
  `ifelse(x > 1, 0, 0)` or `ifelse(x > 1, k, a*b)` with `k <- a*b`, to that
  branch, so derivatives taken from it no longer carry the condition (#2110).
- `method = "ros4"` solves a forward-sensitivity model (`calcSens`, the
  FOCEi inner model) with one LU of the state Jacobian per step instead of
  the dense LU of the whole state + sensitivity system: the sensitivity
  Jacobian is block lower triangular with the state Jacobian on its
  diagonal.  A theophylline FOCEi `fast = TRUE` fit on ros4 runs about 4x
  faster; solves without sensitivities are unchanged.
- `.rxSens(symmetric = TRUE)` builds the second-order forward sensitivities
  of one parameter set (`vars2 == vars`) once per unordered pair.  The
  second-order sensitivity is symmetric (`S_pq == S_qp`), so the full grid
  carries each state twice; with `q` parameters this is `q(q+1)/2` instead
  of `q^2` states per base state.  The kept states keep their names and
  equations.  Off by default; delay models keep the full grid.  Replace and
  multiply (`evid` 5/6) records and compartment turn-off act on the kept
  second-order states too.  A modeled `f()`/`alag()`/`rate()`/`dur()`, an
  `mtime()` and steady-state doses with them address the symmetric grid, and
  the `vars2`-subset grid, too (each kept pair gets the one increment its mirror
  shares), equal to the full grid to the solver tolerance.  A layout the jumps
  cannot address (a dropped pair whose mirror is not kept) is still refused.
- `.rxSens(prune = TRUE)` (default `getOption("rxode2.sensPrune", FALSE)`)
  drops structurally zero forward-sensitivity states, e.g. the depot
  sensitivity to an eta on clearance in an oral model: zero initial condition,
  no direct parameter term, and depending only on other zero states.  The
  remaining states are unchanged.  Off by default; delay models, `mtime()`
  models and models with modeled `f()`/`alag()`/`rate()`/`dur()` are never
  pruned.  Replace and
  multiply (`evid` 5/6) records and compartment turn-off (negative `cmt`) act
  on the kept sensitivity states of the event's compartment, so a pruned model
  gives the same sensitivities as the full layout there.  When every state
  prunes, `.rxSens()` returns no lines.
- Optional background model compiles: with `options(rxode2.compile.async = TRUE)`,
  a model compiled between the internal `.rxCompileAsyncBegin()` and
  `.rxCompileAsyncEnd()` runs `R CMD SHLIB` in the background (at most
  `options(rxode2.compile.jobs=)` at once) while R continues.  The library is
  joined at its first load or bind, when the model is compiled again, and at the end
  of the scope; a failed build errors there as a synchronous build does.  Off by
  default; nothing changes unless a caller opens a scope.
- The C common-subexpression pass of `rxOptExpr()` takes calls and
  `param()` statements with more than 32 arguments.  It declined them, so a
  large model (a `param()` list of many parameters) fell back to the much
  slower R walker for every chunk.  The optimized text is the same.
- The model parser looks up symbols and supported function names in hash
  tables instead of scanning every known symbol for each identifier, so large
  models (thousands of variables, as optimized sensitivity models have) parse
  faster; the parsed model is unchanged.
- The parser's tree walk passes straight through the operator-precedence
  nodes (`logical_or_expression` ... `primary_expression`) that no statement
  handler acts on, instead of running every handler on each of them; large
  generated models normalize about a third faster.  The parsed model is
  unchanged.
- Translating event data now warns when bolus doses go into a compartment
  with a modeled `rate()`/`dur()` (data `rate` is not `-1`/`-2`, so the
  model value is silently ignored), and when doses request a modeled rate
  (`-1`) or duration (`-2`) the model does not define.
  `rxSolve(checkModeledRateDur = FALSE)` (and
  `etTrans(checkModeledRateDur = FALSE)`) turns the check off (#1794).
- Model statements whose value cannot change within a subject -- they read
  no time, state, random draw or smoothly interpolated (linear, spline,
  pchip) covariate, directly or through earlier statements, including if/else
  blocks with such a condition -- are computed once per subject instead of in
  every right-hand-side and output call, and again only when a
  locf/nocb/midpoint covariate they read changes.  This covers the log-normal
  individual parameters (`exp(theta + eta)`) and the parameter-only
  expressions of FOCEi sensitivity models.  The values are recomputed after
  each subject initialization; `options(rxode2.subjConstCovKey = FALSE)` runs
  statements reading a time-varying covariate per call instead, and
  `options(rxode2.subjConst = FALSE)` turns this off (#1726).  User R
  functions, `rxFun()` C functions and other packages' C functions count as
  depending only on their arguments; register one with `rxImpureFun()` to
  keep its lines per call.

- `rxOptExpr()` gives an expensive call (`exp()`, `log()`, `pow()`, ...) its own
  temporary by default, even when it appears only once
  (`options(rxode2.optExprExpensive = FALSE)` restores the old behavior), so a
  parameter-only call inside `d/dt()` or another per-call line becomes a
  statement the subject-level values compute once per subject (#1726).

- Downstream packages that run several models on one solve enable each for
  the solve with `rxSubjConstEnable()`, give each its own block of
  subject-level values with `rxSetIndCache()`, and clear an individual's
  values after changing its parameters with `rxSubjConstClear()`
  (function-pointer slots 114-116, #1726).  A model not enabled computes every
  statement per call, as before.

- `rxSolve()` warns when a multi-row `params` data frame or matrix has an
  `id` column that does not list the data's subjects in data order; rows are
  still used by position.  `rxControl(warnIdSort = FALSE)` silences it, so the
  documented option works again, and data with one subject is exempt (#1520).
- `simeta(n)` and `simeps(n)` re-simulate only the `n`-th ETA/EPS inside a
  model, keeping the others; a correlated element is drawn conditional on
  the others.  The index counts the omega/sigma as given, before items with
  zero variance or supplied in `params` are dropped; an index past the given
  omega/sigma is an error (#1793).
- `rxOptExpr()` repeats its common-subexpression search until nothing more is
  shared.  One pass only shares the innermost repeats, so an expression that
  repeats once its own repeated parts are temporaries (`f(exp(a + b))`
  written several times) was left as written.  It also shares the
  `linCmtB()` calls that only read the record's state, when a model writes
  them more than once (the value, the stored Jacobian, amounts and gradient,
  the second-order and eta-space carry reads); a `linCmtB()` call that
  changes the kernel's state is never shared, and no read is shared across one, so a FOCEi gradient model of a `linCmt()`
  fit makes far fewer `linCmtB()` calls per record.
- Models can now write one-dimensional partial differential equations by the
  method of lines: `grid(x, from, to, n)` declares a grid, `d/dt(C[x])`
  declares a gridded state expanded into ODE states `C_1, ..., C_n`, with the
  difference operators `d2x()`/`dx()`, the boundary conditions `value()` and
  `flux()`, `integrate()` and point values `C[x = value]` (see `?rxPde`,
  #1759).  Piping a `grid()` line replaces the grid of that name, and
  `.rxPrune()` expands the grids first, so forward sensitivities and nlmixr2
  (FOCEi) estimation of these models work.
  The new article "Partial differential equations" walks through them.
- A `grid()` size may be a fixed `ini()` value (`nx <- fix(50)`,
  `grid(x, 0, 1, n = nx)`), and `ini(nx = 100)` then refines the grid
  (#1759).
- A PDE state may be on two grids: `d/dt(C[x, y])` expands into states
  `C_i_j`, with `d2x()`/`d2y()`/`dx()`/`dy()` along each grid, `value()` and
  `flux()` on each edge (a `value()` may use the other grid's coordinate),
  `integrate(C, x, y)` over both grids or `integrate(C, x)` over one, and
  bilinear point values `C[x = a, y = b]` (#1861).
- `rxSolve(method = "cvode", cvodeLinSolver = "band")` now uses a banded
  linear solver, with the bandwidth taken from which states each `d/dt()`
  depends on; it was an alias of `"dense"` before.  This speeds up large
  method-of-lines PDE grids (#1759).
- `crossTime(expr, direction)` is the first time `expr` crosses 0, located
  by root finding on the solved trajectory (for every ODE method), and
  `crossValue(expr, direction)` is 0 once crossed and `expr` until then, so
  a threshold-crossing time can be a model prediction (#1774).  The solver
  watches `expr` while it integrates, so a crossing that returns between two
  records is still found, and its sensitivities follow the implicit-function
  rule `-(dg/dp)/(dg/dt)`, so a crossing-time endpoint can be fitted with
  'nlmixr2' (FOCEi).
- The model-building piping functions moved here from 'nlmixr2lib':
  absorption (`addDepot()`, `addTransit()`, `addWeibullAbs()`,
  `addZeroOrderAbs()`, `addSecondAbsorption()`, `convertTransitMtt()` and
  their `remove*()`/`convert*()` partners), distribution and elimination
  (`addPeriph()`, `removePeriph()`, `convertMM()`, `addCmtProp()` and
  friends), pharmacodynamics (`addDirectLin()`, `addEffectCmtLin()`,
  `addIndirect()`, `addBaseline*()`, `convertEmax()`, `convertKinR0()`,
  `fakeCc()`, ...) and parameter helpers (`addEta()`, `addResErr()`,
  `pkTrans()`, `defaultCombine()`, ...).  This includes the second transit
  chain in `addSecondAbsorption(delay = "transit")` and the new
  `convertTransitMtt()`.  `addEta()` reads the `rxode2.etaCombineType` and
  `rxode2.priorEta` options, falling back to the `nlmixr2lib.*` ones.
- `addSecondAbsorption(type = "zero")` now builds Monolix's zero-order
  double-absorption route (`Tk02`): a modeled `dur(central)` input,
  apportioned by the same logit `F1`, instead of an extra `depot2` with
  a `ka2` rate.  The `splitInfusionBolus()` targets put the
  modeled-duration compartment first so the split promotes it.  A
  zero-order second path combined with `delay = "transit"`, or with a
  zero-order first path, now errors: neither can be expressed with one
  modeled duration per compartment.
- A failed ODE solve now names the states involved: it reports the states
  that are non-finite in the last accepted state or after the failed step,
  and suggests rescaling or a per-state `atol` when the states span 8 or
  more orders of magnitude.  The methods that check each right-hand-side
  evaluation (eg `f45`, `dop54`, `euler`) and `dop853` also name the states
  whose derivative was non-finite, with their values.  A successful solve
  records nothing (#1805).
- `convertAbsSequential()` now covers the transit-delay forms of the
  Monolix sequential double-absorption library, not only lag times.  A
  second path with no delay gains the sequential lag (`Tlag2 = Tk01`),
  a lag path is tied to `Tlag1 + Tk01` when the first path has a lag,
  and a transit chain is reparameterized to `Mtt2 = Tk01 + diffMtt2`
  (or `Mtt2 = Tlag1 + Tk01 + diffMtt2`), estimating `diffMtt2`.
- `addSecondAbsorption(delay = "transit")` gains
  `transitType = "analytic"`: the second path's delay is the `transit()`
  pseudo-function from `Mtt2`/`Ktr2` instead of `transitB` states.  The
  dose fraction moves into transit()'s bioavailability argument, and a
  split to a `transitDose()` compartment becomes a phantom dose, so the
  analytic and ODE forms solve the same profile.  The delay converters
  detect the analytic form as well.
- `convertAbsForceLongerDelay()` now ties a transit-chain delay as well
  as a lag time: `Mtt2 = Mtt1 + diffMtt2` for two transit chains,
  `Mtt2 = Tlag1 + diffMtt2` or `Tlag2 = Mtt1 + diffTlag2` for the mixed
  cases.  Each chain is converted to its mean transit time first.
- `addTransitAnalytic()` adds the other transit form: the delay is
  evaluated with the `transit()` pseudo-function from an estimated
  `Mtt` and `Ktr` (implied `Mtt * Ktr - 1` compartments), with doses
  still recorded on `depot`.  It complements `addTransit()`, which
  builds one ODE state per compartment and estimates `ktr`;
  `removeTransitAnalytic()` undoes it.  The two forms agree at
  `Mtt = N/ktr`, `Ktr = ktr`.  `addTransitAnalytic()` may run before or
  after `addSecondAbsorption()`: in a split model it moves the first
  path's fraction into `transit()`'s bioavailability, and it accepts
  the deprecated `model =` alias like the rest of the family.
- `addSecondAbsorption()` now defaults its fraction to 0.5, the
  library's default, and `libraryNames = TRUE` names the parameters it
  adds the way the library does (`F1` for the fraction, `Tk01` for the
  zero-order duration).  `addBioavailability()`/`addBioavailabilityLogit()`
  accept an `f1` argument to name the fraction.
- `addMetabolite()` now covers the library's metabolite variants:
  `nperipheral = 1` or `2` adds metabolite peripheral compartments
  (`<metab>Peripheral1`, `<metab>Peripheral2`) exchanging with the
  metabolite's central compartment (`k12m`/`k21m` and `k13m`/`k31m`), and
  `elimination = "mm"` gives the metabolite Michaelis-Menten elimination
  (`vmm`/`kmm`) in place of `clm`/`vm`.  Both apply to either
  `transform =` form.  `removeMetabolite()` removes them.
- `addFirstPassEffect()` adds a first-pass effect to a
  parent-metabolite model: one dose on the parent's depot is split with a
  logit `fd` (initial 0.5) between the parent (absorbed at `ka`) and the
  metabolite (absorbed at `kam`, or zero-order over `tk0m`).  An existing
  metabolite compartment gets the absorbed input added to its equation.
  With `apportionment = FALSE` the parent's depot drains into both
  compartments, so the split follows `ka` and `kam`.
- `addMetabolite(transform = "rate")` adds the library's transfer form:
  a free parent-to-metabolite rate `kpm` added to the parent's total loss
  (`- kpm * central`, `+ kpm * central` into the metabolite), with an
  optional metabolite-to-parent back-transfer `kmp` (`reversible = TRUE`).
  It conserves mass when the parent is not eliminated, and
  `removeMetabolite()` removes its transfer terms.
- `addMetabolite()` adds a terminal metabolite compartment: a logit
  fraction `fm` of the parent elimination flux forms the metabolite
  (`clv` or `kel` parent parameterization), which has its own `clm` and
  volume and a `Cm` concentration; `removeMetabolite()` undoes it.
- The model directive `transitDose(cmt)` makes `etTrans()` translate
  bolus records on `cmt` to phantom doses: the record's amount drives
  `transit()` but is not added to the compartment, so ordinary dosing
  records need no `evid = 7`.  `addTransitAnalytic()` and
  `addSecondAbsorption(transitType = "analytic")` write it.
- `rxControl(covsInterpolation=)` gains `"spline"` (a natural cubic spline)
  and `"pchip"` (a monotone piecewise cubic Hermite interpolant that does not
  overshoot) for smooth time-varying covariates; the boundary value is held
  outside the data, and two values give linear interpolation (#1804).
  The model selects them per covariate with `spline(cov)` and `pchip(cov)`,
  like `locf()`; `spline` and `pchip` stay usable as variable names.
- `rxImpureFun()`/`rxRmImpureFun()` register user R functions, `rxFun()` C
  functions or package C functions that draw random numbers, keep state or
  have side effects.  `rxOptExpr()` never shares their calls and
  `rxode2.fullOpt` keeps them in every generated function; unregistered
  functions are treated as pure (#1783).
- The `linCmt()` sensitivity carry that nlmixr2est uses for a
  time-varying covariate is now kept in each model's solve buffer
  (`ind->solve`), like the sensitivities: the model has one carry state per
  (compartment, carried pair) it uses, added after the `linCmt()`
  sensitivities, left out of the ODE integration and not shown as output
  columns.  The carry is no longer
  capped at 8 pairs, so an IOV model whose occasion etas each need one can
  be carried, and a model without the carry stores nothing for it
  (`linCmtCarryMaxPairs()` reports no cap).  rxode2 now needs rxode2lincmt
  0.1.1.9000.  A state saved by `rxSaveState()` from an older build is
  refused by `rxLoadState()`, as for any change of the solver structs.
- Each generated C function now evaluates only the model statements its
  outputs depend on: the ODE right-hand side skips calculated variables
  nothing integrates, the calculated-variable function skips the
  sensitivity right-hand sides it never reads, and `f()`/`alag()`/`rate()`/
  `dur()` evaluate only their own inputs.  Results are unchanged;
  `options(rxode2.fullOpt = "none")` restores the previous code generation.
- Second derivatives of a `linCmt()` model are now exact: differentiating a
  first-order `linCmt()` sensitivity again gives the second-order
  `linCmtB()` reads of 'rxode2lincmt' (`which1 = -20` amounts, `-21`
  concentration), and the model asks the solve to keep them
  (rxode2lincmt#17).  Before, the curvature of the linear system was
  dropped: such a derivative was `0`, which made the exact inner Hessian of
  an `ll()` + `linCmt()` model in 'nlmixr2est' refuse a diagonal term and
  silently lose the linear system's part of an off-diagonal one.
- A first derivative of a `linCmt()` model translated back into its
  symengine environment (`rxToSE(x, envir = )`), or carried through a
  chained `rxFromSE()` derivative, keeps the linear system: the solved
  states (`central`, `rx__sens_central_BY_p1`, ...) are read from it rather
  than treated as constants, and a raw sensitivity-column read is written
  back as its state name.
- The model language has `clamp(x, lo, hi)`, the same as
  `min(max(x, lo), hi)` (and differentiated the same way); a call with
  other than three arguments, or with literal bounds `lo > hi`, is a parse
  error (#1750).
- A reset (`evid` 3 or 4) now cancels the doses of the records before it that
  have not yet entered -- the remaining `addl` repeats and lagged (`alag()`)
  doses -- as NONMEM does, in both tie orders.  `rxSolve(resetCancelsPending =
  FALSE)` (and `etTrans(resetCancelsPending = FALSE)`) gives them after the
  reset as before (#1720).
- An iterated steady-state bolus or infusion is now found as the fixed point
  of the one-cycle map with Anderson acceleration (`rxControl(ssMethod =
  "anderson")`, the new default), so a slowly accumulating state (long
  half-life, slow peripheral compartment, Michaelis-Menten elimination near
  capacity) converges in tens of cycles instead of hundreds or thousands and
  closer to the true steady state.  It falls back to plain iteration when no
  steady state exists; `ssMethod = "iterate"` restores the previous
  behavior (#1762).
- Random effect shape transforms `etaBoxCox(eta, lambda)`,
  `etaJohnDraper(eta, lambda)`, `etaYeoJohnson(eta, lambda)`,
  `etaHeavyTail(eta, theta)`, `etaLogit(eta, theta1, theta2)`,
  `etaSinhAsinh(eta, eps, delta)` and `etaTukeyGH(eta, g, h)` (Petersson et
  al. 2009) for skewed, heavy-tailed and bounded random effects, with exact derivatives in both arguments that
  stay finite through the identity shape (via the new `exprelD()` and
  `absPowLog()`).  In a
  model, named arguments expand into the native call; the R functions run the
  same C code.  See the new article "Skewed and heavy-tailed random effects"
  (#1751).
- Groundwork for solving on GPUs (OpenCL): each function in the
  translation tables now registers whether it is `gpuSafe` (like
  `threadSafe`), the parser records whether a whole model is GPU safe in
  `rxModelVars()$flags["gpuSafe"]`, and a GPU-safe model is also written as
  OpenCL C derivative/Jacobian code.  The device code covers the math
  builtins, the neural network activations, `probit()`, the
  transform-both-sides functions, the incomplete gamma/beta families and the
  Student t functions, including the transform-both-sides values
  (`rx_lambda_` etc.); random draws, `linCmt()`, Bessel functions and
  `llik*()` are not GPU safe.  `rxode2parseGetTranslation()` keeps its
  columns.

- Per-trajectory device integrators for GPU solving, in OpenCL C that also
  builds as host C: `rkt54` (Tsitouras 5(4)), `vern76` (Verner 7(6)),
  `ros54p` (Steinebach's Rosenbrock 5(4), Rodas5P) and the AutoSwitch
  composites `"rkt54+ros54p"`/`"vern76+ros54p"` following the
  `autoSwitch*` rules.  GPU-safe models may now use `delay()`: each subject
  keeps a dense-output history and steps land on the breakpoints of the
  constant pre-history.
- OpenCL runtime for the device integrators: each round integrates every
  waiting subject over its own interval, one subject per work-item, and keeps
  each subject's AutoSwitch state and `delay()` history on the device between
  rounds.  rxode2 calls OpenCL through the context and kernel of the
  suggested `OpenCL` package and neither links OpenCL nor needs its headers;
  the same round also runs as host C on OpenMP threads.  `rxGpuInfo()` lists
  the OpenCL devices and whether each supports double precision.  `ros54p`
  uses the model's analytic Jacobian (generated symbolically when the model
  has no `df()/dy()` lines, as for the other Rosenbrock methods) and skips
  the time derivative for models that do not read time.
- `rxSolve()` methods `"gpuT54"`, `"gpuVern76"`, `"gpuRos54p"`,
  `"gpuT54+gpuRos54p"` and `"gpuVern76+gpuRos54p"` solve with the device
  integrators in batched rounds: events (doses, steady state, lag times,
  covariates) stay on the host and each round integrates every waiting
  subject on an OpenCL device or with the same code on CPU threads.
  `rxControl()` gains `gpuBackend`, `gpuDevice`, `gpuPrecision` and
  `gpuBatch`.  A model that cannot run as device code solves with the host
  counterpart of the method.  Each subject integrates with its own
  tolerances, so `tolFactor` and `atolRtolFactor_()` apply per subject.
  A solve set up from C (as nlmixr2est's estimation methods do) installs
  its GPU setup there, once; when the model cannot run as device code it
  integrates with the host counterpart.  Repeated solves on that setup
  (nlmixr2est's SAEM iterations) round every subject at once, and each
  double-precision OpenCL round waits on the device once.
- With `options(rxode2.gpuTimeline = TRUE)` the GPU methods integrate each
  subject's whole timeline in one launch per solve instead of a round per
  event interval, when the subjects' events do not depend on their states
  (observations, boluses and infusions with a fixed rate or duration; no
  steady state, resets, modeled bioavailability, lag, rate or duration,
  `mtime()`, `evid_()` or `delay()`) and the model never reads an lhs
  before assigning it.  The results are the same as the rounds' (to
  rounding when several doses into one compartment share a time).
- The GPU methods' device code computes the statements that depend only on
  parameters (such as `ka <- exp(tka + eta.ka)`) once per integration
  interval instead of at every derivative evaluation.  It uses the same
  subject-level classification as the host code, so an `if`/`else` block
  with a subject-level condition and lines computed from earlier
  subject-level lines qualify too, and only the statements reading a
  covariate that changes within the interval are computed per evaluation.
  Their values are kept per subject and computed again only when a
  parameter they read changes; `options(rxode2.subjConst = FALSE)` computes
  them at every evaluation instead (#1901).
- OpenCL launches size their work groups from the device so every compute
  unit gets work; `options(rxode2.gpuLocalSize = 0)` leaves the size to the
  driver.
- `rxOptExpr(expensive = TRUE)` (or `options(rxode2.optExprExpensive =
  TRUE)`, which estimation methods calling `rxOptExpr()` follow) also gives a
  single call to an expensive function such as `exp()` inside a larger
  expression its own temporary, so the GPU methods compute the ones that
  depend only on parameters once per interval.
- `rxMemoryEstimate()` (and so `rxSolve()`'s out-of-memory check) now counts
  the GPU methods' per-slot host workspaces and the per-thread `evid_()`
  push pools, and reports the GPU device buffers separately.  An OpenCL
  solve whose buffers do not fit on the device, or whose largest buffer
  exceeds the device's single-allocation limit, stops with a message to
  lower `rxControl(gpuBatch=)`.  Out-of-memory chunking counts the per-slot
  and per-thread buffers as fixed, and a GPU solve replays from its
  `serializeFile=` state on that state's own thread slots.
- An adjoint method's backward pass now takes its per-subject and per-ss-dose
  work from a per-thread arena at the end of the solve buffer, sized at solve
  setup, and `rxMemoryEstimate()` counts it (`adjointWork`).
- New host method `"ros54p"` (Rodas5P, Steinebach's L-stable Rosenbrock 5(4)
  with the analytical Jacobian) and its AutoSwitch composites `"t54+ros54p"`
  and `"vern76+ros54p"`.  It evaluates the time derivative only for a model
  that reads time (`rxModelVars()$flags["timeDep"]`) or a covariate that
  changes over the interval.

- `rxSymInvCholCreate()` builds block-diagonal omegas with
  `lotri::lotriMat()` instead of `Matrix::bdiag()`, removing the
  first-use `Matrix` namespace load (#1675); `Matrix` is no longer
  suggested.

- A modeled infusion rate (`rate(cmt)`, `RATE = -1`) or duration (`dur(cmt)`,
  `RATE = -2`) is now re-read at each data record until the dose is
  delivered, so a covariate or `time` change during the infusion changes it.
  A new rate moves the end of the infusion; a new duration ends it at its
  start plus that duration, or stops it when that time has passed.  By
  default the value read at a record holds until the next record; with
  `nonmem = TRUE` a rate follows NONMEM's `R1`, read with the record that ends
  each interval, and a duration stays fixed like `D1`.  It used to stay at the
  value read at the dose; `rxSolve(rateAtDoseTime = TRUE, durAtDoseTime =
  TRUE)` restores that.  For a model with `rate()` or `dur()`, `etTrans()`
  now also marks the records that are not data records (`addl` repeats and
  the records a dose expands to), so they do not end an interval (#1586).

- `rxSolve(addlCovAtTime =)` sets which records an `addl` repeat that does
  not keep its covariates reads when a data record falls at exactly its time
  and the covariate is filled from earlier records (`locf`, or `midpoint` and
  `linear` with `naInterpolation = "locf"`).  By default (`TRUE`) that record
  counts, so the repeat reads the value in effect at its time, as
  `addlKeepsCov = FALSE` imputes it.  With `FALSE`, the default with
  `nonmem = TRUE`, only the records before the repeat count, as NONMEM reads
  them.

- `rxSolve(doseAtRecord = TRUE)`, on by default with `nonmem = TRUE`, reads a
  dose's `f()`, `alag()`, `rate()` and `dur()` at the dose's own data record,
  as NONMEM reads `F`, `ALAG`, `R` and `D` from the one record a dose has.
  An infusion's stop then removes the rate its start added and ends at the
  start's lagged time plus the duration, and the records a dose expands to
  (an infusion's stop, a steady-state dose's companions) read the dose
  record's covariates, also when `alag()` moves the records.  By default
  rxode2 keeps reading each of these records at its own time and with its
  own covariates, so a covariate or `t` that changes during an infusion can
  change when its stop falls and what rate it removes.  `etTrans()` records
  the records a dose expands to in a new `rxDoseRow` attribute.

- The record walk `rxSolve()` lays out its output rows with (which records
  are rows, the reset time shift, the `addDosing` dose columns) is exported
  to downstream packages through the function-pointer table as
  `rxDfWalkInit()`, `rxDfWalkStep()` and `rxDfWalkDull()` (slots 105-107),
  so a package solving through rxode2 lays out `rxSolve()`'s own rows
  (nlmixr2/nlmixr2est#1356).

- `rxSolve()`'s keep columns and factor-column templates are exported the same
  way: `rxDfKeepSetup()`, `rxDfKeepFirst()`, `rxDfKeepRow()`, `rxDfKeepCols()`
  and `getDfLevels()` (slots 108-112) read and type a row's keep columns as
  `rxSolve()` does (nlmixr2/nlmixr2est#1356).

- Generated model functions set the thread's subject for the random-number
  helpers on each call only when the model can draw random numbers (an
  `rx*()`/`ri*()` draw, `simeta()`/`simeps()`, a user function or another
  package's C function), saving that per-call cost elsewhere (#1726).

- `_update_par_ptr()`, called by every generated model function, returns
  before its steady-state time check when the model has no covariates (#1726).

- `rxSolve()` defaults `indOwnAlloc` to `NA`, as `rxControl()` documents: each
  individual gets its own arrays only when the model can push events
  (`evid_()`, `bolus()`, ...); other models use the shared buffer.  The
  default had been `TRUE`, which `rxMemoryEstimate()` did not count.

- Setting up a subject reads the thread id once instead of once per
  per-thread buffer.  The id is thread-local storage in a `dlopen()`ed
  library, which older glibc (2.35, for one) serves on a slow path for the
  rest of the session once a later library with thread-local storage loads.
  The subject also records its thread slot (`ind->solveThread`), read by
  `rxode2IndSolveThread()` (function-pointer slot 117), so code called per
  record, such as `linCmt()` in rxode2lincmt, can index its per-thread pools
  without that read (#1726, #1896).

- `rxode2IndNAllTimes()`, `rxode2OpNumLinCarry()` and
  `rxode2IndLinCmtCarryRow()` (function-pointer slots 118-120) give
  rxode2lincmt the `linCmt()` carry fields, which it had read through
  host-table rows that the released rxode2 cannot compile against
  (nlmixr2/rxode2lincmt#37).

- `rxDfSolveRefused()` (slot 113) tells a downstream package whether
  `rxSolve()` would refuse the current solve (a `NA` event time, a model
  `method = "vv"` cannot integrate, a single subject that failed, ...) rather
  than return it with `NA` rows; `rxSolve()` decides with the same code
  (nlmixr2/nlmixr2est#1356).

- The explicit Runge-Kutta `"s"` methods (`dop853s`, `rk4s`, ...) record every
  stage of every step only for the discrete adjoint.  A solve with no adjoint
  skips the recording, which gives the same results and a shorter solve time.
- `rxPrune()` rewrites `if`/`else` and string levels with a C walker of the
  parsed model instead of the recursive R walker, with identical output; the
  R walker stays as a fallback (`bench/rxPrune.R`, #1772).
- The compiled right-hand side (`dydt()`), its Jacobian and the
  matrix-exponential / inductive-linearization functions interpolate only the
  time-varying covariates and data columns they read.  Before, every call
  interpolated every covariate, including `DV` (or another data column) that
  only the model outputs read, as in an `ll()` endpoint; the outputs, initial
  conditions and dosing functions still update all of them.  Results are
  unchanged.
- `rxSolve()` no longer expands the `addl` repeats of a dose past a
  subject's last record when only observations are returned
  (`addDosing` `FALSE` or `NULL`); a long `addl` series with a short
  observation window now solves quickly instead of failing with "excess
  work".  Results are unchanged; `addlDropPastObs = FALSE` (also an
  `etTrans()` argument, off there by default) keeps every repeat (#1798).

- The model variable `rxSsAdvance` is `1` while the solver advances a
  steady-state dose and `0` otherwise, so `d/dt(auc) <- (1 - rxSsAdvance)*cp`
  keeps the steady-state history out of an accumulating compartment; an
  `ss = 2` dose keeps such a compartment's value rather than adding it to
  itself (#1797).

- `rxSolve(ssCmt =)` names the compartments the steady-state advance solves,
  or with `-` the ones it leaves out (`ssCmt = "-auc"`).  A compartment left
  out, with its sensitivities, is not tested for convergence and keeps its
  value from just before the steady-state dose, so an AUC compartment no
  longer runs the advance to `maxSS` (#1797).
- `rxSolve()` spends less time per subject outside integration: each
  subject's solve is timed with a monotonic clock read in user space instead
  of `clock()`, a system call, and the subject array is zeroed once per solve
  and reused by the next solve of the same size.  A
  100,000-subject solve of a one-state model is about twice as fast (#1745).

- `rxSolve()` now leaves `indOwnAlloc` to the model by default (`NA`, as
  `rxControl()` documents): only a model that uses `evid_()`, `bolus()`,
  `tte()` or another event-pushing function gets per-subject arrays, so other
  models skip a per-subject allocation and free (#1745).

- Covariate updates are cheaper, with identical results.  A covariate that
  holds one value (and no `NA`) in every record of a subject is set from
  that value without a search (spline interpolation excepted), and the
  interval search for a time between records starts at the interval of the
  record being integrated toward.  Models that read a time-varying
  covariate in the ODE and fits whose subjects carry constant covariates
  spend less per right-hand-side call.
- The function-pointer table (`.rxode2ptrs()`) has a new element named
  `rxode2LinCmtSolveErr`, a solve-error recorder that `rxode2lincmt` finds by
  name.  A `linCmt()` allocation failure on any solve thread is now raised as
  an R error after the solve loop instead of crashing R (#2286).
- Sensitivity rows that the model structure makes zero are no longer built: a structural pattern from the expression graph (`.rxSensPattern()`) is applied before the tangent states are derived.
- A model text is parsed fewer times: the `rxOptExpr()` passes after the first read the previous pass's text, and `rxode2()` of a plain model skips its second parse.
- The optional helpers of the generated model C (`_max()`, `_min()`, the
  transit and `delay()` helpers, ...) are now `static`, so the compiler drops
  the ones a model does not call and compiling a small model is faster.

## Bug fixes

- Two lagged dose rows at one time with different covariates
  (`addlKeepsCov = FALSE`) keep both: the later row holds from there on, as
  without `alag()` (#3220).

- A table `etTrans()` translated for one model and solved with another keeps
  the covariates that are constant in each subject (#3204), and the levels of
  its character and factor covariates.  `iCov` still replaces such a covariate.

- `method = "bs"` with `dense = TRUE` evaluates the model at its own times
  when a step runs on past an observation.  A switch such as `if (tad() > 1.1)`
  or a covariate that changes at observations gave wrong amounts without a
  message (#3256).

- `rxNorm()` keeps the `cmt()` lines of compartments that `splitBolus()`,
  `f()` and the like named earlier, so the normalized model numbers its
  compartments as the original does (#3264).

### Plotting

- A derivative of order 3 of a function without a derivative rule (`rxD()`) is refused with the function's
  name.  It was a difference of differences of differences with the step of a first derivative, which is rounding
  noise (100% wrong); first and second derivatives are unchanged.
- The adjoint expansion of a model with `w <- lag0(wt)` (or `lag()`, `diff0()`) read by `d/dt()` no longer
  stops with "parameters required: w".

- `geom_cens()` now transforms `limit` with the `y` axis; on a log axis the band
  was drawn over the wrong interval (#3188).

- Solving a subject with many fixed rate or duration infusions no longer costs
  the square of their number (#3115).  The start and stop of an infusion are
  paired up front, per subject, so each is one read where the scans walked
  every dose of the subject for every infusion record; `etTrans()`'s own
  pairing of the infusions those scans would pair wrongly (#1348) stands.  One
  subject with 4000 data-table infusions solves in 0.007 s rather than 0.184 s,
  and the time now grows with the number of infusions rather than its square.
  Modeled rate and duration infusions (`rate = -1`, `rate = -2`), and any model
  that pushes its own doses (`evid_()`, `bolus()`, `infuse()`, ...), keep the
  scans.

- `rxSolve(addDosing = TRUE, subsetNonmem = FALSE)` now reports `amt` and
  `rate` of `0` for the stop record of two overlapping same-rate infusions
  (the pairing of #1348), where it reported the negated rate before.  That is
  what it already reported for the same record in data whose infusions
  `etTrans()` does not pair, so the two agree now.

- A model that pushes its own doses (`evid_()`, `bolus()`, `infuse()`, ...) no
  longer corrupts the heap when one of its subjects fails to solve (#3213).
  A push grows the subject's record count during the solve, and wiping the
  failed subject's states wrote one value past the end of the array it was
  given; the wipe now stops at what the subject was allocated.  The solve
  reports the failure as it always did.

- A model whose text is exactly as long as the longest file path (1024 bytes on macOS,
  4096 on linux) is no longer taken for a file name, which stopped with `empty buf for
  FILE_to_parse` or `cannot open the connection` (#3161).

- A table `etTrans()` translated for a model can be solved with an implicit method (`ros4`, `radauiia5`, ...):
  the model with the Jacobian uses it as it is.  It was translated again, which lost the covariates that are
  constant in each subject ("parameter(s) are required for solving"), or, when the parameters also held one,
  used that value instead of the data's (nlmixr2est#2647).

- `ssMethod = "anderson"` now reaches the steady state of higher-order sensitivity states of a slowly
  eliminated compartment: the orders are accelerated in turn instead of all at once, where round-off decided
  whether it gave up (with the "did not converge within 'maxSS' doses" warning).

- The size of the chunks of an automatically chunked solve no longer counts the kept adjoint step records
  (`adjointKeep` of `rxMemoryEstimate()`) against the free RAM: they are held already.  A session that had
  solved with an adjoint method could cut a later solve with such a model into chunks of one subject.

- Changing a column of an event table with many subjects (for example `ev$occ <- ...`), `ev[i, ]` and
  expanding `addl` no longer read the whole table once per subject.  With 2500 subjects one column assignment
  allocated about 10 GB of temporary memory, and in a long R session could end in
  "Cannot allocate memory" at the next process start.
- `rxSolveFree()` clears the per-subject solver counters, which pointed into the memory it frees.  Code that
  read them before the next solve read freed memory.

- A user function with more than one statement, defined inside a model function, is no longer written as `NULL` in `ui$fun`.
  The function was lost when the model was printed, and fitting it with nlmixr2 failed with "function '...' or its
  derivatives are not supported in rxode2".

- The second-order sensitivity to the `f()`, `rate()` or `dur()` parameter of a steady-state dose (and its mixed
  terms) is now right when the right-hand side reads `t`.  It was off, without a message, by 7 to 16 % in the example of
  the issue and by more than 40 % in others; the derivatives of the right-hand side were read at the record's time
  instead of the time of the steady-state cycle (#3135).

- Forward sensitivities of the lag time of a steady-state dose (bolus, `rate`, `dur`, modeled rate or duration,
  `ss = 1` and `2`, default `ssAtDoseTime`) are now right when the right-hand side reads `t`.  They were off, without a message, by up to
  40 %, as were the second-order columns with the lag.  The adjoint methods now serve an eta in such a lag instead of
  declining it (#3104).

- The adjoint methods (`liblsodaadj` and the one-step `s` methods) evaluate the derivative of a modeled `alag()` as the
  solve read it for each dose and infusion stop: at that record (covariates, `newind`), at that time and with that dose
  history.  Wrong or refused before: `alag()` that reads `dose()`, `dosenum()`, `tad()` or `t` when doses overtake each
  other, repeat (`addl`) or share a time; `newind`; `covsInterpolation = "nocb"` with `addl`; for the `s` methods also a
  covariate that changes between the doses.

- The adjoint methods (`liblsodaadj` and the one-step `s` methods) are now right for a steady state that depends on where its
  search starts: a constant state (`d/dt(base) = 0; base(0) = exp(tb)`), a total that the equations conserve (free and bound
  receptor), linear or not.  The sensitivities after the `ss` dose were wrong without a warning; with a continuous infusion
  all of them were.  Such a subject is now reversed over the periods of the search from its own start (the state before the
  dose where a state has no initial condition), and declined with a warning when these do not lead to the solved state.
  A solve that stops before the steady state is reversed over the periods it ran when their number is fixed (the fewest
  periods, or `maxSS`); when the tolerance ends the search later, the number moves with the parameters and the derivative
  is the one of the steady state.  A search that `maxSS` cut off gets the steady state's derivative only when its periods
  have forgotten the start, and an accumulator of an accumulator (`d/dt(a) = x*x` with `d/dt(x) = kin`) is reversed
  over every period.
  A state that needs more than `maxSS` periods is solved directly instead of cut off, an accumulator such as
  `d/dt(auc) = central` no longer spoils the other sensitivities (its own are those of the periods the search ran, as
  in forward sensitivities), and the adjoint methods take `ss = 3` where they take `ss = 1`.  A search that stops early
  is reversed as it ran: all its periods, the first dose where the start still holds it, and the last part of an
  interval of a lagged bolus.  A constant state keeps the derivative of its initial value under a continuous infusion,
  and an ignored copy of a split bolus no longer drops the steady state's term.
  A lagged steady-state infusion longer than `ii` into a compartment with a modeled `f()`, a constant one too, or with a
  modeled `rate()` / `dur()`, gave wrong values; `liblsodaadj`, `dop853s`, `ros4s` and `radauiia5s` now reverse it, also
  at a lag of 0 or of a multiple of `ii`, and with an `f()` that reads the time at a lag longer than `ii`.  A
  steady-state infusion exactly as long as `ii` with a modeled lag of 0 no longer gets a term of that lag.

- A dot in a parameter or variable name (`eta.cl`) no longer stops with a symengine parse error in the adjoint companions
  (`.rxAdjointExpand()` with `hvp` or `outputs`), the sensitivities of a model with `delay()` or with `lag()` of such a
  variable, and `rxSumProdModel(expand = TRUE)`.  A switch at a dotted time (`t >= t.on`) that falls on a moving
  `mtime()` is refused again; its forward sensitivity was doubled.

- Adjoint sensitivities of an initial condition that reads a time-varying covariate (`central(0) <- exp(tb) * WT`): the
  derivative is read with the covariates the solve itself used there: at the start, at every reset (`evid = 3` / `4`)
  and at a steady-state dose.  `rxSolve()` does not change.  Every adjoint method used the first record's covariates after a reset, and the second-order
  pair rows of `liblsodaadj` those of an observation, without a warning.

- The adjoint methods refuse a dose whose lag time is exactly 0 when `f()` reads a `nocb` or `midpoint` covariate that
  changes right after the dose's record: the solution has no derivative there.  A number was returned before.

- `rxSolveAdjointRk4()` and `rxSolveAdjointSeeded()` refuse a model with `linCmt()`; its sensitivities were meaningless.

- An `alag()` that reads the dose history (`tad()`, `tlast()`, `tfirst()`, `dose()`, `podo()`, `dosenum()`) is now read
  again at each lagged dose's data time, so an `addl` repeat is timed with the doses before it, as the same dose written
  as a row is; it used to depend on whether a record fell at that time.

- A translated event table without the `.rxAdded` column no longer splits the doses of `splitBolus()` or
  `splitInfusion()` a second time when many doses fall at the same time.

- `eventSens = "fd"` sensitivities are now reset at replace, multiply and compartment-off records, as with `"jump"`;
  finite differences of the dose parameters do not give these.
- After a solve in which an `alag()` was `NA`, a subject solved again had its records left unsorted until the next
  solve set-up, so a fit (nlmixr2est) could fail from then on.  Each subject is now sorted by its own times.
- Third-order event sensitivities are correct where a `nonmem = TRUE` infusion
  starts at the time of another compartment's lagged dose.
- `method = "liblsoda"` with `dense = TRUE` on a `delay()` model: the solver stops at every dose it has scheduled
  itself (steady state with a lag time), not only the first.  The record index macros had no parentheses around their
  arguments and read before the array, so the solve could step past such a dose and fail with "could not solve the
  system".

- `method = "liblsodaadj"` on a stiff model with more than one dose: the gradient is no longer `NA` or inaccurate.  At
  a dose `"liblsoda"` restarts with the Adams method but keeps the corrector of the stiff method, which gives steps far
  past the stability limit of the Adams formula that cannot be reversed.  The forward solve that `"liblsodaadj"` records
  now restarts with the method and corrector that belong together: Adams with functional iteration, or, once the method
  switch has found the subject's problem stiff, BDF with chord iteration (#1611).  Its states can differ from
  `"liblsoda"`: by the order of the solver tolerance, but at loose tolerances (`1e-3`, rarely `1e-4`) on a very stiff
  model by much more and without a message; use `1e-5` or less there.  Ordinary `"liblsoda"` solves are unchanged.  A
  user-set `hmin` can be too large for such a restart in BDF ("could not solve the system"); use the default `hmin = 0`.
- `method = "t54s"` (the adjoint of `t54`) took steps in proportion to the tolerance and failed at 1e-12: the last
  stage of its error estimate was evaluated at the start of the step.
- `method = "ros6"`, `"ros43"` and `"ros54p"` are no longer off (by percents) after a model time: a
  Rosenbrock step that starts on an `mtime()` switch evaluates its start just
  inside the step, not on the branch before the switch (#3090).
- `rxPrune()` (and so `calcSens` and nlmixr2 estimation) no longer takes the `else` branch too when a branch of an
  `if` assigns a variable that its condition reads; the value of the condition is then kept in a hidden variable
  before the first branch (#3144).
- `mtime()` inside `if`/`else` works in models with sensitivities (`calcSens`, the adjoints), which stopped with a
  syntax error (#3092).
- The one-step adjoint methods (`dop853s`, `radauiia5s`, ...; not the fixed-step explicit ones, which keep the times
  of `rk4`, ...) read the stages at the two ends of a step inside the step. With a right-hand side that switches on a
  data record or an `mtime()` (`(t > m1)`) the step next to the switch mixed both sides, and the error was of first
  order in the step.

- The model with the symbolic Jacobian that the implicit and Rosenbrock methods (`ros4`, `radauiia5`, ...) solve is built in much less time and memory for large models: common subexpressions of the `df()/dy()` lines are written once, and the text used to derive them is no longer parsed and compiled.
* Forward event sensitivities (`eventSens = "jump"`) are now right when `alag()`
  depends on a parameter only through `delay()` and `f()` reads the dose times;
  at the stop of a data duration whose `alag()` reads `delay()`; for an infusion
  pushed by `evid_()` whose `alag()` reads `t`; at third order for an `f()` that
  reads the time of the first dose or of another compartment's dose; and with
  `delay()` in the right-hand side and an `f()` that reads a state.  A
  `calcSens2` parameter that is not in `calcSens` gives a message.

- Event sensitivities (`eventSens = "jump"`) of an `alag()` that reads the time or `delay()` are now right after a fixed-rate infusion, or a fixed-duration one with `doseAtRecord = TRUE`, stops; the stop read the lag's derivative at its own time instead of its start's (#2780).

- A `delay()` time written with `THETA[n]`/`ETA[n]` in a right-hand side now carries its sensitivity, including the jump a dose causes when it reaches the delayed state; it was silently 0 (#2780).  That jump repeats the dose's `f()` as it was read at the dose, also when `f()` reads a state, `delay()` or, when no other dose falls within the delay, the dose history of a named compartment (`tad(depot)`).

- Sensitivities to a parameter-dependent delay time read the slope of a non-constant `past()` pre-history, which was taken as 0, and third-order sensitivities (`calcSens3`) read the third derivative of `past()` (#2780).

- Event sensitivities (`eventSens = "jump"`) of a model whose `f()`, `alag()`, `rate()` or `dur()` reads `delay()` now compile; the derivative called `delay()` directly instead of the generated `_rxDelay()` (#2765).  The derivative carries the sensitivity of the delayed state, a parameter-dependent delay time and the arrival time a modeled `alag()` moves, up to third order; an `alag()` that reads `delay()` no longer falls back to `eventSens = "fd"` (#2780).

- Event sensitivities (`eventSens = "jump"`) of an `f()` that reads the dose history (`tad()`, `tlast()`, `tfirst()`, `tafd()` and their `0` forms, of any compartment) with a modeled `alag()`: each dose time the `f()` reads now moves with that dose's lag (first and second order were silently wrong). A steady-state bolus moves its own `tlast()`; a steady-state infusion reads `f()` before it is counted, so there the earlier dose's time moves. The `tad0()`/`tafd0()` of another compartment moves too, also at third order. At third order only the dose times of the dose's own compartment move.  An `alag()` that itself reads the dose history leaves these dose times as they were.
- A model with sensitivities whose `alag()` reads a state now warns that the moving-time jump is not supported; its
  `alag()`/`f()`/`rate()`/`dur()` event sensitivities were left out (0) without a message.
- Event sensitivities: a dose pushed by the solve (`evid_()`, or an earlier interval's bolus of a steady state whose lag is longer than `ii`) records its dose time like a data dose.
- `method = "indLin"` (and so `matExp()` models) now holds a switched-off compartment (`evid = 2`
  with a negative `cmt`), and its sensitivity compartments, until it is turned on again, as the other
  solvers do.  Before, the compartment kept evolving, and a non-zero amount held in it kept
  moving into other compartments, which made the solution wrong.

- A classic rxode2 `EVID` (101 and up) doses the compartment it names in the event table as well: without a `CMT`
  column (or with another compartment in it) `splitBolus()`, `splitInfusion()` and the other dose-splitting
  directives did not see a dose into any compartment but the first, without a message.  A `CMT` that contradicts
  such an `EVID` is now reported with a warning.
- `as.data.frame()` of a table translated with `splitBolus()`, `splitInfusion()` or a mixed split directive marks
  the doses that are split already (column `.rxAdded`), and translating the table again leaves them alone.  Before,
  they could be given twice (several records at one time, a modeled `dur()` or `rate()` target, `transitDose()`).
  Doses marked by a directive with another kind or other compartments are now an error.  A table without the mark is
  treated as before.  An `etTrans()` table given to another model keeps the mark of its added records too, so `lag()`
  and `lead()` still count data records only.
- `lag()`, `lead()`, `diff()`, `first()` and `last()` of a covariate or of time count data records only, not the records `rxode2` adds (infusion stops, `addl` repeats, `mtime()`, `alag()`, `evid=2` compartment and pushed records).  Calculated variables are unchanged.  For such a model `as.data.frame(etTrans())` has a column `.rxAdded` that marks these records, so a stored table (`nlmixr2est`) solves to the same values; such a model cannot use `.rxAdded` as a covariate (an error).
- Solving a table from `etTrans(allTimeVar = TRUE)` keeps the record marks and links of `etTrans()`, which were dropped.
- An `evid=2` row with a compartment evaluates the calculated variables once instead of twice.  `lag()`, `lag0()` and
  `diff()` of a calculated variable read that row's own value on its output row, and a `d/dt()` reading a lagged lag
  or a counter was wrong after it.
- The row of an `mtime()` record showed the covariate of a neighbour in data order (its placeholder sits at time 0)
  in calculated variables, `addCov` columns and `lag()` of calculated variables.  It is now read by time, as the
  right-hand side reads it.  With `nocb` covariates a solver evaluation at the `mtime()` time read the same wrong value,
  so those states can change within the solver tolerance (more with a fixed-step method or `indLin`).
- The row of a modeled infusion's stop (`dur()` or `rate()`) showed the covariate of its dose's row instead of the one
  at the time the infusion stops (`locf`, `linear` and `midpoint`; `nocb` was right).  `lag()` of a calculated variable
  read it at the next record, and so did the `linCmt()` sensitivities of `nlmixr2est` with a covariate that changes
  during the infusion.  It is now read by time.
- With `alag()` in the model, an infusion's stop (rate in the data too) or a lagged dose's arrival that falls at a
  record's time showed that record's covariate, although it comes before it; calculated variables and `lag()` of them
  now read the covariate of the interval that ends there.  With `addlKeepsCov = TRUE` (`nonmem = TRUE`) an infusion's
  stop showed its dose's covariate instead.
- At an `evid = 4` record, `cmt(0)` reads the covariates of that record, as at an `evid = 3` record and in NONMEM.  The reset
  that the record adds had no covariate values, so `cmt(0)` took those of the record before it (`locf`) (#1587).

- A steady-state bolus (`ss = 1` or `ss = 2`) into a compartment with a `state(0) <- expression` initial condition no longer loses its first dose, which left a fixed dose count (`minSS == maxSS`) one dose short, also with `ssReset = TRUE` and in a `linCmt()` compartment; the sensitivity to `alag()` of a dose that moves (`ssAtDoseTime = FALSE`) now starts from the initial condition, which does not move, also for the dose given again after `ssReset = TRUE` (#2898).
- Simulation of one endpoint with `ar()` keeps the residual standard deviation after a dose or `evid = 2` record; it was up to 1.41 times too large after a dose (#3087), and a first observation at a very negative time no longer gives `NaN`.
- With `addlKeepsCov = TRUE` (or `nonmem = TRUE`) the stop record of an `addl` repeat's infusion has no covariate
  value, like the stop of the dose it repeats.  Before, the dose's covariates held from that stop on, so the solution
  differed from the same doses written out as rows, and the sensitivities to `f()` of a data rate were wrong (#3062).
- The sensitivities and the restart of a steady-state dose read its `f()`, `rate()` and `dur()` with the covariates of
  the dose's record, as the solve does, also when another record has the dose's time.
  So do the `f()` that moves the end of its modeled `rate()` infusion, the steady state of the adjoint methods, and
  the right-hand side by which a lag moves the state `f()` reads.
- In the run-up of a steady-state infusion `lag()` and `lag0()` of a covariate or of time count from the
  steady-state dose record, also for a lagged infusion with a modeled `rate()` or `dur()` and in `linCmt()` models.
  Before, they could count from another of the dose's records and read a later record (#3063).
- A modeled `rate()` or `dur()` of a lagged steady-state dose reads the covariates of the dose's record in every
  cycle; another record at the dose's time with another value supplied them, so the infusions ran at a rate that did
  not match their duration.
- The `alag()` derivatives of a lagged steady-state dose are taken with the covariates of the dose's
  record, as the solve reads `alag()`, also when another record at the dose's time (such as `evid = 2`)
  carries another value (#3075).

- `rxSolve(keep = )`: after the model gave its own doses (`bolus()`, `evid_()`, ...)
  the kept columns of later rows held the values of other data records and read past the
  end of the column.  A kept column now belongs to its data record; a record the solve
  added has `NA`, or with `keepInterpolation = "locf"` / `"nocb"` the value of the record
  before / after it, by time.

- A dose the model gives just after the current time (`evid_()`, `bolus()` with
  `alag()`) no longer makes `lsoda` / `liblsoda` fail with `tcrit behind tcur`: the
  solver restarts at the record that gave the dose.

- Event sensitivities (`eventSens = "jump"`) of a modeled `dur()` where `f()` is exactly 0: the infusion was taken for a dose of duration 0, a bolus, so the derivative with respect to `f()` was that of a bolus and the second- and third-order ones were 0, steady state or not.  The solved states do not change (#2912).
- A steady-state infusion with a data `dur` equal to `ii` and `f()` exactly 0 no longer fails to solve, or stops short of the steady state, when the dosed compartment is empty (#2967).
- Event sensitivities of an `alag()` that reads a state have their jump (the columns were 0), with
  `addlKeepsCov = TRUE` include the covariate step that moves with a lagged dose (an adjoint method and a
  linear, spline or pchip covariate that changes there now stop with a message, and so do third-order
  sensitivities), and a `rate()`, `dur()` or `f()` reading `tlast0()` beside a modeled `alag()` carries the
  earlier doses' lag.  An `f()` reading `tafd()` beside an `alag()` that reads the dose history now stops with
  a message (its derivative missed the lag).
  Second-order sensitivities to an `alag()` read a covariate that steps at the dose as the equations do.
  An adjoint method stops for an `f()` reading `tlast0()` / `tfirst0()` beside an estimated `alag()` (it
  returned `NaN`).
- Sensitivities to a modeled `alag()` with equations that read the dose clock (`tad()`, `tlast()`,
  `tafd()`): the jump at the moved dose now reads them just after the dose (`tad() > 0` was taken as false
  there) and an older dose from the left.  Event sensitivities (first order with a condition on the clock;
  second order also for a continuous use such as `exp(-tad())`) and `liblsodaadj` were wrong without a
  message (#3224).

- The forward sensitivities now jump at a condition that switches a fixed time after a dose (`tad() > 1`,
  `t > tlast(depot) + exp(tp)`, `tafd() > 2`) when a modeled `alag()` moves the dose or the threshold has a
  parameter.  Before, the jump was missing and the sensitivities were wrong without a message.  First and
  second order, for every dose of a regimen, steady state included; a third order, a threshold that reads a
  state and `matExp()` models warn (#3251).  In the cycles of a steady state a switch at an estimated time
  (`t > exp(tp)`, `mtime()`) has its jump too.

- The adjoint methods decline every switch at a time that moves with a sensitivity parameter, with a message:
  also `if (t > lag + 1)` and an `mtime()` that takes the parameter through a variable assigned with `~`,
  whose sensitivities were wrong without one.

- Event sensitivities: an `f()`, `alag()`, `rate()` or `dur()` expression is now translated to C by the model
  parser.  Before, `abs()` was C's integer `abs()` and `gamma()` / `factorial()` were C's log-gamma, which gave
  silently wrong sensitivities; `%%`, `dnorm()` and `is.na()` did not compile.  R user functions there, and a
  derivative that still has to read another record, are refused with a message.

- The derivative of `x %% y` to `y` is `-trunc(x/y)`; it was 0, so sensitivities of a model with an estimated
  divisor were wrong.  As for `floor()`, this is the derivative between the jumps of `%%`: a jump that moves
  with a parameter (`t %% p`) adds no term to the sensitivities.

- Sensitivities: `first()`, `last()`, `lag()`, `lead()` and `diff()` of a parameter have their derivative
  (1, and 0 for `diff()`); it was 0, or the model did not build.  A variable that `lag()` keeps as a symbol
  is followed to its definition before an `f()`, `alag()`, `rate()`, `dur()` or `mtime()` expression is
  differentiated; where that has no derivative it is an error.
- `rxS()` loads `lag()`, `lead()`, `first()`, `last()` and `diff()` of a variable with a dotted name (`lag(z.a)`);
  it was a parse error.
- Sensitivities: comparisons in an event expression (also inside `max()`) have their locally constant
  derivative, constants are folded with the model's `round()` and `%%`, the incomplete gamma derivatives
  are right in the upper tail and for large shapes, and the GPU keeps a small shape positive.
- `rxFromSE()` keeps the operands of `%%` together (`rxMod(x+1,3)` was written as `x+1%%3`).

- `rxS()` no longer swaps the two arguments of `lowergamma()` and `uppergamma()`, so their sensitivities are
  those of the model.  Their derivatives are analytic (`gammapDera()` in the shape, which now also
  works for shapes of `1e-4` and below), not a finite difference of fixed width.

- `rxFromSE()` parenthesizes a second or higher derivative that is a sum (`lowergamma()` in its shape), and the
  derivative of `etaSinhAsinh()` to its `eps`; in a product only the first term was multiplied.

- `mtime()` sensitivities read `tlast()`, `dose()`, `podo()` and `tfirst()` of a compartment (they did not
  compile).
- A dot in a parameter or variable name (`eta.cl`) no longer stops with a symengine parse error in the adjoint companions
  (`.rxAdjointExpand()` with `hvp` or `outputs`), the sensitivities of a model with `delay()`, and
  `rxSumProdModel(expand = TRUE)`; a model with `lag()` of such a variable builds with sensitivities as it does without
  a dot.  Second-order event sensitivities of a modeled `alag()` with a dotted name in a switched factor no longer stop
  with "could not solve the system", and those of a state named `E` no longer lose the terms that vanish at `E = exp(1)`.  A switch at a dotted time (`t >= t.on`) that falls on a moving
  `mtime()` is refused again; its forward sensitivity was doubled.
- With more than one core, subjects made with `et(ev, id = 1:n)` (and the simulations `nSub` / `nStud` make of
  one subject) no longer overwrite each other's infusion stops of a modeled `rate()` / `dur()`, which gave wrong
  concentrations that differed from run to run (#3059).
- Simulations with `nStud` / `nSub` of an event table with several such groups and a model with `alag()`, `f()`,
  `rate()` or `dur()` no longer give errors or `NA`: with a modeled `rate()` / `dur()` each simulation copies each
  subject's own records, and otherwise the simulations read the records without copies.
- With more than one simulation, each simulation's rows now have their own `time`, `evid`, `amt` and covariate
  values.  Those of the first simulation were repeated whenever every simulation had the same number of rows,
  which put values at the wrong time with `mtime()`, or with `alag()` or a modeled `rate()` / `dur()` under
  `addDosing` (#3067).
- `addDosing` output of a solve with a reset pushed by `reset()` / `evid_()` no longer shows another dose's `amt` on
  the reset row, or shifts the amounts of the later doses.
- `rxRestoreState_()` / `rxLoadState()` refuse a saved state of several simulations with a message.
- `rxSolve(addDosing = TRUE)` no longer drops the row of a dose (or shows another dose's `amt`, `ii` or `rate`) when a
  modeled `dur()`/`rate()` infusion stops after a later dose starts (#3064).
- `ar()` in a model with two or more endpoints: the previous residual of an endpoint is that of its previous
  observation.  It was set to 0 by every record of another endpoint and by doses, so the correlation had no effect
  (in estimation and in simulation), without a message.
- A variable read by `lag()` keeps its definition when its name is one symengine reserves (`E`, `I`, `e`, `Catalan`,
  `EulerGamma`, `GoldenRatio`); the fit stopped with "parameter(s) are required" (#3069).

- A model variable named like a dose history value (`tad`, `dosenum`, `podo`, ...) is read as that variable in the
  sensitivity model.  A `tad` variable was silently replaced by the time after dose; the others stopped the load.

- `rxode2(model, calcSens = )`, `calcJac = ` and `calcSens = FALSE` keep the model's `locf()`, `linear()`, `nocb()`,
  `midpoint()`, `spline()`, `pchip()` and `split*()` lines.  They were dropped without a message, so the model solved with
  the default covariate interpolation or with unsplit doses (#2932).  The adjoint models kept all but `spline()` and
  `pchip()`; they keep those too.

- `lag()` and the other backward reads of a calculated variable are right in `d/dt()` after a steady-state dose.
  Solving the steady state cleared the calculated variables, so during the solve the dose's record read a missing
  previous value (0 with `lag0()`), while the output columns showed the right one.  The steady state itself is now
  solved with the previous record's values too.

- A `linCmt()` model solved beside a model with covariate-carry states (nlmixr2est's `est = "nlm"` and the other
  nlm-family methods with a covariate) no longer crashes R at a steady-state dose.

- Event sensitivities with a modeled lag time: an infusion, `replace` or `multiply` record that switches a
  compartment back on now has the sensitivity of the right-hand side that starts with it, at the state the
  compartment has (drug flowing into it, a nonzero `inits=` value that other compartments read), at first,
  second and third order; so do `evid = 7` records and `ss = 2` records with `ssAtDoseTime = FALSE` (first and
  second order).  A bolus into a compartment that is off is no longer solved as a replacement in a
  `matExp()` model with `eventSens = "jump"`.

- A variable that is declared twice with `mtime()` is one model time.  The second one was never set, and a solve could
  stop, in some sessions only, with "could not solve the system".

- `rxFromSE(unknownDerivatives = "central")` returned the negative of the derivative.
- Second and higher derivatives of the `llik*()` functions are exact.  The derivative of `llikExpDrate()`,
  `llikPoisDlambda()` and the other first derivatives was a finite difference with a fixed step of 6e-6, which is
  wrong when the parameter is small: a hand-written `ll(y) ~ llikExp(DV, rate)` with a small rate got a wrong
  inner Hessian in nlmixr2est with `fast = TRUE`, without a message.  They now follow from one table of log
  densities.
- The `size` of `llikNbinom()` and `llikNbinomMu()`, which may be non-integer, has its exact derivative instead of
  0, and so does the observation of the continuous densities (before: a finite difference).  The derivatives of a
  count density truncate the count, as its value does.
- `rxFromSE()` converts `tetragamma()` and `pentagamma()`.  A third derivative through `lgamma()` inside a registered
  derivative stopped with "'tetragamma' not supported", so nlmixr2est fell back to finite differences.
- `rxFromSE(unknownDerivatives = "error")` holds for second and higher derivatives too; they used to turn into a
  finite difference.
- `rxFromSE()` finds the caller's user functions after and inside a higher-order derivative; a function
  named like an attached one (for example `mad()`) stopped with a wrong number of arguments.
- With `rxControl(nonmem = TRUE)`, `rxOptExpr()` could change the solution of a model that reads `time` in a
  `d/dt()` line: the expression it moved into a temporary was read with the record time.  A temporary now gives
  each line that reads it that line's own time (#3132).

- A steady-state dose applies initial conditions that are expressions (such
  as `x(0) = exp(tb)`) again; the sensitivities of those states are now
  restarted with them.  Before, a sensitivity whose initial condition is zero
  kept the value of the preceding doses, so forward sensitivities (and the
  FOCEi gradients built on them) after a later `ss = 1` or `ss = 2` dose could
  be wrong without a message when the steady state depends on where its search
  starts (for example a conserved receptor total).  A numeric `x(0)` is not
  applied again, and neither are its sensitivities.
  `rxOptExpr()`, the sensitivity models (`calcSens`) and the adjoint expansion
  keep an `x(0)` expression that folds to a number (`0*tb`) an expression.
  The sensitivities of an `x(0)` that reads another state (`b(0) <- 2*a`) now
  follow that state, also in `rxSensMatExp()` models and the continuous
  adjoint; before, they were zero at the start.  `rxSensMatExp()` gives the
  sensitivities of an `x(0)` that reads a parameter their initial conditions.
- Third-order event sensitivities: with a right-hand side that reads the time, the `f()` of an infusion with a data rate
  gave a third-order sensitivity of 0 in the parameters that move its stop.  It now takes the time derivatives, and a
  modeled `alag()`, `rate()` or `dur()` is no longer refused for such a right-hand side (#3137), nor an `alag()` that
  reads `delay()`.

- Second-order event sensitivities: a dose with an `alag()` whose first derivatives are both zero at the current values
  but whose mixed one is not (`0.5 + th * eta` at `th = eta = 0`) no longer loses the lag's part.  This was so for a
  bolus, an `ss = 1` or `ss = 2` dose and a right-hand side that reads `tad()` or `tlast()`.
- A 3-compartment `linCmt()` model with an estimated `f()`, `alag()`, `rate()` or `dur()` and a named endpoint can be
  fitted: the parser stopped with "compartment 'cp' needs differential equations defined".
- Adjoint derivatives of `delay()` models with the one-step methods are no longer wrong when a step is as long as the delay (seen for the delay time with `dop853s` and `k87s`, and for an `f()` parameter with `f78s`): a Runge-Kutta node summed from the Butcher matrix missed 0 or 1 by rounding, so a stage at an end of the step could read the delay history from the wrong side of a kink or jump.
- A `linCmt()` model kept none of its initial amounts, such as `central(0)`, when a lag moved the first record
  of a subject past the start of the solve and no observation came before it.

- `linCmt()` models: a replace (`evid=5`) or multiply (`evid=6`) record now
  acts on the sensitivities the solve carries as it does on the amounts.
  Before, `d(pred)/d(eta)` was silently wrong from such a record on, and with
  it the EBEs and the FOCEi gradient.
  So does a compartment switched off with `evid_()`.

- `linCmt()` models without ODEs: a steady-state (`ss=1`) replace or multiply
  record is now iterated to its steady state as in an ODE model, instead of
  using the closed form of an added dose, which gave wrong amounts.

- A model function with only a `model({})` block no longer picks up the `ini({})` of an earlier model function whose `model({})` never ran (for example because it errored first), which failed with "in the ini block but not in the model block" (#2703).
- An `ini({})` whose function lost its exit handler (for example to `on.exit(add = FALSE)`) and then errored no longer leaks into the next `model({})` while an enclosing call such as `test_that()` or `source()` is still running; `model({})` drops it with a warning, as it cannot tell an error from a normal return once the handler is gone (#2800).
- Fitting a model with nlmixr2 no longer stops with "function '...' or its derivatives are not supported in rxode2"
  when the model uses an R function that cannot be converted to C and is defined inside another function.  `rxToSE()`
  and `rxFromSE()` now look up the model's own functions first, as the parser does (#3163).

- A model rebuilt from `ui$fun` (as nlmixr2 does before fitting) keeps the variables its own R functions read from outside
  the model function.  Solving or fitting it failed with "object '...' not found" (#3163).

- An `ini({})` in a function called through a `%>%` pipe (for example piping `model()` into an `rxUi`) no longer loops while it records its calling frames; such a function can list itself as its own parent in `sys.parents()` (#2800).
- A state named `E` (symengine's Euler constant) used in `tlast()`, `tfirst()`, `tad()`, `tafd()`, `dose()`, `podo()`, `delay()`, `transit()` and their `0` forms no longer turns into `M_E` in a model with sensitivities (`calcSens`), which made the sensitivity model fail to parse.
- `rxPrune()` of an `alag()`, `f()`, `rate()` or `dur()` set inside `if`/`else` no longer reads the modifier on the right-hand side (a syntax error that also dropped the first branch); a hidden helper variable carries its value, so the branch not taken keeps the previous assignment or the default (`f()` 1, the others 0).
- A modeled `rate()` or `dur()` steady-state infusion in classic EVID coding whose stop record repeats the start's
  steady-state flag and `ii` (`90110` with `70110`, `80110` with `60110`) solved the stop as a steady-state dose of its
  own: concentrations were far off (large and negative), for ODE models and `linCmt()`.  With an `alag()` record
  (`90109`, `90101`, `70101`) an `ii` on the stop could not be solved, and `90140` with `70140` gave 0.  The stop now
  only ends its infusion, as the stop of a fixed infusion (`10110`) already did; a warning tells when only the stop has
  a steady-state flag.
- A steady-state dose in classic EVID coding with `addl` (`110` with `ii=12` and `addl=2`) lost its `ii` and was solved
  as a plain dose without a message.  Its first dose is now at steady state and its repeats are plain doses
  (`addlDropSs = TRUE`) or steady-state doses (`addlDropSs = FALSE`), as with an `SS` column.
- The endpoint compartment numbers of a model that combines a multi-compartment
  `linCmt()` with ODEs now start after every `linCmt()` compartment (peripheral
  compartments included); they used to point at a peripheral or at a compartment
  past the last state, so `est = "saem"` stopped with "'dvid'->'cmt' or 'cmt' on
  observation record or on a undefined compartment".  This holds for an ODE
  named `depot` too.  An observation on an ODE state that `dvid()` lists (an
  endpoint such as `R ~ add()`), in data that were translated before (with
  classic `EVID`s), now stays on that state in a model with `linCmt()`; the
  second translation read its compartment number in NONMEM order and moved it to
  the depot or to another endpoint.

- The adjoint methods `abs` and `cvodesadj` gave a wrong sensitivity to the parameters of a modeled `alag()`: `abs` for a
  bolus when the model is nonlinear in the dosed compartment, and both for a lagged replace (`evid = 5`) or multiply
  (`evid = 6`) record.  They now use the exact jump, as the one-step methods do.
- `rxPeerSolvable()` accepts a pure `linCmt()` peer that drops only the carry states of a pure `linCmt()` installed model again; #2304 refused it, though `ind_solve()` solves it in closed form (#2257).
- `.rxAdjointDoseTangents()` declines an eta in the lag of a fixed infusion
  into a compartment with a modeled `f()` without an eta, whose tangent
  copies used the record's rate and missed the bioavailability.  It also
  declines an eta in a dosing modifier when the model reads `dosenum()`,
  `dose()`, `podo()` or `transit()` (the split copies count as doses), an eta
  in a lag when the model reads the time since a dose (`tad()`, `tlast()`,
  `tafd()`, `tfirst()`), and an eta in a dosing modifier of a model that
  pushes doses with `evid_()` (#2219).
- `integrate()` in a `grid()` model now expands on very large grids (about 65k
  cells and more), which crashed R with a C stack overflow; the cell sum is
  grouped in nested chunks of at most 256 terms (#2392).
- `rxSymInvCholCreate()$theta.diag` now marks the diagonal elements of
  `chol(Omega^-1)` in the order of `$theta` (upper triangle by column).  Before,
  an Omega that is a single full block of 3 or more etas flagged the wrong
  thetas, so callers that use it for bounds of the omega parameters bounded the
  wrong ones; with a `diag.xform` of `"log"` or `"identity"` (or more than 12
  etas) it stopped with an error.
- `rxModelVars(list())` (or any unnamed list) now gives the usual "need an rxode2-type object" error instead
  of aborting R in a debug build (#2312).
- `method = "cvodesadj"` and `method = "abs"` refuse the sensitivities of a model that reads the dose history (`tad()`,
  `tlast()`, `podo()`, `dosenum()`) when the model changes that history itself (a modeled `alag()`, or doses the model
  pushes with `bolus()`, `evid_()`, ...): they returned a gradient up to 100 % wrong without a message.  The parser records such a read as the new `doseHist` entry of
  `rxModelVars()$flags`.
- `cmt()` of a variable assigned a constant (`cp <- 5; cmt(cp)`, in either
  order) left it `NA` in every row, and so was anything computed from it.  The
  constant is now assigned in the model, like any other assignment to a
  `cmt()` variable, and is no longer listed in `rxModelVars()$ini`: the
  `cmt(cp); cp <- 5` order listed it as `cp = 5`, and the other order as an
  unnamed `NA`.
- `cmt()` of a state no longer drops its initial condition: with `x(0)` written
  before the `cmt(x)`, the state started at 0, and with `x(0)` written after
  `d/dt(x); cmt(x)`, `x` stayed at that value for the whole solve.  An `x(0)`
  of an assigned `cmt()` variable that has no `d/dt()` (`cp <- central/v;
  cmt(cp); cp(0) <- 3`) is now refused, as it is in any other order, instead
  of being accepted.
- `d/dt()` of a variable that the model assigns and declares with `cmt()`
  (`cp = central/v; cmt(cp); d/dt(cp) = ...`) is now the syntax error
  "cannot assign state variable cp", as it is without the `cmt()`.  So is
  `cmt(cp); cp <- 5; d/dt(cp) <- ...`, which was accepted with 5 as the
  initial value of the state `cp`, and an assigned variable that `f()`,
  `alag()`, `rate()` or `dur()` declares (`f(cp) <- 0.5; cp <- central/v;
  d/dt(cp) <- ...`).  A suppressed `cp ~ ...` assignment to a state is refused
  the same way, with or without `cmt()`: written before the `d/dt(cp)`, it was
  accepted, and every later read of `cp`, derivatives included, saw the
  assigned value instead of the state, while the output column showed the
  state.  So is one to a compartment that `cp(0)`, `f()` or `indLin()`
  declares, or that a `matExp()` rate constant declares without `cmt()`.  A
  suppressed derivative, `d/dt(cp) ~ ...`, is unchanged.
- Forward event sensitivities now follow a modeled `f()` through a modeled `alag()` when
  `f()` reads a covariate that is interpolated linearly: the lag moves the arrival time, and
  with it the covariate value `f()` reads, so the lag column carries the covariate's slope.
  An explicit `t` in `f()` was already handled; a step covariate (`locf`, `nocb`) has no such
  term.  The slope enters the generated derivatives of `f()` at every order (`calcSens`, `calcSens2`,
  `calcSens3`); a spline or pchip covariate, whose second derivative in time is not carried, is refused
  with a solve error at second and third order.
  The sensitivities of a modeled `rate()` or `dur()` kept at the dose read the
  covariates of the dose record when the infusion stops (a `nocb` covariate read the stop
  record's own value), as the start does, so they match finite differences of a solve with
  `rateAtDoseTime = TRUE` / `durAtDoseTime = TRUE`; what `rate()`/`dur()` reads from `t` is read
  at the dose record too (next entry).
- Forward event sensitivities of a modeled `rate()`, `dur()` and `alag()` that read `t` now read it at
  the data time of the dose record, where the solve reads it, and not at the time the infusion starts
  after a lag or stops (`dur(depot) = exp(td + t/10)` was 42 % off).  This holds at the start of a lagged
  infusion, at its stop and at first, second and third order.
- A bolus with a modeled `alag()` that reads `t` (`alag(depot) = exp(tl + c*t/10)`): the forward event
  sensitivities read `t` at the dose record, as the solve does, not at the arrival time, also inside the
  `alag()` of the `f()` rows (the lag columns were 22 % to 105 % off).  First, second and third order.
- An `addl` repeat with a modeled `f()` and an `alag()` that reads a `nocb` covariate: the `f()` rows of the
  forward event sensitivities read that covariate at the dose the repeat repeats, as `alag()` does
  (`f(depot) = exp(tf + b*t/10)` was 27 % off in the lag columns).
- Forward event sensitivities of a modeled `rate()`/`dur()` dose pushed from the model with `evid_()`
  read `f()`, `rate()`, `dur()` and `alag()` at the pushed dose (`f(t)` was off by a factor of 19).  A
  steady-state modeled `rate()`/`dur()` infusion, which the solve re-expresses as pushed fixed-rate
  records, reads `f()`, `rate()` and `dur()` as the dose did, not at the time or record of each window,
  at first and second order.
- A solve of a model with forward event sensitivities keeps a modeled `rate()`/`dur()` at the value
  read at the dose, while the same model solved without them re-reads it at each data record
  (`rateAtDoseTime = FALSE`, `durAtDoseTime = FALSE`, the defaults), so the states differ when the
  value can change during an infusion.  The adjoint's error message no longer suggests forward
  sensitivities as the way around it, and the sensitivities are those of the solve with
  `rateAtDoseTime = TRUE` / `durAtDoseTime = TRUE`.  A subscripted parameter such
  as `ETA[4]` in `dur()` no longer counts as a name `rxSolve()` cannot classify (a false positive).
- Forward event sensitivities of a modeled `f()` now read the covariates the way
  `f()` itself does, at the time the dose arrives.  With a modeled `alag()` and a
  covariate that changes between the dose record and the arrival
  (`f(depot) <- exp(tf + b*WT)`), the derivative of the bioavailability used the
  record's covariate value, so the sensitivities with respect to the parameters of
  `f()` were off by the ratio of the two values.  The second- and third-order
  sensitivities (`calcSens2`, `calcSens3`) read them the same way; the rows of an
  `alag()` that reads a covariate keep the dose record's.
- The second- and third-order sensitivities (`calcSens2`, `calcSens3`) of a steady-state (`ss = 1` or `2`) infusion with a duration from the data into a compartment with a modeled `alag()` and an `f()` that reads `t` or a covariate are now given; they stopped with a solve error.  Every window of the steady state reads `f()` at its lagged start, through the lag, as first order does (#2315).
- With `rxSolve(doseAtRecord = TRUE)`, the second- and third-order sensitivities (`calcSens2`, `calcSens3`) of a lagged infusion with a duration from the data and an `f()` that reads `t` or a covariate are now given; they stopped with a solve error.  They read `f()` at the dose record, as the solve and first order do (#2315).
- A steady-state (`ss = 1` or `2`) infusion with a duration from the data (`dur` column) into a compartment with a modeled `alag()` and an `f()` that reads `t` now stops with the rate it started with: the stop of the lagged part of the steady-state solve read `f()` at its own time, so a rate stayed on (a negative `central` of about -1e5, no steady state).
- A steady-state infusion (`ss = 1` or `2`, `rate = -1` or `-2`, or a fixed rate or duration) into a compartment with a modeled `alag()` no longer crashes R ("segfault from C stack overflow") when `eventSens` is active and the model reads a covariate that changes over time.  Reading that covariate at a record pushed by the steady state evaluated `alag()` again, which read the covariate again, without end.  The pushed record's own time is now used.
- `rxode2(calcSens = )` for a model that mixes `linCmt()` with an ODE that reads one of its amounts now stops with an
  error that points to `linToOde()`; solving such a model crashed R.  The same
  error is given when an ODE reads the `linCmt()` output and a `linCmt()`
  parameter is in `calcSens`, whose sensitivities were wrong.
- A steady-state infusion (`ss = 1` or `2`, `rate = -1` or `-2`, or a fixed rate or duration) into a compartment with a modeled `alag()` no longer crashes R ("segfault from C stack overflow") when `eventSens` is active and the model reads a covariate that changes over time.  Reading that covariate at a record pushed by the steady state evaluated `alag()` again, which read the covariate again, without end.  The pushed record's own time is now used.
- A modeled `alag()` no longer moves a compartment turn-off (`evid = 2`, negative `cmt`) or turn-on (`evid = 2`, positive `cmt`) of its compartment: the record acts at its data time, as in NONMEM, where `ALAG` moves doses only.  It used to act at its time plus the lag (a turn-off at 2 with a lag of 1.3 acted at 3.3), so results change for models with such records.  The forward event sensitivities (`eventSens = "jump"`, first, second and third order) with respect to a parameter of the lag now add the jump of a lagged dose that lands in a compartment that is off, and the `liblsodaadj` adjoint no longer adds a moving-time term at a turn-off or turn-on (#2275).
- A steady-state infusion (`ss = 1`) whose modeled `rate()` or `dur()` reads an
  eta, solved with its sensitivities on more than one thread, could give wrong
  sensitivities that changed from run to run: subjects on different threads
  overwrote each other's infusion stops.  The markers are now kept per thread.

- `etTrans()` on a table it already translated keeps each modeled-duration (`rate=-2`) or
  modeled-rate (`rate=-1`) start next to its stop again.  Starts and stops of several
  compartments tied at one time were sorted apart on the second translation, so the solve
  stopped with "end of a modeled duration infusion is not preceded by its start" (#2188).

- Forward event sensitivities of a modeled `f()` now read the covariates the way
  `f()` itself does for each kind of dose, with or without `addlKeepsCov` and
  `doseAtRecord`, for the dose and its `addl` repeats: a bolus or a data-duration
  infusion at its arrival, a data-rate infusion and a modeled `rate()`/`dur()` at
  the dose record.  With a modeled `alag()` and a changing covariate
  (`f(depot) <- exp(tf + b*WT)`) they used the record's value where the solve used
  the arrival's, or the reverse, so the sensitivities with respect to the
  parameters of `f()` were off by the ratio of the two `f()` values.  A covariate
  interpolated in time (`linear`, `spline`, `pchip`) also moves with the arrival:
  the lag column now carries its slope there, at first, second and third order
  (`calcSens2`, `calcSens3`).  An `alag()` that reads a covariate keeps the dose
  record's in every table.  The second- and third-order sensitivities at the
  stop of a lagged infusion with a data duration read `f()` as its start did;
  they read the covariates around the stop record.  At the start and stop of a
  modeled `rate()`/`dur()` infusion the sensitivities used `f()` read at that
  event's time, not at the dose record as the solve does, so the `rate()` and
  `dur()` parameter columns were off when `f()` reads a changing covariate.
- With `addlKeepsCov = TRUE` the `f()` of a data-rate infusion or a modeled
  `rate()`/`dur()` infusion (steady state included), and of its `addl` repeats,
  now reads the covariates of the dose record, as a bolus does; it read those
  interpolated at the repeat's own time, or for a lagged modeled infusion those
  of another record.  With `addlKeepsCov = FALSE` (the default) nothing changes:
  each dose and repeat reads the covariates interpolated at its own time from
  the records around it.
- The chunked solve's up-front manifest check now opens an existing manifest
  the way it is finally written (truncated), so an append-only (`chattr +a`)
  manifest is refused before any chunk is solved; the manifest's contents
  are left unchanged by the check (#2000).
- A chunked solve (`rxSolve(..., file=)`) now writes its chunk and parameter
  files beside the manifest, as `<file>_chunk_NNNNN` and `<file>_params_NNNNN`,
  as documented; they were written to `tempdir()`, so the manifest pointed at
  files that were gone once the session ended.  A solve at a prefix used
  before replaces the earlier solve's chunk files only once it succeeds, and a
  directory the chunk files cannot be created in is refused before any chunk
  is solved (#1968).
- `sigmaUpper` is now used as the upper truncation bound for in-model
  `simeps()` redraws; it used to be filled from `sigmaLower`, so `simeps()`
  truncated EPS to the wrong interval (#1865).
- The discrete-adjoint gradient with respect to a modeled `alag()` is now exact for a lagged replace (`evid` 5) and multiply (`evid` 6) record, whose lag term was missing (`liblsodaadj`, `dop853s`, `ros4s`), and for several doses landing at one time into nonlinear elimination (`dop853s`, `ros4s`): each event adds `w'(g'(x-) f(x-) - f(x+))` times `dlag/dp`, in order, with its own states before and after and the infusion rates running then (`liblsodaadj` also adds the time derivative of a replace or multiply value whose `f()` reads a moving covariate). The one-step methods (`dop853s`, `ros4s`) now also include the change of `f()` with the lag when `f()` reads a covariate that moves in time, for a bolus, replace and multiply record.

- A model that mixes `linCmt()` with an ODE that reads one of its amounts crashed R with every Rosenbrock and `sdirk`
  method (`ros4`, `ros6`, `ros43`, `ros54p`, `sdirk43`) when the model had no `df()/dy()` line.

- In a model that mixes `linCmt()` with ODEs, an ODE reading a `linCmt()` amount (`central`, ...) or, with
  `linCmtSens = "linCmtB"`, a `linCmt()` sensitivity now reads its value at the current time instead of at the start of
  the integration interval, so the result no longer depends on the observation grid; a steady-state start now reaches
  the right periodic solution.  A read above the `linCmt()` line that cannot be given that value (an argument assigned
  below it) keeps the old value with a warning.

- `rxOptExpr()` optimized a chunk in a `mirai` daemon with every
  common-subexpression pass instead of the one a chunk gets serially, so the
  parallel and serial routes returned different models (#1887).
- `rxOptExpr()` stopped chunking a model whose chunks call user functions when
  it optimized them in `mirai` daemons, which did not know them.  The daemons
  now register the caller's `rxFun()` functions, and a chunk calling an R user
  function is optimized in the calling session (#1887).
- Out-of-memory `rxSolve(file=, parallel=)` stopped in every `mirai` daemon for
  a model that calls an R user function.  The parent now registers the
  functions the serial solve calls once in each daemon, with the global
  objects a globally defined one names (#1887).
- Out-of-memory `rxSolve(file=, parallel=)` could stop with `syntax errors` in
  the `mirai` daemons for a model calling an `rxFun()` C function: a daemon
  that compiles the model again did not know the function.  The daemons now
  register the caller's `rxFun()` functions before the chunks run (#2511).
- A steady-state infusion with a fixed duration into a compartment whose `f()` reads `t` or a changing covariate left an
  infusion rate behind after its stop, so the amounts kept drifting: the stop took `f()` at its own time instead of the
  start's (#2285).
- An error raised while subjects are solved on several threads (`cores > 1`) no longer crashes R.  When the solver could not set up its work memory (for example "not enough memory for lsoda context"), when an infusion could not be paired with its start or end, or when a C++ exception such as `std::bad_alloc` was thrown, R stopped with a segmentation fault or "terminate called" instead of an error.  The thread now records the message and `rxSolve()` raises the same error once the threads are done, as it already did with one thread.
- A C++ exception such as `std::bad_alloc` thrown while subjects are solved on several threads no longer ends the R session with "terminate called" for the remaining solver methods (the other Runge-Kutta and Rosenbrock methods, `"cvode"`, the implicit and adjoint methods, and the GPU methods on the host or OpenCL); `rxSolve()` raises it as an R error, as it already did for `"liblsoda"`, `"lsode"`, `"dop853"`, `linCmt()` and `"indLin"` (#2268).
- When a GPU method's subject failed and the OpenCL launch after it failed as well, `rxSolve()` reported only "an OpenCL round failed"; it now raises the subject's own error, such as "not enough memory while solving" (#2269).
- A pure `linCmt()` model solved per subject under a narrower state count that leaves out its carry states (the `linCmt()` sensitivity carry beside a plain prediction model, as in nlmixr2est's `est = "nlm"` with `linCmtSensCarry`) now takes the closed-form solve.  It was sent to the ODE solver with a negative state count, which stopped the fit with "not enough memory for lsoda context" and, raised inside a multi-threaded solve, crashed R with a segfault.
- The `liblsodaadj` gradient with respect to a modeled `alag()` is now exact when the dose goes into a compartment with nonlinear elimination: the jump of the state with the lag is `f(x-) - f(x+)` (before: `J(x+) * (x- - x+)`, right only for a right-hand side linear in the state), also in the self-check replay.
- `rxPrune()` now tests an `if`/`ifelse()` condition that is not already 0/1
  (eg `if (DOSE)`, or `if (SEX)` with `SEX = 2`) as `(cond)!=0`, as C does.  The
  pruned model, and so nlmixr2 estimation models built from it, had used the
  raw value as the branch weight and computed a different value.  `!=` now
  has a derivative rule, so such a condition (or `x != y`) can be
  differentiated for sensitivities (#2226).
- `rxPrune()` now writes an `if`/`else` assignment and `ifelse()` as
  `ifelse(cond, new, old)` instead of the indicator blend
  `cond*new + (1-cond)*old`, so a `NA`, `NaN` or `Inf` in the branch that is
  not taken (e.g. `tad()` before the first dose) no longer makes the pruned
  result, and so the estimation models, `NA` (#2002).  An `else` branch is
  nested in the `no` slot (`ifelse(c1, old, ifelse(c2, new, old))`), and
  `rxS()` knows a condition inside its own branches, so an `if`/`else if`/
  `else` chain whose branches are equal once loaded folds to that branch.
- A `linCmt()` call inside one branch of an `if`/`else`, an `ifelse()`, or
  after a short-circuit `&&`/`||` now runs the closed-form solve on every row,
  so the predictions on the rows that take that branch are no longer 0 or
  stale.  A model whose `linCmt()` argument is assigned inside the branch that
  calls it is now refused, since the solve cannot be placed on every row.
  The C `rxFromSE()` translator converts `ifelse()` and its branch
  derivatives itself, so these models no longer fall back to the slower R
  translator, and user functions with an `if`/`else` still translate to C.
- Forward event sensitivities of a steady-state dose into a compartment with a
  modeled `alag()` now include the jump of the other states' sensitivities at
  the arrival of the lagged dose when the steady-state dose is not the first
  record at time 0 (a steady-state dose after another dose, `ss = 2`, a second
  `ss` dose of a multi-dose subject) and when `alag()` is longer than `ii`.  The
  sensitivity with respect to the lag parameters of every state but the dosed
  one was wrong there; the states and all other sensitivities were not
  affected.
- A steady-state dose whose modeled `alag()` is longer than `ii` now reads a
  time-varying `f()` of its earlier-interval doses at their arrival.  It was
  read at the next record, so the states depended on the sampling times.
- A `d/dt()` defined inside both branches of an `if`/`else`, or in one branch after a default, no
  longer fails symbolic loading (`rxS()`, and so the `focei` inner model and its sensitivities) with
  `object 'rx__d_dt_<state>__' not found`.  The second pruned line reads the value of the first, and
  the first was dropped.  A `d/dt()` that reads another state's `d/dt()` now uses its value at that
  line rather than its final one.
- In a `matExp()` model, `cmt()` of an assigned variable (`cp = central/v;
  cmt(cp)`) made it a state that stayed at 0, with a second `cp` column in the
  output.  It is now a compartment that is not a state, as in an ODE model.  So
  is `cmt()` of a string variable (`s = "a"; cmt(s)`, or one declared with
  `levels()`) or of a suppressed `~` assignment, which were also states that
  stayed at 0.  A compartment that a rate constant moves amount through is
  refused when it is assigned with `=` or a suppressed `~` or given a constant
  value ("cannot assign state variable"), or is a string variable ("cannot be
  a derivative and string variable"), as a `d/dt()` of an assigned variable is
  in an ODE model.  A suppressed `~` assignment to it was a state whose later
  reads saw the assigned value instead (#2262).  A `~` variable that
  `indLin()`, `f()` or `cp(0)` declares without `cmt()` is refused by the ODE
  parser fix, https://github.com/nlmixr2/rxode2/pull/2278.  These rules now
  also cover a compartment whose name starts with `rx` (`cmt(rxn)`), and a
  rate constant that reads a state-free extra compartment is no longer refused
  as state dependent.  A reserved or forbidden variable named as a compartment
  (`cmt(time)`, `d/dt(time)` or `time(0) = d0`, also in an ODE model, and
  `indLin(time)`, `k_depot_time` or `k_depot_id`) is refused instead of
  crashing R.
- Slot 121 of the function-pointer table (`.rxode2ptrs()`) is `rxode2IndLinCmtIni`, the accessor of a subject's initial `linCmt()` amounts that `rxode2lincmt` reads by that number. The seeded-adjoint setter `rxode2AdjSeedSet` had been put there, so a `linCmt()` solve called it with the subject pointer: the initial amounts read back were wrong and a bogus seed callback stayed registered. `rxode2AdjSeedSet` is now slot 134.
- The one-step adjoint methods (`rk4s`, `ros4s`, `radauiia5s`, `dop853s`, the
  composite) gave a subject's second `ss = 2` dose the first dose's
  steady-state sensitivity, so a subject with two `ss = 2` regimens got a wrong
  gradient with no warning; each `ss = 2` dose now uses its own regimen
  (#2266).
- `rxControl(maxordn=, maxords=)` now has an effect with `method = "liblsoda"`.
  The bundled solver reset both maximum orders to 12 and 5 whenever it prepared
  a solver context, so the values you passed were ignored.  The defaults are
  unchanged.
- The implicit and Rosenbrock drivers of the discrete adjoint (`radauiia5s`,
  `sdirk43s`, `gauss6s`, `iiic6s`, `geng5s`, `backwardEulers`, `ros4s`, `ros43s`,
  `ros6s`) evaluate each stage at its own time, and the Rosenbrock ones add the
  df/dt term (`ros4s` as `ros4` does).
  They read every stage at the step start, so with a linearly interpolated
  covariate or a model reading `t` the solution and its sensitivities were
  first order in time.  The `dop853s+ros4s` backward also reads its explicit
  steps' stages at their own times now.
- A `covsInterpolation = "midpoint"` covariate read at an end of an
  integration interval took the value of the record there instead of the mean
  of the interval's two records.  A fixed-step solve (`rk4`, `ros6`,
  `radauiia5` and the discrete adjoint drivers) carried that point value across
  a whole step, so its states were off by up to 3e-3; the ends now read the
  mean.
- A `covsInterpolation = "linear"` covariate read at a record without a value
  of its own (an infusion's stop, a row with an `NA` covariate) took the
  previous record's value at that time instead of the line through it.  A
  fixed-step solve (`rk4`, `ros6`, `radauiia5` and the discrete adjoint
  drivers) carried that value across a step, so its states were off by up to
  1e-3; inside a step such a record is now interpolated across.
- `liblsoda` now completes a switch between the Adams and BDF methods that it
  decides on the last step of an `lsoda()` call (the step that reaches an
  output time).  Before, the next call reset the switch flag, so the solve
  went on with the BDF Newton iteration but kept the Adams coefficients
  until the next order change or restart; `method = "liblsoda"` now agrees
  with `method = "lsoda"` (Fortran LSODA) to roundoff in that case.  A
  pending switch is also kept when the step is shortened to reach `tcrit`.
- Second-order event sensitivities (`calcSens2`, `eventSens = "jump"`) of a
  right-hand side that reads `tad0(x)` or `tafd0(x)` at a dose with a modeled
  `alag()` are now exact.  Those two stay opaque calls in symengine, so their
  explicit time derivative (1 once the dose has landed, 0 before the first
  dose) was missing from the time partial the moving-lag row reads, and the
  jump at the first dose lacked the `tau_p tau_q d(f)/d(tad0)` term.
  The added term stays finite before the first dose (`tad0(x)^0.5` of an
  undosed `x`) and compiles for a compartment named `e`.
- Second-order event sensitivities to a modeled `alag()` parameter were wrong
  when the right-hand side read one compartment's dose time through two
  different calls (`tad0(x)` and `tlast0(x)`, or `tafd0(x)` and `tfirst0(x)`):
  the second-order dose-time term was added once per call instead of once per
  compartment (#2557).
- `calcSens2` on a subset of `calcSens` (a rectangular second-order grid, e.g.
  `calcSens = c("tlag", "WT")`, `calcSens2 = "tlag"`) is no longer mistaken for
  a symmetric second-order layout, which refused a modeled `alag()`/`f()`/
  `rate()`/`dur()` with "symmetric second-order sensitivities".
- The discrete adjoint (`dop853s`, `liblsodaadj` and the other `rk4s` solvers,
  also when `rxSolve()` upgrades a model built by `rxSolveAdjointRk4()`) re-solves
  and differentiates a steady-state period with the covariates of its dose record,
  as the steady-state solve does.  It read them at the period's own times, so a
  covariate that changes inside the period gave wrong sensitivities after an
  `ss = 1` (or `ss = 2`) dose.  A continuous or full-interval steady-state
  infusion after the first record read them at time 0 or at the first record.
- Forward event sensitivities (`eventSens = "jump"`) of a steady-state
  (`ss = 1`/`2`) fixed-rate or fixed-duration infusion whose bioavailability
  `f()` depends on a sensitivity parameter (a theta or eta in `f()`) are now
  exact.  `f()` moves the infusion stop, and that boundary jump was skipped for
  the steady-state infusion, so the sensitivity wrt the `f()` parameter was
  wrong after the stop (e.g. 0.54 instead of 5.0 in a FOCEi gradient).
- Forward event sensitivities of a steady-state infusion longer than `ii`
  (`dur > ii`, overlapping windows) are now exact for a parameter of `f()`, a
  modeled `dur()` or a modeled `rate()`; the stops that end the overlapping
  windows carried no sensitivity jump or forcing removal.  This holds too for an
  `ss = 2` dose given while an earlier regimen's stops are pending, and an
  ordinary infusion stopping inside a steady-state window keeps its `f()` jump.
- Forward event sensitivities of a steady-state infusion combined with a
  modeled `alag()` (lagged pushed start/stop pairs, any `dur` relative to `ii`)
  are now exact for a parameter of `f()`, a modeled `dur()` or `rate()`, and
  second-order (`calcSens2`) sensitivities of a steady-state fixed-duration or
  lagged infusion close each window as the kind it is.
- Second-order event ("jump") sensitivities of overlapping modeled-rate or
  modeled-duration infusions into one compartment are exact again: the stop of
  the earlier infusion used the amount of the later one (the last dose into the
  compartment) instead of its own.
- Sensitivity and Jacobian models (`calcSens`, `calcJac`) no longer drop the
  in-model dosing calls (`bolus()`, `evid_()`, `infuse()`, ...): the doses were
  never given, so both the solution and its sensitivities left them out.
- Forward sensitivities of a modeled `rate()` with two infusions running at
  once in the same compartment now use each infusion's own amount at its stop.
  The stop of the earlier-starting infusion used the amount of the latest
  start, so the sensitivity after it was off (about 30% in the reproducer).
  The plain solve is unchanged.
- Loading a model into symengine (`rxS()`) no longer builds text that grows
  with the square of the number of lines: `d/dt()`, `df()/dy()`, sensitivity
  and lhs lines returned the whole list accumulated so far, which was pasted
  per line.  The load is faster and the 80-state third-order case no
  longer overflows `paste()`.
- An adjoint solve (`rk4s`, `dop853s`, `liblsodaadj`, ...) of a model with a
  modeled `dur()`/`rate()` that can change during an infusion (it reads time,
  `newind`, a covariate or a statement that does) now stops with a message
  when the data request it (`rate = -2`/`-1`) and `durAtDoseTime`/`rateAtDoseTime`
  is `FALSE`.  The solve re-reads such a value at each later record, the adjoint
  reads it at the dose, so the gradient was that of a different model.  Use
  `durAtDoseTime = TRUE` (`rateAtDoseTime = TRUE`) or forward sensitivities.
  Solves with parameter-only `dur()`/`rate()` are unchanged.
- `rxFixPop()` no longer produces `--0.3` (a syntax error) or a changed
  precedence (`-0.5^2`) when a fixed parameter with a negative value is the
  operand of an arithmetic operator; the value is now parenthesized.
- A saved solver state from a model with `mtime()` can be restored again.
  `rxLoadState()` and the C-state replay (`rxSolveFromRaw_()`) refused it with
  "rxRestoreState: mtime0 size mismatch (file: 0, expected: 1)": the saved
  state leaves the per-thread `mtime0` empty, as the solve refills it before
  use, and the reader now accepts that.
- A restore (`rxLoadState()`, `rxSolveFromRaw_()`) that fails part way
  through a truncated or corrupt state now frees the per-subject arrays and
  offset tables it had allocated; they were leaked (#1863).
- `rxSaveState()` stops with an error when no solve is set up (before any
  solve, or after `rxSolveFree()`).  It wrote a state from the released
  arrays and stale counts, which the restore then refused.
- `rxOptExpr()` no longer turns `(1)*a` into `-a`: the unit-coefficient
  product branch did not check that the left factor is a unary minus, so a
  parenthesized positive literal lost its sign.
- `rxSolve(istateReset = FALSE)` lost doses, resets, replaces and
  multiplies with the lsoda family (`liblsoda`, `lsoda`, `lsode`, `bdf`):
  the integrator continued from its history across the event (off by half
  the amount or more in a one-compartment example).  rxode2 5.1.8 has the
  same code.  `istateReset` is now deprecated and ignored (`FALSE` warns);
  every solver always restarts after an event and at an `mtime()` record.
- The Rosenbrock methods `"ros4"`, `"ros43"` and `"ros6"` keep their order
  (4, 4 and 6) when the right-hand side depends on time, through `t` in
  `d/dt()` or an interpolated covariate.  They were first order there:
  `"ros6"` evaluated four of its stages at the wrong times (one 2.37 steps
  past the step's start, one 0.83 steps before it), and none of the three
  added the method's df/dt term.  That term is a forward difference in time,
  taken only when `d/dt()` can depend on time, so autonomous models give the
  same results as before.  `"ros4"` also corrects the sign of one
  coefficient of the term (`d4` of RODAS4), which Boost's `rosenbrock4` has
  wrong.
- Models that use `tad()`/`tlast()`/`tafd()`/`tfirst()` in the right-hand side
  together with a modeled `alag()` and second-order sensitivities (`calcSens2`)
  now load; the event-sensitivity C code maps them to the same helpers as the
  rest of the generated code.
- Forward sensitivities with respect to a parameter of a modeled `alag()` now
  include that the lag moves the dose time `tad()`/`tlast()`/`tafd()`/
  `tfirst()` read: the sensitivity equations (first and second order) carry
  d(f)/d(tlast) times the dose-time sensitivity the solver records at each
  dose, and the jump of the right-hand side at the moved dose is added.  They
  disagreed with finite differences before.  Third-order and matrix-exponential
  sensitivities of such a model are refused, and so is a steady-state dose in
  such a solve (the subject fails with a solve error).  `tafd0()`/`tfirst0()`
  in a sensitivity model also translate back from symengine.
- Third-order event sensitivities (`calcSens3`) now jump exactly at every
  modeled `f()`, `alag()`, `rate()` and `dur()` event, for boluses and
  infusions, including a moving dose time or infusion end, with no finite
  difference in the jump.  Before, only a fixed-time `f()` bolus jumped and a
  modeled `alag()`, `rate()` or `dur()` depending on a sensitivity parameter
  was refused.  A single sensitivity parameter is enough.
  `matExp()`/`indLin()` models keep the fixed-time `f()` jump at a bolus,
  replace or multiply.
- Event sensitivities of an `f()` that reads the time at a dose moved by a
  modeled `alag()` now include the chain rule through the arrival time, at
  every order (the first-order jump was wrong before).
- A modeled `dur()` of 0 now gets the bolus event-sensitivity jumps at every
  order; before, the dose landed without any.
- `rxSolve()` now stops with an error when a third-order (`calcSens3`) jump
  at an event moved by a modeled `alag()`, `rate()`, `dur()` or `f()` meets a
  covariate in the right-hand side that varies within a subject and is
  interpolated with `"linear"`, `"spline"` or `"pchip"`.  Before, the jump
  left out the covariate's time derivative and the third-order sensitivities
  were silently wrong (#2117).
- With `eventSens = "jump"`, the second-order jump at a dose whose modeled
  `alag()` moves with the parameter now takes the time derivative of the
  saltation exactly (Jacobian-vector products from the sensitivity rows plus
  the right-hand side's explicit time partial) instead of a central
  difference in time, whose step grew with the event time.  The Jacobian
  column fallback also uses the sensitivity rows instead of a central
  difference of `dydt`.  The time derivative includes a covariate's
  interpolation slope (`covsInterpolation = "linear"`, `"spline"` or
  `"pchip"`, also for a covariate listed in `calcSens`) when the right-hand
  side reads the covariate, an `if`/`else` condition counts as locally
  constant (derivative 0, not the smoothed step), `tad()`, `tlast()`,
  `podo()` and `transit()` terms map to their C helpers, and every power is
  written as `Rx_pow()` (a derivative template's `^` was C's XOR operator).
  A right-hand side with `delay()` is refused there (the instantaneous
  Jacobian has no delayed-state term).
- An adaptive explicit RK solve (`dop853s` and the `rk4s` family) whose step
  keeps failing the error test down to `dop853`'s minimum step size now fails
  that subject's solve (NA values and the usual warning), as `dop853` does,
  instead of force-accepting the step.
- A model with an R user function that is loaded from the model cache in a new
  R session solves again; it used to stop with "environment were user
  functions were defined is no longer present", or with "user function not
  found" when the function lives in a calling function's frame.  The cached
  model now takes the user-function record of the current parse.
- The adaptive explicit `rk4s` solvers (`dop853s` and the other adaptive
  explicit "s" methods) now cap the step so that `h * lambda` stays inside
  the method's stability region, `lambda` the dominant eigenvalue of the
  right-hand side's Jacobian (a power iteration with a 2-d Ritz step, so a
  complex pair is estimated correctly) and the bound taken along its
  direction (oscillatory and feedback models have complex eigenvalues, where
  most regions are much smaller than on the real axis).  On stiff models the
  error control alone accepted steps outside the region; the solution stayed
  accurate through feedback, but the frozen-step map, and so its exact
  discrete adjoint, was unstable: `rxSolveAdjointRk4(method = "dop853s")`
  sensitivities were off by 1e-2 at `rtol = 1e-6` and by many orders of
  magnitude at tighter tolerances, without a warning (`dop5s` and `ck54s` on
  a feedback turnover model: 1e14 and 1e22 at `rtol = 1e-8`).
- Second-order event ("jump") sensitivities of infusions are now exact when
  `f()`, `alag()`, `rate()` or `dur()` depend on the sensitivity parameters,
  for data-rate, data-duration, modeled-rate and modeled-duration infusions.
  Before, pairs involving a parameter in `f()`, `rate()` or `dur()` were left
  at zero or got only part of their terms.  One switch rule now covers every
  window start and stop.  The forward analytic FOCEi gradient
  (`fast = TRUE`) reads these sensitivities, so it was off by up to a few
  percent for such fits.  A data-rate or data-duration infusion's stop reads
  the `f()` its start used, and the steady-state stop of a modeled `rate()`
  or `dur()` infusion removes the window's second-order forcing.
- `ind_solve()` now uses the caller's model for steady-state doses.  The
  steady-state path (`dop853`, `lsoda` and the `rk4` solvers) called the
  right-hand side that `rxUpdateFuns()` last installed instead of the
  `c_dydt` passed to `ind_solve()`, so a solve pool running a different
  (often narrower) model got a silently wrong steady state or, with a wider
  installed model, a heap corruption abort in `dop853`.  This stopped
  nlmixr2est FOCEI fits with steady-state data and `dop853` or `rk4`.  The
  steady-state steppers (`lsoda`, `ros4`, `ros6`, `backwardEuler`, ...) also
  no longer take the installed model's analytic Jacobian for such a pool
  model; they use a finite difference of its right-hand side.
- In-model random draws (`rxunif()`, `rxnorm()`, `rxpois()`, ...) no longer
  evaluate to 0 while solving: a draw feeding a pushed event (`replace()`,
  `bolus()`, `evid_()`, ...), an `mtime()` or an initial condition is now a
  real draw, reproducible from the seed, and the output shows the same draw
  the dynamics used (#1812).  Draws inside `d/dt()` are still 0.
- Forward sensitivities (`calcSens`, `calcSens2`) of a model whose right-hand
  side switches at a modeled time that moves with a sensitivity parameter
  (`mtime(tsw) <- exp(ltsw)` with `t >= tsw` or `if (t >= tsw)`) are exact:
  the sensitivities jump at the switch by `(f(tsw-) - f(tsw+)) d(tsw)/dp`,
  with the matching second-order terms.  The sensitivity model also keeps the
  `mtime()` declaration, which it used to drop (the solve then asked for `tsw`
  as a parameter).  A comparison of time with an expression of such a variable
  (`t >= tsw + 1`), third-order sensitivities and `matExp()`/`indLin()` models
  are refused.
  With dense output (`dense = TRUE`, and every `delay()` model) the `mtime()`
  record is a stopping point of the integration, so the jump is applied there
  too.  A modeled time with a fractional power (`sqrt()`) compiles at second
  order.

- The same exact jump applies to a switch written without `mtime()`: in a
  sensitivity model a comparison of time with an expression of the
  parameters (`t >= exp(ltsw)`, `if (t > tlag2)`, `t < tb + dur`,
  `t >= tsw + 1`) is a switch at that moving time, declared `mtime()` inside
  the sensitivity model (the solve stops there and has a row at that time).
  It used to get a smoothed (`tanh`) step derivative.  A switch that does not
  move with a sensitivity parameter keeps its comparison.  Other comparisons
  that read time and move with a sensitivity parameter (`t - tb >= 0`,
  `tad() >= tlag`) or a state-dependent switch time leave out the jump, with
  one warning naming them (the sensitivity there is approximate).  Models without sensitivities are unchanged.

- Two switches at the same moving time are no longer counted twice.  The same
  time written two ways (`t >= exp(ltsw)` and `t >= sqrt(exp(2 * ltsw))`, or an
  `mtime()` and a separate `t >= g`) jumps once.  When another switch falls at
  the moving time but does not move with it (a fixed `t >= 2` or `t - 2 >= 0`, a
  time that moves differently), the solve fails with a reason instead of adding
  both jumps.

- A subject's failed-solve reason now has a second word (`errExt`, a new last
  field of `rx_solving_options_ind`; existing bit values unchanged).  Bit 2^30
  of `err` (`rxErrExt`) marks that the reason is in `errExt`, which frees 31
  more reason bits now that bits 0-29 are nearly all used.
  The moving-`mtime()` reason is its first extended reason.

- `liblsoda` resets its maxsteps ("too much work", IDID -1) counter at every
  restart (`istate = 1`), as ODEPACK does.  Before, the steps of all dose
  restarts within one solve added up against `maxsteps`, so long dosing
  histories or `ssMethod = "iterate"` could fail while `dop853` solved them.
  Solves that never reached `maxsteps` are bitwise unchanged.
- Recompiling a deleted model (`rxDelete()` then a solve) under a different
  `rxode2.fullOpt` no longer swaps in the other variant's md5, which crashed the
  solve once the model cache was warm.
- Event sensitivities (`calcSens`, `calcSens2`) build when a parameter used in
  `f()`, `alag()`, `dur()` or `rate()` has a dotted name such as `eta.f`; the
  generated C used the raw name (`'eta' undeclared`) and the second order
  failed with a SymEngine parse error.
- While a compartment is switched off (`evid = 2`, negative `cmt`), its
  sensitivity states (`rx__sens_<state>_BY_...`, first and second order) are
  now frozen too.  They only followed their own on/off flag, so a sensitivity
  fed through an upstream state (e.g. `ka` through the depot) kept drifting
  and the forward sensitivities were wrong once the compartment was on again.
- The discrete adjoint (`dop853s` and the other `rk4s` solvers) now includes the
  modeled `f()` term of a replace (EVID 5) and a multiply (EVID 6) record: the
  gradient with respect to a parameter of `f()` on that compartment was missing
  it.
- `rxLoadState()` and a replay from a serialization file no longer abort R
  with "free(): invalid pointer" after a solve that was refused once it had
  read `linCmtScale` (for example with `rxControl(stiff2 = 1)`).  The solve
  now keeps its own copy of `linCmtScale` instead of a pointer into the
  control list, and a restored copy is freed instead of leaked.
- A saved solver state (`rxControl(serializeFile=)`, `rxSaveState()`)
  keeps all seven `linCmtScale` entries instead of only the first one to
  three, so a restored state has the finite-difference scales of every
  `linCmt()` parameter.  A state saved by a development build since format
  14 still loads (states from released versions, such as 5.1.8's format 9,
  are already refused by the struct-size check):
  the missing entries take the saved value when the saved entries agree
  (with a warning naming those a finite-difference `linCmt()` sensitivity
  reads), or the default 0 otherwise, and only a state whose
  finite-difference `linCmt()` sensitivities need a missing entry that
  cannot be rebuilt is refused.
- The explicit Runge-Kutta discrete adjoint (`rk4s`, `dop853s` and the other
  explicit `*s` methods) gives the exact gradient for a parameter-dependent
  `alag()` when the right-hand side is nonlinear.  The lag-time term was exact
  only for a linear right-hand side; it is now
  `dlag/dp * lambda' (f(x-) - f(x+))` from the model's own `f`.  The Rosenbrock,
  Radau, composite, CVODES and LSODA adjoints keep the old approximation.

- Restoring a saved solver state (`rxLoadState()`, or the C-state replay
  `rxSolveFromRaw_()`) no longer leaks the subjects' observation, censoring,
  covariate and parameter arrays and the factor levels on each restore.

- The `rk4s` family of solvers now steps only the states of a narrowed solve
  (a per-individual `neqOverride`, as nlmixr2est sets when it pools models),
  like `liblsoda`, `lsoda` and `dop853`.  Before, the stage vectors and the
  error norm ran over every pooled state, which cost time and averaged the
  error over the frozen extra states, so the requested tolerance was applied
  too loosely.  A solve with `linCmt()` states is unchanged.

- The parser no longer reads a function name it had already freed.  Every
  function call copies its name into a buffer that is reallocated as it grows,
  and a copy held while more were made pointed into the old buffer; parsing
  a large generated model (an nlmixr2est outer-gradient model) could crash
  R.  Each copy is now its own allocation.

- A syntax error that follows an error underlined with `~` (such as an
  invalid `simeta()` index) no longer crashes R on Windows, or fails
  elsewhere with "string segment too long in rc_dup_str".  The report read
  dparser's parse nodes with a layout that differed from dparser's build; it
  now reads them at dparser's layout and copies only text inside the model.
  Syntax errors again name the text they follow ("syntax error after 'x'")
  and underline it with `~`.

- mu-referencing only records a `covariate*theta` term that is exactly
  `theta*covariate`.  The allometric `0.75*log(V1/exp(tV1))`, whose
  derivative `-0.75` drops `V1`, was recorded with covariate `-0.75` and
  rewritten by nlmixr2's SAEM / mu-referenced methods to `covariate*theta`,
  silently dropping the `V1` dependence (nlmixr2/nlmixr2est#1437); it and
  `(cl.wt + 1)*log(WT/70)` are no longer recorded, while `cl.wt*log(WT/70)`,
  `cl.wt*lwt` (with `lwt <- log(WT/70)`) and a constant coefficient such as
  `cl.wt*log(70)` still are, so the downstream guard that drops constant
  covariates (nlmixr2/nlmixr2est#1433) is not needed.  Whether a mu3/mu4
  covariate (a model variable, including one set in an `if`/`else`) resolves
  to the data is left to nlmixr2's evaluation in the data, so an `if`/`else`
  in the model no longer drops these terms (#1770).

- The R functions `gammapInva()` and `gammaqInva()` returned the results of
  `gammapInv()` and `gammaqInv()` (their `.Call` entries were registered to
  the wrong C functions).  They now return the shape `a`, as the same
  functions in a model always did.

- `gamma(x)` in a model now computes the Gamma function; it was translated to
  `lgammafn()` and returned log-gamma.  This also affected `factorial()` and
  `gammafn()` after a symengine round trip, which rewrites them as `gamma()`.

- `rxSolve(..., addDosing = TRUE)` no longer crashes with a string
  assignment (`x <- "a"`) or a factor covariate in the output: the
  `rate`/`dur`/`ii` columns were allocated after the covariates but filled
  before `time`, so every later column was written three positions off.

- `ini(eta ~ value | COND)` on an existing eta now moves it to the level
  `COND` names (with a message), so an eta added by `model()` can become an
  inter-occasion eta and back with `| id`.  The condition was dropped and the
  eta kept its old level; an eta still correlated with another, or in a
  `same()` block, is now an error (#1773).  A line kept as written between
  other piped eta lines (`| id`, `unfix()`, an error model) is no longer
  overwritten when those lines are combined into a block.

- Piping part of a correlated block (`ini(eta.a + eta.b ~ c(...))` when
  `eta.c` was correlated with them) no longer leaves broken covariance rows
  that made `$omega` fail; the covariances with the rest are dropped with a
  message.

### Model piping

- `addZeroOrderAbs()` on a model whose `depot` feeds a second absorption path
  (`addSecondAbsorption()`) stops with a message naming the order to pipe them
  in, instead of leaving a split directive on a removed `depot` that failed as
  a model syntax error (#2374).

### Delay differential equations
- The `ros4s` discrete adjoint (and the Rosenbrock steps of `dop853s+ros4s`)
  of a `delay()` model whose Jacobian reads the delayed state, such as
  `y*delay(y, tau)`, now matches finite differences; it drifted by about 1e-4
  because the frozen Jacobian's dependence on the history was dropped (#2385).
- `delay()` models now solve with `method = "dop5"` and `method = "bs"`.
  Both are dense solvers, but they recorded no `delay()` history, so
  `rxSolve()` refused them (#1599).
- `delay()` models with `method = "ros4"` now solve on the dense segment
  driver, so `delay()` history is recorded on every step and `hmax` is
  honored (#1599).
- `delay()` models now solve with `method = "cvode"`, which records the
  `delay()` history from CVODE's interpolant on every step, steady state
  included (#1599).
- `method = "cvodesadj"` now solves `delay()` models: the forward solve
  records the `delay()` history and the backward solve carries the delayed
  Jacobian term (and the dose jump of a parameter-dependent delay), so the
  sensitivities are correct; before, the solution and its sensitivities
  ignored the delay (#1599).
- `delay()` models now solve with `method = "liblsoda", dense = TRUE`, which
  records the `delay()` history from LSODA's interpolant on every step;
  `method = "liblsoda"` alone still switches to `"dop853+ros4"` (#1599).
- `delay()` models now solve with `method = "ab"`, which records the `delay()`
  history of every step, caps the step at the smallest delay and restarts the
  Adams-Bashforth history at the delay breakpoints; before, `rxSolve()` refused
  it (#2334).
- The one-step adjoint methods (`rk4s`, `ros4s`, `radauiia5s`, ...) now take
  the dose jump of a parameter-dependent `delay()` from the actual jump of the
  right-hand side, as `cvodesadj` does, instead of the delayed Jacobian on one
  side of it, so the delay sensitivity is right when the right-hand side is
  nonlinear in the delayed state.  A replace or multiply record now jumps the
  delayed state there too, as it does in `cvodesadj` (#2344).
- A composite adjoint method (`"dop853s+radauiia5s"`, ...) now transposes the
  steps of a fully implicit secondary as implicit Runge-Kutta steps; it treated
  them as explicit steps, so stiff gradients were wrong or `NaN`.  The stiff
  steps of a Rosenbrock secondary (`"dop853s+ros4s"`) now include the forcing
  of a modeled `rate()`, `dur()` or `f()` of an infusion, and a primary with
  more than 16 stages (`"c108s+ros4s"`) no longer writes past its work array
  (#2735).

- The Radau adjoint fills (`radauiia5s` and the Radau steps of the composite
  methods) now read the state at a delayed dose arrival, and the delayed
  Jacobian of the anticipating term, at the step's start state `y_n`
  instead of at its first stage, so the delay sensitivity matches finite
  differences when the right-hand side depends on the current state (#2370).
- The one-step adjoint methods (`rk4s`, `ros4s`, `radauiia5s`, ...) and `abs`
  now move a delayed dose arrival with a modeled `alag()` as well as with the
  delay, as `cvodesadj` does, so the gradient of a parameter in `alag()` is
  right when the lagged state is read through `delay()` (#2369).
- First-order forward sensitivities now jump when a bolus with a modeled `alag()` reaches a
  `delay()` lookup (`t = dose + alag + T`), so the sensitivity to a parameter
  in `alag()` is right past that point; before, it was off by about 70% in
  both `eventSens` modes.  The jump of a parameter-dependent delay now also
  lands after the dose lag, is scaled by the bioavailability, is not added for
  an infusion, and is found in data with upper-case columns or no `cmt`; a
  steady-state or reset dose no longer re-solves or resets the solution a
  second time (#2551).

### Event tables

- `etTrans()` accepts its own output for a model with `mtime()`.  It adds a record per model time (`EVID` 10-99 with a
  missing `AMT`), and a plain data frame of its output was then refused with "'amt' value NA for dose event".  These
  records are now replaced by those of the model being solved (nlmixr2/nlmixr2est#1066).

- A table made by `etTrans(allTimeVar = TRUE)` kept no record of which infusion stop belongs to which start (and of the
  other row links) when it was solved, so overlapping infusions of one rate could run for the wrong time with `f()`.

- `etTrans()` keeps `CENS` and `LIMIT` of data without a `DV` column, such as its own output with `DV` dropped.  Every
  `DV` was read as missing, so the censoring was discarded with a warning (nlmixr2/nlmixr2est#1908).

- Overlapping infusions of one rate keep their own stops when translated data is translated again.  `etTrans()` says
  which stop belongs to which start in the `rxInfPair` attribute, which a plain data frame of its output (as a
  nlmixr2est fit solves) loses, so the stops were paired first-in-first-out: with `f()`, or a lagged steady state, the
  infusions then ran for the wrong time.  The `II` of such a stop, otherwise 0, now says how many starts of its rate back
  its own start is.  Counts that no longer fit, because infusions were removed or moved in the translated data, warn and
  pair as before.  The `etTrans()` golden snapshots of the 48 `nmtest` cases with recorded pairs changed in that `II`
  only (nlmixr2/nlmixr2est#2482).

- `etTrans()` reads a `NaN` DV and a `NaN` AMT on an EVID 0 record as it reads
  them everywhere else, which is also how nlmixr2est 7.2.1's `.nmObsRows()` reads
  them: a `NaN` DV is a value, so a record with one and a nonzero AMT stays an
  observation instead of becoming a dose; a `NaN` AMT is missing, so a record
  with a missing DV and a `NaN` AMT is EVID 2 rather than an observation with no
  DV.
- Split directives no longer turn a requested infusion into a bolus
  silently: a split copy that stays a bolus in a compartment with `dur()`/
  `rate()`, a mixed directive whose infusion target has neither, and a split
  copy of a `rate=-1`/`-2` record into a compartment without the matching
  `rate()`/`dur()` now warn (`checkModeledRateDur=FALSE` silences) (#1668).
- `etTrans()` on a table it already translated keeps each modeled-duration (`rate=-2`) or
  modeled-rate (`rate=-1`) start next to its stop again.  Starts and stops of several
  compartments tied at one time were sorted apart on the second translation, so the solve
  stopped with "end of a modeled duration infusion is not preceded by its start" (#2188).
  A hand-encoded classic modeled stop that sorts before its start (an `amt=0` stop, or
  `tieOrder="data"` with the stop listed first) is now paired with it as well, instead
  of warning that the start has no end record.
- A dose with an `ss` other than 0, 1, 2 or 3 (such as the `SS = 99`
  placeholder in nlmixr2data), or with `ss = 1/2/3` and `ii = 0` that
  is not a constant infusion, now warns with its rows; it was silently solved
  as an ordinary dose.  The same steady state pushed by `evid_()` is now an
  error (#1867, #1728).
- A negative `addl` or `ss` in event data or in `et()` is now an error (naming
  the id and row for data); before it was silently treated as no additional
  doses or as a non-steady-state dose (#1792).
- With `addlKeepsCov = TRUE`, a dose's `f()` now reads the covariates of its
  own record, as its `alag()` does, also when `alag()` moves the dose past a
  covariate change.  With an `alag()` on a covariate or a state, `f()` read
  them at the time the dose landed, and the amount moved with the solver's
  steps.  An `addl` repeat that keeps its covariates reads them the same way
  under every interpolation.
- A covariate in `d/dt()` (or any other statement read while solving) no
  longer depends on the ODE method when a lagged dose is in the solve.  The
  dose record's time was found by evaluating `alag()` again with whatever
  covariates the previous update left, and under `nocb` the solve could stop
  with "excess work".
- A reset (`evid = 3`), a reset and dose (`evid = 4`) or a steady-state dose
  (`ss = 1` or `ss = 2`) during an infusion now cancels the infusion's stop
  record too.  The stop used to still apply, leaving the compartment at a net
  rate of `-rate` and the state negative (#1562).
- Turning a compartment off (`evid = 2`, negative `cmt`) during an infusion
  into it now cancels the infusion's stop record too, so the state no longer
  goes negative and the stop no longer turns the compartment back on.  Its
  event sensitivities are reset with it (#1562).
- A record's missing covariate, read for `alag()`, `f()`, `rate()` or
  `dur()`, is filled from the records next to it in the data, wherever a lag
  moves the records in the solve: under `locf` from the nearest earlier
  record with a value (or the nearest later one when none is earlier), under
  `nocb` from the nearest later one (or earlier), and under `midpoint` and
  `linear` in the direction `naInterpolation` gives.  With covariates on the
  observation rows only, an `alag()` on a covariate used to stop the solve
  with "'alag(depot)' and maybe more items produce NA".
- An `addl` repeat that does not keep its covariates (`addlKeepsCov = FALSE`)
  reads the same record for its `alag()` and its `f()` under `locf`, and with
  a data record at its own time reads that record's value (see
  `addlCovAtTime`); its `alag()` read the record its lag happened to sort it
  after, while its `f()` read the record before it.  Under `nocb` its
  `alag()` reads the dose record it repeats, also when another record shares
  the repeat's time, where it used to read the next record (#1582), and the
  event sensitivities of that `alag()` read the same record.
- A simulation that stops with an error no longer leaves its draws for the
  next solve.  The residuals, simulated thetas and per-study draws it had
  made stayed behind, and the next solve without residuals of its own used
  them: after a failed `rxSolve(m, params, ev, sigma = ...)`, a plain solve
  of a model with that residual gave values up to 2.6 off.
- A string comparison on a covariate with a mixed-case name (`Lvl == "c"`)
  now matches the data's levels by name.  The column was not re-leveled to
  the model's strings, so the comparison used the data's factor codes by
  position (#1656).
- A string comparison now warns when its literal is not among the data's
  values (the comparison is then always false), and when the compared
  variable has no character or factor data column to re-level, so the
  comparison would use its value as a level code (#1656).
- `add.dosing(nbr.doses = 0)` (or any `nbr.doses` that is not a whole
  number >= 1) now errors with a message naming `nbr.doses`, instead of
  "'addl' cannot be negative" for an `addl` the caller never passed (#1868).

### Prior simulation
- A `thetaMat` given at the call site, carried in the model's `meta` block
  (as monolix2rx/nonmem2rx imports do), or from an nlmixr2 fit's covariance
  now takes precedence over the `ini({})` priors on the population
  parameters in uncertainty simulation, so a MAP estimate that is not its
  prior mean no longer stops the solve.  A `meta` `thetaMat` or fit
  covariance used to be replaced by the priors.  A prior entry the
  `thetaMat` does not draw is named in a warning, and `usePrior = TRUE`
  still uses the priors (#1502).

### Simulation
- `tte()` simulations now return the `keep` columns instead of `NA`: an added row (start, event, censoring or interval
  end) has the data value in effect at its time, or the next one with `keepInterpolation = "nocb"`.  A factor `keep`
  column stays a factor (#3106).
- The `logit + boxCox` and `probit + boxCox` transforms (`logitNorm()`/`probitNorm()`
  with `boxCox()`) returned `NA` for every value, so these models could not be
  simulated or estimated.  They now apply Box-Cox to the logit/probit value, with
  the inverse, derivatives and log-Jacobian (#2554).
- `simeta()`/`simeta(n)` now redraw ETAs in a chunked solve (`file=`/
  `chunkSize=`); the chunks got no `omega`, so a rejection loop ran to its
  cap with the ETA unchanged (#1866).
- `rxSolve()` on an nlmixr2 fit with a `tte()` endpoint now simulates the
  events, as it does on `fit$finalUi`; it used to return `sim = 0` in every
  record without a warning (#3105).
- `tte()` simulations with `nStud > 1` now simulate every study afresh; the
  later studies reused the first study's event records, so they simulated too
  few events and reported the first study's event times (#2210).
- A `simeta()` called again while a subject is initialized (a rejection
  loop) now draws new ETAs in a model with ODEs; it used to read the same
  pre-generated row every time, so the loop could not leave it.  The first
  `simeta()` of each initialization still reads that row (#1793).
- Without `rxSetSeed()`, `rxSolve()` handed out the seeds it drew before
  translating the events a second time after it, so the simulated ETAs
  shared the thread engines' key and changed when the translation was
  skipped.  Every seed drawn from R's stream now advances `.Random.seed`
  at once, so simulations for a given `set.seed()`/`seed=` change (#1928).

### Documentation
- The `addlKeepsCov` documentation now says that under `nocb` an `addl`
  repeat's `alag()` reads the dose record it repeats (NONMEM's `ALAG1`) while
  its `f()`, `dur()` and `rate()` read the record where it is given (`F1`,
  `D1`, `R1`), and a test pins both (#2335).

- The pipeline article no longer saves its simulation into the installed
  package directory (#1506).

- `?rxSolve` now describes `covsInterpolation = "midpoint"` as it works: the
  mean of the two neighboring records over the interval, as
  `approxfun(method = "constant", f = 0.5)` gives, not a step at the
  midpoint (#1654).

- The syntax function table now lists `podo()`, `podo0()`, `dose()` and
  `dose0()`, says `tafd0()` is 0 with no dose, describes `tlast()` and
  `tfirst()` as the time of the dose, and notes that the `0` forms are the
  ones to use in ODEs for a compartment some subjects never dose (#2118).

- `?rxSolve` gained a "Failed subjects" section: a subject the solver cannot
  finish gives `NA` states and a warning when the output has an `id`,
  `sim.id` or `resetno` column, and an error otherwise (#2119).

### Symbolic translation

- The derivative of a comparison or logical function (`<`, `<=`, `>`, `>=`, `==`, `!=`, `&&`, `||`, `!`) is now 0,
  except for an estimated threshold: data compared with an expression of population parameters alone (`x <= p`,
  `x <= exp(p)`), also inside `&&`, `||`, `!` or `ifelse()`.  That keeps the derivative of a smoothed (`tanh`) step,
  so a gradient-based fit can move the threshold.  Before, every comparison of a plain variable was smoothed and every
  comparison of an expression was not.  The derivatives of `max()` and `min()` are now exact near the switch.  Terms
  that are 0 are dropped before the symengine text is translated, which makes higher-order derivatives of a guarded
  expression faster to translate.

- `rxFromSE()` keeps an operator expression grouped where a `Subs()` places it
  as an operand: the mixed second derivative of `linCmt()` with
  `v <- tv*exp(eta.v)` came back as `B/exp(eta.v)*tv` instead of
  `B/(exp(eta.v)*tv)`, so every second-order sensitivity, inner Hessian and
  nlmixr2est analytic outer gradient of such a model was wrong.
- `beta()` and `lbeta()` with a number as an argument (eg `lbeta(x, 2.5)`) no
  longer stop the symbolic derivatives (sensitivities, adjoint, FOCEi) with
  "non-numeric argument to mathematical function".
- The C translator from rxode2 to symengine text now follows R's precedence
  for `!` (looser than comparisons and arithmetic, so `!a == 1` is
  `!(a == 1)`) and `%%` (tighter than `*` and `/`), and declines what R rejects
  (chained comparisons, `NULL` and other keywords), so the result no longer
  depends on `options(rxode2.symengineC=)`.  `rxToSE("...", envir = e)` now
  binds the expression's symbols in `e` while still translating in C (#2038).
- The C translator from symengine text back to rxode2 now knows the
  threshold-crossing functions (`crossTime()`, `crossValue()`, `crossDot()`,
  `crossBefore()`), passing them through and giving `crossDot()`/`crossBefore()`
  a zero derivative as `rxFromSE()` does, instead of falling back to R; this
  fixed two failing `test-symengine-c-tables.R` tests (#2152).
- `rxS()` no longer keeps an lhs assignment that a later line overwrites
  before it is read, so models built from it (such as the nlmixr2est FOCEi
  `predOnly` model) no longer compute the dead first branch of an `if`/`else`
  (#2126).
- `rxS(doConst = FALSE)` now also emits a constant that follows a
  non-constant assignment of the same variable in place in `..lhs`, so a
  `calcSens`/`calcJac` model outputs the constant rather than the earlier
  value (#2150).
- A `d/dt()` that reads a `lag()`-ed variable assigned with `~` before a
  later reassignment now reads the `~` value in `rxS()`, not the final value,
  so the symbolic ODE, Jacobian and sensitivities match the compiled model
  (#2149).
- The mirai parallel article no longer says `rxSolve(parallel =)` reuses
  running or remote daemons or gives each daemon one OpenMP thread; it now
  recommends `cores =` so that `parallel` x `cores` fits the machine (#1984).
- `rxS()` now loads a `d/dt()` (and a `df()/dy()`) with the value a variable
  has at that line when the variable is reassigned later, instead of its last
  value, so the symbolic Jacobian (`calcJac`) and sensitivities match the
  compiled model (#2144).
- `rxS()` no longer lets a global object stand in for a model variable's
  symbol. A global with the name of a string variable (`levels(a) <- ...`)
  changed the translation silently when it had length one and made it fail
  otherwise, and a global `..maxTheta` or `..maxEta` changed the reported
  THETA/ETA counts.

### Sensitivities
- Forward event sensitivities (`eventSens = "jump"`) of a constant steady-state
  infusion (`AMT = 0`, `SS = 1`) with a modeled `rate()` or `alag()`, and of a
  steady-state infusion lasting exactly `ii` whose stop is moved by `f()`,
  `rate()` or `dur()`, were 0 for the parameters of those modifiers; they now
  match finite differences (#2884).
- Third-order event sensitivities of a modeled `rate()` or `dur()` that reads a
  state no longer miss the effect of an `alag()` whose first and second
  derivatives are both 0 (for example `0.5 + tl^3` at `tl = 0`).
- The event sensitivities of a modeled `rate()` or `dur()` that reads a state
  now read the state and its sensitivities at the infusion's stop where its
  start read them.  Before, the stop removed a different forcing than the start
  added, so the dosed compartment's sensitivity stayed off 0 after the infusion
  (#2641).
- With the default (jump) event sensitivities, an `alag()` that reads the dose
  history (`podo0()`, `dose0()`, `dosenum()`, ...) now reads the history from
  before its dose, as the solve does when it times the dose; it read the history
  that already counted the dose, so the lag sensitivities disagreed with finite
  differences.  For an infusion or a steady-state dose, or when another dose
  arrives between a lagged dose's record time and its arrival, such a subject
  now stops with an error that names the reason instead of returning wrong
  sensitivities (#2528).
- `eventSens = "jump"` with `calcSens2` again supports `delay()` in the right-hand
  side at a dose with a modeled `alag()`: the moving-lag row takes the time
  partial, with its delayed-state term, by a central difference in time instead
  of refusing the model (#1922).
- The event sensitivities (first to third order) of an infusion with its rate
  in the data now read the derivatives of an `f()` that reads a state at the
  state its start saw, not the one at its stop (#2890).
- The second-order event sensitivities of a bolus whose `f()` reads a state are
  now right; the second derivatives of `f()` were read after the dose had already
  changed the first-order sensitivities (#2810).
- The event sensitivities of a bolus, replace or multiply dose whose `f()` reads a
  state are now right in the direction of a parameter-dependent `alag()`; they
  missed how the state at the dose changes with the lag (#2810).
- The first- and second-order event sensitivities of a fixed-duration infusion
  (not at steady state) whose `f()` reads a state are now right: its stop reads `f()`'s derivatives at
  the state its start read them at, and both include how that state changes with a
  parameter-dependent `alag()` (#2810).
- The stop of a steady-state fixed-duration infusion (no longer than `ii`) whose
  `f()` reads a state now removes the first-order sensitivity forcing its start
  added, also with a lag that runs the infusion over `ii` (#2810).
- The second-order event sensitivities of a bolus now keep the second derivative
  of an `alag()` whose first derivatives are all 0 (#2810).
- The first- and second-order event sensitivities of a modeled infusion whose
  `rate()`, `dur()` or `f()` reads a state are now right when a
  parameter-dependent `alag()` moves its start; they missed how the state at the
  start changes with the lag (#2779).
- The pushed infusions of a steady-state modeled `rate()`/`dur()`, or of a steady-state
  fixed duration whose `f()` reads a state, read their event-sensitivity tables at the state
  their start read them at.  The stops read their own state, which left a residual sensitivity
  after the infusion (#2777).
- A pruned first-order sensitivity build (`.rxSens(prune = TRUE)`, nlmixr2est's
  default `sensPrune` with `fast = TRUE`) of a model with a modeled
  `alag()`/`f()`/`rate()`/`dur()` or `mtime()` again keeps the equations of every
  first-order sensitivity.  Since #2164 the structural pre-pass wrote `0` for a
  sensitivity that only a dose or switch jump seeds (an eta only in `f()`), so it
  never decayed after the jump and FOCEi gradients through such an eta were wrong.
- The one-step adjoints (`rk4s`, `dop853s`, `ros4s`, `radauiia5s` and the
  composite) and `liblsodaadj` now give the right lag column for a fixed-rate `ss = 1` infusion
  into a compartment with `alag()` when lag + dur equals `ii`: the infusion stops
  at the end of the steady-state period, as in the forward solve, instead of
  wrapping into the next one (#2575).
- Forward event sensitivities of a modeled `rate()` or `dur()` that reads the
  dose history (`podo0()`, `tlast0()`, ...) now read it at the infusion's stop as
  the infusion's start left it; a dose given while the infusion ran made the
  stop's terms wrong (#2530).
- A model whose `f()`, `rate()` or `dur()` reads `dosenum()` now compiles with
  the default (jump) event sensitivities; the event-sensitivity code called
  `dosenum()` as an undeclared C function (#2522).
- The adjoints (`cvodesadj`, `liblsodaadj` and the `rk4s` family) weight an
  infusion window by the `F*amt` the forward solve read: after the dose is
  counted, at the dose's record.  An `f()` that reads `dosenum()`, `tlast()`,
  `podo()`, `newind` or a covariate changing at a record tied with the dose
  gave a wrong gradient for a modeled `rate()`/`dur()` infusion, and for the
  `f()` parameter of a fixed-rate one (#2505).
- The adjoint's tangent copy of an infusion (an eta in `f()`, `rate()` or `dur()`) read the copy's `f()` at the window's
  stop for the bolus it gets there, while the infusion reads `f()` at its dose.  With an `f()` that reads `t` or a
  time-varying covariate the tangent states differed from rxode2's own sensitivities; the stop now reads `f()` at the
  window's start record (#2523).
- On a nonlinear model, the forward event sensitivities after a classic EVID `120` (ss = 2) bolus record or a
  classic ss = 2 infusion (`10220`, duration shorter than `ii`) whose `alag()` reads a parameter now use the exact
  jump at first and second order; they were off after the record. The lag term now also counts an infusion that
  such a record ends, which was missing on linear models too (#2428).
- The same exact lag jump now applies to a classic ss = 2 infusion lasting `ii` or longer; its first- and
  second-order forward event sensitivities were about 1% off after the record on a nonlinear model (#2440).
  jump; they were off after the record. The lag term now also counts an infusion that such a record ends, which was
  missing on linear models too (#2428).
- On a nonlinear model, the forward event sensitivities after a classic EVID `120` (ss = 2) bolus record whose
  `alag()` reads a parameter now use the exact jump; they were off after the record (#2428).
- The seeded `liblsodaadj` reverse sweep now gives the lag term of a steady-state dose written in classic EVID
  form (`110`, `120`, an `ss` infusion such as `10210`), which lands at its lagged time as a whole: the gradient
  of a parameter that `alag()` reads was wrong with no warning.  Its pair rows are checked against the forward
  third-order sensitivities and are `NA` when the lag reads a direction (#2220).
- The one-step `s` adjoint methods (`rk4s`, `dop853s`, `ros4s`, `radauiia5s`, the composite) now also give the lag
  term of a steady-state dose in classic EVID form (`110`, `120`, `10210`); the gradient of a parameter that `alag()`
  reads was wrong with no warning.  `.rxAdjointDoseFixes()` reports it as `lagSsClassic` (#2220).
- `liblsodaadj` and the one-step `s` adjoint methods now give the lag term of a steady-state constant infusion
  (`amt = 0, rate = R, ss = 1`, classic `10240`) that `alag()` moves; the gradient of a parameter that `alag()` reads
  was wrong with no warning.  `.rxAdjointDoseFixes()` reports it as `lagSsInf` (#2429).
- Forward event sensitivities of a dose with a modeled `alag()` are no longer
  wrong after a reset (`evid = 3`) that is the next record after the dose
  lands: the jump of the compartments it does not dose, held until the next
  step, was added after the reset to the following lagged dose's jump (#2417).
- `method = "liblsodaadj"` no longer adds a lag (and `f()`) term for a lagged
  bolus, replace (`evid = 5`) or multiply (`evid = 6`) record that a reset
  (`evid = 3`) at its landing time cancels; the sensitivities after the reset
  moved with the lag before.  Tests now cover a lagged replace at the
  first and last record times (#2222).
- The one-step adjoints (`rk4s`, `dop853s`, `ros4s`, `radauiia5s`, the
  composites and the other one-step methods) likewise drop a lagged bolus,
  replace or multiply record that a reset or `ss = 1` dose cancels before (or
  at) its landing time; its lag and `f()` terms moved the sensitivities after
  the reset (#2222).
- The one-step adjoint methods (`rk4s`, `dop853s`, `ros4s`, `radauiia5s`
  and their composites) returned wrong sensitivities for a steady-state
  (`ss`) dose into a `delay()` model; every adjoint method now refuses that
  case with an error, as `abs` already did (#2386).
- The one-step adjoints (`rk4s`, `dop853s`, `ros4s`, `radauiia5s` and the
  composite) now end the window of a modeled `rate()`/`dur()` infusion that a
  steady-state dose or a reset (`evid = 3`) cancels at that record, and read the
  rate of a modeled steady-state dose's own infusion as all of the rate after it.
  Before, a modeled infusion still running at such a record kept its `dR/dp`
  forcing and moving-stop term, and an `ss` dose into the same compartment read
  its rate less the cancelled one's, so the sensitivities of the modeled
  parameter were wrong (#2371).
- The lag sensitivity column of a lagged steady-state dose (`ss = 1` or `2`)
  whose `alag()` reads `t` now reads `d(alag)/dp` at the dose record, where the
  lag itself is read, for each infusion stop of the cycle and for the starts,
  stops and boluses pushed after the record; it was read at the stop record or
  the pushed time and was off by several percent (#2476).
- The `cvodesadj` and `liblsodaadj` adjoints now read an infusion window's `dR/dtheta` and
  `dF/dtheta` at its dose, where the forward solve reads `rate()`, `dur()` and
  `f()`, instead of at the backward time or step; a modeled `rate()`/`dur()` or `f()`
  that depends on time, `newind` or a time-varying covariate
  (`durAtDoseTime = TRUE` / `rateAtDoseTime = TRUE`) gave a wrong gradient (#2475).
- The one-step adjoints now give an observation at the time of an infusion stop
  that moves with the parameters (a fixed rate stretched by `f()`, a modeled
  `rate()`/`dur()`) the sensitivity after the stop, as the forward event
  sensitivities and `liblsodaadj` do; it read the one before the stop.  A
  reset, replace or multiply at the time of such a stop is now transposed in
  record order with it, and `liblsodaadj` no longer carries a stop's
  sensitivity through a reset or `ss = 1` dose at its time (#2388).
- `liblsodaadj` gave a steady-state dose's record to two segments when the
  forward pushed an infusion stop a rounding error after it (a modeled
  infusion lasting exactly twice `ii` or more), so its steady state was applied
  in the wrong place and every sensitivity after it was wrong (#2388).

- With the default (jump) event sensitivities, an `alag()` that reads
  `tlast()`, `tad()`, `tfirst()` or `tafd()` now carries how the earlier doses'
  modeled lag moves that dose time in its first- and second-order lag
  sensitivities.  Third-order sensitivities (`calcSens3`) of such an `alag()`
  now stop with an error instead of leaving that term out (#2537).
- `liblsodaadj` now also reads the stop terms of a tangent copy (an eta in `f()`
  of an infusion) at the window's dose, so a modeled `rate()` that depends on time
  no longer gives a wrong gradient there (#2510).
- With `alag()` exactly 0, the lag sensitivity column of a dose whose `f()` reads
  a linearly interpolated covariate now carries the covariate's time slope, as
  the one-sided (right) derivative at that kink, for a bolus, an infusion with a
  duration from the data and their steady-state forms; it was dropped (#2356).
- The lag sensitivity column of a lagged steady-state bolus whose `f()` reads `t`
  no longer adds `f()`'s time slope for the steady-state cycles, which read `f()`
  at the dose record's time; it was 1-7% off at any lag (#2358).
- Forward sensitivities of a steady-state infusion with a duration from the data
  (`dur < ii` or `dur > ii`) now keep the columns of the parameters in the dosed
  compartment's `f()` when `f()` is 0: the forcing is carried as
  `(amt/dur)*dF/dp` instead of being recovered from the rate as `R/F` (#2355).
- Second-order sensitivities of an infusion with a duration from the data (also
  in steady state) no longer treat its stop as a start when `f()` is 0, which
  gave wrong columns for an `f()` with a nonzero second derivative (#2355).
- The `liblsodaadj` debug self-check (`RX_LSADJ_SELFCHECK`) no longer calls
  R's console from worker threads with `cores > 1`; each subject's report is
  kept and printed on the main thread after the solve (#2270).
- `method = "cvodesadj"` and `method = "abs"` now give the right adjoint
  sensitivities across a record that switches a compartment off (a negative
  compartment, `evid = 2` with `cmt < 0`) and across records that change the
  dose history the model reads (`tad()`, `podo()`, `dosenum()`, `transit()`
  with a later `evid = 7` record, several doses).  The backward pass used the
  on flags and dose history of the last record for every step, so the
  sensitivities were wrong without a message.  An off record that moves with its
  compartment's `alag()` (one depending on a sensitivity parameter), or that
  ends a running infusion whose rate, duration or `f()` depends on one, is a
  solve error.  In
  every adjoint method, a subject whose records all fall at its first time
  now gives 0 for a compartment switched off there, not `dX0/dp` (#2252).
- `method = "liblsodaadj"` now gives the right sensitivities for a subject whose
  last record switches a compartment off (every step was reversed with the
  compartment off), and for an off record of a compartment with a modeled
  initial value (the record resets it to a constant, so it carries no `dX0/dp`)
  (#2333).
- The one-step adjoint methods (`rk4s`, `dop853s`, `ros4s`, `radauiia5s`,
  `dop853s+ros4s`, `rxSolveAdjointRk4()`) read a modeled `f()`'s parameter
  derivative at each bolus, replace or multiply at the event's own time.  They
  read it at the start of the subject's solve, so an `f()` reading `t` gave a
  wrong gradient for a dose after time 0 (#2265).
- The same methods read an infusion's `f()` and modeled `rate()`/`dur()`
  parameter derivatives at the infusion's start, and a fixed-rate infusion's
  duration with the `f()` of its start rather than of its end (#2265).
- The same methods read the `f()` and modeled `rate()`/`dur()` parameter
  derivatives of an `ss = 1` dose at the dose's time rather than at time 0 (#2265).
- With `alag()`, the same methods read a modeled `rate()`/`dur()` infusion's
  parameter derivatives and its `f()` at the dose record, as the solve does,
  rather than at the lagged start; a `rate()`, `dur()` or `f()` that reads `t`
  or a time-varying covariate gave a wrong gradient (#2504).
- With `method = "abs"` and `tieOrder = "data"`, an observation listed before
  a dose, replace or multiply record at the same time no longer has the jump of
  that record in its adjoint sensitivities; it now reads only the records before
  it, as the solution does (#2311).
- `method = "liblsodaadj"` had the same fault: under `tieOrder = "data"` an
  observation listed before a co-timed dose, replace, multiply or reset record
  had that record's jump in its sensitivities, also in the seeded sweep
  (#2311).
- The adjoint sensitivity to a modeled `f()` of a fixed-rate or fixed-duration
  `ss = 2` infusion (`rk4s`, `dop853s`, `ros4s`, `radauiia5s`, the composite
  and `liblsodaadj`) left out the infusion the `ss = 2` record starts, whose
  stop (fixed rate) or rate (fixed duration) moves with F, and was wrong after
  that infusion ended (#2330).
- `liblsodaadj` now solves a subject with `dop853s` when its recorded Adams
  steps are an unstable map for the adjoint (a fast state below `atol`), whose
  sensitivities were far from the solution's; the solve warns how many
  subjects fell back.
- A sensitivity model (`calcSens`) no longer changes the solution of a model
  using `tad0()` or `tafd0()` before the first dose: symengine read them as
  `t - tlast0()` / `t - tfirst0()`, which is `t` instead of 0 there.  They now
  stay `tad0()` / `tafd0()` calls (`tafd0()` in a sensitivity model also no
  longer fails with "'tfirst0' not supported").
- Forward sensitivities now include the `f()` of a fixed-duration infusion,
  read at its start and removed at its stop, steady-state (`ss = 1`/`ss = 2`)
  infusions shorter than `ii` included.  They were missing, so a parameter
  reaching `f()` directly or through a state got a wrong sensitivity during
  and after the infusion (#1568).
- Forward sensitivities of a fixed-rate infusion (`rate=` without `dur=`) now
  include its parameter-dependent `f()`, which moves the infusion's stop.  The
  sensitivity with respect to a parameter reaching only `f()` used to stay 0
  (#1676).
- The adjoint sensitivities (`rk4s` and the other explicit and implicit
  discrete adjoints, `liblsodaadj`, `cvodesadj` and `abs`) now include the
  `f()` that bioavailability applies to a replace (`evid = 5`) or multiply
  (`evid = 6`) value, alone or with other events at the same time; the
  sensitivities with respect to the `f()` parameters were wrong, and a
  multiply was scaled by its raw value in `liblsodaadj` and `abs` (#1871).
- `rxSolveAdjoint()` now accepts a model function, as `rxSolve()` does; it
  used to fail with an rxode2 syntax error on the `ini({})` block (#1504).
- `rxSolveAdjoint()` and the adjoint builds now send a dose without a `cmt`
  to the first state, and a numeric `cmt` to that state, as `rxSolve()`
  does; a dose without a `cmt` used to fail in the build (#1504).
- Event-sensitivity setup skips symbolic expansion when no dosing derivative
  needs it, reducing setup time for large sensitivity models (#1632).
- The analytic Jacobian an implicit method uses now has rows for
  `rx__sens_*` states, such as the eta sensitivities of nlmixr2's FOCEi
  inner model; they were left zero, which made `ros54p`/`gpuRos54p` FOCEi
  fits take tiny steps (about 40 times slower than `liblsoda`).
  `rxode2(calcJac = TRUE)` also no longer drops the states that follow an
  `rx__sens_*` state.
- Symbolic derivatives of `ifelse(cond, yes, no)` are now exact (those of
  `cond*yes + (1-cond)*no`) instead of a finite difference (#2002).
- Forward sensitivities of a steady-state infusion whose duration from the data
  equals its interval (`dur = ii`, solved as a constant rate) now carry `f()`:
  the columns of the parameters in `f()` were zero, and with an `f()` that
  reads `t` or a covariate those of the `alag()` parameters were off (#2299).
  Second and third order of such a dose stop with a solve error that names the
  reason.

### Expression optimization
- `rxPrune()`/`.rxPrune()` now parenthesize an operand when operator
  precedence requires it, as `deparse()` does.  A model built with
  `substitute()`/`bquote()` has no `(` call around a substituted compound
  argument, and pruning wrote `y - (f + e)` as `y-f+e` (#2131).  Operands
  the model grammar takes only in parentheses, such as `a^(b^c)`, `-(-a)`
  and `a*(!b)`, are parenthesized too.
- `rxOptExpr()` avoids CSE temporary-name collisions and warns on repeated
  optimization; each model should be optimized only once (#1632).
- `rxOptExpr()` no longer reuses a common subexpression temporary after one
  of its variables is reassigned, which gave the later use the stale value
  (#1782).
- Parsing a function call whose argument is a long signed sum, such as
  `exp(1 + a - b + ...)`, is no longer exponential in the sum's length; it
  dominated `rxNorm()`/`rxOptExpr()` and FOCEi setup on models with long
  lines.  Function arguments must now be separated by commas: `max(a b)` is
  a syntax error instead of silently becoming `max(ab)` (#1674).
- A function call with an empty argument, such as `max(, b)`, `max()` or
  `exp()`, is now a syntax error, as is a wrong number of arguments to a
  one- or two-argument math function such as `log10()` or `pow()`, or more
  than one argument to `tlast()`, `tad()` and the like; these used to
  translate to malformed C that failed to compile (#1674).
- The sign at the start of a `d/dt()` right-hand side is now parsed only as
  part of the expression, removing the last ambiguity in the model grammar.
  A doubled sign or a signed negation there, `d/dt(x) = - -k` or
  `d/dt(x) = -!a`, is now a syntax error, as it already was in any other
  assignment; write `-(-k)` or `-(!a)` instead (#1674).
- `rxOptExpr()` no longer merges repeated random draws (`rxnorm()`,
  `rnorm()`, `runif()`, ...), `simeta()`/`simeps()` or functions registered
  with `rxImpureFun()` into one evaluation, so `rxnorm() + rxnorm()` stays
  the sum of two draws (#1783).

### Compilation

- After a model using `lag(x, n)` was parsed, every model parsed later in the
  session lost the `(double)` cast on the second and later arguments of its
  calls, so a user function such as `udf(x, 2)` received an integer where it
  reads a double.  The casts are now kept.
- A cached model library that exists but will not load (still being linked by
  another process sharing `rxTempDir()`, or left empty) is now rebuilt, or
  waited for under the build lock, instead of failing with "something went
  wrong in compilation".  Libraries are linked to a private name and renamed
  into place, so another process never loads a partly written one (#1558).
- R's `CFLAGS` is now read once per session instead of running
  `R CMD config CFLAGS` before every model compile; it is re-read when a
  Makevars file changes (#1675, #1711).
- `rxModelVars()` no longer has a `timeId` element, the session time of a
  model's first translation that nothing read; the same model now serializes
  identically across sessions.  `md5` and the `splitInfusion*` elements move
  down one index, and `rxModelVars` saved by earlier versions are still read
  correctly (#1729).
- A model with an initial condition (`x(0) <- ...`) and a `linCmt()` written
  inline in another state's `d/dt()` now compiles; it failed with
  `'__DDtStateVar_0__' undeclared`.  This is the shape of the SAEM model
  nlmixr2 builds for a `linCmt()`-driven effect compartment (#1755).
- A comparison written as a bare argument of `sum()`, `prod()`, `max()`,
  `min()`, `sign()`, `rxord()`, `mix()`, `obs()` or an R user function (for
  example `prod(a == 2, b)`, which `rxSumProdModel()` produces) was cast as
  `(double) a==2` and read as garbage.  Each argument is now cast as a whole
  (#1671).
- A model with more than 90 `mtime()` statements now fails to compile with
  a clear error; it compiled and then solved wrongly or crashed R, since
  `mtime()` events use the event ids 10 to 99 (#1702).

### Solving

- An infusion with its rate in the data (`rate=`) into a compartment whose
  `f()` reads a state now solves: `f()` is read when the infusion starts, as
  for a modeled `rate()`.  It used to stop with "'amt()' calculation and maybe
  more items produce NA" (#2890).  A steady-state (`ss`) dose of this kind still
  stops with that error.

- The `f()` of an infusion with its rate given by `infuse()` or `evid_()` now
  sees its own dose in `dosenum()`, `podo()` and `tlast()`, as that of an
  infusion in the data does (#2890).

- The generated Jacobian now zeroes the rows of a compartment switched off
  (`evid = 2`, negative `cmt`) and of its sensitivities, as the model's
  `d/dt()` already does, so `method = "ros4"` keeps its accuracy while a
  compartment is off.

- A `d/dt()` that reads `lag()`, `diff()`, `lead()`, `first()`, `last()` (or
  their `0` forms) of a variable, covariate or time steps at every record, so
  `liblsoda`, `lsoda`, `lsode`, `bdf`, `cvode` and the `dense = TRUE` solvers
  now stop and restart there.  They stepped past observation records, giving a
  wrong solve that was not smooth in the parameters (#2792).
- A model object parsed by an earlier rxode2 (saved or cached) has no record of
  whether it reads that history; its stored model text is now reparsed at solve
  setup, so it gets the same restarts without being rebuilt (#2819).
- With `addlKeepsCov = TRUE`, a lagged dose row with a missing covariate now
  has its `alag()` (and `rate()`, `dur()`, `mtime()`) read with that covariate
  filled at the dose's data time when the lag is re-evaluated during the solve,
  as it is when the records are sorted.  It was filled from the records around
  the dose's arrival, so an observation at the dose's data time could change
  when the dose fired (#2553).
- A fixed-rate infusion's `f()`, which stretches the infusion to
  `F*amt/rate`, is now read with the dose counted, as a bolus, a
  fixed-duration infusion and a modeled `rate()`/`dur()` read it, so an
  `f()` reading `dosenum()`, `podo()` or `tlast()` sees the dose.  It was
  read while the events were sorted, before any dose, so for example
  `f(depot) <- 1 + 0.5*dosenum()` gave every fixed-rate dose `F = 1`
  (#2508).

- A subject whose observations all fell close together right after a late or
  steady-state dose (for example a lagged `ss = 1` dose with no record after
  the lagged dose time) failed with `could not solve the system`: the default
  `hmax`, taken from the observation spacing, was too small to cover the
  earlier gap or the steady-state interval within `maxsteps`.  A computed
  `hmax` is now never so small that the longest gap or dosing interval takes
  more than half of `maxsteps` (#2494).

- On Windows, an OpenMP worker that exited (a solve asking for fewer threads
  than the one before it, as the threaded adjoint solves do) could crash R in
  the destructor of a thread-local buffer, because MinGW frees thread-local
  storage before running those destructors.  Such buffers now live on the heap
  there and are freed through a pthread key (#2483).
- The `abs` adjoint's per-dose pre-dose state buffer is now one of those heap
  thread-local buffers too, so it no longer risks the same Windows crash (#2498).
- The stiffness probes of `rkt54` and `vern76` (used by their automatic switching
  to an implicit method), `ros54p` and the GPU solver no longer count the carry
  states of `linCmt()` sensitivities as ODE states (#1858).
- A model mixing `linCmt()` compartments with ODE states that a solve pool
  (e.g. nlmixr2est) integrates through `ind_solve()` while another model is
  installed now gets its full state vector on every method, not only
  liblsoda/lsoda; before, its `dydt()` and Jacobian read past the end of the
  solver's ODE-length work vector (#2295).
- A solve pool can now ask `rxPeerSolvable()` (slot 146 of the pointer table)
  whether a peer model can be integrated through `ind_solve()` on the current
  solve.  A peer with `linCmt()` compartments must have the installed model's
  exact `linCmt()` layout and width, and a pure-ODE peer is refused while the
  installed model has `linCmt()` compartments; those peers were solved wrong
  (#2300).
- `alag()` now reads `newind` as the dose's own record has it (1 only for
  the subject's first record), when the events are sorted, while solving and
  in the output, so a later dose or `addl` repeat uses its own lag and the
  dose row reports the time the solve used; an infusion's stop reads its
  start's `newind`, so the infusion keeps its length (#1662).
- A dose with a modeled duration or rate now reads its own record's
  covariates when the solve recomputes its input; when a lag or an earlier
  dose's still-running zero-order input reordered the records it could take
  another record's covariates, and so another dose's duration (#1916).
- A state-dependent `mtime()` re-timed at the time of a dose no longer applies
  that dose a second time (#1663).
- With `addDosing = TRUE, subsetNonmem = TRUE`, the `mtime()`, infusion-off
  and zero-dose rows the output hides now advance `newind`, so `newind` (and
  any lhs that reads it) matches the full table and the solve (#1665).
- A model with an initial condition (`x(0) <- ...`) and a compartment declared
  only by `cmt()` (a model with an observable endpoint, such as
  `Cc ~ lnorm(...)` next to a state endpoint, gets one) no longer writes past
  the end of a subject's states when it sets the initial conditions.  The
  write landed on the first state of the previous subject's first record:
  under `cores > 1` it could remove that subject's dose at `t = 0` (the
  concentration was then 0 throughout), and on one core it changed that
  record's state in the output.
- While the solver integrates, an `addl` repeat without covariate values of
  its own is now interpolated across, as a record pushed while solving is.  At
  the repeat's exact time a linear covariate read the previous record's value,
  so `addl` dosing (and its forward and adjoint sensitivities) solved
  differently from the same doses given as data records.  The dose, `f()` and
  `alag()` at the repeat still read it as `addlCovAtTime` says.
- With the default `hmax = NA`, `method = "liblsoda"` (the default),
  `"liblsodaadj"` and `"cvode"` cap the step at the subject's own mean time
  difference (plus `hmaxSd` standard deviations), as the other methods do,
  instead of the mean over every subject in the data.  A subject's solution no
  longer changes when other subjects are added to or removed from the data,
  and `hmaxSd` now applies to these methods; default `liblsoda` and `cvode`
  solves of multi-subject data change slightly (#2120).
- `rxSolve(file=, parallel=)` now sends each `mirai` task only its own chunk's
  events, parameters and residual draws, and keeps at most two chunks per
  daemon in flight, instead of sending every task (and the task function's
  enclosing frame) the inputs of the whole solve (#1987).
- The reversible adjoint methods (`rk4s`, `dop853s`, `dop5s`, `ros4s`,
  `radauiia5s`, ...) now read a `locf` or `nocb` covariate at the ends of an
  interval with the value it has inside it, as the base methods do, in the
  solve and in the backward sweep.  The step landing on a record where the
  covariate changed used the record's own value, so `rk4s` (and `rk4` on an
  adjoint-expanded model) differed from `rk4` by the step size times the jump.
  Resampled covariates keep the record's own value there.
- A chunked solve (`file=`/`chunkSize=`) with a multi-row `params` data
  frame or matrix gave every chunk the whole table, so chunks were solved as
  extra simulations or failed with "number of parameters ... needs to be a
  multiple of the number of subjects"; each chunk now gets its own subjects'
  rows, and any other number of rows (such as several simulations per
  subject) is refused
  (#1520).
- A dense solve (`dense = TRUE`) no longer steps across an `mtime()` record:
  the record is a stopping point, as it is without `dense`.  With the
  Bulirsch-Stoer (`"bs"`) method a right-hand side that switches at `t >=
  mtime` ignored the switch (the other dense methods only found it by step
  rejection).

- A chunked GPU solve (`rxSolve(file =)` with a GPU method) now sizes each
  chunk's GPU batch and thread count for that chunk's subjects; before, every
  chunk ran with the slots and `cores` of the whole dataset (#1988).
- The automatic chunk size of a GPU solve (`rxSolve(file =)` without
  `chunkSize =`) now sizes the GPU slot buffers for the chunk below
  `gpuBatch` subjects; before, it charged the whole dataset's `gpuBatch` slots
  as fixed, so a large dataset could fall to one subject per chunk (#1988).
- A solve that failed during setup (for example a missing parameter) left
  the model locked, so `rxUnload()` refused to unload it, and could leak
  per-subject and split-bolus buffers; `rxSolveFree()` now releases them
  (#1761).
- A chunked `rxSolve(file =, parallel = n)` with no `chunkSize` now shares the
  free RAM among the `n` mirai daemons (less a per-daemon session overhead)
  when it sizes the chunks; before, each daemon got a chunk sized for 80% of
  the free RAM, so a parallel solve could ask for `n` times that (#1970).
- A chunked solve (`rxSolve(file=)`) now creates the directory of its `file=`
  prefix when it does not exist, and stops before solving any chunk when that
  directory cannot be created or written to; before, it failed writing the
  manifest after every chunk had been solved (#1969).
  A failed check removes every directory it created, including one a `..`
  in the prefix passes through (#2001).
- The automatic out-of-memory chunk size now takes the per-thread adjoint work
  arena, the inverse-CDF memo and the per-thread infusion buffers off the top
  as fixed, rather than spreading them over the subjects, so chunks are no
  longer sized larger than these leave room for (#1970).
- The automatic out-of-memory chunk size of a solve with `nStud > 1` now counts
  every study of a chunk's subjects; chunks are cut by subject and solve all
  studies, so they were `nStud` times larger than the free RAM allowed (#1970).
- `rxSaveState()` and `rxSolve(serializeFile=)` no longer read past the end of
  the event-id buffer when a model has more parameters than the translated
  event table has columns, and a restored state now places the covariate and
  string-`lhs` tables where the solve that saved them did (#1760).
- An implicit method (`ros4`, `iem`, `ros43`, ...) in a solve set up from C,
  as `nlmixr2` estimation does, now uses the model's analytic Jacobian, as
  `rxSolve()` does; before, it read an empty Jacobian, so stiff fits ran
  slowly or failed to solve.
- An implicit method solving one of `nlmixr2`'s narrower peer models in the
  pool of a wider one now uses a finite-difference Jacobian of the peer
  instead of the pool model's Jacobian, which belonged to a different model
  and was written past the end of the peer's Jacobian buffer; `iem`, `ros4`
  and `ros43` also size the peer's state by its own state count.  A model
  without `df()/dy()` lines gets the finite difference instead of a zero
  Jacobian (#1757).
- The explicit methods (`rk4`, `dop5`, `t54`, `vern76`, ...) solving one of
  `nlmixr2`'s narrower peer models in the pool of a wider one now step only
  the peer's states; before, they stepped the pool model's state count and
  overwrote the next output rows (#1757).
- Growing the per-thread dose pools for a solve with more cores than they
  were sized for (`rxSolve(cores=)` above `OMP_NUM_THREADS`, for example) no
  longer leaks three of their arrays: `freeExtraDosing()` never freed
  `nAllocIgnoredDoses` or the outer `extraDoseTime`/`extraDoseDose` arrays.
- AutoSwitch composites with a `t54` or `vern76` primary (`"t54+ros54p"`,
  `"vern76+ros43"`, ...) now run the same stiffness estimate as a `dop853`
  primary and the GPU composites on every accepted step, and hand the rest of
  the interval to the stiff secondary from where it reports stiffness.  Before,
  they switched only when the primary failed, so on a stiff model such as TMDD
  they kept stepping with the explicit primary.
- The analytic Jacobian of a model that names a state before its `d/dt()`
  (for example an initial condition such as `target(0) <- r0` above the
  equations) is now stored at the state's index.  It was stored by the order
  the states were first parsed, so the entries landed in the wrong cells and
  the implicit methods (`ros4`, `ros43`, `sdirk43`, the `"primary+stiff"`
  composites, ...) stalled or failed with `could not solve the system`.
- While a solver integrates toward a record, a time-varying covariate
  interpolated with `locf` or `nocb` now keeps, at the ends of the interval,
  the value it has inside it.  At the record a `locf` covariate took the
  record's own value, which belongs to the next interval, and at the start of
  the interval a `nocb` covariate took the previous record's, so a solver that
  lands on the record, such as `dop853`, integrated the step with the wrong
  value in its last (first) stage.  `dop853` now integrates a
  piecewise-constant covariate exactly; results move at the level of the
  solver tolerance wherever a step covariate changes at a record a solver
  stops on, including next to a lagged dose or a record pushed by `evid_()`.
  Resampled covariates (`resample = TRUE`) follow the same rule; outputs at a
  record still report the record's value, and `linear` and `midpoint`
  interpolation and the `liblsodaadj`, `cvodesadj` and `abs` adjoint methods
  are unchanged.
- The libode-based methods (`"t54"`, `"vern76"`, `"dop54"`, the implicit
  methods and the rest of that family) now integrate with the subject's
  tolerances, so a per-subject `tolFactor` loosens them as it does for the
  other methods; before, they used the shared `atol`/`rtol`.
- `rxSolve()` now stops with an error when an `rxControl()` object is passed
  as `params` or `events`, as it already did for `inits`, and a parameter list
  that is empty or whose first column is empty gives the parameter-size
  error.  With a `sigma` to simulate, these used to crash R with a floating
  point exception or fail with an unrelated internal error (#1551).
- At an `evid=3` reset, `cmt(0)` statements now read the covariates of the
  reset record, as NONMEM re-runs `$PK` there, instead of the covariates at
  time 0 (#1587).
- `ros4` and `iem` no longer crash R (`free(): invalid next size`) on a
  model that combines `linCmt()` with an ODE state.  Their Jacobian was
  sized for every state, including the `linCmt()` ones, while the stepper
  holds only the ODE states.
- A dose moved by `alag()` now takes the time-varying covariates imputed at
  its actual dosing time, as `addl` repeats do with `addlKeepsCov = FALSE`
  (the default); the covariates stay on the data records' own times.  It used
  to carry its record's covariates to its arrival, which now happens only with
  `addlKeepsCov = TRUE`.  `nonmem = TRUE` turns on `addlKeepsCov` unless it is
  given, since NONMEM keeps a dose record's covariates with the dose (#1584).
- With `addlKeepsCov = FALSE`, `etTrans()` now adds a hidden record (internal
  `evid` 8, never output) at the data time of each dose that `alag()` moves.
  ODE solves (dense output, `delay()` and `lsoda` included) and `linCmt()`
  solves now stop where the dose record's covariates start, so a lagged dose
  solves the same as an explicit record at that time.
  `linCmt()` used to advance across that time with a single covariate value.
  Re-translating a translated table keeps its knots, and the knots do not count
  as observations. Hand-encoded classic `evid` doses get the knot too
  (#1584).

- With `addlKeepsCov = FALSE`, a record with a missing covariate inside a
  lagged dose's lag window now reads the covariate along the data times. It
  used to read the lagged dose's covariates at its arrival (#1584).
- Re-solving a solved object with new events (`rxSolve(<rxSolve>, params,
  events)`) solves the model that produced it instead of re-parsing the model
  text on every call, which also keeps the event (jump) sensitivities of a
  `calcSens` model, and a data frame solve or `$params<-` update translates its
  events once instead of twice.  Both were slowdowns introduced in 5.1.1; MAP
  estimation in posologyr was about 10 times slower
  (levenc/posologyr#70).  Event tables under 100,000 rows are now sorted with
  base R's radix sort, which gives the same order as the `data.table` sort
  without its setup cost on every solve.
- `method = "cvode"` now honors `dense = TRUE`, as `rxIsDense()` and the
  documentation describe; the CVODE dense driver existed but `dense = TRUE`
  was silently dropped (#1599).
- `method = "liblsoda"` now accepts `dense = TRUE`, which lifts the `hmax`
  default like the other dense methods (LSODA already interpolates between
  its own steps), and `rxIsDense("liblsoda")` is `TRUE` (#1599).
- `liblsoda`, `lsoda`, `lsode` and `bdf` now stop exactly at every record
  that is not a plain observation (a dose, an infusion edge, an `mtime()` or
  evid 2 record) and at an extra dose between records, instead of stepping
  past it and interpolating back, and restart at an `mtime()` record as they
  do at a dose.  A time window in the model that started at an `mtime()`
  record was stepped over: an input switched on for 0.05 time units there
  was missed entirely.  It is now caught at the default tolerances and at
  tight ones.
  Plain observation records are still stepped past and interpolated;
  results at doses move within the tolerances.
- With `rxSolve(..., nonmem = TRUE)`, `f()`, `rate()` and `dur()` of an
  `addl` repeat now read `time` as the first data record at or after the
  repeat, as NONMEM evaluates `F1`, `R1` and `D1`; by default they still
  read the actual time of the `addl` dose (#1583).
- A modeled `rate()` or `dur()` infusion on a data record (an `addl` repeat
  included) whose `alag()` reads a state now ends one duration after where
  its start ran.  The stop was timed by reading `alag()` again with the
  state at the start, not the state its lag was read with, so it came early
  or before the start, and a single dose could deliver part of its amount or
  a negative one.  A dose pushed while solving, such as a steady state's
  extra dose, still reads `alag()` with the state at its start.
- With `rxSolve(..., nonmem = TRUE)`, `alag()` of an `addl` repeat now reads
  `time` as the time of the dose record it repeats, as NONMEM evaluates
  `ALAG1`; by default it still reads the actual time of the `addl` dose
  (#1583).
- An `mtime()` written after `alag()`, `dur()`, `rate()` or `past()` no
  longer clears their marks in `rxModelVars()$needSort`, and an `f()` written
  after an `mtime()` no longer reads as an `alag()`; the marks now do not
  depend on the order of the statements.  With the marks cleared, as in
  5.1.8, a state-dependent `alag()` was not evaluated again at its dose's
  data time and a state-dependent `dur()` or `rate()` was not computed again
  at its dose: both kept the value from the initial state.
- A state-dependent `alag()` on a fixed-rate infusion (a positive `rate` in
  the data) is now evaluated at the dose's data time with the state there, as
  for a bolus, and the infusion's stop moves with its start.  It read the
  initial state, so the infusion ran where the initial state put it.
- An `alag()` that reads a state (directly, through another variable, or
  possibly through `linCmt()`, a random draw or another impure call) is now
  read at the data time of every bolus, fixed-rate, fixed-duration or
  modeled `rate()`/`dur()` infusion, replacement or multiplication it lags
  (#2086): the solve stops there for
  `addl` repeats, with `addlKeepsCov = TRUE`, and for doses written with
  rxode2 `evid` codes, as it already did for a data record's dose with
  `addlKeepsCov = FALSE`.  Such a dose took its lag from the initial state
  unless a record sat at its data time.  A fixed-duration infusion now stops
  at its lagged start plus its data duration; a record at its data time
  moved only its start, so it ran longer or shorter and delivered the wrong
  amount.  `rxModelVars()$needSort` marks these models with bit 32; a model saved
  before that mark keeps the earlier stops.
- An `mtime()` written after `alag()`, `dur()`, `rate()` or `past()` no
  longer clears their marks in `rxModelVars()$needSort`, and an `f()` written
  after an `mtime()` no longer reads as an `alag()`; the marks now do not
  depend on the order of the statements.  With the marks cleared, as in
  5.1.8, a state-dependent `alag()` was not evaluated again at its dose's
  data time and a state-dependent `dur()` or `rate()` was not computed again
  at its dose: both kept the value from the initial state.
- `method = "cvode"` now re-initialises from the last accepted step and
  carries on when a step fails its error or convergence test, instead of
  failing the solve.  A stiff model carried across a dose-free stretch, such
  as a 5-days-on / 2-days-off schedule, failed with "could not solve the
  system" once observations no longer re-initialised CVODE.  The same holds
  with `dense = TRUE` (#1790).
- `rxSolve()` with an event table that has no rows now stops with "no rows
  in event table or input data" and no warning; with an occasion eta
  (`| OCC`) it reported a model syntax error.  A chunked solve (`file=`)
  still returns an empty result (#2095).
- A nesting variable with no levels in the data, such as an occasion factor
  that is `NA` in every row, is now an error naming it instead of a model
  syntax error.
- `liblsoda`, `lsoda` and `dop853` now solve a span over which the states
  decay through the subnormal range (below about `2e-308`) to zero, such as
  a long washout observed to its end or a long gap between a nonzero initial
  condition and the first dose.  The subject failed with "could not solve
  the system" (`dop853`: "step size is not finite"); before a non-finite
  state failed the subject, `liblsoda` returned `NaN` here with no warning.
  The finite-difference Jacobian of `liblsoda` and `lsoda` divided by an
  increment that had underflowed, and the `dop853` error norm overflowed.
  `bdf` and `cvode` now guard the same Jacobian increment (#1681).
- A compartment turn-off (`evid = 2` with a negative `cmt`) no longer
  overwrites that compartment in the subject's first output row with its
  initial value.  Every method except `lsoda`, `liblsoda`, `liblsodaadj`,
  `dop853` and `indLin` did (for example `rk4`, `lsode`, `cvode`, `ros4` and
  the fixed-step methods), so with `addDosing = TRUE` a dose at the first
  record showed 0 in the dosed compartment.
- `dop853` with `dense = TRUE` (and the dense `"dop853+ros4"` composite), and
  every `delay()` model solved with `dop853`, `dop5`, `bs`, `ros4` or the
  `delay()` default, now re-evaluate a state-dependent `alag()` at an
  observation, and read modeled rates and durations again at each data
  record, as the other methods do.  They integrated through observations
  without handling them, so a lag that reads the state at its dose's data
  time could read the state of an earlier record.

### Steady state
- A steady-state infusion with a modeled `rate()` or `dur()`, where that or `f()`
  reads a state, now reaches the steady state of the same regimen given as repeated
  doses.  Every cycle kept the duration read before the cycles, and an infusion
  longer than `ii` never ended after the dose (#2638).
- A steady-state infusion shorter than `ii` with a modeled `rate()` reading a
  state now stops with the rate its last start adds.  The stop removed the rate
  read before the steady-state cycles, so the difference kept infusing after
  the infusion ended (#2636).

- `rxSolve(ssReset = TRUE)` with an `ss = 1` bolus now gives as many doses as
  `ssReset = FALSE`; the reset erased the first one, which changed the result
  when `minSS == maxSS` or `maxSS` was reached (#2891).
- A lagged steady-state dose whose modeled `dur()` is 0 (a bolus) now gives as
  many doses as a plain lagged bolus; it gave one too few, which changed the
  result when `minSS == maxSS` or `maxSS` was reached (#2891).

- A steady-state fixed-duration infusion shorter than `ii` (`dur` in the data)
  whose `f()` reads a state now gives the same states with and without
  `calcSens`, and with an `alag()` those of the same regimen given as repeated
  doses.  Its later starts and stops used the rate read before the steady-state
  cycles, so with sensitivities the infusion never ended (#2864).
- Second-order event sensitivities of a classic `ss = 2` fixed-duration record
  longer than `ii`, with an `alag()` and an `f()` that read parameters, no longer
  count the record's own `f()` forcing among the rates before it (#2864).
- A steady-state fixed-duration infusion longer than `ii` whose `f()` reads a
  state now reaches the steady state of the same regimen given as repeated
  doses.  Each stop of the steady-state cycles removed the rate of the newest
  infusion instead of the oldest, which kept the rates of the first cycles
  running (#2864).
- A steady-state fixed-duration infusion lasting exactly `ii` whose `f()` reads a
  state now reads it at each interval's start, as repeated doses do; it ran at
  the rate read before the steady state.  Its event sensitivities are no longer 0
  when `f()` is 0 (#2864).
- The stop of a steady-state fixed-duration infusion no longer takes the rate of
  another steady-state infusion into the same compartment (`ss = 2` while an
  `ss = 1` infusion runs); the difference kept running after both had ended, also
  with a constant `f()` (#2864).
- A fixed-duration infusion cancelled by a steady-state dose or an `evid = 3`
  reset no longer hands its rate to the stop of a later steady-state infusion
  into the same compartment; that stop removed the cancelled infusion's rate
  and left the compartment at a wrong, often negative, rate (#2753).
- `rxSolve(ssMethod = "anderson")` (the default) now reaches the steady state of a
  slowly eliminated model with forward-sensitivity states (`calcSens`, `calcSens2`,
  `calcSens3`); the acceleration gave up there, so the sensitivities stopped short
  of their steady state or ran into `maxSS` (#2684).
- A steady-state infusion shorter or longer than `ii` in a model whose
  `alag()` is 0 now enters the right-hand side's dose history, so `dosenum()`, `tlast()`,
  `tad()` and `dose()` in the ODEs agree with the lhs, as they do without an
  `alag()` line; `dosenum()` there stayed 0 (#2610).
- An unlagged steady-state infusion with a modeled `rate()` or `dur()` that
  reads `tad0()` or `t`, and lasts at most `ii`, is now re-read at each data
  record after its dose, as the same regimen given as repeated doses is; it
  kept the rate read at the dose (#2629).
- A lagged steady-state infusion lasting exactly `ii` now enters the
  right-hand side's dose history at its lagged start, so `tlast()`, `tad()`,
  `dose()` and `dosenum()` in the ODEs agree with the lhs after
  `record + alag()`; the solve had skipped the arrival.  A later `ss = 1`
  dose or a reset before the arrival cancels it, as it cancels the starts of
  a shorter infusion (#2593).
- A pushed dose (such as the stop of a steady-state infusion longer than `ii`)
  was applied a second time when, at its own time, a later dose pushed another
  one or a modeled `rate()`/`dur()` dose moved its stop, so the infusion
  stopped twice and the states and sensitivities were wrong from then on.  It
  is now applied once (#2577).
- A dose that a lagged steady state pushes (with `alag() > ii`) and that
  arrives before an `evid = 3` reset now counts in the solve's `dosenum()`
  whether or not an observation lies between them; without one it was
  dropped (#2594).
- Two or more lagged steady-state infusions given at the same time into one
  compartment now each pair with their own start and stop records, found
  through the link `etTrans()` records from each record a dose row expands to
  back to that row's dose record.  A modeled `rate()`/`dur()` took the other
  regimen's stop, and equal-rate data infusions shared one start, so the
  profile was wrong; it now equals the sum of each regimen solved on its own,
  for any mix of `ss = 1`, `2` and `3`, with `tieOrder = "data"`, and for the
  copies `splitInfusion()` makes (#2619).  A co-timed plain lagged infusion at
  the same rate no longer lends its start, and its duration, to the
  steady-state record (#2634).  That link now names the row's dose
  record in the record's own compartment, rather than the time knot carrying
  the same row's covariates (which can sort first with `tieOrder = "data"`) or
  another compartment's copy.
- A lagged steady-state infusion with a modeled `rate()` or `dur()` now reads
  an `alag()` that reads `t` at the dose record, as a rate or duration from
  the data does; it read it at the already lagged start, so the lag was
  `alag()` at `t + alag(t)` (#2476).
- An `ss = 1` dose (and an `ss = 2` dose with `ss2cancelAllPending = TRUE`)
  now cancels the lagged doses of earlier records that have not yet arrived,
  as an `evid = 3`/`4` reset does and as NONMEM does (#1588).
- A steady state solved with `method = "indLin"` (or with a `rxToIndLin()`
  model) never met `ssAtol`/`ssRtol`, because the `output` sink the conversion
  adds keeps accumulating, so it always ran all `maxSS` doses.  The sink is now left
  out of the convergence test, so the steady state stops once the model states
  converge (#1749).
- An iterated steady state (bolus, infusion or constant infusion) that used
  `maxSS` doses without meeting `ssAtol`/`ssRtol` silently returned the last
  iterate; `rxSolve()` now warns once per solve when this happens (#1749).
- A steady-state fixed-duration infusion shorter than `ii` into a compartment
  whose `f()` depends on a state now stops by removing the rate its start
  added.  The stop used the rate before the steady state was solved, leaving
  a residual rate after the infusion (#1568).
- A steady-state bolus now runs each dosing cycle on a clock from 0 to `ii`,
  as NONMEM does, so a model whose ODE reads `t` reaches a steady state.  The
  cycles used to keep advancing `t`, so the solve failed or returned values
  that depended on `maxSS` (#1585).
- Steady-state infusions, including those longer than `ii` and lagged ones,
  run each dosing cycle on the same 0 to `ii` clock, so a model reading `t`
  reaches a steady state there too (#1585).
- `tad()` and `tad0()` inside a steady-state cycle now count from that cycle's dose, so a
  model whose ODE reads `tad()` (such as a transit compartment) reaches a
  steady state; it used to count from the dose record and the solve failed
  (#1585).
- A `linCmt()` steady-state constant infusion (`ss = 1` with a rate and no
  `ii`, or an infusion lasting `ii`) no longer reads an unset solve end time,
  which could skip the solve and give a wrong steady state depending on the
  build.
- A steady-state bolus into a compartment whose `alag()` is longer than `ii`
  now includes the doses of the earlier intervals that arrive inside the
  observed one; they were dropped, so the profile decayed from the trough
  instead of matching explicit dosing (#1499).
- A steady-state infusion lasting its whole dosing interval with a modeled
  `dur()` or `rate()` into a compartment with an `alag()` now stops at its
  lagged end even when the modeled duration rounds just above `ii`; it
  stopped one interval after the unlagged dose time (#1592).
- A `linCmt()` steady-state bolus with `alag()` longer than `ii` now matches
  the ODE model and NONMEM.  After a dose that a steady-state record
  schedules between two records, the `linCmt()` solver advanced to the next
  record twice (#1591).
- `linCmt()` models now follow `minSS`/`maxSS` as the equivalent ODE model
  does: `minSS = maxSS = n` gives the profile after exactly `n` prior doses,
  and a steady state converged by `minSS` doses (for example with
  `ssAtol`/`ssRtol` disabled) stops there.  They used to return the exact
  steady state for every `minSS` (#1500).
- Every dose a steady-state record schedules between two records (the
  starts and ends of a steady-state infusion with `dur > ii` or with
  `alag() > ii`) is now applied at its own time with every solver.  Only
  the first one between two records was applied, so a short infusion could
  never end; `dop853` also integrated past that dose twice (#1499).
- A steady-state infusion into a compartment whose `alag()` is an exact
  multiple of `ii` now gives the record's own lagged infusion (and those of
  the intervals in between); they were dropped, so the profile decayed from
  the dose arrival time on (#1590).
- An `ss = 2` infusion (fixed or modeled rate or duration) into a compartment
  with `f()` now solves without an `alag()`; it stopped with `SS=2 & Modeled
  F does not work` although the same regimen with `alag() <- 0` solved and
  matched explicit dosing (#1602).
- A steady-state infusion lasting exactly `ii` (fixed `rate` or `dur`) into a
  compartment with an `alag()` now stays on until its own lagged dose ends;
  with `ssAtDoseTime = TRUE` it turned off `alag()` too early (#1590).
- A steady-state dose with a modeled `dur()` that follows a zero-amount record
  (for example a zero `evid = 5` replace) is now solved as an infusion; the
  duration check read the wrong record and solved it as a bolus (#1602).
- The off phase of a steady-state infusion, and every phase of one longer
  than `ii`, now uses the covariates of the steady-state dose record, as
  NONMEM does; it used the covariates of a later record (#1589).
- A steady-state dose into a compartment with an `alag()` (even
  `alag() <- 0`) now places the lag with the covariates of its own record; the
  segment after steady state used the covariates of the subject's last record
  (#1589).

## New features

- `dop853` forms its stage vectors two elements at a time from four states
  on, which the compiler vectorizes at R's default `-O2`.  Results are
  unchanged, bit for bit; a 20-state transit chain solves about 8% faster and
  a FOCEi fit with sensitivities (12 states) about 3% faster, while a model
  with three states is unchanged.
- `liblsoda` takes the weighted max-norm of its error and correction
  vectors without a call to libm's `fmax()` for every state.  Results are
  unchanged, bit for bit; a FOCEi fit of a 2-compartment oral model runs
  about 12% faster, and a 5000-subject simulation about 7%.

- Every right-hand-side, Jacobian and `lhs` evaluation of a model no longer
  copies the subject's whole solving state (about 1.7 kB) for the
  random-number functions the model may call (`rxnorm()`, `rinorm()`,
  `simeta()`, `simeps()`, ...); they read the subject in place.  Simulated
  values are unchanged, bit for bit, at any number of cores; a 5000-subject
  simulation runs about 10% faster and a FOCEi fit about 2%.

- `liblsoda` updates its history array and corrector vectors two elements
  at a time, which the compiler vectorizes at R's default `-O2`.  Results are
  unchanged, bit for bit; a FOCEi fit with sensitivities (12 states) spends
  about 8% fewer instructions in the solver and runs about 4-6% faster, while
  a 3-state simulation is unchanged.

- `rxFromSE()` and `rxToSE()` now translate in C what they used to send to
  the R tree walker -- `log()` of a sum (#1673), `lgamma()`, `sin()`/`cos()`/
  `tan()` of a multiple of `pi`, `Subs()`, higher-order `Derivative()`, the
  finite-difference fallback and every `.rxSEeq` function -- and
  `rxS()` loads assignments through the C translator.  The output is
  unchanged.  On the three-period model of #1682, translating the
  `foceiControl(fast = TRUE)` outer model fell from about 1470 s to 15 s,
  and `rxFromSE()` from 75-84% of the model setup to a few percent (#1682).

- `rxFromSE()` and `rxToSE()` cache their translations for the session; text
  translated again is not re-parsed.  `rxSymEngineCacheReset()` clears the
  cache, `options(rxode2.symengineCacheMB = )` bounds it and
  `options(rxode2.symengineCache = FALSE)` turns it off.

- `etTrans()` gains `tieOrder = "data"`, which keeps records of a subject
  that share a time in the order of the rows in the data, the way NONMEM
  processes them, instead of resets, then doses, then observations (#1593).

- `rxSolve()` gains `tieOrder`.  `tieOrder = "data"` processes records of a
  subject that share a time in the order of the rows in the data, so a dose
  listed before a reset at the same time is wiped by it and an observation
  listed before a co-timed dose is predicted before the dose, as in NONMEM.
  It is the default with `nonmem = TRUE`; otherwise the default stays
  `"evid"` (resets, then doses, then observations) (#1593).

- `rxSolve(omegaSeparation = "invchol")` (and `sigmaSeparation = "invchol"`)
  draws the omega (sigma) entries a `thetaMat` carries jointly with the
  thetas, like `"tnpri"`, but on the inverse Cholesky scale (the `thetaMat`
  is moved there by the delta method), so every drawn matrix is positive
  definite and none is redrawn (#1486).

- `cvode` now re-initialises only where the state or the right-hand side may
  change (a dose, a reset, an infusion edge, an `mtime()` or evid 2 record, a
  covariate change), instead of at every record.  Across a plain observation
  record it carries on with its step, order and history, stopping exactly at
  the next record it may not cross and interpolating the observations in
  between, so a solve with many observation records takes far fewer
  right-hand-side evaluations.  A time window in the model, such as
  `if (t >= a && t < b)`, that starts at or just after a plain observation
  record can now be stepped over, as `liblsoda` and `lsoda` can step over
  one; give its start an `mtime()` or an event record.

- Time-to-event endpoints can be simulated with `ev ~ tte(haz, ...)`, using
  the options of Monolix's `{type=event}` definitions (`eventType`,
  `maxEventNumber`, `rightCensoringTime`, `intervalLength`) plus `dropout`.
  The cumulative hazard is a hidden model state, event times are found with
  a root finder, and the simulation returns Monolix/NONMEM-style rows.
  `tteTime(ev)` and `tteCount(ev)` give the last event time and the event
  count inside the model.  Every ODE solving `method` except the adjoint
  sensitivity methods can simulate them, the hazard may use `delay()`,
  and steady-state doses hold the cumulative hazard fixed (a `delay()` of
  the cumulative hazard is refused with them).

- `tte()` endpoints can be estimated: each record of the endpoint scores
  the events and survival since its previous record from the hidden
  cumulative hazard, the first record being the start of observation
  unless `tte(origin = TRUE)`.  `tteTime()`/`tteCount()` of an estimation
  solve come from the endpoint's `DV = 1` records.

- `dop853`, `dop5` and `ros4` now start the segment after a plain
  observation record with the step size they proposed at the end of the
  previous one, instead of choosing a first step again.  `dop5` also keeps
  it across a dose, an infusion start or stop and the other records that
  change the state or the dosing, capped by 1/100 of the time scale of the
  state just after the event; `dop853` and `ros4` restart there.  An
  `mtime()` or evid 2 record restarts all three.  A solve with many
  observation records, or `dop5` with many infusion edges, takes fewer
  right-hand-side evaluations, with the same error control.

- `minSS` and `maxSS` now accept any count from 1, and `maxSS` may equal
  `minSS`, so `minSS = maxSS = n` gives exactly the state after `n` doses
  before the steady-state one (Monolix `nbdoses = n`).  They used to require
  `minSS >= 5`, `maxSS >= 7` and `maxSS > minSS`.  A constant infusion
  (`ii = 0`) keeps iterating to convergence whatever the dose counts (#1492).

- `rxRmvt()` simulates from the multivariate t distribution, truncated to
  `lower`/`upper` by the exponential tilting method of Botev and L'Ecuyer
  (2015), with the threefry engine.  Packages linking to rxode2 can solve the
  tilting once with `rxRmvtSetup()` and draw from the current thread's engine,
  thread safely, with `rxRmvtDraw()` (new C pointer table entries in
  `rxode2ptr.h`, along with `rxRmvtSEXP` and `rxRmvtFree`).

- Packages linking to rxode2 can read the thread id they gave with
  `setRxThreadId()` back through `getRxThreadId()`, a new entry of the C
  pointer table (`rxode2ptr.h`).

- Packages linking to rxode2 can set a subject's `newind` with
  `setIndNewind()`, a new entry of the C pointer table (`rxode2ptr.h`), so a
  walk of their own over a subject's records with `calc_lhs` gives a model
  that reads `newind` 1 at the first record and 2 after it, as rxode2's
  output does.

- A package that includes rxode2's `rxode2parseSbuf.h` can define
  `RXODE2_SBUF_FORMAT` (`PKG_CPPFLAGS = -DRXODE2_SBUF_FORMAT`) to have its
  `sAppend()`, `sPrint()` and `addLine()` calls checked by `-Wformat`.  Under
  R's default `-Werror=format-security` a format that is not a literal and
  has no arguments then fails to compile.  Without the macro nothing changes.

## Bug fixes

### Event tables

- `etTrans()` now reads two records differently, each with one warning that
  names the rows (1-based rows of the data as given, the first ten; under a
  chunked `rxSolve(file =, chunkSize =)`, rows of each chunk):
  - a record with `evid` 0 (or `mdv` 0 standing in for it), a missing `dv`
    and a nonzero `amt` is a dose of that amount, an infusion with a `rate`
    or `dur` ("'evid' 0 with a missing 'dv' and a nonzero 'amt' is read as a
    dose"); it was kept as an observation with no `dv`, its dose dropped;
  - with no `evid` column, a record whose `mdv` is missing and whose `amt` is
    0 is `evid` 2, a record with no observation ("a missing 'mdv' with a zero
    'amt' is read as 'evid' 2, not a dose"); it was a dose of 0.  A missing
    `mdv` that is a dose now keeps its `rate` or `dur`, as `mdv` 1 does; it
    was a bolus.

- `etTrans()` now stops on a record whose `evid` is missing but that carries
  dose information: a nonzero `amt`, or a `rate` or `dur` that is positive or
  modeled (-1, -2), as a record with no `evid` column is read.  It used to keep
  the record as an observation and drop the dose or infusion silently; with no
  `evid` column at all such a record is still a dose.

### Simulation

- Truncated multivariate normal draws (`rxRmvn()` with `lower`/`upper`, and
  truncated simulated etas) now have the right distribution.  The draws were
  left in the standardized scale and mis-permuted, so their covariance ignored
  `sigma`, and `isChol = TRUE` used the wrong product of the factor.

- `rxSolve(seed = )` now gives the same simulation after an earlier
  `rxSetSeed()`.  The `rxSetSeed()` stream overrode `seed=`, so two solves
  with the same `seed` differed; it is now suspended for that solve and left
  where it was (#1507).

- `rxSolve(seed = )` now restores the caller's `.Random.seed` (or its
  absence) when it returns, so it no longer replaces the session's random
  stream.  The simulated values for a given `seed` are unchanged (#1503).

- `rxControl(seed = )` no longer reseeds the session's random stream when the
  control is built; the seed is stored and applied by the solve that uses it.
  A seed that reaches the solve only through the control (for example from a
  model's `meta` block) now suspends `rxSetSeed()` and restores the caller's
  `.Random.seed` as `rxSolve(seed = )` does.  The simulated values for a
  given `seed` are unchanged (#1550).

- Re-solving an `rxSolve()` result by assignment (`$<-`, `[[<-`, `[<-`, eg
  `s$params <- p`) now reapplies the seed stored in its control, so the draws
  are reproducible; they used to be fresh values.  `update()` still uses only
  a `seed` passed to it (#1550).

### Solving

- `liblsoda` (and `liblsodaadj`, whose forward solve it is) now fails a
  subject whose interpolation to an output time fails ("intdy -- t = ...
  illegal"), with "IDID=-3, illegal input detected (see printed message)".
  It used to report success and return the last step's state at that time
  (0 throughout for `d/dt(y) <- 1e308`), with no "could not solve" warning.
  `intdy()`'s test of whether an output time lies in the last step now
  takes its tolerance as `dlsoda.f` does, from the magnitudes of the step's
  time and size with the step's sign; at negative times it rejected output
  times a few ulps past a step's start.

- A fixed-duration infusion into a compartment whose `f()` depends on a
  state now stops by removing the rate its start added, `f()` being read
  once, at the start.  The stop used to evaluate `f()` again, leaving a
  constant residual rate in the compartment after the infusion (#1568).

- With `dop853` (dense output and AutoSwitch composites included), `newind`
  now becomes 2 after a subject's first record during the solve; it stayed
  1 for the whole solve, so a right-hand side, `f()` or `evid_()` reading it
  treated every record as the first (#1526).

- During the solve, every other method now advances `newind` after a
  subject's first record instead of before it, so that record's `f()`,
  `alag()`, `rate()`, `dur()` and `evid_()`/`bolus()` calls see
  `newind == 1`, as the output table already did (#1526).

- The `rk4s`-family and `liblsodaadj` adjoint sensitivities now read a
  modeled `f()` at the subject's first record with `newind == 1`, as the
  forward solve does, instead of using the later doses' `dF/dp` for it; the
  `rk4s` family does the same for a modeled `rate()`/`dur()` infusion and
  for a steady-state dose at the first record (#1526).

- Forward sensitivities through `alag()`, `f()`, `rate()`, `dur()` and a
  parameter-dependent `delay()` are now right for a parameter that also
  has a numeric default in the model (for example `lg <- 0.3` with
  `alag(depot) <- lg` and `calcSens` including `lg`), and for a default
  that the solve overrides with a supplied value or a data covariate.
  Before, the default was folded into the event derivatives, so the
  targeted parameter's sensitivity was 0 (or a defaulted delay lost its
  jump term) and an overridden default kept its model value there.  The
  second-order `delay()` jump now also uses the solve's value of a
  parameter in a state coupling (for example `kd*depot`), so an overridden
  default no longer gives the wrong jump.

- The default `hmax = NA` no longer gives a `NaN` maximum step to a subject
  with a single time difference, so `method = "dop853"` no longer fails with
  `IDID=-3` on a subject with one observation after its start.  `hmaxSd` now
  adds its standard deviation term to every subject, not only the last one
  (#1501).

- An `rxParams()` pipeline now starts from a model function, an `rxUi` or
  `rxode2(model)`, like `rxSolve()`; it used to stop with "need an rxode2
  compiled model as the start of the pipeline" unless given the compiled
  `$simulationModel` (#1505).
- A steady-state bolus solved with `lsoda`/`liblsoda` no longer drops its
  first iterated dose: the solver restarted from its internal state instead of
  the dosed one, so a steady state stopped by `minSS` (with `ssAtol`/`ssRtol`
  disabled) was not a whole number of doses (#1492).
- `minSS` and `maxSS` now count the doses before a steady-state bolus,
  including the one an `alag()` adds, so with `ssAtol`/`ssRtol` disabled
  `minSS = n` gives exactly the state after `n` prior doses, as Monolix's
  `nbdoses = n` does.  It used to stop after `n + 2` (`n + 3` with a lag
  compartment) (#1492).
- Steady-state infusions count `minSS` and `maxSS` the same way, including
  infusions longer than the dosing interval and lag times longer than it.
  They used to stop after `n + 1` doses, `n + 8` when the infusion was longer
  than the interval, and one more with a lag (#1492).
- A steady-state infusion lasting two or more dosing intervals now integrates
  every interval of the overlapping infusions it starts; `lsoda` skipped all
  but the first, so a steady state stopped by `minSS` was not a whole number
  of doses (#1492).
- Occasion (inter-occasion variability) variables now always step (locf)
  whatever `covsInterpolation` is; under `"nocb"` a simulated occasion eta
  used to switch at the previous record.  A model that declares `linear()`,
  `nocb()` or `midpoint()` for an occasion variable now stops with an error
  (#1483).
- The parameters a par-loader (or `rxForcedPars()`) injects into a solve are
  kept with that solve.  They were read from the loaders' buffer, which holds
  the last solve's, only when the object's `$params` was first built through
  `$`.  After another solve, `rxInjectedPars()` gave that solve's injected
  values (or `NULL`), and a re-solve from the object used them; and when
  `.DollarNames()` (tab completion), `$counts`, `.params.single` or
  `$add.dosing` built `$params` first, they were never recorded.

- A solve's `$params` and `$counts` are now built one way.  They had two
  builders, one behind `$` and one that `.DollarNames()` (tab completion),
  `$counts` and other first accesses ran, so with a multi-row `params`
  `$counts` had `sim.id` and `id` columns or not depending on which ran (it
  now has them either way), and a model with no parameters had a 1 x 0
  `$params` or a 0 x 0 one (now 0 x 0).  The first `$params` of a solve with
  thousands of parameters is also much faster, and a solve's first
  `$params`, `$counts`, `.DollarNames()` or event-table method builds only
  what it uses rather than all of them and the event table.

- A `params` data frame with a character column now solves, one row (used
  for every subject, or for the subjects `nSub` asks for) or many, and when
  simulating with `omega`; it failed with "Not compatible with requested
  type".  A column no parameter reads (a label, a character id) is skipped;
  a character or factor column a parameter reads is converted as a data or
  `iCov` column is, so `sex == "male"` compares by level name.  A factor was
  compared by its level code, so the comparison could silently pick the
  wrong level.

- A one-row `params` data frame or matrix is now used for every subject, as
  a named vector is; with more than one subject, the subjects after the first
  were solved with `NA` parameters.  A one-row `params` with an id column
  names one subject, so with more subjects `rxSolve()` now stops, naming the
  id and the subjects in the data, whether the solve would recycle the row
  or simulate from it (`omega`, a model with etas) and in a chunked solve.
  Such a solve's `$params` is one row with no id column, as a named vector's
  is, and its `$counts` has one row per subject (it was a malformed one-row
  frame).  A chunked solve (`file =`, `chunkSize =`) given one shared row
  (also a named vector) gives that row for every subject, with its id, in
  `$params`; with chunks of unequal size reading `$params` failed.

- The forward sensitivity with respect to a parameter-dependent `delay()`
  duration doubled the dose-induced jump at each breaking point when the
  solve needed an automatically generated Jacobian (the default method
  for a delay model), with the default or `eventSens = "fd"` event
  sensitivities.  The jump is now applied once.

- A subject whose solve fails no longer changes the other subjects' results,
  for every method: `dop853` gave them zeros, the methods first released in
  5.1.3 and `cvodesadj` left them out, and `liblsodaadj` and `abs` gave them
  sensitivities of 0.

- `ind_solve()` (as nlmixr2est uses it) no longer reads a failure left by the
  previous solve of the same subject as a failure of the new one.

- A `cvode` subject that fails on its steady-state path now gives the
  solver-failure reason line; it was `NA` with the "could not solve" warning
  but no reason.

- A subject whose solve failed is now named with its reason once the solve is
  over ("[solve error: <reason>]: N warning(s) for subject(s): <ids>", and the
  `lsoda` and `liblsoda` "IDID=" texts likewise), whichever thread solved it.
  A reason used to be printed only for the subjects solved on the main
  thread, and not at all by `lsoda`, `liblsoda`, `rk4` or `cvode`.  A
  solver's own failure (a non-finite right-hand side, a step limit) and
  `lsoda`'s step limit are no longer reported as "Corrupted event table
  during sort (1)" and as an unhandled exception.

- `rxSolve()` and `etTrans()` no longer change the objects they are given:
  - with an occasion (nested) eta, `rxSolve()` turned the occasion column
    of the caller's data frame into a factor, so, for example, `simulate()`
    of an nlmixr2 fit changed the fit's data;
  - an unnamed `inits` vector (and the vector given to `rxInits()`) was
    given the model's state names;
  - a translated event table (`etTrans()`'s result) given to `rxSolve()` or
    `etTrans()` had its hidden translation changed.

- A subject whose `dop853` solve fails is now reported on one line,
  dop853's own ("exit of dop853 at x = ..., more than nmax = N are needed",
  or "..., step size too small h = ..."); an "IDID=-2, larger nmax is
  needed" or "IDID=-3, step size becomes too small" line used to follow it.
  A step size that became non-finite (from a `NaN` derivative), which only
  that "IDID=-3" line reported, now reads "exit of dop853 at x = ..., step
  size is not finite".  Inside a `"dop853+<stiff>"` composite, where such a
  step hands the interval to the stiff solver, dop853 prints none of these.

- The aggregated `dop853` step-limit and step-size warnings and the `intdy`
  warning used to print values read from no argument (indeterminate numbers).
  They now aggregate on their fixed text (with the real `nmax`) and give the
  `x`, `h` and `t` they saw as mean +/- sd (min/max).  The `etTrans()` rate and duration errors format the subject ID
  as a string.  A model's `printf()` whose format does not match its arguments
  (`printf("%d", x)` with a double `x`) now gives a `-Wformat` warning when the
  model compiles; it compiles as before.

- A non-finite derivative or state (an infinite rate constant, say) now fails
  the subject in the 32 methods that integrated on through it: `f78`, `rk4`,
  `ck54`, `ab`, `abm`, `abs`, `dop5`, `bs`, `ros4`, `iem`, `sem`, `sb3a`,
  `sb3am4`, `mm`, `em`, `trapz`, `ssp3`, `ssp33`, `rk4s`, `rk3s`, `heuns`,
  `midpoints`, `eulers`, `ros4s`, `ros43s`, `ros6s`, `radauiia5s`,
  `sdirk43s`, `gauss6s`, `iiic6s`, `geng5s` and `backwardEulers`.  They
  returned `NaN` (`ros4` finite values) with no warning; the subject is now
  `NA`, with the "could not solve" warning and its reason, as the other
  methods give it.

- A state that is not finite after a step now fails the subject in every
  method.  This includes a state that starts as `NA` or infinite, even one
  no equation uses (`spare(0) <- NA`): most methods used to solve around one
  or the other (`liblsoda` an `NA` one, `dop853` and `cvode` an infinite
  one).  `indLin` returned `NaN` with no warning, and a failed `cvodesadj`
  step kept the subject's last values with no warning.

### linCmt() models

- `linCmt()` models now refuse `"linear"` covariate interpolation (from
  `covsInterpolation` or a declared `linear()`) for a covariate that varies
  within a subject and feeds the `linCmt()` parameters, pointing to
  `"locf"`, `"nocb"`, `"midpoint"` or an ODE model.  The closed form cannot
  follow the ramp and silently gave the `"midpoint"` solution (#1669).

- `linCmt()` models now solve a time-varying covariate as the equivalent ODE
  model does.  Each interval between records used the covariates of the record
  that ends it, so the default `covsInterpolation = "locf"` gave the `"nocb"`
  solution.  An interval now takes its own covariates (`"locf"` the start
  record's, `"nocb"` the end record's, `"midpoint"` their mean, `"linear"` the
  value at its middle); results of `linCmt()` models and fits with a
  time-varying covariate change under `"locf"`, `"midpoint"` and `"linear"`
  (#1483).

- After a subject whose `linCmt()` solve failed (a data error such as a
  modeled rate in a model without `rate()`), the later subjects on that thread
  returned zeros, since 4.0.0.  They now solve as usual.

- The finite-difference `linCmt()` sensitivities that nlmixr2est requests
  return `NA` for a subject whose solve failed, in place of the mean of its
  earlier time points.

### Model functions

- `logit()` (in R and in models) is now computed as
  `log(x - low) - log(high - x)`, so it keeps full precision as `x`
  approaches `high`, and it returns `-Inf`/`Inf` at `x == low`/`x == high`
  (like `qlogis()`) instead of `NaN`.  `expit()` returns `low`/`high` for
  `-Inf`/`Inf`, so `expit(logit(1) + eta)` is 1 instead of `NA`.  The
  `logitNorm()` and `logit + yeoJohnson` residual transforms use the same
  form (#1474).
- A continuous steady-state infusion (`ss=1`, `amt=0`, `rate>0`) into a
  compartment the model does not have wrote past the infusion-rate buffer
  (crashing R on macOS and Windows); it is now ignored with the usual
  "dose to compartment ... ignored" warning, like any other dose to a
  missing compartment.

- A population solve (`omega = NA`) of a model with a nested omega, such as
  an occasion eta (`iov.cl ~ 0.1 | occ`), now sets the etas of every level
  to zero; it stopped with "The following parameter(s) are required for
  solving".  nlmixr2est's population `predict()` of a fit with
  inter-occasion variability goes through it.
### Symbolic derivatives

- `rxS()` evaluates a comparison or logical operator whose operands are
  all numbers (`5 > 1` is 1), and an `ifelse()` whose condition is a number
  is its branch.  A constant branch (`ifelse(kbase > 1, 3, 4)` with
  `kbase <- 5`) simplifies to its value (`3`) instead of staying as
  `4*(1-(5>1))+3*(5>1)` in every model and derivative built from it.
- The C translator behind `rxFromSE()`/`rxToSE()` now writes numbers as R
  does (`1e+05`, `1e-04`) and no longer answers for text the R translator
  constant-folds differently, so both give the same output.

- A model variable, parameter or covariate named `T` or `F` (or any other
  name `baseenv()` binds) is now kept as a variable when a model is loaded
  into symengine.  `rxFromSE()` constant-folded it as `TRUE`/`FALSE`, so
  `b*(F+1)` became `b` (#1692).

- `rxFromSE()`'s R walker, used for expressions the C translator declines,
  is faster: the symbol rewrites run only on names they can match, and
  their anchored pattern and the reserved-name table are built once instead
  of on every leaf (#1673).

- An error inside a symbolic calculation that shows a progress bar (the
  Jacobian and sensitivity builds of `rxode2(calcSens = )`, the adjoint
  expansion, inductive linearization, expression optimization) is now
  reported as itself; the progress bar's clean-up replaced it with
  "Aborted calculation".

- The derivative of a function of `abs()` of a sum (`exp(2 * abs(k - 0.9))`)
  keeps `abs()`'s argument.  It was written `abs(+)` (since 5.1.7), so a
  sensitivity model or an nlm-family gradient of such a model failed with
  an rxode2 syntax error.  `rxFromSE()` likewise writes a sum inside `!()`
  or `lgamma()` whole.

- Forward sensitivities of a model written with `THETA[n]`/`ETA[n]` now
  build: `rxode2(model, calcSens = )` accepts `"THETA[1]"` or `"THETA_1_"`,
  and `calcSens = TRUE`, where before each stopped with "Aborted
  calculation".  The adjoint solves and the adjoint objective gradient
  (including its `errModel` parameters) accept both spellings too.  A `calcSens`
  name that is not a model parameter (a state, a calculated variable or an
  unknown name) is now an error that names it, in the forward and the
  adjoint builds; before, the adjoint builds returned a meaningless column.

### Solving

- The aggregated `dop853` step-limit and step-size warnings and the `intdy`
  warning used to print values read from no argument (indeterminate numbers).
  They now aggregate on their fixed text (with the real `nmax`) and give the
  `x`, `h` and `t` they saw as mean +/- sd (min/max).  The `etTrans()` rate and duration errors format the subject ID
  as a string.  A model's `printf()` whose format does not match its arguments
  (`printf("%d", x)` with a double `x`) now gives a `-Wformat` warning when the
  model compiles; it compiles as before.

- The aggregated solver warning summary no longer drops warnings silently.
  Once it holds 64 distinct messages, the warnings of any further message are
  counted in a last line, "[more than 64 distinct messages]: N warning(s) not
  shown".  Past 256 distinct solve ids (subject x simulation) for one message,
  the ids not listed are given as a lower bound, "(at least N more)", instead
  of a count that was too low.

- `rxSolve(..., method = "vv")` now stops with an error naming the
  requirement when the model's states are not coordinate-momentum pairs
  (`d/dt(q_i) = p_i`).  Velocity Verlet ignores the coordinate derivatives,
  so such a model, e.g. a first-order `d/dt(y) <- -k*y`, used to return its
  initial state at every time (#1469).

### Adjoint sensitivities

- `method = "liblsodaadj"` gives accurate sensitivities where a state sits at an equilibrium, such as the
  derivative to a bioavailability of 0, a turnover state at its baseline, or a steady-state infusion lasting a
  multiple of `ii`; before, they were wrong without a warning, because the error control did not limit the steps.
  A subject with such a state is solved a second time with steps that a small displacement of the state controls;
  a finite `hmax` is no longer needed (#3082).
- The one-step adjoint methods with an error test (`ros4s`, `dop853s`, ...) always have a sensitivity in it, so their
  error follows `atol` and `rtol` where a state sits at an equilibrium and its sensitivities move (a dose with `f() = 0`,
  a turnover state at or near its baseline, a rate that is zero for a while, a steady-state infusion lasting a multiple
  of `ii`); before, they were wrong without a warning.  A finite `hmax` is no longer needed.
  The forcing by the parameters is part of that test, so a parameter that is 0 (a covariate effect at its start) is
  covered too.
- `method = "ros4"` and `"ros4s"` take an `hmax` that the user gives, so a short input is no longer stepped over.
- `rxPrune()`: modifiers set in an `if` for compartments such as `a.b` and `a_dot_b` no longer share one hidden
  variable.
- `method = "liblsodaadj"` no longer fails where only the displaced solve of a state at rest fails.
- The adjoint methods keep a switch at an `mtime()` inside a steady state (`ss = 1`), which they ignored: a model time now
  keeps its place among the equations, its value written in the parameters and covariates.
- The implicit methods (`radauiia5`, ...) read the end of an interval on its own side: a step that passed it by a rounding
  error took the right-hand side after an `mtime()` switch there.
- A forward solve kept for the `liblsodaadj` gradient (`rxode2AdjKeepCtl()`) is not reused at other covariate values.

- The one-step `s` adjoint methods (`rk4s`, `dop853s`, `ros4s`, `radauiia5s`, the composite) now reverse a steady-state dose into a compartment with a lag time, constant or modeled, shorter or longer than `ii` (#2218): an `ss = 1` or `ss = 2` bolus, and an `ss = 1` fixed-rate infusion shorter than `ii`.  Such a subject failed with a generic solver error and an `amt()` NA message; the doses a lag longer than `ii` brings after the record now also carry their bioavailability and lag terms.  The lagged infusions these methods do not reverse (`ss = 2`, a modeled rate, duration or bioavailability, or one as long as `ii`) stop the solve with an error that names the reason.  A modeled `rate()`/`dur()` `ss = 1` infusion is now reversed by `ros4s`, `radauiia5s` and the composite too, which refused it.
- The discrete adjoint of the one-step `s` methods (`rk4s`, `dop853s`, `ros4s`, `radauiia5s`, the composite) now reverses compartment-off records and a dose history that changes between records.  A compartment switched off (a negative compartment number, `evid = 2` with `cmt < 0`) has `d/dt = 0` and is read as 0 until a dose or an `evid = 2` record switches it on, and `podo()`, `tad()`, `tlast()`, `dosenum()` read the history of the last records (an `evid = 7` transit record, or several doses); the backward sweep used the end-of-solve on flags and dose history for every recorded step, so the adjoint of such a subject was wrong with no warning (an error as large as the derivatives).  Each recorded step now keeps the record state it was integrated with; the sweep evaluates the Jacobian with it (the rows of a switched-off compartment are zero) and the off record cuts the compartment's costate.  An off record together with a modeled lag time, with a modeled rate, duration or bioavailability of an infusion into the compartment, or with a steady-state dose while a compartment is off (when the dose is given or at the end of the solve), stops the solve with an error that names the reason (these methods do not reverse them); `cvodesadj`, `abs` and `liblsodaadj` reverse such records (#2252). A model that reads the dose history and has an `alag()` that depends on a sensitivity parameter now stops with an error for these methods instead of returning wrong sensitivities.

- `rxSolveAdjointRk4()` now carries the whole model into the adjoint
  expansion, each statement read at its own position: initial conditions,
  numeric defaults, reassigned constants, algebraic and string outputs (with
  `levels()`), `mtime()`, `past()`, `param()`, `dvid()`, extra `cmt()`
  compartments, covariate interpolation, dose splitting and adaptive dosing.
  Before, most were dropped (the solve started from 0 and a supplied default
  was ignored).  A dosing modifier that reads a state, or an `mtime()` or
  `past()` that depends on a sensitivity parameter, is refused.

- The adjoint solve methods now include the initial-condition term, so a
  parameter that enters through an initial condition (directly or after a
  reset) gets its sensitivity instead of 0, including an initial condition
  that reads another state's (`y(0) <- b * x`), also in a subject with a
  steady-state (`ss = 1`) dose; an `ss` dose in a subject whose records are
  all at its first time is refused.

- A phantom dose (`evid = 7`) with a modeled `f()` no longer adds a
  bioavailability sensitivity in the `rk4s` family and liblsodaadj.

- Adjoint solves of a model that pushes doses at run time (`bolus()`,
  `evid_()` and friends inside `if()`) no longer corrupt memory and crash
  R in the `rk4s` family of methods.

- The discrete adjoint of the one-step `s` methods is now exact for a
  model with `delay()`: each stage's delayed Jacobian sends its costate back
  through the cubic-Hermite history it read, the steps land on the delay
  breakpoints (a dose or the start, plus multiples of the delay) and read the
  history from the side of the step, and the adaptive methods also control
  the history's error.  The delayed-state term was first order in the step
  size, so the sensitivities could be off by as much as the derivatives
  themselves with the default steps.  Two `delay()` of one state with
  different delays in one equation now stop with an error.

- `liblsodaadj` now refuses a model with `delay()` instead of returning
  wrong values (it keeps no delay history, and its backward pass has no
  delayed-Jacobian term).

- `abs` now gives the adjoint of a model with `delay()`: the forward records
  the history of its steps, and the backward sends the cotangent of each RK4
  stage and Adams-Bashforth history point back through the history it read,
  as for the `s` methods.  Before, its solution ignored the delay history, so
  its values and sensitivities were wrong (#2334).

- `abs` sensitivities over a fixed-rate infusion are now correct: the
  backward recomputed its RK4 startup stages with the infusion rates at the
  end of the solve instead of those running over each step, so they were off
  by about 3e-4 relative whatever the step size (#2337).

- The continuous adjoint (`rxSolveAdjoint()` and the adjoint objective
  gradient) now includes the initial-condition term, so a parameter that
  enters through an initial condition such as `y(0) <- y0` gets its
  sensitivity instead of 0.

- The continuous adjoint's objective gradient now takes an observation at
  the time of a replace or multiply event (`evid = 5`/`6`) after the
  event, as the solve does; before, the gradient was off.

- The continuous adjoint's objective gradient no longer drops duplicate
  observation rows (several observations at one time).

- The continuous adjoint now stops with an error for a reset
  (`evid = 3`/`4`), which it does not support, instead of returning wrong
  sensitivities; use `rxSolveAdjointRk4()`.

- The adjoint builders no longer constant-fold a numeric default such as
  `k <- 0.5` in the model.  Before, a supplied `k` was ignored in the
  derivatives and its sensitivity was 0.

- `rxPrune()` (and so the symengine loads used for sensitivities) no
  longer produces invalid model code for a model with more than one
  string-valued output, such as an unconditional string and one assigned
  in `if`/`else`.

- An adjoint method that `rxSolve()` cannot run on a model is now named in
  the error, with the reason, as in "method='ros4s' cannot solve a model
  without the adjoint expansion; build it with calcSens or
  rxode2::.rxAdjointExpand()".  The error said "method='rk4s'" whatever the
  method, and blamed missing Jacobian lhs.

- `method = "cvodesadj"` no longer fails its backward solve, returning
  wrong sensitivities, when two events fall at the same time.

- `method = "cvodesadj"` now includes an event at an observation's time
  (or after a reset at the same time) in that observation's sensitivities,
  transposes same-time events in reverse of the order the forward solve
  applied them, and evaluates each of several same-time lagged boluses at
  its own post-dose state.  Its `alag()` lag-time sensitivity now uses the
  exact change in the derivatives across the dose, so it is also correct
  when the derivatives are nonlinear in the dosed compartment, and is no
  longer dropped for a bolus lagged onto the first time.

- With both `f()` and `alag()` modeled on a compartment, the adjoint
  lag-time sensitivity was `1/F` times too large; it now uses the dose
  that lands.  The same applied to the delay-equation dose jump.

- `method = "cvodesadj"` now includes the bioavailability (`f()`)
  sensitivity, also for an observation at a dose time; before, it was
  missing entirely.

- The adjoint bioavailability (`f()`) sensitivity of an infusion is now
  right for fixed-rate, fixed-duration and modeled `rate()`/`dur()`
  infusions in the `rk4s` family, `liblsodaadj` and `cvodesadj`.  Before,
  fixed infusions missed it in every method, and modeled ones in
  `liblsodaadj` and `cvodesadj`.

- The adjoint lag-time (`alag()`) sensitivity of an infusion now accounts
  for the shift of the whole infusion window; before, it was missing in
  every method.

- Overlapping infusions into one compartment, and modeled infusions into
  several compartments that end at the same time, now give the right
  adjoint sensitivities.  Before, each infusion stop closed the most recent
  infusion instead of its own, and overlapping infusions overwrote each
  other's terms instead of adding them.

- `method = "cvodesadj"` no longer fails its backward solve, returning
  wrong sensitivities, when two events fall at the same time.

- `method = "abs"` now stops with an error when sensitivities are
  requested through an `f()`, `alag()`, `rate()` or `dur()` that depends on
  a sensitivity parameter, which it does not support, instead of silently
  leaving those terms out.  Constant modifiers still solve.

- An observation at the time of a replace or multiply (`evid = 5`/`6`),
  including one at the first time, right after a reset or at the last
  record time, now reads the post-event adjoint sensitivity with
  `method = "cvodesadj"` and `method = "abs"`; before, it read the
  pre-event one.  `method = "liblsodaadj"` now applies the events at the
  last record time (a replace, multiply, reset, dose with a modeled `f()`
  or `ss = 1` dose) to an observation there; an `ss = 1` dose there was up
  to about 360 off.

- A subject whose `method = "cvodesadj"` adjoint solve fails now returns
  `NA` states and sensitivities, as a failed forward solve does; before, it
  kept finite states with zero sensitivities.  Its forward pass also stops
  at `maxsteps` steps per output interval, like the other solvers.

- The adjoint bioavailability (`f()`) sensitivity of a steady-state
  (`ss = 1`) fixed-rate or fixed-duration infusion longer than its dosing
  interval is now included, in the steady-state term and for the infusions
  of the earlier periods that are still running; before, it was wrong in
  every adjoint method that supports ss.  `method = "liblsodaadj"` also keeps the `f()` term
  of a fixed-duration infusion that is still running at the last record.
  With such an infusion lasting an exact multiple of `ii`, the state sits at
  an equilibrium that the error control cannot see past, so `liblsodaadj`
  needs a small `hmax` (its error falls as `hmax^2`) and `dop853s` a finite
  one; `?rxSolveAdjointRk4` says so.

- A replace, multiply or reset at the time of a steady-state (`ss = 1`) dose
  no longer changes the adjoint sensitivities in the `rk4s` family of
  methods: the ss dose replaces the whole state, but the jumps recorded
  before it were transposed into its steady-state term (off by up to about
  150).  The same holds for a continuous steady-state infusion (`ss = 1`,
  `amt = 0`), in `liblsodaadj` too (off by up to about 400).

- Other same-time events around a steady-state dose now give the right
  adjoint sensitivities: a replace, multiply or reset at the time of an
  `ss = 2` dose (`rk4s` family, off by up to 120); several `ss = 1` doses at
  the first time, where the last sets the steady state (`rk4s` family, and
  `liblsodaadj` with `f()`, off by up to 66; in the `rk4s` family an `ss = 1` or
  `ss = 2` bolus after a continuous ss infusion at the same time read its
  interval as 0, off by up to 355); and, in `liblsodaadj`, a plain
  dose at the time of an `ss = 1` dose, which was included in the
  steady-state period (off by up to 43).

- `method = "abs"` now includes the bioavailability (`f()`) and lag-time
  (`alag()`) adjoint sensitivities of a bolus dose.  It still refuses them,
  and modeled `rate()` and `dur()`, for infusion doses.

- With `method = "cvodesadj"`, and with `method = "liblsodaadj"` when
  nothing was integrated between resets, an observation recorded at the
  time of a reset (`evid = 3`) returned the pre-reset sensitivity; it now
  reads the post-reset state, as the other adjoint methods do.

- A dose that follows a reset at the same time (`evid = 4`, or `evid = 3`
  and a dose at one time) lost its bioavailability (`f()`) adjoint
  sensitivity in the `rk4s` family of methods and in
  `method = "liblsodaadj"`; it is now kept.  Events at the same step are
  now transposed in reverse order in the `rk4s` family, which also fixes a
  dose together with a replace or multiply at one time.  The bioavailability
  that `f()` applies to a replace or multiply value is still missing from
  the adjoint sensitivities.

- Several events at one time (doses, replaces, multiplies and resets) now
  give the right adjoint sensitivities with `method = "liblsodaadj"` and
  `method = "abs"`, which kept only the first of them.  The liblsodaadj
  self-check replay (`RX_LSADJ_SELFCHECK`) also starts from a
  parameter-dependent initial condition and restores it at a reset.

- A steady-state (`ss = 1`) dose after the first record no longer gives
  wrong adjoint sensitivities: in the `rk4s` family the observations
  before it picked up the steady-state term, and in
  `method = "liblsodaadj"` the observations after it lacked it.  This
  covers bolus, periodic and continuous infusion steady states.

- Several `ss = 1` doses in one subject now each use their own regimen in
  the `rk4s` family of adjoint methods; before, they all used one recorded
  steady-state period, so a later dose with a different amount or interval
  gave wrong sensitivities.  `method = "liblsodaadj"` carries one `ss = 1`
  dose per subject and no longer refuses several subjects that have one
  each at different times.

- A fixed-duration (`dur =`) steady-state infusion got no steady-state
  term at all in any adjoint method, so its sensitivities were wrong; it
  now gets one.

- The adjoint bioavailability (`f()`) sensitivity of an `ss = 1` bolus is
  now carried through every steady-state period, at the window start and
  later; before, only the dose at the event time counted, not the doses of
  the earlier periods that make up the steady state.

- The adjoint methods now refuse a steady-state dose solved with
  `minSS = maxSS`.  They differentiate the converged steady state, not the
  state after that fixed number of doses, so their sensitivities did not
  match the solved state.  The adjoint steady-state refusals now point to
  `rxode2(model, calcSens = ...)` for forward sensitivities instead of a
  `sensMethod` argument that does not exist.

# rxode2 5.1.8

## New features

- `rxode2()` now uses jump event sensitivities by default for any model
  with sensitivities; before, they were used only when `eventSens` was
  given.  Use `eventSens = "fd"` for the old behavior.  `calcJac` is still
  forced on only when `eventSens` is given.

- New event bus (`rxEventListen()`, `rxEventEmit()`, `rxEventScope()` and
  friends) so packages such as nlmixr2log can be told when a top-level
  simulation, fit or result is finished.  Only the outermost operation
  emits: work inside `rxEventScope()` is silent, and the scope depth is
  inherited by worker processes started inside it.  `rxSolve()` now emits
  `solveComplete` (never for `rxControl()`, nested solves or errors).  With
  no listener registered, emitting costs a single length check.

- New `linCmtMicro()` returns the micro-constant parameterization
  (`k`, `k12`, `k21`, `k13`, `k31`, `v` and `ka`) of each `linCmt()`
  call in a model, as R expressions of the model variables.  It lets
  translators (like babelmixr2) write a `linCmt()` model with another
  program's closed-form linear compartment solutions.

- New assertions `assertRxUiTransform()`, `assertRxUiErrType()` and
  `assertRxUiAddProp()` refuse a model whose residual transformation
  (like `boxCox()` or `lnorm()`), residual error type (like
  `add() + pow()`) or `add() + prop()`/`add() + pow()` combination
  (`combined1` or `combined2`, including the `rxode2.addProp` default) is
  not in the allowed set; endpoints without a residual error (like
  `pois()` or `ll()`) are not checked.  They let an estimation method that supports only some
  residual error models stop with a clear error instead of fitting a
  different one.

- New assertions `assertRxUiNoFixedResiduals()` and
  `assertRxUiNoFixedOmega()` refuse a model that fixes a residual error
  parameter (`add.sd <- fix(0.7)`) or a between-subject variability
  (`eta.ka ~ fix(0.6)`), for estimation methods that would otherwise
  estimate them anyway.
- `rxPriorBuildSpec()` and `rxPriorLogDensity()` now evaluate lotri's
  univariate continuous priors beyond normal and Cauchy (`dlnorm()`,
  `dgamma()`, `dbeta()`, `studentT()`, `dexp()`, `dunif()`, `dweibull()`,
  `dlogis()`, `dchisq()`, `invGamma()` and the rest of the catalog except
  `wiener()`), with the log density and its gradient, truncated to the
  parameter's own bounds (#1387).

- The Stan-based `linCmt()` kernels and their gradients, `.solComp2()`,
  `.solComp3()` and the `rxDerived()` conversions moved to the new
  'rxode2lincmt' package, which rxode2 now imports.  rxode2 no longer builds
  against 'StanHeaders', 'RcppEigen' or 'RcppParallel', which shortens its
  installation; exported functions and compiled model code are unchanged.

- Add `splitInfusion()`, `splitInfusionBolus()` and `splitBolusInfusion()`
  model directives to split or relocate doses at `etTrans()`
  translation time, mirroring `splitBolus()`. `splitInfusion()` splits
  infusion records (both data `RATE`/`DUR` and modeled `rate()`/`dur()`
  infusions, including their stop records). `splitInfusionBolus()` and
  `splitBolusInfusion()` split bolus *and* infusion records; a plain
  bolus dose is split so the FIRST target (`splitInfusionBolus()`) or
  the LAST target (`splitBolusInfusion()`) receives a modeled infusion
  start/stop pair (it must declare a modeled `dur()` or `rate()`
  property, otherwise its copies stay boluses) while every other
  target receives a bolus copy -- so one dose record can feed both an
  infusion and a bolus path (Monolix-style double absorption with
  mixed zero-/first-order routes). Unlike `splitBolus()`, these
  directives apply at translation time only, not to `evid_()` doses
  pushed while solving. Only one splitting directive (`splitBolus()`,
  `splitInfusion()`, `splitInfusionBolus()` or
  `splitBolusInfusion()`) is allowed per model.

- The Stan-based `linCmt()` kernels and their gradients, `.solComp2()`,
  `.solComp3()` and the `rxDerived()` conversions moved to the new
  'rxode2lincmt' package, which rxode2 now imports.  rxode2 no longer builds
  against 'StanHeaders', 'RcppEigen' or 'RcppParallel', which shortens its
  installation; exported functions and compiled model code are unchanged.

- An error-model argument can now be an expression, like
  `cp ~ add(cp.sd * exp(eta.cp.sd))`.  It becomes a hidden modeled
  variable assigned before the endpoint (`rx.cp.add ~ cp.sd * exp(eta.cp.sd)`,
  then `cp ~ add(rx.cp.add)`), the same way a number like `add(3)` becomes a
  fixed parameter.  `logitNorm()` and `probitNorm()` now take a modeled
  variable or expression for their standard deviation; their bounds stay
  numbers.

- The adaptive dosing functions (`bolus()`, `infuse()`, `infuseDur()`,
  `replace()`, `multiply()`, `phantom()`, `evid_()`) now take any expression,
  including one whose variables appear nowhere else in the model, like
  `infuseDur(100 * bsa, 1, central)` or `bolus(DOSE * 30)`; those variables
  become model parameters or covariates instead of an "undeclared ... assign
  first" error.

- Building a model ui, and therefore `model()` piping (which rebuilds it),
  is faster: 3-5x on large models.  User ui functions are looked up once per
  function name instead of once per call, the per-line model rebuild is no
  longer quadratic, and mu-referenced covariate derivatives are computed in
  one symengine environment and cached between builds.  The resulting ui is
  unchanged.

- A user function a model function defines in its body, or encloses (like
  one made by a function that returns the model function), now lives in the
  model: it is found first, kept in the model's `meta` and written into
  `ui$fun`.  Such a function is converted to C, with its derivatives, for
  that model only; it is never registered globally, so another model does
  not see it and a global `rxFun()` of the same name is left alone.  A
  function the C translator cannot handle (or that reads variables it does
  not define) is called from R instead (#1416).

- Building, compiling and solving a model no longer writes rxode2 namespace
  variables with `assignInMyNamespace()`; the mutable state lives in an
  internal environment.  Each such write cost milliseconds once other
  packages (like nlmixr2) registered S3 methods on rxode2 generics, about 60%
  of an evaluation-only FOCEi fit (#1425).

- New `rxSolve(..., nonmem = TRUE)` evaluates statements that do not depend
  on a state (like NONMEM's `$PK`) with `time` set to the time of the data
  record that ends the interval being integrated; `d/dt()` and
  state-dependent statements keep the continuous time.  `addl` repeats,
  infusion ends, lagged and run-time doses do not end an interval, while
  `mtime()` times do.  It also covers `linCmt()`, `matExp()` and
  `calcJac`/`calcSens` models, where `rxS(pkTime = TRUE)` keeps that time
  apart as `rx_time_pk~t` when symengine inlines it into `d/dt()`.  With
  `covsInterpolation = "nocb"` and `addlKeepsCov = FALSE` this matches
  NONMEM 7.4 for TIME in `$PK`, a covariate changing between `ADDL` doses and
  an `MTIME` change point (#1429).

- `dnorm()` is now supported in model syntax, with 1-3 arguments
  (`dnorm(x, mean, sd)`) and symbolic derivatives.  In model functions
  (`ini()`/`model()`), `dnorm()`, `pnorm()` and `qnorm()` also take R's
  arguments by name, including `log=` for `dnorm()` and `lower.tail=`/`log.p=`
  for `pnorm()` and `qnorm()`.

## Bug fixes

- Event (`eventSens = "jump"`) sensitivities with a modeled `alag()` now use
  the exact jump `f(x-) - f(x+)` at the dose time instead of its
  linearization `J*(x- - x+)`, matching the fix in cOde.  The old jump was
  wrong whenever the model is nonlinear in the dosed state, for example 3x
  too large for a Michaelis-Menten model.  The second-order lag jumps were
  also corrected for these models.
- Event sensitivities of replace (`evid=5`) and multiply (`evid=6`) records
  now include a modeled `f()` on the replaced value or factor, and their
  second-order jumps now include the lag and `f()` terms.  The second-order
  lag jumps of `rxSensMatExp()` models now include the dependence of the rate
  constants on the parameter.
- `rxode2(..., calcSens = , indLin = TRUE)` no longer expands the
  sensitivities twice; with `calcSens2` it used to abort with
  `free(): invalid next size`.
- `calcJac = TRUE` with a dotted state or parameter name (e.g. a
  sensitivity wrt `eta.cl`) no longer generates C that fails to compile.
- `method = "lsoda"` now reads a model's analytic Jacobian (`calcJac = TRUE`
  or `df()/dy()` lines) untransposed; it used to get the transpose, so stiff
  sensitivity models could fail with too many steps.
- Jump event sensitivities no longer treat the `alag()`/`f()` that a
  `delay()` model puts on its sensitivity compartments as event
  compartments; a 2nd-order `delay()` model with a dose used to abort.
- `eventSens = "jump"` now falls back to `"fd"` for a model whose `alag()`
  depends on the states; the lag is evaluated at the dose's own time, where
  the jump runtime has no sensitivities.
- An `x(0)` statement in a model no longer moves `alag()` and the
  `splitBolus()`-family directives onto the wrong compartment.  A
  steady-state dose with `alag()` then gave 0 before the lag time instead of
  the steady state (#1452).
- The parser now zeroes its tables when a model grows past their first
  block, and tracks the variable and string-variable table sizes separately;
  a model with more than 5000 compartments or string variables could read
  uninitialized memory or write past the end of a table.
- Comparing a string variable assigned in the model (like
  `tRACE <- "A"`) with a literal (`tRACE == "B"`) now uses the numbering
  of the variable's assigned strings.  Before, the literals were numbered
  separately, so the comparison could give the wrong answer unless both
  appeared in the same order (#1456).
- Steady-state dosing in a model using `delay()` now brings the
  delay()-driven states to steady state; the steady-state iterations record
  the delay history and the converged dosing interval becomes the history
  before the dose (added to the existing history for `ss=2`).  Before,
  `delay()` returned the initial condition during and after the steady-state
  solve (#1447).
- `rxFixRes()` no longer fails with `subscript out of bounds` on a model with
  a literal residual value, like a named ordinal `Y ~ c(p0 = 0, 1)` or
  `cp ~ add(0.5)`; the literal is already in the model, so its generated
  fixed parameter is left alone.  This crashed nlmixr2 fits of these models
  (#1450).  A fixed residual parameter is now assigned before the first
  model line that uses it, not just before its endpoint.
- rxode2 now requires dparser (>= 1.3.1-14).  Earlier dparser versions
  shared a first reduction path in `reduce_one()` across threads, which
  could segfault rxode2's parallel expression optimization
  (`rxOptExpr()`) on clang builds (nlmixr2/dparser-R#33; CRAN's clang
  checks of babelmixr2).
- `delay(x, tau)` before the start of integration now returns the
  evaluated `x(0)` when `x(0)` is set from a parameter or a computed
  value, instead of 0; only a literal `x(0)` worked before (#1441).
- `rxControl()` and `rxSolve()` now reject a zero `atol`, `atolSens`, `ssAtol`
  or `ssAtolSens`.  A zero absolute tolerance gave a failed or silently wrong
  solve, since the states start at zero (#1440).
- A time-varying covariate resampled with `rxSolve(..., resample = TRUE)` is
  now read from the sampled subject at the right time.  Functional `alag()`,
  `rate()`, `dur()` and `mtime()` read outside the subject's data, and the
  ODE could see the sampled subject's covariate frozen at one value when that
  subject had not been solved yet (#1439).

- Time-varying covariates other than the first are no longer read from the
  wrong data after a dose is pushed while solving (`bolus()`, `evid_()`, ...).
  A pushed record interpolates its covariates, and `last()` of a covariate
  skips pushed records.

- A linearly interpolated covariate past its last non-missing value (a
  trailing `NA`, or past a pushed record) is now carried forward instead of
  becoming `NaN`.

- `lag(time)` (or `lag(t)`, `diff(time)`, `lead(time)`, ...) no longer aborts
  R while the model is compiled; it now returns the time of the subject's
  previous (or next) record.  `lag()` of another reserved name like `amt` is a
  syntax error, and `lag(x, 0)` no longer normalizes to an empty expression
  (#1434).

- When a variable read by `lag()` is assigned more than once, the symengine
  form of the model (`rxS()`, and the models built from it) now computes an lhs
  that reads it (directly or through `diff()`) with the value at that point,
  not the final value (#1435).

- A `d/dt()` written between two assignments of a variable read by `lag()`
  now reads the value at that point in the symengine form of the model
  (`rxS()`), not the final value, matching how `rxSolve()` evaluates it
  (#1445).

- A time-varying covariate (including `DV` when the model refers to it,
  as in `res <- DV - central`) no longer corrupts doses with modeled lag
  times and durations in more than one compartment.  Interpolating the
  covariate looked up neighbouring records and overwrote the compartment
  of the dose being given, so a later infusion could be sent to the wrong
  compartment and the amounts go negative (nlmixr2/nonmem2rx#263).
- When a lagged first dose sorted after a time-zero record, that record read
  its time-varying covariates (including the `CMT` that selects a
  multiple-endpoint prediction) from the dose record instead of its own, so a
  time-zero observation could get the wrong endpoint's `IPRED`
  (nlmixr2/nlmixr2est#1182).  A missing (`NA`) covariate on the first sorted
  record is now filled like on any other record instead of staying `NA`.
- The `ar()` estimation lines (FOCEi and the log-likelihood methods) now
  take the previous residual and time gap from the previous observation,
  skipping dose and `evid=2` records, so the first observation gets the
  marginal likelihood again and a dose's (filled) `DV` no longer enters the
  AR(1) residual (#1453).  The new internal model variable `rx__isObs__` is 1
  on an observation record and 0 otherwise.  `rxOptExpr()` no longer hoists a `lag()`-family call
  into a shared temporary, which could move a self-referencing
  `x <- f(lag(x, 1))` reference above the assignment of `x`.
- `qnorm()` was documented as the normal pdf; it is the normal quantile
  function.  `qnorm(p, mean, sd)` with more than one argument can now be
  translated to symengine (it errored before).

- `rxFromSE()` now keeps the grouping of a substituted derivative that is a
  sum or starts with a minus, so a derivative like `-(x)*dnorm(x)` is no longer
  spliced into a product as `--(...)` or with the wrong precedence.

- `rxOptExpr()` and the symengine translation no longer segfault with
  more than one thread on clang builds (CRAN's r-devel clang checks of
  nlmixr2est).  They parse in parallel, but dparser before 1.3.2 shares one
  vector across concurrent parses; they now parse serially unless the
  loaded dparser is at least 1.3.2 (#1427).

- `ui$fun` of a model that had been solved printed a stray `NULL` line in
  place of the cached simulation model.

- `$` on an rxUi no longer adds rxode2's own call frames (like
  `rxPriorLogDensity()`'s) to the environments searched for user-defined
  functions; it records the nearest frames outside rxode2 instead.  What those
  frames held (like a large `theta`) is now freed when they return, instead of
  staying in memory until later calls pushed them out of the search list.

- Parsing a model no longer reads freed memory when a garbage collection
  happens while the built-in function table is claimed; this showed up as
  intermittent "INTEGER() can only be applied to a 'integer'" errors or crashes
  (introduced in 5.1.7).

- The per-thread LSODA work-array and context pools are no longer reported
  by valgrind as definitely lost at R exit (seen in nonmem2rx's checks).

- `ui$fun` of a model that had been solved printed a stray `NULL` line in
  place of the cached simulation model.

- `$` on an rxUi no longer adds rxode2's own call frames (like
  `rxPriorLogDensity()`'s) to the environments searched for user-defined
  functions; it records the nearest frames outside rxode2 instead.  What those
  frames held (like a large `theta`) is now freed when they return, instead of
  staying in memory until later calls pushed them out of the search list.

- `rigeom()` and `ripois()` returned 0 for every subject, because model code
  called them through a pointer typed to return `int` while they return
  `double`; they now return their draws.

- Function pointers between rxode2 and compiled models now match the
  functions they call (`__assignFuns`, user-defined functions and
  `simeta()`/`simeps()`), so solving is no longer flagged by UBSAN's
  `-fsanitize=function` (#1420).

- The model parser now keeps its own copies of the model md5 and
  matrix-exponential code, which the code generator reads in a later
  call; it used to hold pointers into R strings that could be garbage
  collected in between (the model prefix global is copied too, so it
  never dangles).  Generated C symbols are now keyed by the parsed md5
  handed to the code generator, and its unused `timeId` argument was
  dropped (#1421).

- `rxFun()` of a function whose body has no braces (like
  `function(x) x + 1`) translated each part of the expression as its own
  statement, so the C function returned `1` and its derivative was 0.

- A covariate column named `value` or `dose` is now passed through
  when the data has an `amt` column.  Without `amt`, `evid`, `mdv` or
  `method` columns it is read as the `amt` alias and now stops with an
  informative error instead of turning every record into a dose (#1386).

- A column named exactly `cmt` is now used as the compartment even when
  the data also carries another compartment spelling (like an unused
  `CMT`, `YTYPE`, `state` or `var` column); those used to stop with
  "can only specify either 'cmt', 'ytype', 'state' or 'var'" (#1410).

- `linToOde()` of a `linCmt() ~ ...` endpoint named the translated
  prediction `rxLinCmt`, which rxode2 reads back as a `linCmt()` model,
  so the ODE model failed with "'depot', 'central' are required for
  linCmt() but defined in ODE too".  The prediction is now named
  `rxLinCmtOde`.

- `linToOde()` of a model with `linCmt()` and other ODEs now keeps the
  compartment numbers of the `linCmt()` model (depot and central first),
  so data using compartment numbers dose the same compartments.

- `linToOde()` now translates `linCmt()` that is part of an expression
  (like `cp <- 1e6 * linCmt()`, or inside an ODE); before, the model was
  returned with `linCmt()` unchanged.

- `linToOde()` now translates a `linCmt(ka, cl, v) ~ ...` endpoint with
  arguments, and writes the ODEs once when several endpoints use the
  same `linCmt()` (like `linCmt() ~ add(a) | phase1` and
  `linCmt() ~ add(b) | phase2`), which before ran past the translated
  linear compartment calls.  The prediction of a `linCmt() ~` endpoint
  gets a name the model does not already use.

- A model with a numeric residual error like `cp ~ add(3)` can now be piped
  and rebuilt from its own function; the generated fixed parameter was
  added a second time and the model then failed to parse.

- `linMod()` no longer drops the model's between subject variability: the
  `iniDf` it returned kept the thetas twice and no etas, so an eta like
  `eta.cl` became a covariate and lost its mu-reference.

- Piping a line that calls a ui user function whose parser form differs
  from what is written (like `model(p <- plogis(tp + eta.p))`) no longer
  fails with a syntax error.

- With `options(rxode2.verbose.pipe = FALSE)`, promoting a covariate to a
  parameter with `ini()` (like `ini(covwt = 0.5)`) now removes it from
  `$covariates` and re-runs the mu-reference analysis, so the model is the
  same as with the default verbose setting; only the messages depended on it.

- Promoting a covariate to a between subject variability with `ini()` (like
  `ini(etav ~ 0.1)`) now re-runs the mu-reference analysis, so the new eta is
  in `$eta` and mu-referenced as in a model written with it from the start.

- A model echoed after a syntax error that is only found once the whole
  model is parsed (like an undeclared `bolus()` argument) no longer drops
  its first character (`/dt(depot)` instead of `d/dt(depot)`).

- A model whose ui user function requests the model variables (like
  `linModM()`) now restores the ui parsing state after it is built.

- A model subtracting a negated term (`a - -b`) or adding a positive one
  (`a + +b`) now compiles; the generated C code read the two signs as the
  `--`/`++` operator.  `a - Inf` also compiles now instead of generating
  `aR_NegInf` (#1399).

- A `mixest` or `mixunif` data column can now be combined with other
  covariates; previously any other covariate made `etTrans()` fail with
  "mixest is time-varying but must be constant within an individual" or an
  out-of-bounds error, depending on the column order.

- `rxSymInvCholCreate()` can treat a positive-definite Omega whose
  off-diagonal zeros do not split it into contiguous blocks as fully
  parameterized instead of erroring with "theta has to have N elements"; such
  zeros are not zeros of the Cholesky factor, so they become free parameters
  (#1365).  It is off unless a callback registered with
  `.rxSymInvBlockZeroFreeCallback()` asks for it: the released nlmixr2est
  infers its own omega parameter positions from the zero pattern of the matrix
  it passes in, so accepting that matrix rather than its filled replacement
  makes `est="vae"` stop with a position-count mismatch.  It becomes
  unconditional once a nlmixr2est that does not infer positions that way is
  released.

- A solve with exactly one observation now simulates its residual error;
  previously the one-row draw was discarded and each `eps` came back as a fixed
  element of the `sigma` covariance matrix, regardless of the seed (#1364).
- `splitInfusion()`, `splitInfusionBolus()` and `splitBolusInfusion()` are
  now kept in the simulation model of a model with a residual-error
  endpoint; before, only `splitBolus()` was carried over, so solving such a
  model silently skipped the dose split (#1381).

- Second derivatives of registered functions now convert.  A multi-variable
  `Derivative(f(...), v1, v2)` -- what symengine emits during a second-order
  sensitivity expansion -- aborted with "'Derivative' conversion only takes one
  function and one argument" unless every intermediate derivative happened to
  be a bare registered call, which most are not.  Four defects contributed: the
  multi-variable loop searched the previous derivative's operands for the next
  variable instead of differentiating the expression; `digamma` and `trigamma`
  were missing from the arity table although registered derivatives emit them,
  so they were rejected as "requires 0 arguments (supplied 1)"; symengine's
  tuple-form simultaneous `Subs(..., (a, b), (e1, e2))` is not parsable R and
  failed before the converter saw it; and the `xi` renaming was not idempotent,
  producing `rxrx_xi_1` when text made a second pass, which leaked into the
  generated model as a free parameter.

- A second derivative through `linCmtB()` is refused again rather than
  falling through to a numeric difference.  `linCmtB()` is itself the
  first-order parameter sensitivity of the solved form, which carries no
  second-order state sensitivity, so the difference is not the second
  derivative of the prediction.  Returning one made nlmixr2est's
  `.foceiAddHdEta2()` succeed where it is meant to fail, so a `fast=TRUE`
  FOCEi fit of a `linCmt()` model built an inner Hessian with a fabricated
  curvature term instead of falling back to finite differences; an
  `ll()` + `linCmt()` fit converged to -22.4 rather than 118.5.  Second
  derivatives that do not involve `linCmtB()` still convert.

  The failure was silent further up: a model needing these had no analytic
  second-order sensitivities, so the FOCEi-family analytic outer gradient fell
  back to finite differences without saying so.

- The Boost special functions no longer promote `double` to `long double`
  internally.  The promotion is Boost's default and costs several times the
  runtime for accuracy the surrounding solve cannot use.


- Simulations no longer depend on the number of threads.  With `rxSetSeed()`
  in force the seed sequence advanced by the thread count, the eta draws made
  before an ODE solve and `rxRmvn(ncores=)` split their normal draws by
  thread, and in-model draws such as `rxnorm()` continued each thread's stream
  across subjects.  Parameter draws now give the single-threaded result at any
  `cores`/`ncores`; in-model draws are seeded per subject, so their values
  change from earlier versions (#1376).

- Fixed installation with clang/LLVM OpenMP (CRAN
  `r-devel-linux-x86_64-debian-clang` and `r-devel-linux-x86_64-fedora-clang`).
  `R_NO_REMAP` is now defined on the compile command line
  (`-DR_NO_REMAP` in `src/Makevars.in`), which is the only way to have it in
  effect before any R header is included, as "Writing R Extensions" requires.
  Without it R's `match` macro expanded inside the `declare variant match(...)`
  pragma in LLVM's `omp.h` and the compile failed.  CRAN released 5.1.7.1 as
  an interim fix for the same problem; see that version below.

- `rxSolve()` of a function-style (`ini()`/`model()`) model no longer
  converts its ODEs to `linCmt()` unless asked.  `rxSolve.rxUi()` still
  defaulted to `useLinCmt=TRUE` and ignored `options(rxode2.useLinCmt=)`; it
  now uses a `useLinCmt` set in the model's meta block, else the option
  (default `FALSE`), like every other model type (#1389).

- `rxProgress()` and `rxProgressStop()` now give an error for a zero-length
  argument such as `rxProgress(NULL)` instead of crashing R, and
  `rxProgressAbort()` falls back to its default message when `error` is empty
  (#1377).

- `rxSolve(omegaSeparation="tnpri")` no longer draws the omega entries the
  `thetaMat` gives no variance from the `dfSub` inverse Wishart; they stay at
  their estimates, as documented.  `sigmaSeparation="tnpri"` likewise ignores
  `dfObs`.  The "thetaMat has too many items" message now says when an
  ignored column could be drawn with `"tnpri"` (#1388).

- Parsing a model (`rxModelVars()`, `rxode2()`, `rxNorm()`) no longer takes
  time quadratic in the number of `;`-terminated statements; a 1600-state
  chain went from about 19 s to 0.2 s.  A lone `;` is now a statement only as
  an empty `if`/`while` body; semicolons elsewhere parse as before (#1398).

- Unloading rxode2 now releases the call frames it keeps for finding user
  defined functions before its final `gc()`, so what they hold is freed
  while rxode2 is still loaded; before, it stayed in memory after
  `unloadNamespace("rxode2")` (#1408).

- Two fixed-rate infusions into the same compartment at the same rate are now
  paired with their own stop records when they overlap.  `dose()` reported the
  wrong amount (60 instead of 100 for a 100 mg infusion with a 50 mg one nested
  inside it), the dosing records of `addDosing = TRUE` output carried the same
  wrong amount, and with `f()` each infusion's duration was scaled from the
  other's stop time, so the solved amounts were wrong too.  `etTrans()` now
  records the start/stop pairing (the `rxInfPair` attribute) for the subjects
  where the solver could not recover it, so its output changed for those
  subjects only; the `etTrans()` golden snapshots were updated for the 48
  `nmtest` cases that gain the attribute, which are otherwise unchanged.  An
  infusion start written with a classic internal `evid` and no stop record of
  its own is now reported as having no duration instead of borrowing the stop of
  another infusion at the same rate (#1348).
- A prior spec from `rxPriorBuildSpec()` (which nlmixr2est fits with priors
  keep) is now freed by R with its external pointer instead of by a finalizer
  in rxode2's DLL, so freeing it after `unloadNamespace("rxode2")` no longer
  crashes R where the DLL is actually unloaded, as on Windows (#1406).

- The environment used to look up R user functions is now set only for the
  length of the rxode2 call that sets it (`rxode2()`, `rxSolve()`, `$` on a
  ui, `rxToSE()`, ...).  It used to be the first caller of the session, whose
  frame was then never freed and whose same-named function a later model
  could use instead of its own.  A model now also finds its user function
  when an earlier model used a different one (#1409).

# rxode2 5.1.7.1

Published on CRAN by Prof Brian Ripley on 2026-09-29, not released from this
repository.

- Prof Brian Ripley fixed the rxode2 build so that rxode2, and the packages
  that depend on it, would install on the r-devel clang flavours again.
  `src/rxomp.h` undefines R's `match` macro when R's headers have already been
  included, before `omp.h` is reached, where it otherwise expanded inside
  LLVM's `#pragma omp begin declare variant match(...)`.  With thanks.

  The source is kept in this repository on the `cran-5.1.7.1` branch, tagged
  `v5.1.7.1`; upstream it is
  `cran/rxode2@435808f390db2092b31364075e43e4881d9cb9a9`.  rxode2 5.1.8
  addresses the same problem differently, by defining `R_NO_REMAP` on the
  compile command line.

# rxode2 5.1.7

## New features
- `rxUiEtaDistAnchors()` reports which model variable holds each argument of a
  declared distribution.  `rxEtaDistExpand()` hoists every family argument onto
  its own line, `rxEdA.<eta>.<role>`, so the compiled model computes them per
  observation; this says where those values land, so an estimator can read them
  from the solve instead of evaluating the same argument expressions again in
  its own code.  `NA` marks an argument the family emits no line for.  Pass the
  declarations for an EXPANDED model: `rxEtaDistExpand()` removes `etaDist` from
  the `iniDf`, so they cannot be read back off the expanded ui.

- The mu-reference scan now tells the two declared-distribution routes apart
  when a covariate appears in a `dist()` argument.  A covariate written into a
  `rxEdA.<eta>.<role>` anchor reads locally like `theta + coefficient*covariate`
  and was claimed as a mu2 covariate on both routes.  That is right on the cdf
  route, where the decoder reads the anchor and it is genuinely in the
  observation path, and wrong on the direct route, where the anchor feeds the
  prior alone.  Measured on a subject-constant covariate arm with a true
  coefficient of 0.75 from a start of 0.35: the cdf route needs the claim
  (0.5526 with it, 0.1841 without), and the direct route needs it skipped
  (0.7441).

- The declared-distribution expansion now hoists each family argument onto its
  own named line, `rxEdA.<eta>.<role>`, and the decoder refers to that name:

  ```
  rxEdA.eta.cl.shape <- 1/exp(lclrv)
  rxEdA.eta.cl.rate  <- 1/(exp(lclrv) * exp(lclm))
  eta.cl <- gammapInv(rxEdA.eta.cl.shape, phiU(rxN.eta.cl))/(rxEdA.eta.cl.rate)
  ```

  The line is keyed by lotri's ROLE rather than the family's argument name, so
  `scale` means the same thing across families and is a usable group key.  The
  point is that a covariate on a declaration's rate becomes a term added to one
  named line -- an ordinary edit every downstream consumer already handles --
  instead of a substitution buried inside a quantile call.

  Both spellings of `dist()` emit the same anchors (the `model({})` form carries
  them through the user-function `before` hook), so the two remain
  byte-identical, and only arguments the family's quantile template actually
  uses get an anchor -- a normal-based family collapses to its latent and never
  references some of its arguments.

  Fits are unchanged: this is a refactor of the generated model text.  Measured
  on a declared-gamma covariate model, the estimates and objective function
  value match the pre-anchor run to every printed digit.

  `rxEtaDistMuRef()` knows about the new prefix.  Its scan for generated lines
  was `^rx[NTLSUuc][.]`, so without this a declaration parameter that had moved
  onto an anchor came out silently non-mu-referenced -- the same failure its own
  comment warns about for `rxT.`.


- `rxEtaDistMuRef()` mu-references the parameters of a declared random-effect
  distribution.  `rxEtaDistExpand()` writes them as bare thetas inside an
  inverse-CDF call, so none of them is in `theta + eta` form and none of them
  is mu-referenced -- the case `saem` and the FOCEi family handle worst.  This
  carries each of them (and the copula correlation) on its own random effect
  with a small FIXED variance, which is the structure NONMEM gets from
  `MU_5 = THETA(5)` with `$OMEGA (0.0 FIXED)`.

  The helper variance must not be ~0, which is where the NONMEM idiom stops
  porting: nlmixr2's mu-theta M-step is weighted by `omega^-1`, so a ~0
  variance pins the parameter at its `ini()` value while still reporting it as
  estimated.  Values below 1e-6 are refused with that explanation.

  The result is a *different* model -- the helper variance is real
  between-subject variability -- so it is a way to travel, not a way to
  finish; use it as stage one and refit the intended model from its
  estimates.

- Random effects can now be declared non-Gaussian.  `lotri`'s `dist()`
  line says what a random effect's distribution is, and
  `rxEtaDistExpand()` turns it into an ordinary model:

```r
ini({
  lclm  <- log(5)
  lclrv <- log(0.09)
  dist(eta.cl) ~ dgamma(shape=1/exp(lclrv), rate=1/(exp(lclrv)*exp(lclm)))
})
model({
  cl <- eta.cl   # a gamma distributed clearance
  ...
})
```

  No variance is written for a declared random effect -- the declaration
  fixes its marginal and the latent scale is standard normal, so `dist()`
  implies `~ 1`.  A block is written out only for a correlation between
  two declared random effects.

  The technique is Bauer's (NONMEM 7.5.1): keep the latent random effect
  standard normal and change the CDF -- `z ~ N(0, 1)`, `u = phiU(z)`,
  `eta = Q(u)` -- with correlation induced on the latent scale as a
  Gaussian copula.  The expansion happens on the UI, so `rxSolve()`
  simulates from the declared distribution with no special case of its
  own, and it rewrites the declared correlation block into unconstrained
  `rxCor.*` thetas plus a fixed identity omega, which is a form every
  downstream estimation method already handles.

- New model functions for the inverse CDFs this needs: `phiU()` (the
  normal CDF bounded away from 0 and 1, so a quantile cannot return an
  infinity), `ibeta()`/`ibetaDer()`/`ibetaInv()` (`pbeta`/`dbeta`/`qbeta`)
  and `studentTCdf()`/`studentTDen()`/`studentTInv()`.

- The event table and the runtime dose-pushing statements (`evid_()`,
  `bolus()`, `infuse()`, `infuseDur()`, `replace()`, `multiply()`,
  `phantom()`, `reset()`) now share one implementation of the NONMEM event
  semantics, so the same regimen written either way produces the same
  internal records.  A test drives both over the same events and compares
  them record for record, so the two can no longer drift apart.

## Bug fixes
- A model's declared-distribution expansion is now derived once rather than on
  every solve.  `rxSolve()` asks `rxEtaDistExpand()` whether the model declares
  a distribution, and for a solve-ready object answering that meant rebuilding
  the ui -- re-parsing a model that had already been parsed -- and, for a model
  that does declare one, building a NEW expanded model each time.  Models live
  in the ODE model pool, so that re-set up the problem on every call instead of
  reusing the one already set up.  The expansion is a pure function of the
  model, so the result is now cached on the object under the model md5
  `rxModelVars()` already carries; a changed model is re-derived rather than
  answered from a stale memo.  Measured on a three-eta `linCmt()` model that
  declares nothing: repeat calls 0.0331 s to 0.00010 s, and `rxSolve()` of
  twenty subjects 0.0781 s to 0.0398 s.

- Solving a model no longer re-emits the warnings its parse already gave.
  `rxSolve()` asks `rxEtaDistExpand()` whether the model declares a
  distribution, and on a solve-ready object that lookup had to rebuild the ui,
  re-parsing the model and repeating every parse-time diagnostic.  A model with
  no declaration at all could warn from inside `rxSolve()`.

- `gammap()`'s derivative with respect to its shape argument, and every
  derivative of `gammapInv()`/`gammaqInv()`, are now in the derivative
  table.  They were absent, and a missing rule does not error: rxode2's
  symbolic differentiation silently substituted a one sided finite
  difference instead.  Any model using an inverse incomplete gamma was
  therefore differentiated numerically without saying so -- worst exactly
  in the tails, where the inverse CDF is steepest.  The new
  `gammapDera()`, `ibetaDera()`, `ibetaDerb()` and `studentTCdfDnu()`
  supply the shape derivatives that have no elementary closed form.

- The DENSITIES now differentiate too: `gammapDer()`, `ibetaDer()` and
  `studentTDen()` have derivative rules, in closed form.  This is the
  second derivative of an inverse-CDF chain -- `d(q)/d(p)` is one over the
  density at the quantile, so anything needing a second derivative of that
  (a Laplace inner Hessian, an analytic outer gradient) has to
  differentiate the density in turn.  Without a rule that silently became
  a one sided finite difference taken *of* a function that is itself a
  finite difference.  Any model using `gammapDer()` was affected, not only
  a declared random effect distribution.

### Event translation

- A steady-state dose into a compartment with a modeled `alag()` pushed
  from inside a model now expands the way the event table expands it, so
  the two spellings of the regimen agree.  A steady-state dose has to be
  solved unlagged while the dose the subject receives is lagged, and only
  the event table split the record into that pair; the pushed form solved
  to something else (in the reported case the two differed by 9.05, and now
  agree to 9e-07) (#1349).

- `addl` no longer repeats a pushed observation, "other" (`evid=2`) or
  reset (`evid=3`) record.  A pushed `evid_(t, 3, ..., addl = 2)` reset the
  system three times; the event table warns and ignores `addl` for those
  records, and the push path now does the same.

- A pushed phantom dose (`evid=7`) keeps a modeled rate or duration instead
  of silently becoming a bolus, and a pushed `evid=2` record naming a
  compartment turns that compartment back on -- both matching what the same
  row does in the event table.

- `evid_()` now accepts a negative compartment, by name or number
  (`evid_(t, 2, 0, -depot, 0, 0, 0, 0)`), to turn that compartment off --
  the same signal the event table takes from a negative `CMT` column.

- A steady-state constant infusion (`ss=1`, `ii=0`, `amt=0`) written as a
  hand-encoded classic internal `evid` (>= 100) carrying a duration now
  errors in the event table too.  The runtime push path already refused it
  (#1350); the event table accepted it and steady-stated the compartment to
  zero.

- A split bolus now splits every record a dose translates to rather than
  only the first, which a lagged steady-state bolus needs.

- A steady-state constant infusion (`ss=1`, `ii=0`, `amt=0`) pushed from
  inside a model with a duration -- modeled (`rate=-2`, e.g. via `evid_()`),
  fixed (`infuseDur()`), or a hand-encoded classic internal `evid` (>= 100)
  -- now errors instead of silently steady-stating the compartment to zero.
  That combination never had a usable rate (a constant infusion never turns
  off, so there is nothing for the duration to measure), and the event-table
  path already refused it; the runtime push path did not check for it
  (#1350).

- Piping an omega block into a model with ten or more etas no longer
  permutes the etas that were not piped over.  They were renumbered with
  `factor(paste(neta1))`, which sorts the numbers as TEXT -- "10" before
  "2" -- so the survivors came back in an arbitrary order.  That splits a
  correlated block across the matrix, and it can renumber a repeated
  (`same()`) block ahead of the block it repeats, which has no
  representation at all since the linkage is a relative offset backwards
  (`$omega` then errored with "must refer to an earlier parameter").

- `rxRename()` now follows a repeated (`same()`) block's marker to the new
  name.  The block a repetition mirrors is recorded BY NAME in the
  `condition` column -- which is what lets the marker survive renumbering
  -- so a rename has to be followed too; left alone it pointed at a name
  that no longer existed and `$omega` refused to assemble ("refers to
  '<old>', which is not in this block").

- Nested (inter-occasion) simulation gave every random effect the wrong
  variance whenever a level carried more than one parameter.  The omega
  a level draws from is laid out occasion-major, with the parameters
  inside each stamp, but the expansion indexed it parameter-major, so
  the two were transposed: with `lotri(a ~ 0.01, b ~ 1, cc ~ 100) | occ`
  every parameter in occasion 1 drew variance 0.01, every one in
  occasion 2 drew 1, and every one in occasion 3 drew 100.  A single
  parameter per level is unaffected, which is why this went unnoticed.
  Any covariance specified within an occasion was likewise placed
  between occasions of one parameter rather than between the parameters
  of one occasion (#1345).

## New features

- Correlated inter-occasion variability is now supported.  A `| occ`
  block may carry off-diagonal elements, and they are simulated at the
  level they were declared at.  `assertRxUiIovNoCor()` no longer reads a
  repeated (`same()`) block as a separate level of variability.

- `rxSymInvCholCreate()` gains a `same=` argument.  Blocks that repeat an
  earlier one -- NONMEM's `$OMEGA BLOCK(n) SAME`, written `same()` in a
  `lotri`/`ini` block -- share that block's parameters rather than being
  estimated separately.  For a block diagonal omega whose blocks are
  identical the derivative with respect to a shared parameter is just
  the block diagonal sum of each copy's contribution, so this needs no
  change to the C++ inner problem.

- `$omegaSameMap` reports, for each eta, which earlier eta it repeats,
  which is what `rxSymInvCholCreate(same=)` takes.
- The same model variable can now be used by more than one residual-error
  endpoint, as long as each endpoint is named, as in
  `cp ~ add(add.sd1) | phase1` and `cp ~ add(add.sd2) | phase2`.  rxode2 gives
  each of those endpoints its own hidden alias (`rx.cp.phase1`,
  `rx.cp.phase2`, recorded in `$endpointAlias`) when the simulation or
  estimation model is assembled, so they get separate residual parameters,
  separate simulated residuals and separate `ar()` state, while the
  `model({})` block still prints, extracts and pipes as it was written.
  Previously this needed hand-written aliases (`cp.phase1 <- cp`, ...) and
  otherwise failed to solve with "The simulated residual errors do not match
  the model specification".  Two endpoints on the same `linCmt()` are
  supported the same way.

- Model piping selects one of several endpoints by its condition, as in
  `model(cp ~ prop(prop.sd) | phase2)`, and drops one with
  `model(-phase2)`.  Piping an endpoint that shares its variable without
  naming a condition now says which conditions are available instead of
  reporting the lhs as duplicated.

- Two endpoints that share a condition (`cp ~ add(a)` written twice) now give
  a clear error at parse time asking for a `| <name>`, rather than failing
  later with a confusing message about the additive standard deviation.

- `linCmt()` models can now report a PER-COMPARTMENT dose-time sensitivity.
  `linCmtB(which1 = -3)` differentiates with respect to one delay shared by
  every dose feeding the linear system, so a regimen that doses a lagged
  depot alongside an unlagged central -- the paired IV/oral design
  bioavailability is routinely estimated from -- had to be refused.  Two new
  modes read a per-origin decomposition of the linCmt() amounts instead:
  `which1 = -9` is the derivative with respect to a delay on one
  compartment's doses alone, and `which1 = -10` returns the amounts that
  arrived through one compartment, which chain-rules to bioavailability as
  `A^(q)/F_q`.  `which2` packs the origin compartment and the wanted output
  (`q*8 + out`, `out = 7` for the reported concentration).  Both match
  central finite differences across one to three compartments, IV and oral,
  bolus, infusion and steady-state bolus regimens, including models that lag
  their linCmt() compartments differently.  The decomposition is maintained
  only for a model that declares a modeled `alag()`/`f()` on a `linCmt()`
  compartment (nlmixr2/rxode2#1119).

- `linCmt()`'s sensitivity state now belongs to the INDIVIDUAL rather than to
  whichever thread happens to be running it.  The theta-keyed window of
  hoisted closed-form constants and the last-row value memo are the two
  pieces whose value across calls is the whole point of having them, and
  holding them per thread meant both had to be keyed on the subject id and
  were discarded whenever another individual landed on the same slot.  They
  now live in the solving structure for the individual, allocated on first
  touch inside the solve and released with the subject alongside the delay
  history and the rate history; the subject-id keys are gone, and a solve
  being independent of how subjects were handed to threads is now structural
  rather than something the transition-matrix path has to restart per subject
  to enforce.  Pure scratch -- the Eigen work matrices and the kernel object
  -- deliberately stays per thread, since it is overwritten on every call and
  a per-individual copy would be memory holding nothing.  Results are bitwise
  identical, including across thread counts.  Measured on an idle machine by
  alternating two cleanly built installations, a FOCEi fit runs 1.15x (two
  compartment) to 1.19x (one compartment) faster at an identical objective
  and an identical evaluation count.  A plain `rxSolve()` shows almost
  nothing, and that is the expected shape: every subject of one solve shares
  a theta, so the window was already valid as a thread walked from subject to
  subject -- only a fit, where each individual carries its own random
  effects, has anything here to recover.

- The `linCmt()` per-row path no longer allocates.  `getVc()`, `adjustF()`
  and `getJacCp()` took a `const Eigen::Matrix&` while every caller passes an
  `Eigen::Map` over the parameter buffer, so each call materialized a
  heap-allocated vector and copied into it; they take an `Eigen::Ref` now,
  which binds the map directly.  `adjustF()` is on the value path, so that
  temporary was being built for every row, every output and every inner pass
  of a fit.

- New internal `rxSetIdLvlFactors()` C callable lets a host package (e.g.
  nlmixr2est during `focei`/`saem` estimation) populate the global subject-id
  factor table directly, so aggregated solver warnings can be attributed to the
  real subject id even when the data passed to `rxSolve_()` is not a classed
  `rxEtTran` table.  It takes a character vector of ids, coerces an
  integer/real/logical one, and clears the levels for any other type.  When the
  id still cannot be resolved, the aggregated-warning flush prints the 1-based
  internal solve index (e.g. `internal #1`) instead of a bare `Unknown`; a
  subject whose id is literally `Unknown` is still printed as itself.  In a
  multiple-simulation solve the subjects past the first simulation are labelled
  by subject and simulation (e.g. `2 (sim 2)`) rather than falling back.
- `rxIndLinExpStats()` reports the per-thread matrix-exponential cache used
  by `matExp()`/`method="indLin"` solving: `computed`, `reused`, `noSlot`
  (exponentials taken by a thread with no cache slot of its own, so the pool
  was never sized or is narrower than the thread team) and `slots`.  The same
  computed/reused counts already rode out of an `rxSolve()` as
  `$counts$dadt`/`$counts$jac`, but an estimation package drives the solver
  directly and never builds that data frame, so from inside a fit the cache
  was unobservable.  The counters survive the pool free that runs at the start
  of the next solve, so a measurement can span the solves a fit is made of.
  Measured with the accessor on an optimized build, the cache it reports is
  worth 1.60x on a `matExp()` FOCEi fit (93.8% of the exponentials reused) and
  1.15x on a 200-subject `matExp()` solve; `RXODE2_INDLIN_NO_EXP_CACHE=1` is
  the A/B switch, and `bench/indlin_expcache_ab.R` is the harness.

- A `linCmt()` sensitivity row's state-transition matrix and its parameter
  derivatives are now assembled from their CLOSED FORM in the constants the
  theta-keyed window already holds -- the eigenvalues and spectral
  matrices, `ka`, and each of their tangents -- rather than by probing the
  kernel with unit-basis prior states.  The probe needs one kernel
  evaluation per direction per column, so it could only pay for itself on
  an interval that demonstrably recurs, and it had to exclude rate-bearing
  rows; the closed form costs about one kernel evaluation altogether, so it
  is assembled for any interval -- irregular designs, first occurrences and
  infusions included -- and cached where the interval repeats, which is
  where the reuse is worth more than any build.  This is the same exact
  closed form summed in a different order (the matrix assembled, then
  applied), the order the transition-matrix path already shipped, so it can
  differ from the row-by-row order in the last few digits: measured against
  the row tail the disagreement is a few units in the last place, and
  against reverse mode it is the same spread the row tail itself has.
  Where the probe engages -- and its entries are exact by construction --
  the two matrices agree to 1e-14.
  Measured on an optimized build against the previous default, the
  closed-form route is never meaningfully slower and is up to 2.2x faster
  on the designs the probe could not serve.  Which designs those are is
  the whole of it: where the sampling is regular the probe already served
  nearly every row and nothing changes, and the gain is on schedules whose
  intervals do not repeat.  It carries into a fit -- a 40 subject by 100
  observation two compartment oral FOCEi fit runs 1.37x faster on an
  irregular schedule (53.4s to 38.9s) and unchanged on a uniform one, with
  the objective function identical to 1e-11.  The probe-built route stays
  available as `linCmtSensPhi=1`, and `FALSE` still evaluates row by row
  in the order earlier versions used.  `linCmtSeqStats()` reports the rows
  served as `phiAnalyticRows`.

- The `linCmt()` sensitivity delta memo now keeps serving a row's own
  repeat executions after its give-up guard has disarmed.  The guard stops
  the window building exponentials for gaps that never recur, which is what
  a schedule with no repeated interval produces; but one row is looked up
  several times under one set of parameters -- once per `linCmtB()` call
  the model generates, and again on every inner re-walk of a fit -- and
  disarming was discarding those repeats too, so an irregular design
  rebuilt the exponentials, and with `linCmtSensPhi=2` reassembled the
  transition matrix, once per EXECUTION rather than once per row.  A slot
  outside the round-robin now holds the current row's gap while the guard
  is disarmed; it is never read as evidence that an interval recurs, so the
  guard's reading of the design and the probe-built route's engage rule are
  unchanged.  Results are bitwise identical either way (the memo is exact
  caching, tested with it forced on and off).  Measured on a 40 subject by
  100 observation two compartment oral FOCEi fit, an irregular sampling
  schedule runs 1.14x faster and a uniform one is unchanged, which brings
  the cost of an irregular schedule relative to a uniform one from 1.31x to
  1.08x.  `linCmtSeqStats()` reports the builds served this way as
  `expSolo`.

- `linCmtSensType="ADm"` differentiates the `linCmt()` closed form with
  every requested direction carried through a SINGLE forward-mode pass,
  where `"AD"` repeats the whole evaluation once per direction with one
  tangent each.  The solution itself -- each exponential, each division of
  the depot transfer, the eigen-decomposition -- is therefore evaluated
  once per row rather than once per direction.  Results match `"AD"`: the
  multi-direction scalar reproduces the operation order of every
  forward-mode rule it replaces, and carries the same Eigen cost traits so
  the small matrix products unroll the same way (validated over 1/2/3
  compartments x IV/oral x every `trans` x every steady-state form x
  infusion x every requested-direction mask).  On the amortized row path
  that is bitwise on every platform tested.  The two are different template
  instantiations, though, so a compiler may contract a multiply-add into an
  FMA in one and not the other; through the full evaluator that is what
  clang on arm64 does, and there the two agree to round-off rather than to
  the bit.  Unlike the amortized
  ordinary-row path this also shares the work on steady-state rows, which
  have no constants/tail factorization and so were paying a full evaluation
  per direction.  `linCmtSeqStats()` reports the rows served as `dualRows`.

- Model parsing is no longer superlinear in model size.  `statement` in the
  `dparser` grammar could derive the empty string (its last alternative was a
  bare `end_statement`, which is `(';')*`), so `statement_list : (statement)+`
  admitted any number of empty statements at every position.  `dparser`
  resolved that ambiguity by greediness, re-walking the whole accumulated parse
  tree at each position, and every parse in the package paid for it --
  `rxode2()`, `rxNorm()`, `rxModelVars()`, `rxS()` and `rxOptExpr()` alike.
  Requiring a semicolon in that alternative makes the grammar unambiguous.  On
  a 301-line model `rxNorm()` drops from 3.18s to 0.07s and `rxOptExpr()` from
  5.61s to 0.43s; per-line parse cost, which grew tenfold between a 25-line and
  a 301-line model, is now flat.  Model text that is only whitespace and
  comments is now treated as a blank model, as an empty string always was.

  One degenerate form is no longer accepted as a consequence: an `if` or
  `while` with no body at all and no braces (`if (a > 1)`, `while (a > 1)`,
  `if (a > 1) else b <- 1`).  These used to parse because a statement could be
  empty, which is the ambiguity being removed -- an empty body makes
  `if (a > 1) b <- 1` ambiguous, since `b <- 1` could be the body or the next
  statement, so the old behavior cannot be kept alongside the fix.  Write an
  empty body as `{}` or `;` (`if (a > 1) {}`), both of which parse as before.
  Bodies that only look empty, such as a block holding nothing but a comment,
  are unaffected.  R rejects all three of these too, so the grammar now agrees
  with R where it used to be more permissive, and they are reported as an
  ordinary model syntax error naming what to write instead rather than as a
  bare parser error.

- The common-subexpression search in `rxOptExpr()` runs in C.  It counted
  subexpressions in a named R list and looked them up with `[[text]]`, a linear
  scan, so the search was quadratic in the number of distinct subexpressions --
  which on a second-order sensitivity model is enormous.  A new dparser grammar
  (`inst/rxCse.g`) and C pass (`src/rxCse.c`) count into a hash instead, one
  statement at a time across threads, and the counts are merged by the earliest
  position each subexpression was seen so the result does not depend on the
  thread count.  On a 286-line second-order model the search drops from ~143s
  to ~1.5s.  Output is byte-identical; anything the C pass will not reproduce
  exactly -- an unsupported left-hand side, `past()`, a numeric literal it
  cannot render the way `as.character()` would -- makes it decline so the R
  implementation runs.  Set `options(rxode2.optExprC = FALSE)` to force the R
  implementation.

- `rxOptExpr()` decides whether to chunk on the model's SIZE rather than its
  line count.  Chunking amortizes the parse, and parse cost tracks characters,
  so a model with many short lines was being chunked when chunking made it
  slower.  The threshold is `options(rxode2.optExprChunkChars = )`, default
  512 KB; `chunkLines=` still caps the chunk size and `chunkLines = 0` still
  forces a single whole-model pass.  A model between 40 lines and the size
  threshold is now optimized whole, so it gets better sharing and no
  `rx_expr_c<i>_` temporaries.

- `options(rxode2.compile.O=)` now reaches the compiler.  The level was written
  into the generated model's `PKG_CFLAGS`, and `R CMD SHLIB` puts `PKG_CFLAGS`
  ahead of R's own `CFLAGS` in `ALL_CFLAGS`, so R's `-O2` came last and won --
  the option had no effect and every model was built at `-O2` whatever it was
  set to.  The level is now applied through a temporary user Makevars for the
  duration of the build, so the documented default (`-O3`) is what models are
  actually compiled at.  Only the `-O` is changed; R's other flags, and any
  `CFLAGS` the user sets in their own Makevars, are left alone.

- `rxNorm()` parses a model once rather than twice.  With no condition set it
  asked `rxCondition()` whether one was, and `rxCondition()`'s lookup key is a
  digest of the normalized model -- so the model was normalized to build the
  key, the text discarded, and then normalized again to be returned.  It is now
  normalized once and the same text used for both.  `rxOptExpr()` also dropped
  an unused `rxModelVars()` call, so one `rxOptExpr()` now parses once instead
  of three times.  On a 301-line model `rxNorm()` drops a further 0.074s ->
  0.039s and `rxOptExpr()` 0.43s -> 0.34s.

- Symbolic derivative setup (`rxS()`, `.rxJacobian()`, `.rxSens()`, and so the
  `nlmixr2est` model builds that use them) is 4-5x faster.  The cost was never
  `symengine` itself -- `symengine::D()` is under 1% of the total -- but the R
  text translation around it: `rxFromSE()` re-parsed every `symengine` string
  with R's `parse()`, emitted through nested `paste0()` and a nine-deep `sub()`
  regex chain, and saved and restored the whole `options()` list on every leaf.
  Two changes address it.  The `.rxSEcnt` constant renderings are now computed
  once when the package is built instead of by `eval(parse())` on each numeric
  leaf.  A new `dparser` grammar (`inst/seFromSE.g`) and C emitter
  (`src/seFromSE.c`) then translate `symengine` output directly; expressions
  the emitter does not reproduce exactly fall back to the R walker, so output
  is unchanged.  `.rxSens()` on a fifteen-state model drops from 1.27s to
  0.19s.  Set `options(rxode2.symengineC = FALSE)` to force the R walker.
  The `symengine` expressions of a jacobian or sensitivity build are now
  translated as one batch rather than one call per line, and the batch is
  spread across threads once it is large enough to pay for them.

- `linCmtSensType="auto"` stays forward-mode AD (`"AD"`).  An intermediate
  development version made reverse-mode AD (`"ADr"`) the default on the
  strength of timings that had been taken through `devtools::load_all()`,
  which compiles at `-O0`; on an optimized build forward mode is at least as
  fast as reverse for every number of requested sensitivity directions on
  every configuration, and reverse is 2-4x slower on a three compartment
  oral model, because its per-row tape build costs more than the extra
  forward passes.  `"auto"` therefore resolves to `"AD"` on every solve
  path (`rxSolve()`, threaded solves, `ind_solve()` and
  `linCmtModelDouble()`), and `"ADr"` remains an explicit option.

- Reverse-mode AD (`linCmtSensType="ADr"`) now solves across threads: the
  Stan tape is per thread under `STAN_THREADS`, so it is no longer forced
  onto one core.  Results match forward mode to round-off.

- The `linCmt()` forward-mode sensitivity evaluation is amortized across
  rows: the theta-only constants of the closed form (the elimination
  constant or the 2/3-compartment eigen-decomposition, and ka) and their
  derivatives are taken once per theta-keyed window, and each ordinary row
  costs one allocation-free forward pass per requested direction through
  the dt-dependent tail of the solution (steady-state rows and the
  finite-difference families keep the full evaluator).  Together with the
  removal of per-row heap allocation from the sensitivity hot path this
  makes the sequential sensitivity solve 1.6x (two-compartment) to 2.1x
  (three-compartment) faster on an optimized build, with results identical
  to round-off.  `linCmtSeqStats()` reports the window refills and how
  many rows took the amortized tail.  The per-subject hybrid strategy this
  window machinery was first built for (`rxSolve(linCmtSensStrategy=)` and
  the `linCmtHybrid*` thresholds, introduced on this development branch and
  never released) was measured to win nowhere once the sequential path
  itself was amortized, and has been removed.

- A last-row value memo removes the repeated work of the generated model
  executing the same `linCmtB()` value call many times per row (measured:
  about fifteen executions per row -- five full computations and ten
  restores).  A repeat with an identical key returns the cached value with
  the Jacobian left standing for the sensitivity reads; sentinel calls and
  model reshapes invalidate the memo.  Measured on an optimized build this
  makes the sequential sensitivity solve a further 1.5x (two-compartment)
  to 2.3x (three-compartment, sparse) faster; results are identical.
  `linCmtSeqStats()` now also reports the value-execution classes and the
  memo hits.

- A thin value path consolidates the two per-row visits a fit makes to a
  pure `linCmtB()` row (the solver's state fill and the left-hand-side
  walk): a value re-execution of an already-solved row now returns the
  saved amounts and concentration scaling only, skipping the sensitivity
  setup, the rate cache, the Jacobian restore and the concentration
  gradient recompute.  The Jacobian is restored lazily if a sentinel or
  read call for that row follows, so carry models are unaffected (tested
  against reverse mode).  `linCmtSeqStats()` reports the served
  executions as `valueLite`; in a FOCEi posthoc evaluation the
  left-hand-side walk is served entirely by this path.

- A delta-keyed memo caches the tail's dt-dependent exponentials (and
  their derivative in every requested direction) per distinct row gap
  under the theta window, so designs with repeated observation spacing
  evaluate their sensitivity rows without recomputing any exponential --
  a uniform sampling schedule needs one exponential build per window and
  every other row is multiply-only.  The memo is exact caching (bitwise
  identical results, tested), sized at four gaps from measured designs,
  and can be disabled with `RX_LINCMT_DELTA_MEMO=off`; a design with no
  gap reuse stops building speculatively after eight consecutive misses so
  it pays essentially nothing; a stretch whose gap repeats the previous row's --
  what a regular sampling schedule produces and an irregular one does not
  -- re-arms it, so an irregular stretch no longer disables the memo for
  the regular rows that follow it under the same parameters.
  `linCmtSeqStats()` reports the builds and hits.

- Where a `linCmt()` sensitivity row's interval repeats -- as it does under
  regular sampling, and across the dosing intervals of a repeated regimen
  -- that interval's state-transition matrix is now assembled once and the
  later rows of the same width propagate through it, instead of evaluating
  the closed form again in every requested direction.  Measured at 1.1 to
  1.6 times faster on those designs, most at three compartments and many
  directions.  The matrix is built only when a *different* row is seen to
  share an interval width -- the one thing that shows the interval really
  does recur in the design -- so a design whose intervals never repeat
  builds none and is unaffected, in a fit as in a single solve.  (A row
  re-queried while a fit's inner problem re-walks a subject is the same
  interval asked about twice, not a recurrence, and does not count.)  Each
  subject starts from a blank interval state, so a solve is unchanged by
  the number of threads it runs on.  Rate-bearing rows of an infusion and
  steady-state rows keep the previous route.

  This is the same exact closed-form solution evaluated in a different
  order: the interval's matrix is summed first and then applied, where the
  previous route accumulated the same products as it went.  Floating-point
  addition is not associative, so the two can differ in the last few digits
  -- neither is an approximation of the other and neither is the more
  correct.  Measured over every compartment count, parameterization,
  regimen and direction mask, the largest disagreement was a few units in
  the last place of the values involved (against an independently
  integrated reference the new order was in fact the closer of the two
  slightly more often).  `rxSolve(linCmtSensPhi=FALSE)` restores the
  previous order for anyone who needs to reproduce earlier results digit
  for digit; `linCmtSeqStats()` reports how many matrices were built and
  how many rows used one.

- `linCmtB()` derivatives are now emitted as direct reads of the
  sensitivity state columns: the parser registers a derivative slot when
  a `rx__sens_<cmt>_BY_<slot>` state is referenced as a bare symbol, and
  the derivative table writes the concentration gradient as arithmetic
  over those states (matching the internal per-`trans` scaling exactly,
  so results are bitwise identical; a `trans` without a covered scaling
  keeps the call form).  A FOCEi inner model drops from about eleven
  `linCmtB()` executions per row to the single value call.  The measured
  effect is modest (the read calls already short-circuited cheaply):
  about 1.0-1.1x on the sensitivity solve and 1.04x on a dense FOCEi
  fit, with the identical objective.

- `rxPriorLogDensity(ui, theta, omega)` evaluates a model's `ini({})` priors
  as a Bayesian penalty at the current parameter values -- the value and
  gradient kernel an estimation method's objective function needs, as
  opposed to `rxSolve()`'s use of the same priors to simulate study-level
  variability around the initial estimate. Supports `dnorm()`/`stdNormal()`,
  `dcauchy()` (bounds-truncated using the parameter's own `lower`/`upper`),
  the joint theta+omega `multiNormal()` block, and `invWishart()` degrees of
  freedom on an omega block, with three methods: `"general"` (a textbook
  Bayesian log density), `"nwpri"` (NONMEM's own `$PRIOR NWPRI` omega
  parameterization, NONMEM7 Technical Guide eq. 1.157/1.159/1.170, which is
  not the same density as the textbook one), and `"tnpri"` (the assumption
  Monolix's Bayesian estimation and NONMEM's own estimation make -- all
  estimated parameters, including omega, are jointly normal; an `om.<eta>`
  member is on the same raw omega scale as `"general"`, since neither
  Monolix nor NONMEM place the prior on a Cholesky factor). Neither
  `"nwpri"` nor `"tnpri"` has a Cauchy analogue (nlmixr2/nlmixr2est#929).

  The value/gradient math itself (`rxPriorLogDensityEval()`) is pure C++
  with no R/Rcpp call of any kind, added to rxode2's C function-pointer
  table (`inst/include/rxode2prior.h`) so a downstream package's own C++
  objective function can call it directly from inside an OpenMP-parallel
  region -- `rxPriorLogDensity()` is a thin R convenience wrapper over it.
  `rxPriorBuildSpec(ui, method)` builds the reusable spec the evaluator
  needs (an R-only, one-time, main-thread step).

  `rxPriorOmegaToCholOmegaInvGrad(omega, gradOmega)` chain-rules a
  raw-omega-scale gradient (from `rxPriorLogDensity()`, or from anywhere
  else) into the equivalent gradient with respect to the upper-triangular
  free elements of `chol(Omega^-1)` -- the parameterization FOCEI's own
  `op_focei.cholOmegaInv` varies internally (`nlmixr2est/src/inner.cpp`).
  A method that estimates omega directly (SAEM) does not need this
  conversion. Like the density kernel itself, the underlying
  `rxPriorOmegaToCholOmegaInvGrad()` C++ function is pure, with no R/Rcpp
  call, and is exposed through the same function-pointer table.

- `rxPriorLogDensity()`/`rxPriorBuildSpec()` now evaluate a marginal
  `dnorm()`/`dcauchy()` prior placed directly on ONE omega covariance
  (off-diagonal) element, not just a diagonal (variance) one --
  `prior(eta.cl, eta.v) ~ dnorm(0, 0.1)` in a model whose `eta.cl`/`eta.v`
  covary. This is distinct from a whole-block distribution
  (`invWishart()`/`multiNormal()`), which still requires naming the
  model's entire connected block; a marginal prior only needs its two
  names to covary with each other, so it also works on a two-name subset
  of a larger correlated block. Previously refused outright with "a prior
  on an off-diagonal omega element is not supported" -- unreachable
  through real `ini()` syntax until lotri's own `prior(a, b) ~ dnorm(...)`
  parsing was relaxed to allow it (see lotri's own NEWS). `rxSolve(...,
  usePrior=TRUE)`'s simulation path does not yet support this (it draws a
  deviation added to the model's own initial estimate, which this needs
  its own machinery for) and gives a clear error rather than the
  confusing one this would otherwise have produced.

- `rxSetActiveParLoader()` / `rxClearActiveParLoader()` activate a registered
  parameter loader for solves that do not go through `rxSolve.rxUi()` -- an
  estimation method's internal solves, for example.  Previously the only way in
  was to `.Call()` rxode2's compiled entry points by name from another package,
  which is not a supported interface (and `R CMD check` flags it).

- `rxRegisterUiAssembled()` / `rxRemoveUiAssembled()` register a hook called
  with a freshly assembled `rxUi` **before** it is compressed.  This is the
  point at which a package can attach parse-time state to a model: a
  user-defined function (`rxUdfUi()`) can only return code, and once the ui is
  compressed `rxUiDecompress()` yields a fresh environment on every call, so an
  in-place assignment made any later is invisible to the caller.  The hook
  receives the ui environment and may assign into it; pair that with `sticky` so
  the slot survives piping and `saveRDS()`.

- A parameter carried in `rxForcedPars()` now counts as **supplied** when solve
  parameters are resolved.  Previously the forced values were written after
  resolution had already rejected the solve, so a parameter that existed only as
  a forced parameter failed with "the following parameter(s) are required for
  solving" and needed a placeholder data column purely to get past the check.
  This lets a model own parameters that never appear in the data.

- A solve-time ui preparation hook registered with `rxRegisterUiPrep()` may now
  take `(ui, solveModel)` rather than only `(ui)`.  `solveModel` is the model
  whose parameter order the `gpars` layout actually uses, which a hook that
  resolves parameter positions by name needs.  Existing one-argument hooks are
  unaffected.
- `rxSolve()` simulates parameter uncertainty from the prior distributions
  the model's `ini({})` block specifies, which is what NONMEM does with
  `$PRIOR NWPRI` and `$PRIOR TNPRI`.  Writing a prior in the `ini({})`
  block needs `lotri` 1.0.5 or newer; with an older `lotri` the block
  cannot express one and prior simulation simply does not engage.
  `omegaSeparation="tnpri"` below works with any `lotri`.  A model that carries priors uses them
  whenever variability is simulated, so `rxSolve(model, ev, nStud=100)` is
  all that is needed.

  Each omega block is drawn from an inverse Wishart with **its own**
  degrees of freedom (`prior(eta.cl, eta.v) ~ invWishart(20)`), which the
  single `dfSub` argument cannot express; a block with no prior is left at
  its point estimate.  A normal prior on a population parameter
  (`tka ~ 0.01`) gives the `thetaMat`, and a block may name omega elements
  as well (`tcl + om.eta.cl ~ c(...)`) for one joint variance over the
  thetas and the omega values.

  A prior mean has to be what the model already says the entry is, since
  the draw is added to that value; a prior centered elsewhere is an error
  rather than a simulation that quietly differs from the model.

  Because a jointly drawn omega is not guaranteed positive definite, such a
  draw is retried up to `priorPdRetry` times (10 by default); if none is,
  the nearest positive definite matrix of the kept draws is used with a
  warning, since the projection is biased toward singularity.

  `usePrior=FALSE` ignores the priors.  Priors take precedence over a
  `thetaMat`/`dfSub` carried in the model's `meta` block, with a warning;
  one given at the call site wins over the priors instead.  Chunked solves
  (#1252) are a clear error rather than a solve that silently drops the
  prior.

  Nested/occasion models are supported (#1253): each prior's degrees of
  freedom go on the nesting level holding its block, and a level with no
  prior stays at its estimate.  Because a level is drawn as a whole, a
  prior covering only part of a level is an error -- drawing it would
  redraw the rest of the level and correlate blocks the model declared
  independent.

- `rxSolve(omegaSeparation="tnpri")` (and `sigmaSeparation="tnpri"`) draws
  the omega/sigma entries carried in a `thetaMat` jointly with the thetas,
  rather than redrawing their correlations with a separation strategy.
  This is the general form of the `TNPRI` above, for a `thetaMat` that did
  not come from an `ini({})` block prior.

  A covariance step already gives one: `nonmem2rx` emits a `thetaMat` with
  columns like `IIVCL, omega1.2, IIVV1, ...` and a nlmixr2 fit's `$cov`
  uses `om.<eta>`/`cov.<eta1>.<eta2>`.  Both spellings are recognized, as
  are the sigma equivalents.  Until now the off-diagonal entries were
  dropped as "too many items" and the correlations were redrawn from LKJ,
  discarding what the covariance step measured; drawing them jointly also
  keeps the covariance *between* a theta and an omega entry, which no
  separation strategy can carry.

  It is opt-in because an eta-named `thetaMat` column already means that
  eta's variance under the existing strategy, so the same column cannot
  silently change meaning.  `omega` has to be a matrix, since the draws
  are added to it.

- `rxUiPriors()` returns the priors a model specifies, with the parameter
  name, the prior, its `neta1`/`neta2` (`NA` for a population parameter) and
  the parameter's `lower`/`upper` bounds.  The predicates
  `testRxUiPriors()`, `testRxUiNormalPriors()`, `testRxUiOmegaDf()` and
  `testRxUiOmegaNormalPriors()` report what kind of priors are present, so a
  method that *implements* priors can branch instead of asserting.
  `testRxUiOmegaDf()` and `testRxUiOmegaNormalPriors()` are mutually
  exclusive, since an omega prior is either degrees of freedom (`NWPRI`) or
  a normal prior (`TNPRI`) and lotri rejects a model that gives both.

- `assertRxUiNoOmegaDf()` and `assertRxUiNoOmegaNormalPriors()` reject the
  omega prior forms a method cannot use, the `NWPRI` and `TNPRI` ones
  respectively.

- `assertRxUiNoPriors()` and `assertRxUiNormalPriors()` let an estimation
  method declare which prior distributions it can use.  A prior specified in
  the `ini({})` block must never be silently ignored -- that would make the
  fit do something other than what the model says -- so a method that cannot
  use priors calls `assertRxUiNoPriors()` and one that only handles normal
  priors calls `assertRxUiNormalPriors()`.  Both are no-ops when the
  installed `lotri` has no prior support, since then there are no priors to
  reject.

- `rxSolve(zeroVarParamHandle=)` says what happens when `params` supplies a
  value for an omega/sigma item whose variance is zero (say
  `eta.base ~ fix(0)`).  Such an item is dropped from the matrix that is
  simulated from and given to the model as a literal zero instead, which
  discards the supplied value: `"warn"` (the default) does that and says so,
  `"ignore"` does it silently, and `"keep"` uses the supplied value.

- `rxSolve(safeLog=2)` floors `log(0)` at `log(.Machine$double.eps)` the way
  `safeLog=TRUE` does, but treats a **negative** argument as a domain error and
  returns `NaN`.  `safeLog=TRUE` (the default) and `safeLog=FALSE` are
  unchanged.  This is for a hand-written likelihood taking `log()` of a
  parameter that must stay positive: under `safeLog=TRUE` an invalid negative
  value returns a large finite number, which `-log(sigma)` turns into a reward
  of roughly `+36` per observation instead of a rejection.

- A function that produces models can now name them.  `rxModelName()` is an
  `s3` generic dispatched on the name of the function that was called, so a
  `rxModelName.readModelDb()` method names every model
  `rxode2(readModelDb("PK_1cmt"))` builds (here, `"PK_1cmt"`) instead of
  leaving it named after the text of the call.  The method is given the call
  and its (unevaluated) arguments, matched to the argument names of the
  function being called; a call with no method keeps the default name.

- `rxModelVars(m)$indLin$wIndLin` now reports the states whose
  `indLin(<state>) <- <expr>` forcing references a compartment, rather than
  always being empty.  It is worked out by replaying the parsed assignments and
  forcings in source order, so hand-written `matExp()` models are covered as
  well as converted ones, and a forcing that reaches a compartment only through
  an assigned variable (`cp <- central/20`) counts too; a forcing built only
  from parameters or covariates (e.g. `indLin(Gc) <- Gprod`) stays unflagged, as
  does one whose variables were reassigned to something state free before it
  reads them.  A forcing inside an `if`/`while` may not run, so it adds to what
  the forcings before it established rather than replacing them.  In a model
  that also has a `linCmt()`, every forcing is flagged: a solved concentration
  moves within the step, so such a forcing cannot be treated as constant over
  the interval the way a locf covariate can.  The entries are the 0-indexed
  positions in `$state`, named with those states.

- `rxModelNameLhs()` registers the name an assignment is making, for
  assignment operators like `nlmixr2save`'s `:=` (`fit := nlmixr2(...)`).  It
  names the model when the model expression itself names nothing -- an
  anonymous model function, or a call with no `rxModelName()` method -- so the
  model is built with that name rather than none.  `rxModelNameFromExpr()`
  exposes the whole naming sequence for packages that capture a model
  expression with `substitute()`.

- `rxMemoryEstimate()` now accounts for what `method="indLin"` allocates, as
  two new components: `indLinExpCache` (the per-thread matrix-exponential
  cache) and `indLinWork` (the per-thread solver scratch).  Both depend on
  which driver the model runs -- a pure `matExp()` model holds one rate matrix,
  while true inductive linearization iterates and carries a Jacobian, `P(h)`
  and its inverse as well -- and both scale with `cores` rather than with
  subjects, so `rxSolve()` reaches the same out-of-memory decision for
  `method="indLin"` that it already reached for every other solver, and
  `rxSolveChunked()` sizes its chunks without charging per-thread buffers to
  each subject.

- `rxSolve(method="indLin")` now solves subjects in parallel and honors
  `cores`.  Inductive linearization was held to a single core because it was
  listed with the Fortran COMMON-block solvers (`lsoda`, `lsode`, `bdf`); it is
  not one of them, and its matrix-exponential and scheme caches were already
  per thread.  It now goes through the same thread-safety switch as
  `liblsoda`, so a model whose functions are not thread safe still drops to one
  core with the usual warning.  The answer, and the `rxIndLinSteps()` step
  counts, are unchanged from the single-core solve.

- Solve-time hooks let a package change what a solve sees from outside the
  model text.  `rxForcedPars(ui) <- c(cl = 1.2)` sets parameter values that
  override `params`/data and the initial estimates on every solve; they are
  stored on the ui (hidden from the printed model, registered `sticky`), so
  they survive piping and travel into a `nlmixr2` fit built from that model,
  which keeps a fit carrying externally-owned values (e.g. trained weights)
  self-contained.  For a block that is computed rather than fixed, a package
  registers a C **par-loader** (`rxRegisterParLoader()`) that runs once per
  solve, single-threaded, after the global parameter matrix is laid out and
  before integration; `rxInjectedPars()` reports what it changed, and those
  values are saved on the solved object so re-solving reproduces them in a
  session where the injecting package's buffer is gone.  A loader registered
  with `rxRegisterParLoaderNamed("<pkg>:<fn>")` runs *only* for a model that
  flags that name with `rxParLoader(ui) <- "<pkg>:<fn>"`, so an injector cannot
  reach an unrelated model; an unnamed loader keeps running on every solve.
  `rxRegisterDydtForce()` adds a term to a state derivative at the end of the
  generated model's RHS, so it is integrated like any other -- it runs inside
  the parallel per-subject solve, so such a callback must be thread safe and
  must check `neq[0]` before writing a `dydt` slot.  `rxRegisterUiPrep(name,
  fn)` calls `fn(ui)` at the start of every ui solve, before parameters are
  loaded, so a package can rebuild C-side state that a saved-and-reloaded ui no
  longer has; resolve positions by name rather than a stored index, and keep it
  cheap and a no-op for models it does not own, since it runs on every ui
  solve.  A failing prep hook is downgraded to a warning.  Pair each
  registration with `rxRemoveParLoader()` / `rxRemoveDydtForce()` /
  `rxRemoveUiPrep()` in `.onUnload()`.  See the [solve-time hooks
  article](https://nlmixr2.github.io/rxode2/articles/rxode2-solve-hooks.html).

- Building a symengine environment with `rxS()` no longer rebuilds its function
  symbols on every call (#1283).  The opaque symbols it loads (`linCmtA()`,
  `delay()`, `lag()`, the derivative helpers, ...) were made by splicing each
  name into a fresh function body, so R created -- and byte-compiled -- about
  250 new closures per call.  They now share one body, are built when the
  package itself is built, and are reused by every symengine environment; a user
  function registered at run time with `rxFun()` or `rxD()` is built the same
  way on first use.  This removes a fixed per-call cost for every consumer that
  loads models into symengine repeatedly, such as an nlmixr2 fit; the saving is
  largest for small models and in a `pkgload::load_all()` session, where the
  discarded closures were byte-compiled again on each call.

- Translating a model no longer grows process memory without bound (#1289).
  Three leaks, none of them visible to `gc()`, `rxUnloadAll()` or `rxClean()`,
  and all of them paid again every time an already-translated model was
  translated again:

  - `.rxModelVarsCharacter()` derived the parse prefix from `tempfile()`, so it
    differed on every call.  `rxTrans.character()` is memoised and memoise keys
    on its arguments, so each call missed the cache *and* added an entry to it
    -- about 0.4 MB per `rxModelVars()`/`rxNorm()` call.  The prefix is now
    derived from the model, which is the only thing it has to distinguish.
    Translating also leaves the parsed model in the C parser's state, which the
    code generator reads, so the two callers that translate *for* that state
    (rather than for the returned model variables) now ask for a real
    translation -- otherwise a cache hit left the parser holding some other
    model and `rxDelete()` followed by `$compile()` could not regenerate its
    code.

  - `reset()` (src/tran.c) allocated `tb.lho` beside `tb.lh`, but `parseFree()`
    freed only `tb.lh`, leaking `MXSYM * sizeof(int)` (~200 KB) per parse.

  - `.udfAddToSearch()` appended the calling environment to a list that was
    never pruned, pinning a call frame per `$` on a `rxUi`, per `rxSolve()` and
    per `rxode2()`; its index also had to mint a new name per environment, and
    R interns names for the life of the session.  The list is now bounded by
    `options(rxode2.udfSearchLimit = )` (default 20, oldest forgotten first)
    and membership is tested by identity.

  Repeating the reprex from the issue -- 500 `rxNorm()` calls on one model --
  grew process memory by ~190 MB before and does not measurably grow it now.

- `ind_solve()` now solves the subject it is asked for, whatever order the
  solve loop is in (nlmixr2/nlmixr2est#1020).  Its `cid` argument is a subject
  id -- `ind_solve()` itself indexes `rx->subjects[cid]` with it -- but most of
  the per-individual drivers it dispatches to mapped it through `rx->ordId`
  first, i.e. read it as a position in the run-time-ordered solve sequence.
  The two readings agree only while `rx->ordId` is the identity, and
  `sortIds()` deliberately reorders subjects most-expensive-first once there
  are at least `throttle` times more threads than subjects.  From then on an
  external per-individual driver -- such as nlmixr2est's FOCEi, which solves
  one subject at a time through `ind_solve()` -- had its subject id
  reinterpreted as a position, so the wrong individual was integrated while the
  caller attributed the result to the subject it asked for.  A fit's objective
  function and estimates therefore depended on the solve order, and since that
  order comes from wall-clock timing, the same fit on the same data could give
  different answers from run to run.  Every driver now reads the argument as a
  subject id and the position -> id mapping happens in the `par_*()` loops that
  walk positions, so the load-balancing order is unchanged and `rxSolve()`
  results are unaffected.

- `method="lsoda"`, `"lsode"`, `"bdf"` and `"indLin"` now draw the same random
  numbers for a subject as every other solver does.  Each `par_*()` loop seeds
  the per-subject stream immediately before solving that subject; these four
  seeded `seed0 + solveid - 1` where the others seed `seed0 + id`, so a model
  containing `rxnorm()` or similar gave a different simulation under `lsoda`
  than under `liblsoda` from the same `seed=`, and the first subject was seeded
  outside the block `setRxSeedFinal()` reserves, which could repeat a seed used
  by an earlier solve.  Simulated values from these four methods therefore
  change; the other methods are unaffected.

- Solving twice in one session with an explicit `seed=` no longer re-uses seeds
  the first solve already spent.  Each `par_*()` loop claims a block of
  per-subject seeds with `getRxSeed1(cores)` but consumes one per subject, so
  it has to close the block with `setRxSeedFinal(seed0 + nsolve)`; 97 solvers
  never did, leaving the global seed advanced by `cores` rather than by
  `nsolve`.  `par_cvodesadj()` additionally never called `setSeedEng1()` at
  all, so its subjects inherited whatever stream happened to be current
  instead of a per-subject one.  Simulated values from the affected methods
  change.

- A `matExp()` sensitivity system is now exponentiated as `k` independent
  blocks rather than as one `n(1+k)` square.  `rxSensMatExp()` emits a rate
  matrix that is block lower triangular with the same diagonal block `A` in
  every block row, so its exponential is `k` Frechet blocks of size `2n`
  sharing one `exp(A*dt)`.  The structure is read off the operand -- the
  emitted diagonal blocks are assignments of the same constant, so they agree
  bitwise -- and the `output` accumulator and any infusion or forcing columns
  are carried along with it, so the assembled answer is the same matrix in a
  different summation order and agrees with the one it replaces to 1e-15.  The
  split is taken only where it is cheaper than the exponential it replaces,
  and never changes which solver path a model takes.
  Measured on an optimized build, 40 subjects with distinct parameters over an
  irregular 100 point schedule, single thread: on the exponential path the
  solve is 1.0x to 4.1x faster, growing with the number of sensitivity
  parameters and with the compartment count (1.5x at two compartments with
  three parameters, 2.1x at three compartments with four, 4.1x at three
  compartments with seven).  Models that still reach the iterative path are
  unchanged (1.03x), since the exponentials are a small share of their time.
  `RXODE2_INDLIN_NO_BLOCK_EXP=1` forces the split off, and `rxIndLinSteps()`
  reports how many exponentials took it as `blockExp`.

- A prior distribution can now be set by piping, not only written in the
  `ini({})` block (#1254):

```r
mod |> ini(prior(tka) ~ dnorm(0, 10))
mod |> ini(prior(eta.cl, eta.v) ~ invWishart(4))
```

  Piping a prior replaces whatever was on that parameter, the way piping a
  label or an estimate does.  The line is validated by `lotri` in the
  context of the real parameters rather than by a second implementation
  here, so a piped prior is checked exactly like one written in the block.

  Note the normal prior shorthand keeps its piping meaning: `mod |>
  ini(tka ~ 4)` still changes the initial estimate, as it always has.  Use
  the explicit `prior()` form to set a prior by piping.

## Bug fixes

- `sortIds()`'s run-time solve ordering is reachable again.  The throttle is
  documented (and was originally written) to SUPPRESS the sort when
  `nsubject * throttle <= nthreads`; a refactor flattened the
  suppress-branch into the sort-branch without negating the comparison, so
  the sort was taken only when threads outnumbered subjects -- the one
  regime the throttle exists to exclude.  At the default throttle of 2 a
  131-subject fit needed 262 cores before it would reorder anything, so
  `rx->ordId` stayed the identity on any ordinary machine and the ordering
  was dead code.  The comparison is now `nall * throttle > cores`,
  evaluated in 64 bits because `throttle` is user-settable and the product
  overflows 32.  `.rxSortIdsWanted()` exposes the gate so the direction is
  asserted by a test rather than by a comment.

- `sortIds()` now sorts in C++ instead of calling back into R's
  `.order1()`.  The sort runs once per solve pass of an estimation, so
  with the gate reachable again the `data.table` round trip (~300us for a
  few hundred subjects, ~1s per fit) cost more than the ordering it
  computes saves: correcting the gate alone measured ~8% SLOWER on a
  131-subject SAEM fit on 4 threads, and correcting it with the C++ sort
  measured ~4% faster.  Sorting in C++ also removes a latent truncation:
  with `forderForceBase(TRUE)`, or with `data.table` absent, `.order1()`
  drops `NA`s and returned fewer than `nall` positions, which left the
  tail of `rx->ordId` holding stale entries.

  On that fit the ~4% is not the load balancing the sort is named for.
  Sorting by ascending cost, and a permutation carrying no cost
  information at all, are just as fast; a rotation, which reorders
  without scattering, is not.  What pays is that the subjects a thread
  team works on concurrently stop being neighbours in `rx->subjects`.
  Scheduling the same identity order in coarser chunks does not
  reproduce it, so it is not simple adjacent-subject false sharing --
  the per-subject slices of the `gsolve` slab are worth a look on their
  own.  The cost ordering itself is worth at most ~0.5% here, which is
  the whole makespan `schedule(dynamic,1)` leaves on the table at ~98
  subjects per thread.

### Compilation

- The Fortran sources are no longer compiled with a C-only diagnostic flag on
  check configurations whose `FFLAGS` carries one.  `flang` accepts `-Wall` but
  reports it unusable once per Fortran file, which `R CMD check` collects as a
  significant installation warning.  The flag comes from the configuration
  rather than from rxode2, which sets no `PKG_FFLAGS`, so `configure` drops it
  from the Fortran compile line only when the Fortran compiler is `flang` and
  `flang` itself reports it unusable.  Every other toolchain, `gfortran`
  included, compiles exactly as before.

- `getSolvingOptionsInd()` now walks the subject array at the stride it was
  allocated with rather than at its own translation unit's
  `sizeof(rx_solving_options_ind)`.  `src/rx2api.c` is the package's ABI
  surface and is compiled separately from the code that owns the array, and R's
  default make rules track no header dependencies, so an object file whose own
  source did not change is linked in unchanged after a change to the struct.
  The two views then differed by exactly the appended bytes and every subject
  but the first was read from the wrong address -- silent heap corruption for
  any caller that walks subjects, reported downstream as an absurd allocation
  size or a segfault (nlmixr2/nlmixr2est#1039).  Fields keep their offsets by
  the append-only convention the struct already documents, so the stride was
  the whole of the disagreement.

- The per-thread `linCmtB()` object is a tagged struct rather than an anonymous
  one named by its typedef, which is what recent clang warns about
  (`-Wnon-c-typedef-for-linkage`) since its members are C++ (Eigen matrices, a
  Stan object).  The warning was the macOS `R CMD check` failure.

- A model that fails to build now shows the compiler's own error lines (and
  only those -- warnings and progress chatter are dropped, and the list is
  capped by `options(rxode2.compileErrLines=)`), followed by how to get the
  rest (`rxode2::rxLastCompile("stderr")` for the full compiler output,
  `rxode2::rxLastCompile("c")` for the generated C code).  The
  Rtools/C-compiler advice is only given when the failure actually looks like
  a toolchain problem: a diagnostic naming a source file and line is about the
  code that was compiled, so the message says the generated C code is at fault
  and points at the issue tracker, while a driver, linker or loader that fails
  without reaching the source still gets the setup advice.  Previously every
  failure blamed the toolchain, which sent users off validating Rtools when
  the compiler had already named the generated-code defect (#1197).

- A model that compiles but will not load reports what the loader said rather
  than the loader's error replacing the diagnosis, and a build failure found
  without recompiling (the model's dll was already present) no longer errors
  with `could not find function ".badBuild"` or reports a previous model's
  compiler output.

- Re-compiling a `linCmt()` model from its own `rxModelVars()` no longer
  fails with `implicit declaration of function 'linCmt'`.  Whether to expand
  `linCmt()` was read from a parser global that only an actual parse
  refreshes, and `rxGetModel()` returns model variables it is handed without
  re-parsing them, so the expansion was skipped -- or run on a model that had
  no `linCmt()` -- depending on what happened to be parsed last.  The model
  itself is asked now, so `rxode2(rxModelVars(ui))` builds and the result no
  longer depends on build order (#1227).

- `rxLastCompile()` now prints its section rules -- `cli::rule()` was called
  but its result was never messaged -- and takes `what=` to choose which
  sections are messaged (`rxLastCompile("stderr")` for the compiler error
  alone).  The returned list is unchanged.

- The statement form of `ifelse()` -- `ifelse(cond, stmt, stmt)`, where each
  branch is a statement rather than a value -- now compiles anywhere in a model.
  Its handler appended `if (` to the code buffers without first clearing the
  preceding statement's text, so the generated C ran the two together
  (`kin=3if (t<2) {`) and only a model whose *first* statement was an `ifelse()`
  compiled.  The construct now emits and normalizes exactly like the equivalent
  `if (...) {...} else {...}`, so it round-trips through `rxNorm()` and
  translates for symengine derivatives (sensitivities, FOCEi) the same way
  (#1211).

- `rxCompile()` now re-parses the model it is handed whenever the parser's
  current model is a different one.  Code generation reads the parser's global
  model state, and the old guard only checked whether *some* model was loaded,
  so a re-compile requested while an unrelated model was parsed wrote that other
  model's C under this model's name and handed back its model variables.
  Building a model with `rxode2()` never hit this (it parses, then compiles
  immediately), but re-loading one whose `.so` is gone did -- as when a saved
  fit is restored in a new session, since its DLL lived in the original
  session's `tempdir()`.  Such a fit came back solving a different model, e.g. a
  restored SAEM fit failing with "The following parameter(s) are required for
  solving: eta.v, eta.cl".

- Event ("jump") sensitivities now compile when a dosing modifier (`dur()`,
  `f()`, `alag()`, ...) depends on more than one estimated parameter.  Each such
  parameter contributes its own assignment line to the same generated buffer,
  but the rewrite of nlmixr2's indexed `THETA[n]`/`ETA[n]` to the codegen locals
  `_THETA_n_`/`_ETA_n_` only collected the indices used by the *first* line, so
  an index appearing only in a later line survived as raw symengine array syntax
  and the model failed with "'ETA' undeclared".  This hit any model with, say, a
  food-effect duration built from two etas, whether or not the parameters were
  mu-referenced (#1196).

- Building a model no longer hangs forever on a lock left behind by an
  interrupted session, and two processes no longer build the same model at
  once.  `rxTempDir()` exports itself with `Sys.setenv()`, so every subprocess
  (a `testthat` parallel worker, for one) inherits ONE shared build directory
  -- but the build lock was acquired as `file.exists()` followed by `sink()`,
  a check-then-create pair that does not exclude, so two processes could both
  see no lock and both compile the same artifact into that directory.  The
  losing write surfaced as "error building model", "cannot open the
  connection" or "cannot change working directory", depending on which step
  it lost.  Separately, nothing ever removed a lock whose owner had been
  killed, and the wait for it was unbounded, so a single interrupted compile
  wedged that model for the life of the cache.  The lock is now taken with
  `dir.create()` -- the portable atomic test-and-set -- and the wait for
  another builder is bounded (`options(rxode2.buildLockTimeout=)`, 300s by
  default) before the abandoned lock is reclaimed.

### Mixture models

- A `mix()` model whose call has been expanded by symengine -- the form
  every estimation method's prediction model is built from -- is now still
  recognized as a mixture model.  The expansion emits one reserved
  `rx_mixsel_<k>_<n>_` selector per component, spelling out the component
  count the dropped `mix()` call carried, so `mixnum` reports it and a
  per-individual `mixest` supplied in the data or in `iCov` reaches the
  solve.  The total is spelled out rather than inferred from the largest
  selector present, because a component whose expression folds to zero --
  any sensitivity with respect to an eta only one component uses -- drops
  its selector out of the expression entirely.  Previously such a model parsed with no mixture at all: the
  `mixest` column was discarded, `ind->mixest` stayed 0, and every
  `mix()`-derived variable solved as 0 -- which silently corrupted the
  predictions in the fit table (nlmixr2/nlmixr2est#1041).

- `ind->mixest` is now set when the value is read from the data, not only
  inside `_mix()`.  A model that reads `mixest` without calling `mix()`
  never ran `_mix()`, so the supplied assignment never reached it.

- A `mixest` or `mixunif` column in `iCov` now splits a homogeneous event
  group when the model is a mixture model.  Subjects that share an event
  table are solved as one group, and the group was only split on iCov
  columns that are model parameters; `mixest` is a reserved variable, so the
  whole group took the first subject's component.

- `rx_mixsel_<k>_<n>_` is now a reserved variable name, like `mixest`,
  `mixnum` and `mixunif`.  A model cannot use it for anything else, and
  selectors that disagree with each other, or with a literal `mix()` in the
  same model, about the number of components are a syntax error.

- Note that the expansion drops the mixture PROBABILITIES along with the
  `mix()` call, so an expanded model can be told which component a subject
  belongs to (`mixest`) but cannot sample one from a supplied `mixunif`.
  Simulation from `mixunif` needs the `mix()` call itself, which every
  hand-written model keeps.

- An `iCov` column that a homogeneous solve group is split on no longer
  drops the subject when its value is `NA`.  The split key came from
  `interaction()`, which is `NA` for a row with any `NA`, and the `split()`
  it feeds discarded that row -- so the subject vanished from the solve
  output instead of being rejected.

### Model piping

- Model piping no longer promotes a reserved rxode2 variable to a population
  parameter.  Appending or prepending a line that used `t`, `time`, `tlast`,
  `newind`, `rxFlag`, one of the `M_` constants or `pi`/`NA`/`NaN`/`Inf`
  added it to the `ini({})` block, and the resulting model then failed to
  parse with "the following parameter(s) were in the ini block but not in the
  model block".  Reserved names are now retained as-is, and the list comes
  from the parser itself rather than a second copy in R.

- `rxRename()` now refuses to rename a parameter to a reserved rxode2
  variable.  `rxRename(t = tcl)`, `rxRename(lhs = tcl)` and
  `rxRename(cmt = tcl)` produced the same unparseable model, and
  `rxRename(pi = tcl)` or `rxRename(E = tcl)` produced a model that parsed but
  silently ignored the renamed parameter, since the name reads back as the
  constant.

- Piping a model's `ini()` into another model no longer silently leaves shared
  random effects behind.  Three cases dropped an eta with no error and no
  message, leaving the destination model on its own initial estimate: when the
  two models shared exactly *one* eta, when a shared eta was `fix()`ed (it came
  across unfixed), and when the source model had random effects at more than
  one level (`| occ`), which dropped every eta.

- `ini()` piping of a random effect now honors `unfix()` and a `| condition`.
  `mod |> ini(eta.ka ~ unfix(0.7))` changed the estimate but left the eta
  fixed; `mod |> ini(eta.occ ~ 0.2 | occ)` stopped with `incorrect number of
  dimensions`; and a correlated block, `mod |> ini(eta.a + eta.b ~ c(0.6, 0.01,
  0.3) | occ)`, stopped with `argument is of length zero`.

- A piped correlated block now records its covariance at the level of the etas
  it links rather than always at `id`, so a `| occ` block no longer lands split
  across two omegas.

- `ini()` piping now says when a piped `| condition` does not match the level
  the random effect already sits at.  Piping an estimate does not restructure
  the model, so the eta keeps its own level, which used to happen silently.

- A piped random effect keeps its label the way a piped population parameter
  always has; subsetting the omega used to drop the labels with the estimates.

- `ini()` piping no longer adds a covariance between two random effects that
  sit at different levels.  The resulting `$omega` could not be assembled at
  all, so the model stopped as soon as anything asked for it.

### Estimation / symengine translation

- A model variable named after one of symengine's constants (`e`, `I`,
  `Catalan`, `GoldenRatio` or `EulerGamma`) is no longer shadowed by that
  constant in the symbolic layer.  `rxS()` bound the constants into the model
  environment, so reading the name back gave the constant rather than the
  model variable and differentiating by it failed with "Input is not a
  SYMBOL"; the remaining `symengine::D()` call sites in the Jacobian, adjoint,
  delay-differential, event-sensitivity and mu-referencing code also passed
  the model-side name straight to symengine, which for the event-sensitivity
  code silently dropped the term instead of erroring.  A `matExp()`/`indLin()`
  model likewise emitted `k_p_q=exp(1)` for a rate constant that was the
  parameter `e`, `lag(e, 1)` lagged Euler's number, and a delay whose duration
  depended on `e` lost its breaking-point correction terms and then computed
  its jump amplitude from `M_E` (#1359).  `E` is the one exception: it is the
  symengine spelling of the model language's `M_E`, so the environment's `E`
  still means Euler's number and a model variable of that name is reached
  through its internal name instead.

- A model using the modulo operator `%%` can now be estimated.  `%%` was
  missing from the infix operator tables of the `if`/`else` rewriter
  (`rxPrune()`) and of `rxOptExpr()`, so both emitted it as the prefix call
  `%%(a, b)`, which is not parsable rxode2.  Since every nlmixr2 estimation
  method runs those two stages, a model that solved fine failed to fit with a
  syntax error -- blocking `%%` as the way to write a square-wave or circadian
  time-dependent parameter.  Operands that are not a plain name or number are
  parenthesized, as the grammar requires (#1229).

- `floor()`, `ceil()`, `round()`, `trunc()`, `sign()`, `fround()`, `fprec()` and
  `fsign()` can now be used with the nlmixr2 estimation methods.  They parsed
  and solved, but symengine's `Math` group generic has no method for them, so
  loading such a model raised `non-numeric argument to binary operator` and no
  estimation method could run it -- which ruled out `floor(time/24)`, the
  natural way to write a circadian or square-wave switch.  They are now loaded
  as opaque function symbols (like `rxMod()`) and are locally constant, so their
  derivative is 0 at every order.  `fsign(x, y)` transfers the sign of `y` onto
  `abs(x)`, so it gets a real derivative instead: `sign(x)*fsign(1, y)` in `x`
  and 0 in `y` (#1230).

- Every other parser-known function symengine has no method for now loads too,
  rather than silently corrupting the model.  This covers the special functions
  (`bessel_i()`, `bessel_j()`, `bessel_k()`, `bessel_y()`, `logspace_add()`,
  `logspace_sub()`, `fmax2()`, `fmin2()`, `gammaq()`, `gammapDer()`,
  `gammapInv()`, `gammapInva()`, `gammaqInv()`, `gammaqInva()`) and the
  derivative helpers rxode2 itself emits (`llikNormDmean()`, `dSELU()`,
  `d4GELU()`, `d2PReLU()`, `dSwish()`, ...).  The failed assignment used to be
  stored as the variable's value and written into the model as `<var>=.expr`,
  which failed later with no hint of where it came from -- or not at all, when
  nothing read the variable.  The set is now a deny list of the functions
  symengine differentiates itself, so a function added to the parser is loadable
  by default, and an assignment that still cannot be loaded says which variable
  and why instead of continuing.

- `ftrunc(x)` builds.  Its arity was recorded as two arguments while C's
  `Rf_ftrunc()` takes one, so `ftrunc(x)` was rejected by the parser and
  `ftrunc(x, digits)` failed to compile -- the function could not be used at
  all.

- `dSwish()` can be used with the estimation methods.  Its symengine expansion
  was missing a closing parenthesis, so the text could not be parsed back and
  the model failed to load.

- The parser no longer accepts a function it cannot generate compilable C for.
  `abs0()` and `polygamma()` exist only between `rxToSE()` and `rxFromSE()`
  (`abs0(x)` is written `abs(x)`/`fabs(x)`, and `polygamma(n, x)` is
  `psigamma(x, n)`), and `d2PReLU()` had no implementation anywhere -- `PReLU()`
  is piecewise linear, so its second `x` derivative is the literal 0
  `rxode2parseD()` already returns.  Writing any of the three built C with an
  undeclared function, which rxode2 reported as a code-generation bug and asked
  the user to file; they now fail at the model text with the usual unsupported
  function message.  Both symengine directions still convert them.

- The description of `fsign()` in `rxSyntaxFunctions` said `abs(x)*sign(y)`,
  which is wrong when `y` is 0: the function carries the sign of `y` onto
  `abs(x)` and treats 0 as positive, so it returns `abs(x)` there rather than 0.

- `rxDfdy()` (and `rxModelVars()$dfdy`) report an ETA derivative as
  `df(A)/dy(ETA[1])` instead of leaking the internal name
  `df(A)/dy(_ETA_1_)`.  Both `THETA[n]` and `ETA[n]` are translated back from
  their internal spellings for display, but the ETA translation was written
  into the buffer and then unconditionally overwritten, so only `THETA[n]`
  survived.

- A model comparing a string covariate against a literal (e.g. `cl <- exp(tcl
  + eta.cl + cllow * (LowID == "Yes"))`) no longer translates to an undefined
  parameter.  A character literal reaches symengine as the symbol
  `rxQ__<escaped>__rxQ`, and while the R translator decodes it back to a
  quoted string, the C translator added in 5.1.7 emitted the symbol verbatim
  -- so the generated model carried `LowID==rxQ__Yes__rxQ` and solving it
  failed with "the following parameter(s) are required for solving:
  rxQ__Yes__rxQ".  Only symengine's own underscore naming reached the C path
  (the bracket form declines and falls back to R), which is why it surfaced in
  the sensitivity models a `nlmixr2est` FOCEi fit builds rather than in a
  plain `rxode2()` call.  The C translator now decodes the literal, and hands
  the expression back to the R translator for any byte whose `deparse1()`
  spelling it cannot reproduce exactly.

- Symbolic translation now simplifies constant arithmetic instead of emitting
  it.  A fully constant expression folds to its value (`1/gamma(2)` is `1`, not
  `1/1`), extending the fold that was already applied to the right-hand operand
  of every binary operator, and the arithmetic identities are applied: `x/1`,
  `x*1`, `1*x`, `x+0`, `0+x` and `x-0` all reduce to `x`, the same identity as
  the `x^1` rule that was already there.  Only the right-hand operand is
  folded, so `0-x` and `1/x` are correctly left alone.  The named constants
  still win, so `pi*2` remains `M_2PI` rather than becoming `6.28...`.  This
  shows up most in generated sensitivity code, where differentiating leaves a
  great many `*1` and `+0` terms behind; the emitted values are unchanged.

### Event translation

- A steady-state dose into a compartment with a modeled `alag()` pushed
  from inside a model now expands the way the event table expands it, so
  the two spellings of the regimen agree.  A steady-state dose has to be
  solved unlagged while the dose the subject receives is lagged, and only
  the event table split the record into that pair; the pushed form solved
  to something else (in the reported case the two differed by 9.05, and now
  agree to 9e-07) (#1349).

- `addl` no longer repeats a pushed observation, "other" (`evid=2`) or
  reset (`evid=3`) record.  A pushed `evid_(t, 3, ..., addl = 2)` reset the
  system three times; the event table warns and ignores `addl` for those
  records, and the push path now does the same.

- A pushed phantom dose (`evid=7`) keeps a modeled rate or duration instead
  of silently becoming a bolus, and a pushed `evid=2` record naming a
  compartment turns that compartment back on -- both matching what the same
  row does in the event table.

- `evid_()` now accepts a negative compartment, by name or number
  (`evid_(t, 2, 0, -depot, 0, 0, 0, 0)`), to turn that compartment off --
  the same signal the event table takes from a negative `CMT` column.

- A steady-state constant infusion (`ss=1`, `ii=0`, `amt=0`) written as a
  hand-encoded classic internal `evid` (>= 100) carrying a duration now
  errors in the event table too.  The runtime push path already refused it
  (#1350); the event table accepted it and steady-stated the compartment to
  zero.

- A split bolus now splits every record a dose translates to rather than
  only the first, which a lagged steady-state bolus needs.

- A steady-state constant infusion (`ss=1`, `ii=0`, `amt=0`) pushed from
  inside a model with a duration -- modeled (`rate=-2`, e.g. via `evid_()`),
  fixed (`infuseDur()`), or a hand-encoded classic internal `evid` (>= 100)
  -- now errors instead of silently steady-stating the compartment to zero.
  That combination never had a usable rate (a constant infusion never turns
  off, so there is nothing for the duration to measure), and the event-table
  path already refused it; the runtime push path did not check for it
  (#1350).

- Piping an omega block into a model with ten or more etas no longer
  permutes the etas that were not piped over.  They were renumbered with
  `factor(paste(neta1))`, which sorts the numbers as TEXT -- "10" before
  "2" -- so the survivors came back in an arbitrary order.  That splits a
  correlated block across the matrix, and it can renumber a repeated
  (`same()`) block ahead of the block it repeats, which has no
  representation at all since the linkage is a relative offset backwards
  (`$omega` then errored with "must refer to an earlier parameter").

- `rxRename()` now follows a repeated (`same()`) block's marker to the new
  name.  The block a repetition mirrors is recorded BY NAME in the
  `condition` column -- which is what lets the marker survive renumbering
  -- so a rename has to be followed too; left alone it pointed at a name
  that no longer existed and `$omega` refused to assemble ("refers to
  '<old>', which is not in this block").

- Nested (inter-occasion) simulation gave every random effect the wrong
  variance whenever a level carried more than one parameter.  The omega
  a level draws from is laid out occasion-major, with the parameters
  inside each stamp, but the expansion indexed it parameter-major, so
  the two were transposed: with `lotri(a ~ 0.01, b ~ 1, cc ~ 100) | occ`
  every parameter in occasion 1 drew variance 0.01, every one in
  occasion 2 drew 1, and every one in occasion 3 drew 100.  A single
  parameter per level is unaffected, which is why this went unnoticed.
  Any covariance specified within an occasion was likewise placed
  between occasions of one parameter rather than between the parameters
  of one occasion (#1345).

- Translating an event table no longer slows down with the number of subjects
  alone.  Whether an id had been seen was tested once per input row against
  vectors holding one entry per subject, as `std::find()` linear scans, so the
  cost was `O(rows * subjects)`: with the row count held fixed at 120000,
  going from 100 to 12000 subjects cost 12.6x.  The membership tests now use
  a set, which is flat -- 15x faster at 12000 subjects -- and the vectors are
  kept for their size and for the order the "IDs without observations" warning
  lists them in.  A dosing-only id was also matched with a linear scan once
  per row when dropping those rows.

- An infusion pushed from inside the model with `evid_()` now turns back off.
  `evid=4` (reset + dose) used both slots of the translated event for the reset
  and the infusion start, so the stop record was dropped and the infusion ran
  for the rest of the solve; a modeled `rate=-1`/`rate=-2` dose was pushed
  without its companion "off" record at all, so the solve failed outright with
  data error 997/886 instead of scheduling the infusion.  The translator emits
  up to three records now, and a pushed infusion matches the same regimen
  written into the event table for fixed rate, fixed duration, modeled rate,
  modeled duration, `evid=4`, `addl`, `ss=1`, `ss=2` and a split bolus.  A
  steady-state dose pushed into a compartment that also carries a modeled
  `alag()` is still not expanded the way the event table expands it, and a
  steady-state constant infusion pushed with a duration rather than a rate is
  still not rejected the way the event table rejects it; both remain known gaps.

- The last-record guard for a modeled `rate()`/`dur()` infusion start was off by
  one: `handleTurnOnModeledRate()`/`handleTurnOnModeledDuration()` rejected only
  `idx >= n_all_times` and then read (and, through `updateRate()`/`updateDur()`,
  wrote) record `idx + 1`.  The only way to reach it was the lone modeled start
  the push path used to emit, so with that fixed the guard is defensive rather
  than a user-visible fix.  Separately, `_rxPushDose()`'s event-array growth
  under-reserved when a bolus is split across compartments -- it counted the
  translated events rather than the records they expand into, which the `idose`
  growth beside it already did -- and now allocates the guard slot its own
  comment promises for `ix` and `timeThread` too.

- `updateRate()` no longer leaves `ind->idx` pointing at the dose record when a
  modeled `rate()` evaluates to zero or less.  Both of its error returns skipped
  the trailing restore of the saved index, so the corrupted value stayed live
  solver state until the error was picked up after the integration step.  The
  restore now happens before the checks, as it already did in `updateDur()`.

- `dose()` and `tad()` no longer read the wrong infusion when two infusions run
  at the same rate into different compartments.  The internal `_getDur()` scan
  that recovers an infusion's duration paired records by amount alone, so an
  infusion of `+rate` matched the first `-rate` it found, which may belong to
  another compartment's infusion (or, in the backward direction, be a bolus of
  the same amount).  A fixed rate/duration infusion emits its stop record with
  the same internal event id as its start, so the scans now compare that too --
  the pairing `handleInfusionGetEndOfInfusionIndex()` already performed.  An
  overlapping 100 mg and 50 mg infusion both run at 10 mg/hr reported
  `dose() = 60` for the first; it now reports 100.  A steady state infusion
  with a modeled `alag()` reported `dose() = 0` for the same reason and now
  reports the whole dose, and before the lagged dose lands `dose()`, `tad()`
  and `tlast()` are `NA` -- what a plain lagged infusion has always reported.
  Separately, an orphaned
  infusion end sitting at dose index 0 reports the missing start instead of
  falling through to the forward scan and returning a negated duration
  (nlmixr2/rxode2#1322).

- Translating an event table no longer re-wraps its own output columns once
  per row.  The row loop in `etTrans()` took each output column as a fresh
  `Rcpp` vector on every row -- a no-op cast, since the columns were
  allocated as the right type, but one that still paid Rcpp's
  preserve/release bookkeeping at every one of roughly nine sites per row.
  The pointers are taken once instead, which is 2.7x on `etTrans()` alone and
  2.8-3.8x on a solve at 160000-320000 rows.

- `etTrans(allTimeVar = TRUE)` no longer errors when an `iCov` covariate is
  supplied.  Under `allTimeVar` every covariate is emitted as a per-row
  column, but the column for an `iCov` covariate was never allocated, so
  taking it failed instead of returning the covariate.

- `tad()`, `tafd()`, `tlast()`, `dosenum()` and `dose()` no longer skip an
  infusion when the subject's dosing record starts with a bolus.  The dose
  history asked for the infusion duration with the solver's running dose
  counter (`ind->ixds`), which the output pass never advances, so the lookup
  either failed -- the infusion was then dropped from the history entirely,
  leaving `dosenum()` un-incremented and `tad()` counting from the earlier
  dose -- or silently returned a different infusion's duration, which made
  `dose()` report the wrong amount.  The duration is now looked up from the
  record being handled.  Solving itself was never affected (#1316).

- The dose history no longer measures an EXTRA dose's infusion against an
  unrelated dose record.  The steady-state and modeled-lag infusion paths
  append extra doses whose amount and time live in `ind->extraDose*` rather
  than in `ind->idose`, so the duration lookup -- an index into `idose` -- had
  no entry to find and fell back to the solver's running dose counter, reading
  whichever regular record it happened to point at.  For a steady-state
  infusion with a modeled `alag()` that produced a duration of 0, entering the
  infusion into the history with an amount of 0; another arrangement could
  find no matching off-record at all and drop the dose from the history.  An
  extra dose's duration is now taken from the matching off-record in the
  extra-dose arrays, paired from the end of the pool so that an infusion
  longer than the inter-dose interval -- which overlaps itself, leaving more
  off records than on records -- is measured against its own off rather than
  against the one closing an earlier overlapping infusion (#1321).

### Simulation

- Residual error (`sigma`) is now simulated for every subject when the
  subjects come from the event table's `id` column (`et(id = )`) rather
  than from `nSub=`.  Identical subjects are translated once and shared,
  so the residual draw was sized from that one representative: subject 1
  got the only draws and every other observation reused the last of them,
  making the simulated residual nearly constant and any prediction
  interval built from it far too narrow.  The counts that size the draw
  are now expanded by the shared group the way the rest of the solve setup
  expands them.  `omega` was never affected (#1341).

- A chunked solve (`rxSolve(file=, chunkSize=)`) with a `sigma` now
  reproduces the unchunked solve.  `rxSimThetaOmega()` draws study by study,
  and inside one study it draws that study's etas and THEN that study's
  residuals, so a pre-draw that left the sigma out was a study short of the
  unchunked stream from study 2 onward -- every eta after study 1 was a
  different (still valid) draw -- and the residuals themselves were redrawn
  per chunk on top of that.  The parent now draws the residuals for the whole
  solve and hands each chunk the slice its subjects own (#1339).  The parent
  therefore holds one residual per observation, per study, for the whole
  solve.

- `confint()` on a solved object now says whether the `thetaMat` the solve was
  given was actually drawn from.  A `thetaMat` is ignored unless the
  variability is being simulated (`nStud > 1`, or `simVariability=TRUE`), so
  the message makes it clear whether the reported interval carries parameter
  uncertainty.  Nothing is said when the solve had no `thetaMat` (#1308).

- `confint()` on a solved object again uses the study dimension to build the
  confidence bands around the simulated percentiles when `nStud > 1`.  When
  the event table holds a single subject, rxode2 numbers the `nStud * nSub`
  simulations in `sim.id` and emits no `id` column, and `confint()` read that
  `sim.id` as the individual identifier; it therefore ignored `nStud`, said
  "you need at least 2500 simulations", and returned plain pooled percentiles.
  It now recovers the study/individual split, so a `nStud > 1` simulation run
  from a one-subject event table gives the same answer as the same simulation
  run from an event table that lists the subjects explicitly (#1308).

- `confint(mean="binom", ciMethod=)` now reaches `binomProbs()`.  The option
  was read out of an undocumented `method` argument, so the documented
  spelling was silently ignored and the interval always came back from
  `binomProbs()`'s own default.  `method=` keeps working when it names a
  `ciMethod`, and is left alone otherwise (#1308).

- `confint()` counts the individuals in the solved data rather than reading
  `nSub` back off the solve arguments, so a data set that carries its own
  subjects reaches the 2500 individual threshold that puts confidence bands
  around the percentiles.  A solve of 2500 or more subjects supplied as data
  now returns the banded summary instead of the pooled percentiles (#1308).

- A multi-subject `rxSolve()` with `nsim`/`nStud > 1` no longer sizes the
  per-individual solve pool as `nsub` times the number of individual solves
  it needs.  The over-allocation grew with the square of the number of
  subjects, so a large study either ran out of memory or overflowed the size
  to a negative number and stopped with `nothing to solve` -- which is what
  made `nlmixr2est::addNpde()` and `vpcSim()` fail on a large fit
  (nlmixr2/nlmixr2#412).  Results are unchanged.

- A chunked solve (`rxSolve(file=`/`chunkSize=`)) with `nStud > 1` now
  simulates the omega uncertainty it was asked for.  It previously returned a
  plausible looking result drawn entirely from the point estimate omega, with
  the between study variability silently gone (#1252).

  The draw is made once in the parent, so every chunk shares the same per
  study omegas -- drawing per chunk would put subjects in different chunks
  into different studies.  `$omegaList`/`$sigmaList` are reported on a chunked
  solve as they are on a plain one.

  This changes existing chunked results with `nStud > 1`; they were wrong
  before.  Note that reproducing a chunked solve exactly needs both seeds
  pinned, `set.seed()` as well as `rxSetSeed()`, because the omega draw runs
  on R's RNG while the etas run on rxode2's.

- A chunked solve (`rxSolve(file=`/`chunkSize=`)) with a `thetaMat` now
  solves instead of erroring out with "when specifying 'thetaMat' the
  parameters cannot be a 'data.frame'/'matrix'" (#1263).  The chunked solve
  hands each chunk a parameter data frame, but `thetaMat` was still forwarded
  alongside it -- a combination `rxSolve()` refuses -- so the solve died at
  any `nStud`, including `nStud = 1`.

  The thetas are now drawn once in the parent, in the same draw the omega
  already uses, and the `thetaMat`/`thetaDf`/`thetaLower`/`thetaUpper`/
  `thetaIsChol` arguments are stripped from what the chunks are forwarded --
  so every chunk shares one draw, as it must for subjects in different chunks
  to belong to the same study.  A `thetaMat` given without an omega is drawn
  too, and `$thetaMat` is reported on a chunked solve as it is on a plain
  one.

  A joint (TNPRI) draw is the one case still refused: the omega/sigma
  entries a `thetaMat` carries under `omegaSeparation="tnpri"` are drawn
  with the thetas, which the one draw the chunks share cannot express, so
  a chunked solve asking for it is now a clear error rather than a result
  drawn from the point estimate omega.  Prior simulation from `ini({})`
  stays refused under a chunked solve for the same reason.

- A chunked solve given an `omega`/`thetaMat` and a per-subject parameter
  `data.frame` now says so, rather than dying inside the draw with "Not
  compatible with requested type: [type=list; target=double]".  The draw
  every chunk shares is made from a named parameter vector.

- A chunked solve with `dfObs > 0` no longer simulates sigma uncertainty
  per chunk.  `sigma` is forwarded to each chunk (the residual draw is per
  observation, so it is not something a chunk's slice of the parameter
  table can carry), so every chunk drew its own per study sigma and
  subjects in different chunks ended up with different residual covariance
  inside the same study -- which `$sigmaList` did not report either.  It is
  now a clear error rather than a wrong answer; a fixed `sigma`
  (`dfObs = 0`) is unaffected.

  A fixed `sigma` still parts the two solves' random streams, which is worth
  knowing rather than fixed here: `rxSimThetaOmega()` interleaves each study's
  residual draw with that study's eta draw, and the shared pre-draw carries no
  residual draw, so from study 2 on a chunked solve draws different etas than
  the unchunked one.  Each study's etas still come from that study's omega --
  the simulation is right, it is simply not the same draw -- and this is
  unchanged from before, but it reaches any model with an error term
  (#1339).

- A chunked solve is no longer refused outright for a prior written in
  `ini({})`.  A prior on the population parameters is a `thetaMat`, which the
  shared pre-draw now covers.  A prior on an omega block rides on arguments
  that draw cannot take and is still refused, now with a message that says so.

- A chunked solve with `nSub` greater than the number of subjects the event
  table has is now an error rather than a solve of one subject.  Chunks are cut
  by the ids the event table carries, so the `nSub` replication of a
  single-subject table never happened.

- The `lkj`/`separation` omega strategy no longer hangs on a simulated
  standard deviation it cannot use (#1255).  `cvPost()` retried a
  non-finite draw with no bound, but the failure is often not random: with
  the default `omegaXform = "variance"` the transform is a `sqrt()`, so a
  **negative** simulated standard deviation gives `NaN` on every attempt
  and the solve span at 100% CPU with no error, no warning and no way to
  tell a hang from a slow solve.  The attempts are now bounded and the
  error names the cause and points at `thetaLower = 0`.

### Initial conditions data frame

- The `iniDf` now tolerates the `prior` column that `lotri` 1.0.5 adds for
  prior distributions (#1248).  `testIniDf()`/`assertIniDf()` used to
  reject every model built with such a `lotri`, and the ini rows that are
  constructed by hand internally (adding a covariance between two etas,
  promoting a parameter, `linMod()`) hard-coded the column list and so failed
  to `rbind()` with "numbers of columns of arguments do not match".  These now
  match whatever columns the `iniDf` actually has, so an `iniDf` without the
  column still works.

### Parsing

- Two or more subject-level random effects in one mu-referenced expression now
  name the clashing parameters and both fixes -- declaring one at its own level
  (`etaVcOcc ~ 0.1 | OCC`) or splitting the line -- rather than reporting
  `currently do not theta + eta1 + eta2`.  The guard keeping occasion-level etas
  out of `$nonMuEtas` now reads `env$info$level`, where the level names live.

- A variable that is used *only* as an argument to an adaptive dosing call
  (`evid_()`, `bolus()`, `infuse()`, `infuseDur()`, `replace()`, `multiply()`,
  `phantom()`, `obs()`) is now a parse-time error instead of an uncompilable
  model.  These statements consume their arguments as text, so such a variable
  was never registered and the generated C referenced an undeclared identifier;
  the failure only showed up as a compiler error that looked like a broken
  toolchain.  The message now names the variable, the argument and the
  function, and points at the fix (assign it to a model variable first):

  ```
  undeclared 'DOSE' in 'amt' of 'infuseDur()'; assign first: 'amtVal <- DOSE'
  ```

  The check runs once the whole model is parsed, so a variable assigned below
  the dosing statement still counts as declared (#1231).

- A wrong-arity `linCmtA()`/`linCmtB()` call (e.g. `linCmtA(a,1,1,0)`, one
  argument short) now reports a parse-time syntax error instead of
  segfaulting R.  `handleFunctionLinCmt()` indexed its fixed argument
  positions without checking how many arguments were actually given, so a
  short call dereferenced a NULL parse node (#1266).

- A `param()`/`params()` statement, and the interpolation statements
  (`locf()`, `linear()`, `nocb()`, `midpoint()`), no longer splice the
  preceding line into their own normalized text.  They build that text by
  appending to the normalizing buffer and, unlike an assignment, did not
  reset it when the statement started, so `"y=z*a;param(a,c);"` normalized to
  `"paramy=z*a(a,c);"` -- text that no longer parses -- whenever such a
  statement followed an assignment or a `d/dt()` line (#1279).

- Repeated `param()` statements in one model now normalize to the single
  merged declaration that `rxModelVars()$params` already reports, instead of
  being kept as separate statements.  A generated model that appends a
  `param()` statement to an already-built model text (for example to add
  `DV` to a general-likelihood prediction model) previously left a normalized
  model whose first `param()` statement did not name every parameter, so
  code that read or edited that statement silently missed the later
  declarations.  The merged statement takes the place of the first `param()`
  statement and spans the parameter vector up to the last declared
  parameter, so re-parsing the normalized text gives back the same
  parameter order (#1279).

- A variable that is both declared in `param()` and assigned in the model now
  gets its interpolation recorded.  Such a dual lhs/parameter takes a slot in
  the parameter vector like any other parameter, but the slot in the
  (uninitialized) interpolation vector was never written, so
  `rxModelVars()$interp` held a garbage code for it and printing it could fail
  with `malformed factor`.

- Parsing a model no longer corrupts the caller's `PROTECT` stack.  The
  translation table and `_goodFuns` were claimed on the protect stack by one
  function and released by another, with the whole parse in between; an
  `Rf_error` raised in that window (a model syntax error, say) unwound the
  stack while the outstanding count stayed set, so the *next* parse released
  entries it no longer owned and popped the caller's own protections.  Callers
  holding a protect index across the parse then failed -- on macOS this
  surfaced as `R_Reprotect: only 137 protected items, can't reprotect index
  143` thrown out of `vapply()`, which made `rxOptExpr()` silently abandon
  chunking and fall back to optimizing the whole model.  Those objects now use
  `R_PreserveObject()`, which an unwind does not undo.

- `loggamma()` no longer fails to compile.  It is symengine's name for
  `lgamma()` and the parser accepted it, but code generation emits the rxode2
  name verbatim as the C name and there is no `loggamma()` in C, so a model
  using that spelling parsed and then failed at the compiler.  (`gammafn()` and
  `lgammafn()` in the same table work only because they happen to coincide with
  `Rmath.h`.)  Its derivative was never affected: symengine differentiates
  `loggamma` natively to `polygamma(0, x)`, so a model differentiating it
  already got the exact `digamma()`.

- `ceiling()` is now a supported function.  rxode2 knew C's `ceil()` but not
  the name R users actually write, and because `ceiling` was absent from the
  function table it fell through to the user-defined-R-function path, found
  base R's *primitive* `ceiling`, and reported "user function 'ceiling'
  requires 0 arguments (supplied 1)" -- `formals()` of a primitive is empty.
  `floor()` had worked the whole time.  `ceiling()` now parses, compiles to
  `ceil()`, takes one argument, and is locally constant like `ceil()`,
  `floor()` and `round()`, so its derivative is 0 and it can be used in models
  that take sensitivities.

- `psigamma()`, `log1pmx()` and `polygamma()` now check how many arguments
  they were given.  All three guarded the count with `length(x == n)` instead
  of `length(x) == n`; `x` is a call, so `x == n` compares its elements and
  `length()` of that is always at least one, leaving the guard permanently true
  and the error below it unreachable.  Too few arguments failed with
  "subscript out of bounds" from the missing element, and extra arguments were
  silently dropped -- `psigamma(a,b,c)` translated as `psigamma(a,b)` and
  `polygamma(0,x,y)` as `polygamma(0,x)`.  Correct calls are unaffected.

### Model interface

- `ui$modelName` is now always a single character string, as it was always
  documented to be.  It came from `as.character()` of the substituted model
  expression, which returns one element per part of a call, so
  `rxode2(readModelDb("PK_1cmt"))` gave `c("readModelDb", "PK_1cmt")` and an
  anonymous model function gave a four-element vector including the deparsed
  body.  The name is the tidied first deparsed line of the expression instead:
  a symbol keeps its name and a call becomes its own text
  (`readModelDb("PK_1cmt")`), unless a `rxModelName()` method or
  `rxModelNameLhs()` names it better.  Names wider than 60 characters are
  truncated.  An anonymous model function names nothing, so its `modelName` is
  `NULL` rather than a piece of its body.  Values assigned by other packages
  (or read from models saved by earlier versions) are also collapsed to a
  single string on access (#1019).

- A trailing `#` comment on an `ini({})` line may now contain a double quote or
  a backslash.  Such a comment is promoted to a `label()` call when the model is
  parsed with its source refs intact, and while the label text was escaped
  correctly it was then interpolated into the replacement argument of `sub()`,
  which parses backslashes and strips one level.  The generated
  `label("fixed to a "small value"")` did not parse, so the model failed with a
  bare syntax error pointing into regenerated text rather than at the offending
  source line.  Because the promotion only runs when source refs are kept, the
  same model resolved fine without them -- so a package build could be green
  while a test suite run with `keep.source = TRUE` was red on the identical file
  (#1195).

- A trailing `#` comment on an `ini({})` line keeps its `label()` when the
  comment itself contains a `#`, including the common `## comment` form.  The
  code portion of the line was matched greedily, so on a line with two `#` it
  ran on to the last one and left the first sitting in the generated code, where
  it commented out the `label()` that had just been appended.  The label was
  dropped silently -- the model still parsed and built, it simply lost the label
  (#1205).

- A `#` comment inside an `ini({})` statement that spans more than one line no
  longer breaks the model.  The comment was promoted by appending
  `; label("...")` whether or not the statement on that line had finished, so a
  comment between an opening `(` and its `)` -- or on a line ending in an
  operator such as `+` or `~` -- put the `;` in the middle of the statement and
  the model failed with a bare `unexpected ';'` pointing into regenerated text
  rather than at the offending source line.  A comment is now promoted only
  where it trails a complete statement; one inside an unfinished statement stays
  a comment and is dropped.  A comment on the line that closes the statement
  still becomes that parameter's label.  As with #1195 the promotion only runs
  when source refs are kept, so the same model built fine from an installed
  package while failing under `keep.source = TRUE` (#1318).

- A comment-only `ini({})` line indented with a tab is no longer turned into the
  label of the preceding parameter.  The comment-only test allowed leading
  spaces only, so a tab-indented comment fell through to the label branch, whose
  code portion then captured just the tab.  The bare `; label("...")` that
  produced parses -- a leading `;` is legal -- so there was no error and the
  comment silently became the label of the parameter above it (#1318).

- The "cannot find additive standard deviation" error tested a `$predDf`
  column that does not exist, so its multiple-endpoint hint was appended even
  for single-endpoint models.

- A modeled `ar()` correlation on an endpoint written with a condition
  (`cp ~ add(add.sd) + ar(corv) | phase1`) is now found; the endpoint was
  matched against the left-hand side, which never carries the condition.

- An endpoint's condition is no longer treated as a residual parameter, so
  `model(cp ~ add(add.sd) | assay1)` names the endpoint instead of failing with
  "the following parameter(s) were in the ini block but not in the model block:
  assay1".

### Solving

- The automatic ODE-to-`linCmt()` conversion (`rxSolve(..., useLinCmt=TRUE)`,
  the default) no longer drops a right-hand side term that is not proportional
  to a compartment.  `transit()` absorption, a zero-order or endogenous
  production rate and a dose carried in a covariate column were all parsed and
  then discarded by both the topology detector and the emitted `linCmt()` call,
  so the model solved was not the model written -- either identically zero, or
  non-zero and plausible but wrong (a transit chain silently became plain
  first-order absorption, reported here as `nlmixr2/rxode2#1370`).  `linCmt()`
  is driven entirely by the event table's dosing records and has no parameter
  that can carry such a term, so a model containing one now keeps its explicit
  ODEs, and `odeToLin()` names the term it declined to convert.

- The same conversion no longer substitutes a different rate constant for the
  one that was written.  The emitted `linCmt()` call passes parameter NAMES
  only, so anything else in a rate coefficient or in the concentration line was
  discarded: `- 2 * kel * central` solved as if it eliminated at `kel`,
  `cp <- central / (vc * 1000)` reported `central / vc` (a thousandfold error),
  and a covariate factor written into the ODE (`(cl / vc) * cms * central`) was
  dropped.  Detection now compares the system's own rate constants and reported
  volume against `rxDerived()` -- the same parameterization inference
  `linCmt()` itself uses, so the two cannot drift apart -- and keeps the
  explicit ODEs unless they agree.  Folding such a factor into the parameter
  (`cl <- exp(lcl) * cms`) converts as before.

- The same conversion no longer renumbers a model's compartments out from
  under its event data.  `linCmt()` orders its compartments `depot`, `central`
  and keeps no state for a peripheral, so a model that declares
  `d/dt(central)` before `d/dt(depot)` numbers them the other way round: a
  record addressing compartment 1 by index (which includes an event table with
  no `cmt` column at all) dosed central before conversion and depot after,
  turning an IV profile into a plausible oral one.  Such a solve now keeps the
  explicit ODEs.  Addressing a compartment by name, and NONMEM-style data
  observing a one compartment model in `cmt = 2`, both still convert.

- Every implicit method (`ros4`, `iem`, `ros43`, ...) and every AutoSwitch
  composite is much faster, because the analytic Jacobian model is no longer
  regenerated on every `rxSolve()`.  The augmented model's *text* was cached but
  `rxode2()` was then re-run on it every call -- a full parse of a model
  carrying one `df()/dy()` line per Jacobian entry, so quadratic in the number
  of states -- followed by a second pass through `rxSolve.default()`.  The
  compiled model is cached instead.  On a single subject with seven doses over
  0-168 h, `"dop853+ros4"` drops from 0.0199 s to 0.0132 s on a 1-cmt oral model
  and from 0.592 s to 0.0234 s on an 11-state PBPK model; `ros4` on its own
  drops by the same amount.  This was the whole of the composite slowdown
  reported in nlmixr2/rxode2#1307, and it applies equally to delay differential
  equations (whose default method is the composite) and to FOCEi, which solves
  once per iteration.

- AutoSwitch composites now actually switch.  `dop853`'s stiffness detector is
  gated on its accepted-step count, which restarts on every `dop853()` call, and
  rxode2 calls it once per interval -- so reporting stiffness needed about 64
  accepted steps inside one observation interval, which a PK interval never
  takes.  In practice a composite only switched when `dop853` failed outright,
  after exhausting `maxsteps`; `"dop853+ros4"` on a stiff TMDD model returned
  bit-identical output to plain `dop853`.  The detector's estimate and verdict
  counters now persist across the intervals of a subject solve, and are
  evaluated on every accepted step.  The same TMDD solve is now 1.7x faster than
  its own primary because it switches, while genuinely non-stiff models still do
  not switch at all.

- A composite that switches no longer integrates the interval twice.  The stiff
  secondary continues from the last step the primary completed instead of
  restarting from the interval start.  In the dense path this also fixes an
  inconsistency: the fallback rewound the state and the delay history but not
  the observation cursor, so a segment that was supposedly re-solved kept the
  discarded attempt's observation values.

- A composite whose primary is not `dop853` -- `"dop5+ros4"`, `"bs+ros4"`,
  `"f78+ros4"` and the rest -- now switches on the main timeline.  Those
  primaries' drivers ignored the stiff secondary entirely, so the composite ran
  as the plain primary there while its steady-state intervals did switch.  The
  stiff Robertson problem, which neither `dop5` nor `bs` can solve alone, now
  solves through both composites.  `dense = TRUE` for a composite is documented
  and enforced as `"dop853+ros4"` only, which is what was ever implemented;
  asking for it on another composite used to silently run the plain primary's
  own dense stepper.

- The documented AutoSwitch controls do something again.
  `autoSwitchNonstifftol` sets the ratio at which a step is called stiff (the
  same `eigen_est * h / stability_size` test Julia's AutoSwitch uses),
  `autoSwitchStifftol` sets the same ratio for the optimistic re-probe after a
  subject has already switched, so lowering it makes stiff mode stickier,
  `autoSwitchStiffFirst` starts the solve on the stiff secondary, and
  `autoSwitchSwitchMax` guards the switch back.  All five had been left without
  a consumer when the composite became reactive.  `autoSwitchDtfac` has nothing
  to mean in a reactive scheme and is now documented as accepted and inert
  rather than removed.  The wait before the primary is probed again now doubles
  on each probe that fails, so a persistently stiff subject stops paying for
  probes.

- `dop853`'s stiffness estimate used the signed step size, so on a reverse-time
  integration it was negative and the detector was silently dead.  Steady-state
  intervals solved with `dop853` used scalar tolerances while the rest of the
  same solve used the per-compartment ones, so a sensitivity model -- whose
  tolerances are scaled per equation -- integrated its steady-state intervals to
  different tolerances than everything else.

- `rxSolve()` on a model function's `rxUi` no longer loses what the model's
  `meta` block carries -- most visibly a `sigma`, whose residual variables the
  solve then rejected as unsupplied parameters.  `rxSolve.rxUi()` is not a
  registered S3 method, so a call from user code lands on `rxSolve.default()`,
  which hands the model back to `rxSolve()` with the whole `rxControl()`
  expanded into named arguments; the `meta` block is only read for options the
  caller did not name, so naming all of them hid it.  The entries `meta`
  supplies that are still at their default are now left unnamed on the way
  back.  (A call from inside the package, including from `test_check()`, found
  `rxSolve.rxUi()` directly and was never affected.)

- `rxSolve(method="indLin")` on a model function's `rxUi` now solves.  The
  `matExp()` conversion ran before that same hand-back, so it replaced the ui
  with a plain model built from the ui's equations and the `ini()` values were
  never supplied -- the solve stopped asking for the population parameters.
  A function or `rxUi` is now converted on re-entry, when the simulation model
  and its parameters are both in hand.

- A subject's sticky ODE tolerance now stays with that subject.  The
  per-individual `tolFactor` (and the loosening `nlmixr2est` applies through
  `atolRtolFactor_()`) was folded into the tolerance arrays a thread already
  held, so it survived into whatever subject that thread solved next and
  compounded once per subject; every subject after a loosened one was solved at
  the wrong tolerance, with the result depending on how the subjects happened to
  be distributed over the threads.  Each subject's tolerances are now derived
  from the solve's base `atol`/`rtol`/`ssAtol`/`ssRtol` and its own factor.  The
  factor is also recorded on the subject itself rather than on the thread's
  copy, so it is no longer lost, and it is bounded as a multiplier instead of
  being clamped to `maxAtolRtolFactor` -- which had made a request to loosen
  tolerances tighten them on the next solve.  A loosening requested when no
  subject is being solved no longer attaches itself to whichever subject was
  solved last.

- Modeled duration (`rate = -2`) and modeled rate (`rate = -1`) doses that fall
  at exactly the same time now solve.  Each such dose is expanded into a
  start/stop pair sharing one time and the solver pairs the two positionally, but
  the event sort keys on the compartment-bearing `evid`, so tied doses
  interleaved (`start2 start1 stop2 stop1`) and the solve failed with data errors
  686/886 (or 797/997 for a modeled rate) -- even for doses into different
  compartments, which is a legal data set.  `etTrans()` now re-pairs each start
  with its own stop after the sort, matching on compartment and infusion type;
  the pass only runs when the data set has a modeled rate/duration dose and it
  leaves already-correct records in place.  The four data-error messages now say
  what the problem is instead of only naming a number (#1218).

- Fixed an out-of-bounds read of the extra-dose pool while advancing to the
  first extra dose at or after the current step.  The index was bounds checked
  before it was incremented rather than after, so a subject whose extra doses all
  precede the step -- reachable with tied modeled duration steady state doses --
  read one element past the end and then dereferenced it as a record index,
  corrupting the heap.
- A parallel chunked solve (`rxSolve(file=, chunkSize=, parallel=)`) no longer
  fails outright when the `mirai` daemons load a different rxode2 than the
  parent is running -- a source checkout, or a library updated underneath a
  long-lived pool.  The whole control list is forwarded to each daemon by name,
  and `rxSolve()` rejects an argument it has no formal for, so a parent one
  version ahead lost every chunk to `unused argument`.  A control the daemons
  cannot take is now dropped, with a warning naming it and the version they
  loaded, rather than losing the solve over a setting that version had no notion
  of.  What they can take is asked of the daemon itself, so a matching pool
  drops nothing.
- `rxSolve()`'s thread-safety dispatch no longer has a code path that could
  silently substitute `liblsodaR` for the solving method a user explicitly
  requested. The path was reachable only once a currently-disabled model
  classification was re-enabled, so it never fired in a release, but every
  `par_*` solver already reseeds its RNG per subject as a pure function of
  that subject's position, so the swap was never buying the reproducibility
  it was meant to protect (#1240).
- An event pushed by the model with `evid_()` (and the `bolus()`, `infuse()`,
  `replace()`, `multiply()`, `reset()`, `phantom()` and `obs()` helpers) now
  gives the same solution as the identical event written in the data, on every
  solving method.  The ODE methods fired the model body from `dydt()` at the
  start of the next integration interval: the time value was right, but the
  event was inserted only after the solver had been asked to integrate past it,
  so `liblsoda`, `dop853` and `cvode` applied the jump one observation late and
  `lsoda` dropped it altogether.  `evid_()` now fires from a single shared point
  at the record itself -- once per distinct record time, with the pushed event
  landing in the slot immediately after that record -- so ODE, `linCmt()` and
  `indLin()` models agree with each other and with the explicit event.  A model
  that pushes an event but defines no `lhs` variable also compiled to an empty
  `calc_lhs()` and never pushed anything; its body is now emitted.  A pushed
  event that extends the timeline past its original last record is no longer
  truncated by the dense `dop853` driver, and `dense=TRUE` is now dropped (with
  a warning) for a model that pushes: a dense segment integrates across every
  observation between two key events at once, which cannot honour an event the
  model decides on at one of those observations.  A model that combines
  `delay()` with a pushed event is now an error rather than silently returning
  one of two wrong answers: `delay()` requires the dense output that a pushed
  event rules out.

- An adaptive dosing helper guarded by `t == <mtime>` no longer pushes its dose
  twice when that `mtime()` names a time the event table already contains.  The
  same model written as a function (`ini({})`/`model({})`) and as an
  `rxode2({})` block disagreed, because `rxSolve()` defaults to
  `useLinCmt=TRUE` for a function model: that one was auto-converted to a
  `linCmt()` model, and the `linCmt()` driver fired `evid_()` from both its own
  internal model evaluation and a second pass for the same-time observation.
  Both forms now push once, and the doubled dose (silent except in the state at
  the next time point) is gone.

- `rxSolve()` no longer returns silently wrong, run-to-run varying results when
  a multi-row `params` data.frame (one parameter set per `id`) is combined with
  `omega = NA` or `sigma = NA`.  `c()` on a data.frame drops the data.frame
  class and yields a ragged list -- the per-id columns keep their length while
  the appended zeros have length one -- which was then read out of bounds while
  solving, so the random effects that `omega = NA` fixes at zero were filled
  from unrelated memory instead.  With eight or more subjects this changed the
  solved values on every solve of identical input, occasionally to non-finite
  ones.  A multi-row `params` matrix hit the same problem from the other side:
  `c()` dropped its `dim`, so `omega = NA`/`sigma = NA` failed outright with
  "The following parameter(s) are required for solving".  `omega = NA` on a
  model with no between subject variability (which failed with "invalid 'times'
  argument") and `sigma = NA` on a model with no residual error are now the
  no-ops they should be.

- An `omega`/`sigma` entry whose variance is zero (say `eta.base ~ fix(0)`) is
  now supplied to the model as a literal zero when `params` is a matrix, as it
  already was for a data.frame or a named numeric vector.  Such an entry is
  dropped from the matrix that is simulated from, so a matrix `params` reached
  the solver without it and `rxSolve()` failed with "The following parameter(s)
  are required for solving".  A matrix that did supply the item kept its value
  where a data.frame had it replaced by zero; both replace it now, and
  `zeroVarParamHandle=` chooses (see New features).

- A `params` matrix that supplies a random effect is now recognized as
  supplying it, so that effect is no longer simulated on top of the supplied
  value.  `rxSolve()` decided whether `params` already had a random effect with
  `names(params)`, which is `NULL` for a matrix -- its names are the column
  names -- so the answer was always "no".  The supplied column was silently
  ignored and a random draw used in its place: with `eta.base = 100` supplied
  for every subject, a data.frame gave `101 102 103 ...` and a matrix gave
  `0.92 1.84 2.67 ...`.  There was no warning, and the values look reasonable
  unless you know what they should be.

- Supplying a value for one random effect no longer stops the others from being
  simulated.  A supplied effect is dropped from the `omega` before solving, but
  the subset that drops it took a single remaining effect down to a scalar,
  whose `dim` is `NULL`, and `all(NULL == c(0L, 0L))` is `TRUE` -- so the whole
  `omega` was dropped and the remaining effect was neither simulated nor
  supplied (`The following parameter(s) are required for solving: eta.b`).  The
  matching `sigma` code already guarded this.

- `?rxSolve` no longer states that `method="dop853"` cannot solve in
  parallel.  Only the non-reentrant Fortran COMMON block solvers (`lsoda`,
  `lsode`, `bdf`) are excluded from threading by `solveMethodThreadSafe()`;
  `dop853` has been thread-safe and has honored `cores`.  Documentation only,
  no behavior change (#1305).

- `rxMemoryEstimate()` no longer double-counts the ODE state output matrix.
  `gsolve_n0` is a piece of `gsolve`, not a sibling of it -- `rxFillMemLayout()`
  adds `n0` into `gsolve_total` -- but `total` summed every reported element, so
  it counted the single largest allocation of an ordinary solve twice and could
  approach double the real figure.  `gsolve_n0` is still reported (and still
  printed indented under `gsolve`), it is just no longer added to `total`.  The
  out-of-memory guard in `rxSolve()` and the chunk sizing in
  `.rxOomChunkSize()`/`rxSolveChunked()` both act on `total`, so a solve that
  fits is no longer refused and chunks are no longer about half the size they
  should be.

- `rxMemoryEstimate()` now counts the per-individual event and solve arrays.
  When `op$indOwnAlloc` is set -- which `rxSolve()` defaults to the model's
  `evid_` parser flag, so any dose-pushing model (`bolus()`, `obs()`) gets it,
  as does anyone passing `rxSolve(..., indOwnAlloc = TRUE)` -- `rxAllocInd()`
  gives every individual its own `dose`/`ii`/`all_times`/`timeThread`/`evid`/
  `ix`/`idose`/`solve` arrays, and `gsolve` is still allocated at its full size
  regardless, so those arrays are memory on top of it.  The estimate ignored
  them entirely, which understated `total` -- the direction that makes an
  out-of-memory guard useless.  They are now reported as an `indOwnAlloc`
  component, computed by `rxFillIndAllocTotal()` in `inst/include/rxMemoryCalc.h`
  alongside the rest of the layout.

- `rxMemoryEstimate()` now scales the event-indexed buffers with `nSub`,
  `nStud` and `nsim`.  The replicated subject count was applied to the subject
  total but never to the event total, so `rxControl(nSub = 100)` on a
  one-subject table reported the one-subject figure for `gsolve_n0`,
  `gall_times`, `gevid` and `gpars` -- an undercount of the largest allocation
  by the full replicate factor, and again in the direction that makes the
  out-of-memory guard useless.  `nsub` and `nsim` now mean to the estimate what
  they mean in `rxData.cpp`: `nsub` is the subjects of ONE simulation and
  `nsim` is how many times that block is replicated, so `nStud` lands in `nsim`
  (where it also correctly pays for the extra-simulation copies in
  `gall_timesS`) and `nSub` grows the events of a single simulation.
  `effectiveSubs` still reports the total individual count.

- `rxMemoryEstimate()` sizes `ordId` by individuals rather than events.
  `rx$ordId` is the solve ORDER over individuals -- `nsub * nsim` ints -- but
  the estimate charged one int per event, overstating it by the number of
  events per subject.

- `rxMemoryEstimate()` now reports `gEtaPre`, the pre-generated eta draws.
  `rxPreGenEta()` mallocs `nsim * nsub * neta` doubles before the parallel
  solve loop whenever the model has etas and a nonzero omega, and none of it
  was counted.

- `rxMemoryEstimate()` now reports `gSampleCov`, allocated when
  `rxControl(resample=)` asks for covariate resampling, and counts the
  per-thread pointer table that accompanies the `gInfusionRate` buffers.

- `rxMemoryEstimate()` now charges the two per-individual history buffers:
  the `delay()` dense history (`ind$delayHist`) and the `linCmtB()` output-time
  rate history (`ind$linCmtRateHist`), neither of which was counted at all.
  Both grow by doubling inside the solve rather than being sized up front, so
  unlike every other component these are a documented BOUND rather than a
  mirror of a `calloc`: the capacity the doubling reaches at roughly one stored
  step per event, floored at the initial allocation.  They are zero for a model
  that uses neither.

- `rxMemoryEstimate()` no longer returns `NA` for very large event counts.  The
  per-subject event totals were summed in integer arithmetic, so a solve past
  2^31 events -- exactly the size this estimate exists to judge -- overflowed
  and then failed with "missing value where TRUE/FALSE needed".

- An `integer` or `logical` covariate column no longer makes `rxSolve()`
  quadratic in the number of rows.  While building the solving data set each
  covariate column was coerced to double once per output row; for a column
  that is already double that coercion is free, but for an integer or logical
  column it allocated and converted a copy of the whole column on every row.
  The result was correct but progressively slower -- roughly 14x a double
  column at 20000 rows and 90x at 160000 -- and the only hint was the timing,
  since a logical covariate arises naturally from ordinary R code such as
  `flag = x == "value"`.  Each covariate column is now coerced once, so every
  storage mode solves at the speed a double column always did.

- A model that reads `CMT` as a covariate no longer slows down with the number
  of subjects.  `CMT` is carried as an integer column, and the copy of each
  covariate into the solving buffer -- done once per subject -- coerced the
  whole column to double every time, costing about 3x an otherwise identical
  double covariate at 20000 subjects.  The columns are now coerced once, as
  above.

### Sensitivities

- A model reading only some `linCmtB()` sensitivity directions (a FOCEi inner
  model with fewer etas than `linCmt()` parameters) solved every row as `NA`
  after a steady-state dose: the Jacobian columns nobody requested were
  carried into the next row's state reconstruction as the `NA` the buffer
  starts with, instead of zero.

- A 3-compartment oral `linCmt()` model whose depot amount goes negative (a
  negative dose larger than what is left in the depot) no longer drops the
  depot from that interval's solution.  The depot branch was skipped for a
  negative amount, which returned the wrong amounts and sensitivities under
  forward-mode AD and crashed under reverse-mode AD (`linCmtSensType="ADr"`)
  (#1275).

- A 3-compartment oral model's `linCmtB(which1 = -2, which2 = 6)` read (the
  `d/d(ka)` sensitivity column) is now registered by the parser; it was
  rejected as an unknown read, which left that column unfilled.

- `linCmtB()` gained internal per-subject sensitivity-carry sentinels
  (`which1 = -4` to `-8`) that nlmixr2est uses to keep a `linCmt()` eta
  gradient exact when a time-varying covariate makes a parameter differ
  between rows (`-8` pins a subject's pass to the full transition advance so
  an event-modifier jump fed to `-7` is propagated); they are not reached by
  a model that does not request them.

- `linCmtB(which1 = -3)` -- the dose-time (moving boundary) sensitivity a
  modeled `alag()` on a `linCmt()` compartment needs -- no longer reports a
  biased value for an individual whose regimen does not carry one shared
  delay.  The `-dA/dt` identity it rests on assumes every dose feeding the
  linear system is delayed together; which compartments the model lags is
  known when the model is built, but which ones an individual actually doses
  is data, so it is now decided while solving.  An individual dosing only
  unlagged `linCmt()` compartments gets an exact `0` (its amounts do not
  depend on the delay), one mixing lagged and unlagged doses gets `NA`
  instead of the single-delay answer, and one dosing only lagged
  compartments is unchanged.  A paired IV/oral design -- the case that most
  often estimates a modeled `alag()`/`f()` -- previously took a silently
  wrong gradient on its IV arm.  The same rule fixes an individual with no
  `linCmt()` dose at all whose compartments were started from an initial
  condition: those amounts decay in time, so `-dA/dt` reported a nonzero
  sensitivity, but an initial condition is not delayed by `alag()` and the
  answer is 0.  A plain `amt = 0` dose is not counted, so it cannot refuse a
  regimen it contributes nothing to, and neither is a dose into a mixed
  model's ODE compartment -- including a steady-state infusion there, which
  used to cost the `linCmt()` compartments an answer that was exact
  (#1119, #1237).

- `linCmtSensH` (the fixed finite-difference step used by the `forwardH`/
  `centralH`/`forward3H`/`endpoint5H` `linCmtSensType` options) is now read
  from its own control slot instead of `linCmtSensType`'s.  `rx->sensH` was
  populated from the `linCmtSensType` control index a second time, so a fixed-
  step `linCmt()` sensitivity used the integer sensType code itself as its
  step size (e.g. `10.0` for `forwardH`) instead of the intended default of
  `1e-4`, wildly distorting those finite-difference sensitivities (harmless
  for the AD sensitivity types, which never read `sensH`) (#1276).

- `rxode2()` now refuses to build a model that calls `linCmtB(which1 = -3)`
  (the dose-time sensitivity) while its `linCmt()` compartments carry more
  than one distinct modeled `alag()` -- e.g. `alag(depot)` driven by one
  parameter and `alag(central)` by another.  `which1 = -3` is the derivative
  wrt ONE delay applied to every dose feeding the linear system; such a model
  previously solved and silently returned that single-delay answer instead of
  the true per-compartment sensitivity, which the entry point cannot compute
  (#1237).

- `linCmtB()` gained a dose-time (moving boundary) sensitivity, `which1 = -3`:
  the derivative of a `linCmt()` model with respect to a delay applied to every
  dose feeding it, which is what a modeled `alag()` on its dosed compartment
  produces.  `which2 = -3` gives it for the reported concentration, `which2 >= 0`
  for the amount in that compartment; chain-rule it with `d(alag)/dp` for the
  sensitivity wrt a model parameter.  The system is linear and its whole input
  is delayed together, so the derivative is exactly `-dA/dt` -- it matches a
  finite difference to round-off for bolus, infusion, and steady-state-bolus
  regimens across one to three compartments, IV and oral.  It reports `NA` for
  a steady-state infusion (its amounts are established analytically, so the
  infusion rate afterward is not well defined at that index -- #1236) and
  requires that every dose reaching the linear system share the same
  `alag()` (#1119).

- A model that mixes `linCmt()` with `d/dt()` now expands its sensitivities
  once.  The `linCmt()` call has to be resolved before the sensitivity
  expansion, and the model was re-parsed with `calcSens=` afterwards, which
  differentiated the already-expanded model a second (and, with
  `eventSens=`, a third) time.  The result carried
  `rx__sens_rx__sens_<state>_BY_<p>___BY_<p>__` compartments nobody asked for
  and an interleaved compartment layout, which the event-sensitivity map then
  read as a second-order Hessian block.  The `linCmt()` text is now built
  first and the sensitivities expanded once, from that text.  As a
  consequence `summary()` of such a model prints the `linCmt()` model as
  written, without the generated `rx__sens_*` equations after it (#1119).

- `.rxLinCmt()` no longer invents a `peripheral1` compartment for a one
  compartment oral `linCmt()` (nor a `peripheral2` for a two compartment oral
  one): the compartment count it decodes includes the depot, and it was read as
  the number of disposition compartments.  An ODE state named like the invented
  compartment was dropped from `rxStateOde()`, so it never got a sensitivity
  expansion -- its `rx__sens_<state>_BY_<param>__` compartment did not exist at
  all -- and it also raised a bogus "share a name with linCmt() reserved
  compartments" warning (#1119).

- `eventSens="jump"` now applies to the ODE compartments of a model that also
  has a `linCmt()`.  Every `linCmt()` model was downgraded to finite differences
  because the moving-boundary jump for a modeled `alag()`/`f()` on a `linCmt()`
  compartment is not implemented; the ODE compartments of such a model carry
  ordinary solved sensitivity compartments and are unaffected by that.  The
  downgrade is now limited to the models that need it: a pure `linCmt()` model,
  a reserved-name collision, or a modeled `alag()`/`f()`/`rate()`/`dur()` on a
  `linCmt()` compartment itself (#1119).

- The event-sensitivity jump map is now checked against the true compartment
  indices rather than assuming them.  The runtime injection addresses the
  sensitivity compartment of (state `k`, parameter `p`) as
  `nState + p*nState + k`; a model whose compartments do not lie that way falls
  back to finite differences instead of having jumps written into the wrong
  compartment (#1119).

### Delay differential equations

- `rxOptExpr()` no longer fails on a `past(state, tau)` whose delay duration is
  an expression rather than a name or a number (`past(G, exp(lT))`,
  `past(G, tau*2)`), which raised `unsupported lhs in optimize expression` and
  printed the duration into the middle of the progress bar.  This made
  `optExpression=TRUE` unusable for such a delay differential equation; it now
  optimizes, and the duration follows the same common subexpression its
  `delay()` terms do, so the history stays matched to them.

- A generated delay differential equation model (`rxode2(..., calcJac=TRUE)`,
  `calcSens=`, or an nlmixr2 estimation model) now resolves the `past()` delay
  duration the same way it resolves the history itself.  A duration written as
  an intermediate (`T <- exp(lT)`) was emitted verbatim while every `delay()`
  had its duration inlined, so the generated model named a duration no `delay()`
  used any more and `rxSolve()` rejected it with `duration 'T' does not match
  any delay(...)`.  This also covers a duration or a history written with
  `THETA[n]`/`ETA[n]`, as every mu-referenced model is: they were left
  unresolved, and an unresolved history additionally emitted no per-parameter
  sensitivity pre-history at all.

### Matrix exponential / inductive linearization

- `meOnly()`/`indLin()` no longer write past the end of their buffers when a
  downstream package sets a per-individual effective state count
  (`setIndNeqOverride()`).  Those buffers were sized by the effective count
  while the model-generated `ME()`/`IndF()`/`calc_jac()` bodies always index by
  the compiled state count, so a shortened count overran them -- quadratically
  for `ME()`.  The generated code is now called through a full-size buffer and
  the leading effective block copied back; with no override, which is every
  path rxode2 itself takes, the calls and the numerics are unchanged.

- `rxToIndLin()` -- and therefore `rxSolve(method="indLin")` -- now converts a
  model that mixes `linCmt()` with `d/dt()`.  It walked `$state`, which counts
  the `linCmt()` pseudo-compartments (`depot`, `central`, `peripheral*`); those
  have no `d/dt()` behind them, so it emitted `cmt()`/`indLin()` lines for
  derivatives that do not exist -- one of them the literal R variable name
  `.tmp` -- and the generated model did not parse.  Only the `d/dt()` block is
  converted now; the solved compartments stay with the analytic solver and are
  copied back after each step.  A term reading a `linCmt()` goes to the
  `indLin()` forcing rather than into a rate constant, since a solved
  compartment moves within the matrix-exponential step, and such a forcing takes
  the iterating path so the driver refines it.

- A `df(<state>)/dy(<state>)` Jacobian entry may now reference `linCmt()`.  A
  `linCmt()` call retyped the whole statement, so the entry lost its Jacobian
  routing and was emitted into `dydt()`, where `__PDStateVar__` does not exist:
  the model failed to compile.  For the same reason a `matExp()` rate constant
  or `indLin()` forcing built from a `linCmt()` concentration now reaches the
  `ME()`/`IndF()` functions instead of reading a stale value.

- `rxSensMatExp(calcSens3=)` now carries the `indLin()` forcing at third order,
  as `calcSens` and `calcSens2` already did.  Only the rate-matrix cross terms
  were generated, so third-order sensitivities of a nonlinear model were short
  every term the forcing contributes; the warning that said so is gone.

- The `Al-Mohy` matrix exponential evaluated the wrong Pade numerator below
  degree 13.  The coefficients depend on the degree, and the routine read a
  fixed table -- the degree-13 row -- and truncated it, which is not the
  degree-p numerator.  The answer stayed convergent but only to a few `1e-12`
  where every other backend reaches machine precision, and only against an
  exact solution is that visible.  The row is now built for whichever degree was
  selected.

- The `Al-Mohy` matrix exponential returned a wrong answer for a very large
  matrix norm.  The squaring count was returned as the factor `2^s` in an `int`
  and clamped so it could not overflow, but clamping caps the scaling while
  leaving the norm untouched, so degree-13 Pade ran far outside its range and
  produced a plausible finite number: a one-compartment model with a rate
  constant of `1e20` returned `5.1e-08` for a quantity that underflows to zero.
  The squaring count is now carried as a count.

- `rxSolve(indLinMatExpType=)` now defaults to `"Al-Mohy"` rather than
  `"expokit"`.  With the degree bug below fixed, all four backends agree to
  solver tolerance and take the same steps on every problem tested, and
  `"Al-Mohy"` is the cheapest per exponential: about 4-5% on a Michaelis-Menten
  population and 34% on a stiff van der Pol one, where an exponential-Rosenbrock
  step rebuilds its operator every step and the exponential cache cannot help.
  On a linear model the difference is unmeasurable, the cache serving nearly
  every call.  Results move in the last digits, as any change of exponential
  kernel does; pass `indLinMatExpType="expokit"` to keep the previous one.

- `rxSolve(indLinMatExpType="Al-Mohy")` chose its Pade degree and its scaling
  inconsistently, which could return a silently wrong answer or a solve that
  never finished.  The scaling came from the Al-Mohy-Higham threshold table,
  whose entries each belong to one specific degree, while the degree itself came
  from `indLinMatExpOrder` (default 6) -- so any matrix with a 1-norm up to the
  table's largest threshold, 5.37, was evaluated at degree 6 with no scaling at
  all where the table calls for degree 13.  Both are now taken together from the
  norm, as the `taylor` backend already did.  A two-compartment linear model
  returned `1.8e-06` against about `1e-11` for every other backend, and one
  van der Pol subject at `mu = 95.7866` under an exponential Rosenbrock step ran
  for over 390 seconds -- a bad exponential can make the error estimate
  unsatisfiable, so the step controller shrinks the step without limit instead
  of failing -- where the other backends took 0.03 s.  Both now agree with the
  other backends, and on a 50-subject stiff population `Al-Mohy` goes from not
  completing in 418 s to 0.92 s, the fastest of the four.  Consequently
  `indLinMatExpOrder` no longer applies to `Al-Mohy`; it still applies to
  `expokit`.

- `rxSolve(<function or rxUi model>, method="indLin")` failed with "Can only
  parse scalar data".  With the default `useLinCmt=TRUE` the ODE was first
  rewritten into `linCmt()`, leaving a model with `linCmt()` pseudo-compartments
  and no `d/dt()` for the matrix-exponential conversion to work from.  That
  rewrite is now skipped when `method="indLin"` is requested, so such a model
  integrates its own rate matrix rather than being replaced by the analytic
  solution.

- A steady-state infusion (`ss=1` or `ss=2` with a `rate`) gave a diverging
  solve under `method="indLin"`.  Its solver was the only one that never drained
  the pending-dose queue, which is where the infusion's off record is held, so
  the steady state itself was found correctly and the infusion was then left
  running for the rest of the timeline.  Steady-state boluses and ordinary
  (non-steady-state) infusions were unaffected.

- `method="indLin"` is substantially faster.  The ODE-to-`matExp()` conversion
  ran on every `rxSolve()` call although it is a pure function of the model, and
  cost several times the solve it was preparing for; it is now done once per
  model (`options(rxode2.indLinConvCache=FALSE)` restores the old behaviour).
  The matrix exponential itself was recomputed on every fixed-point pass even
  though the rate matrix cannot change between them, and identical exponentials
  are now reused (`RXODE2_INDLIN_NO_EXP_CACHE` disables this).  Together these
  are several times faster on a nonlinear model and more on a linear one; no
  result changes.

- `indLinRichardson` extrapolated `indLinIteration="exprb32"` with the factors
  for a second-order base step, which exprb32 is not -- it is third order, so
  each level took its leading term down by a constant instead of removing it,
  and the step was sized from an estimate a whole order off.  Asking for a level
  therefore made the answer worse: on a Michaelis-Menten model at `1e-8`,
  `indLinRichardson="always"` delivered `3.7e-6` where `"never"` delivered
  `1.0e-7`.  The tableau now takes both the base order and how far a level
  advances it from the scheme, so `"always4"` is `1.2e-8` for a ninth of the
  steps `"never"` needs.  Only `exprb32` is affected: it is neither the default
  nor reachable from `"auto"`, which never raised its level.

- `rxSolve(indLinForcing=)` chooses how `method="indLin"` carries the
  `indLin()` forcing across one relinearization step.  It was folded into an
  augmented column exactly as a constant infusion rate is, so it was frozen for
  the whole step.  `"ramp"` (the new default) evaluates it at both ends of the
  step and integrates the line between them exactly -- the phi2 term -- with the
  rate matrix taken at the step midpoint; `"constant"` is the previous scheme,
  which reaches the same second order by averaging a start-linearized and an
  end-linearized answer.  It applies to the `"picard"` and `"newton"` schemes;
  the exponential Rosenbrock ones never freeze the forcing.

  Only the endpoint value moves with the iterate, so the rest of the step is
  built once and a pass costs a forcing evaluation and a matrix-vector product
  rather than a matrix exponential.  The converged ramp step is symmetric, so
  its error expands in even powers of the step alone and `indLinRichardson` now
  removes two orders per level instead of one -- third order becomes fourth,
  fourth becomes sixth, fifth becomes eighth.  That is where the difference
  shows up: under the default `indLinRichardson="auto"` a nonlinear model is
  several times to a hundred times more accurate at the same tolerance for the
  same or fewer steps, while with no extrapolation the two are a wash, both
  being second order there.

- `rxSolve(indLinJac=)` chooses where the forcing Jacobian comes from when
  `method="indLin"` needs one, which is only under `"newton"`, `"exprb"` and
  `"exprb32"` -- Picard needs none, so a non-stiff model under the default
  scheme never forms one.  `"symbolic"` uses the model's own analytic Jacobian,
  which the `matExp()` conversion already emits as `df()/dy()` lines, and costs
  no extra forcing evaluations; `"fd"` central-differences the forcing at `2n`
  evaluations.  `"auto"` (the default) takes the symbolic one when the model
  carries it and falls back to finite differences otherwise, which is what
  happens above `getOption("rxode2.indLinJacMaxStates")` states where the
  emission is skipped.

  On cost the two are a wash at compartmental sizes -- within about 25% of each
  other either way from 3 to 16 states, with no consistent ordering, and the
  symbolic emission adds a fraction of a second once at model build.  The
  reason `"auto"` prefers symbolic anyway is exactness rather than speed: an
  exponential Rosenbrock step's order conditions assume the Jacobian is exact,
  and on a stiff van der Pol the symbolic one delivered a smaller error for the
  same work.

- `rxSolve(indLinIteration="exprb32")` adds the Luan-Ostermann third-order
  exponential Rosenbrock pair.  Its embedded second-order member is `"exprb"`
  itself, so the two differ by a computable quantity and it sizes its step from
  that rather than from the extrapolation column -- which is what `"exprb"` has
  to use and why `"exprb"` is held at fourth order.  It is NOT the default and
  is not selected by `"auto"`: measured at matched delivered accuracy it wins
  only on a stiff problem at a loose tolerance, by about 1.2 to 1.7 times, and
  loses elsewhere, badly so on a non-stiff population.  The reason is the cost
  of the third phi function, which needs an augmented matrix three rows wider
  than the plain step; at the small dense systems compartmental models produce,
  widening the exponential costs more than the extra order saves.

- `rxSolve(indLinIteration=)` chooses how `method="indLin"` solves each
  relinearization step: `"picard"` (the previous and only behaviour),
  `"newton"`, or `"exprb"`, an exponential Rosenbrock step that does not
  iterate at all.  Which is cheapest depends entirely on the problem -- on a
  non-stiff model the iteration never limits the step and Picard is cheapest,
  while on a stiff one it is the only thing limiting it -- so `"auto"` (the
  default) starts on Picard and switches only once steps are actually being cut
  for non-convergence.  A model that never needs a Jacobian therefore never
  forms one.  On a van der Pol oscillator integrated over a full relaxation
  period at matched accuracy this is about 39 times faster than Picard at
  `mu = 100` (593 relinearizations against 45,913) and about 426 times faster at
  `mu = 1000` (581 against 1,001,968), which takes a full cycle at that
  stiffness from impractical to routine; a Michaelis-Menten model is left on
  Picard and unchanged.  With both schemes
  given their best extrapolation level, that division holds: Picard is ahead on
  a non-stiff model at working tolerances and the exponential Rosenbrock step is
  ahead on a stiff one, and at a delivered error of 1e-8 on a non-stiff model.
  `"exprb"` runs at fourth order or above, since its error estimate comes from
  the extrapolation column and the third-order one is not reliable enough to
  size a step from.

- `method="indLin"` extrapolates further when it pays.  Each relinearization
  step could previously be raised from second to third order by running it also
  at half length; it can now use a Romberg column of up to four entries (`h`,
  `h/2`, `h/4`, `h/8`) for up to fifth order, at 3, 7 and 15 fixed-point solves
  per step.  `indLinRichardson="auto"` (the default) raises the level as the
  step the controller settles on crosses each break-even.  `"always4"` and
  `"always5"` force the new levels.  On a 200-subject Michaelis-Menten solve
  this halves the time at `atol=rtol=1e-8`, and on a single subject at `1e-12`
  it is over seven times faster than the third-order step.

- `indLinRichardson="auto"` keeps the extrapolation level it has earned for the
  rest of the subject, instead of dropping back to second order at every
  observation and re-earning it.  A step that only needs a few relinearizations
  never reached the break-even, so a model observed at a dozen times ran most of
  its profile at second order however low the break-even was set: on a
  200-subject Michaelis-Menten solve the default took 0.626 s to reach a
  delivered error of 1e-4 where forcing the fourth-order column took 0.098 s.
  It is now 0.112 s, and 0.341 s rather than 0.646 s at 1e-6.  The break-evens
  themselves are also measured rather than derived, and differ between the
  fixed-point and exponential-Rosenbrock steps, whose costs per level differ.  A
  model whose forcing reads no state is unaffected: the matrix exponential is
  already exact for it and there is nothing to extrapolate.

  Two consequences for anyone reading step counts.  A loose tolerance now does
  use extrapolation -- it turns out to pay there too, taking fewer steps than
  the second-order path rather than the same number -- and the delivered error
  at a loose tolerance is much smaller than before, so a ratio of errors across
  a tolerance sweep is no longer a way to read off the order of the default
  path.  Use `indLinRichardson="never"` for that.

- `rxSolve(indLinMatExpType="taylor")` adds a Taylor scaling-and-squaring
  matrix exponential, which needs no linear solve; its degree is chosen per
  call from the norm.  It is as accurate as the default `"expokit"` on every
  problem tested, including a linear system where `"Al-Mohy"` at its default
  order is six orders of magnitude worse.  The default is unchanged: profiling
  puts all of LAPACK at roughly 3% of a solve, so avoiding the linear solve does
  not pay on nonlinear problems.

- `$counts$dadt` and `$counts$jac` report the matrix exponentials computed and
  reused for a `method="indLin"` solve.  Both counters were previously unused on
  this path.

- `method="indLin"` no longer uses the R API from inside the parallel solve.
  The Al-Mohy matrix-exponential backend took its workspace from `R_alloc`, and
  the default expokit backend warned through `RWarn` on a singular Pade
  denominator; neither is safe from a worker thread.  The singular case also
  used to continue with an unfinished matrix, and now reports and returns zeros.

- `method="indLin"` no longer throws from inside the parallel solve.  Two code
  paths in the inductive-linearization solver raised an R-level error from a
  worker thread, which crashes the session rather than reporting an error; both
  now report through the usual per-subject error flag.

- An `indLin(<state>) <- <expr>` forcing that references a compartment is now
  evaluated at that compartment's current value.  The generated forcing
  function took no state vector, so the compartment kept its `NA_REAL`
  declaration and any state-dependent forcing (e.g. Michaelis-Menten
  elimination, `indLin(central) <- -vmax*central/(km+central)`) solved to `NA`
  under `method="indLin"`.  A forcing that references no state is unchanged.

- `method="indLin"` iterates again, so it is inductive linearization rather than
  one relinearization per `hmax` substep.  Within each substep the matrix and
  the forcing are rebuilt at the latest iterate while propagation restarts from
  the substep's starting state, until the states reported by
  `rxModelVars(m)$indLin$wIndLin` stop moving to within `atol`/`rtol`.  Plain
  Picard iteration only barely contracts once the substep is comparable to the
  forcing's own time scale -- a Michaelis-Menten forcing with no linear
  elimination sits right at the stability boundary, oscillating for ~1e5 passes
  -- so each step is relaxed by a secant estimate of the iteration's contraction
  ratio.  Relaxation does not move the fixed point, so the converged answer is
  the undamped one.  Models with no forcing, or with a forcing that reads no
  state, keep the single-pass path and are unchanged.

- Converting an ODE model to `matExp()` form (`rxToIndLin()`, and therefore
  `rxode2(..., indLin = TRUE)` and `method="indLin"`'s auto-conversion) now puts
  the nonlinear part of a right-hand side into an `indLin()` forcing instead of
  into a rate constant.  A rate constant that reads a compartment is not a rate
  constant -- the matrix exponential assumes the rate matrix is constant in the
  states -- and burying the nonlinearity there meant the solver could not
  iterate it.  Michaelis-Menten elimination now converts to
  `indLin(central) <- -vmax*central/(km + central)` with an empty rate matrix
  rather than to `k_central_output = vmax/(km + central)`.  This also removes a
  rate constant that was singular when the compartment was empty.  Because these
  models now reach the iterating solver path, they are far more accurate: a
  one-compartment Michaelis-Menten solve that was about 70% off at the default
  settings is now within about 0.01%.  `rxIndLinStrategy()` and
  `rxIndLinState()` no longer affect the conversion, since no way of factoring a
  multi-state product yields a state-free rate constant; both are kept so
  existing code keeps working.

- `rxSensMatExp()` (`rxToIndLin(calcSens=)`) splits the system the same way.  It
  used to take its rate matrix from the full Jacobian, so for a nonlinear model
  every rate constant read a compartment and the propagated primal was `A(X).X`
  rather than `f(X)`.  The nonlinear part now rides in an `indLin()` forcing, and
  each sensitivity compartment gets its own forcing
  `d(f)/dp + (df/dy).S^p`, at first and second order.  A state-free input term
  (`d/dt(x) = k0 - ke*x`), which the Jacobian never saw, is carried too instead
  of being dropped.  Michaelis-Menten forward sensitivities now match the
  ordinary ODE `calcSens` path, and since the rate matrix is constant the
  matrix exponential is cached across substeps.  A rate constant that reads a
  compartment is a parse error for a sensitivity model as well now.  Third-order
  sensitivities do not yet get a forcing contribution.

- `eventSens="jump"` gets the right event-time (`alag`) jump sensitivity on a
  `matExp()` model that has an `indLin()` forcing.  The `replace()`/`multiply()`
  jump rows need the right-hand side at the pre-event state, which was taken
  from the model Jacobian dotted with the state -- correct only while the whole
  right-hand side is the rate matrix times the state.  With a forcing it is
  short by the forcing's own contribution, which on a Michaelis-Menten model put
  those sensitivities about 3.6% out.  It now comes from the rate matrix and the
  forcing function directly.  This also affects hand-written `indLin()` models,
  not only the ones `rxSensMatExp()` generates.

- `rxSolve(indLinRichardson=)` Richardson-extrapolates each `method="indLin"`
  relinearization step, raising it from second to third order: the step is run
  once whole and twice at half length, and since a second-order step has a
  quarter the error at half the length, the two answers together cancel it.
  That costs three fixed-point solves per step instead of one, so it only pays
  once the tolerance is tight enough that taking far fewer steps outweighs it.
  `"auto"` (the default) decides per interval: after the first accepted step it
  compares the step the controller settled on against what is left of the
  interval, and switches when finishing at that step would take more than 27 of
  them -- the break-even point, since a second-order step needing `N` steps
  becomes a third-order one needing about `N^(2/3)` at three times the cost
  each.  `"always"`/`TRUE` and `"never"`/`FALSE` force the choice.  On a
  Michaelis-Menten model the switch-over lands at about `atol=rtol=1e-5`; at
  `1e-8` `"auto"` takes 544 steps where the second-order step takes 12,865.

- `rxSolve(indLinStepSearch=)` and `rxSolve(indLinMaxIter=)` control the
  fixed-point iteration `method="indLin"` runs inside each relinearization step.
  `indLinStepSearch="secant"` (the default) estimates the iteration's
  contraction ratio from the last two residuals and relaxes by it, which costs
  nothing extra and is what makes an oscillating iteration converge at all;
  `"exact"` spends one more matrix exponential per iteration to locate the
  residual-minimizing factor in closed form; `"none"` is plain, undamped Picard.
  All three converge to the same answer -- relaxation does not move the fixed
  point -- so the choice trades iterations against work per iteration; on a
  Michaelis-Menten model the default is about five times faster than `"none"`.
  `indLinMaxIter` (default 20) caps the iterations per step; running out is not
  an error, since the iteration contracts in proportion to the step and the
  solver reads it as a step that is too long.

- A `matExp()` rate constant that depends on a compartment is now a parse error
  rather than a silently invalid model.  The matrix exponential is only correct
  when the rate matrix is constant over the step, so a `k_from_to` that reads a
  state breaks the method's central assumption; the error names the constant and
  the compartment it reaches and points at `indLin()`, which is where a
  state-dependent term belongs and where the solver can iterate it.  This
  applies to sensitivity models built by `rxSensMatExp()` as well.

- `method="indLin"` chooses its own relinearization step for models with a
  state-dependent `indLin()` forcing, instead of subdividing each interval
  evenly by `hmax`.  The forward answer (matrix built at the step's starting
  state) and the converged backward answer bracket the truth symmetrically, so
  their difference is a local error estimate that costs nothing extra; the step
  is then chosen from it the same way the other adaptive solvers choose theirs.
  `atol`/`rtol` and `maxsteps` now control the accuracy of these models and
  `hmax` only bounds the step.  An iteration that will not converge is treated
  as a step that is too long and is retried shorter rather than reported, so
  stiff forcings that previously failed outright now solve; non-convergence is
  reported only once the step or the step budget runs out.  `$counts$slvr`
  reports the relinearization steps actually taken, where it used to read zero.
  One consequence worth knowing: as with every adaptive method, the solution is
  now a piecewise function of the parameters, which adds a little noise to
  finite-difference gradients taken through it.

  Each step also advances on the average of the two answers the error estimate
  is built from, whose leading errors are equal and opposite, so what is
  propagated is second order where either alone is first.  This costs nothing --
  both are already in hand -- and it is what brings the step count down: the
  error now falls roughly in proportion to `atol`/`rtol` rather than to their
  square root, so the work needed for a given accuracy grows like
  `1/sqrt(error)` instead of `1/error`.  On the Michaelis-Menten model above,
  matching the accuracy the old scheme delivered at its default now takes about
  a twentieth of the steps, and the gap widens the more accuracy is asked for.

  The forward answer is evaluated at the step's starting time as well as its
  starting state, so that it and the converged answer really are the two ends of
  one quadrature.  Evaluating both at the step end cancels the state error but
  leaves the explicit-time error, which silently dropped any forcing that reads
  `t` back to first order: on a Michaelis-Menten model with an `exp(-t)` input
  the error at `atol=rtol=1e-9` falls from 4.6e-03 to 1.1e-07.

- `rxSensMatExp()` no longer emits an `indLin()` forcing that is
  algebraically zero, which had been demoting every sensitivity model with two
  or more compartments to the fixed-point iteration.  The generator splits the
  system term wise as `dX/dt = A.X + F(X)` and keeps whatever `rhs - A.X`
  leaves as the forcing; symengine holds `A_ij * X_j` as a product of a sum and
  a symbol and does not distribute it, so from two compartments up the
  subtraction left a residual that prints as non-zero and is zero.  A
  structurally non-zero forcing is what classifies a model as state dependent,
  so the whole solve took the inductive-linearization driver -- Picard/Newton
  substepping with error control and several exponentials per substep --
  instead of one cached matrix exponential per interval.  One compartment
  emitted no forcing at all, which is why it was the only configuration where
  `matExp()` was competitive.  The residual is now cancelled before it is
  tested, and the same cancellation collapses the un-simplified `k_<cmt>_output`
  constants the split produced (`-q/v-(-q/v-cl/v)` is now `cl/v`), which the
  generated model re-evaluated on every `ME()` call.  An expansion that takes a
  forcing from reading a compartment to reading none is kept however long it
  gets, since that is the difference between the two drivers; everywhere else
  it buys no reclassification and is kept only where it does not lengthen what
  it replaced, so a genuinely nonlinear forcing is untouched.  Measured on an optimized build,
  40 subjects over an irregular 200 point schedule with three sensitivity
  parameters, single thread, the solve is 9.6x faster at two compartments and
  12.5x at three, with
  the solved values unchanged to 3e-14 -- the dropped terms contributed nothing
  but cost.  `bench/indlin_zero_forcing_ab.R` is the harness.

### Serialization

- A saved solver state now round-trips the `indLin()` convergence set
  (`op->indLin`, from `rxModelVars()$indLin$wIndLin`).  Only its length was
  written, so restoring a state for a model with an `indLin()` forcing left the
  set itself empty and the relinearization iteration indexed a null pointer.

- A saved solver state now round-trips the initial-condition and scale vectors
  it claims to.  Their lengths were taken from the distance to the next pointer
  in the `gsolve` slab rather than from the vectors themselves, so they spanned
  the intervening `lhs` and tolerance blocks and no state could be restored at
  all: `rxLoadState()` failed with a size mismatch for every model.  The two
  lengths now travel with the state, which is what the format version is bumped
  to 3 for; a state written by an earlier version is rejected with a message
  asking for it to be re-saved.

### Installation / linking

- `rxode2` again installs and works with `lotri` 1.0.4 (the requirement was
  relaxed from 1.0.5).  Priors (`prior(x) ~ ...`) and repeated blocks
  (`same()`) still need `lotri` >= 1.0.5, and their tests are skipped with an
  older `lotri`.

- On Windows, `STAN_THREADS` and the TBB link are kept when building against
  `RcppParallel` >= 6.2.0, which ships `tbb.dll`/`tbbmalloc.dll` with the
  package again.  `configure` now decides whether to strip the TBB flags by
  looking for the TBB library in `RcppParallel`'s `lib` directory rather than
  by the shape of the `-L` flags it emits, so the TBB-less build introduced in
  5.1.6 is used only with `RcppParallel` 6.0.0--6.1.1, which shipped no TBB
  library on Windows.  (The 5.1.6 release notes had this backwards:
  `RcppParallel` 6.2.0 restored the TBB library on Windows rather than
  dropping it.)

# rxode2 5.1.6

## New features

- Added the event ("jump") sensitivity shape to rxode2's linked
  function-pointer API, so a downstream package can install a model's shape
  from C++ without an R round trip: `rxode2EventSensLoadFull()` (all six dims,
  where the older `rxode2EventSensLoad()` omitted `nParam3`/`useCalcJac`),
  `rxode2EventSensGetDims()`/`rxode2EventSensSetDims()`,
  `rxode2EventSensSetActive()`, `rxode2EventSensDeactivate()`, and
  `rxode2EventSensShapeSize()`/`rxode2EventSensShapeSave()`/
  `rxode2EventSensShapeRestore()`, which snapshot and reinstall a whole shape
  (dims plus the model's dosing-derivative function pointers) through a
  caller-owned opaque buffer.  This lets several peer models with different
  shapes be solved through one shared solve pool, installing each batch's
  shape and restoring the previous one afterwards.

- Added `setIndCmt()` to the function-pointer API, the writer counterpart of
  `getIndCmt()`, so a downstream package can re-base the per-observation `CMT`
  covariate without reaching into `op->cmtCov`/`ind->cov_ptr` by field.
  `getIndCmt()` reports a missing `CMT` as `NA_INTEGER`, distinct from the `1`
  it returns for a model with no `CMT` covariate at all (where every observation
  really is compartment 1), so a caller re-basing the column can leave missing
  rows alone.

## Bug fixes

### Compilation cache

- The compiled-model cache key now includes `eventSensCode`, so two builds of one
  model whose generated C differs -- event sensitivities on vs off -- no longer
  share a `.c`/`.so` path in the rxode2 cache directory.  Previously the second
  build overwrote the first while any model object created earlier kept resolving
  its entry points by name, so it silently began executing the other variant: the
  declared `lhs` width was unchanged but most slots were never written, and
  `rxSolve()` returned whatever was left in the buffer.  A model with no
  event-sensitivity code keeps exactly the prefix it had, so no existing cache
  entry is invalidated (#1171).

### Dependencies

- The suggested `xgxr` is now required to be `>= 1.1.6`.  Its
  `xgx_scale_x_log10()`/`xgx_scale_y_log10()` return the `ggplot2` scale
  itself from that version on, rather than a length-one list wrapping it.

### Installation / linking

- Fixed the Windows build against `RcppParallel` 6.2.0, which no longer ships
  the TBB library there (6.0.0 still built).  `configure` already dropped the
  `-ltbb`/`-ltbbmalloc`
  link flags when they are unavailable, but still compiled with `-DSTAN_THREADS`
  and `-DRCPP_PARALLEL_USE_TBB=1`, which pulls `stan::math`'s `ad_tape_observer`
  (a `tbb::task_scheduler_observer`) into the objects and left undefined
  references to `tbb::detail::r1::observe` at link time.  Those defines are now
  dropped together with the link flags, `stan-math`'s `init_chainablestack.hpp`
  is kept out of the build, and the main thread's AD tape -- which that
  observer would otherwise have created -- is constructed in `src/linCmt.cpp`
  instead (by Jeroen Ooms).

### Solving

- Fixed heap corruption when `simeta()`/`simeps()` resample inside a solve.
  Both go through `simvar()`, which reseeded its threefry stream with
  `getRxSeed1()`; unless `rxSetSeed()` had been called that draws from R's own
  random number generator, which allocates R objects and can trigger a garbage
  collection.  Doing so from an OpenMP worker thread corrupted R's heap, and
  the session then failed later in an unrelated place (`cannot get data pointer
  of 'NULL' objects`, `'rho' must be an environment`, `corrupted double-linked
  list`, or a segfault).  The in-solve resample now draws from a per-thread
  engine seeded on the main thread and touches no R API.

- The `simeta()`/`simeps()` resample no longer replays the simulated
  parameters.  Its engines are keyed off a threefry draw rather than off the
  `runif()`-derived seed handed out at solve setup, which `rxSolve()` goes on
  to reuse for the simulated `omega`/`sigma` deviates; a resampled `eta` could
  therefore come out exactly equal to another subject's simulated `eta`.

# rxode2 5.1.5

## New features

- `library(rxode2)` is faster.  `.onLoad()` no longer calls
  `requireNamespace()` on the suggested packages (`pillar`, `tibble`,
  `arrow`, `dplyr`, `nlme`, `units`, `digest`) before registering their
  S3 methods.  The registration helper already installs an `onLoad`
  hook when the other namespace is not loaded yet, so the eager loads
  only added startup cost; the methods are still registered at the same
  point in time from the user's perspective.

- `rxControl(sigdig=)` now derives the ODE solver tolerances with one
  solver-independent formula -- the same for stiff, non-stiff and auto-switching
  solvers.  The `rtol` exponent IS `sigdig` and `atol` sits three orders below it:
  `rtol = 10^(-sigdig)` and `atol = 10^(-sigdig-3)`.  The sensitivity tolerances
  match the main solve (`rtolSens = rtol`, `atolSens = atol`), since gradients and
  covariances are built from them, and the steady-state tolerances run one order
  looser (`ssRtol = ssRtolSens = 10*rtol`, `ssAtol = ssAtolSens = 10*atol`).  This
  matches how `nlmixr2est` derives solver tolerances from its optimization
  `sigdig`, so the same `sigdig` means the same thing whether it is used for
  estimation or for a plain `rxSolve()`.

  `sigdig` remains `NULL` by default and continues to have no effect unless you
  pass it, so solves that do not name `sigdig` are unchanged.

  Two notes for callers who do pass it.  First, the mapping is keyed to `sigdig`
  as a request for that many significant digits, which for small `sigdig` is
  *looser* than what the previous symmetric `atol = rtol = 0.5*10^(-sigdig-2)`
  gave: at `sigdig = 4`, `rtol` moves from `5e-7` to `1e-4`, which is also looser
  than the `1e-6` default `rtol` (`atol` moves the other way, from `5e-7` to
  `1e-7`).  If you were using `sigdig` to tighten a solve, raise it or set
  `atol`/`rtol` directly.  Second, each tolerance is resolved independently and
  only when you did not supply it, so an explicit `atol`/`rtol` overrides the main
  solve but does not propagate to the sensitivity or steady-state tolerances --
  set those directly if they should change too.
- The SUNDIALS public headers are now vendored into the package
  (`src/sundials_inc/`) alongside the already-vendored SUNDIALS C sources,
  and the `LinkingTo: sundialr` dependency has been dropped.  This
  guarantees the vendored sources always compile against headers from the
  same SUNDIALS release, instead of silently drifting when sundialr updates
  its bundled SUNDIALS (#1155).  The vendored include is injected via
  `PKG_CPPFLAGS` so it precedes the LinkingTo include flags; otherwise the
  older SUNDIALS copy bundled inside StanHeaders would shadow it.

- `rxSerialize()` now writes the base R types only (`"xz"`, `"bzip2"`,
  `"base"`); `qs2` is no longer a write format.  `rxDeserialize()` still reads
  `qs2`/`qdata`-serialized data and base91-encoded strings, so objects stored
  by earlier versions remain readable.  Test data was converted from `.qs2` to
  `.rds`.

## Bug fixes

### Serialization

- `qs2` moved to `Imports`.  `rxDeserialize()` used it without declaring it
  anywhere, and because the call sites named the package as a string, the
  dependency was invisible to `R CMD check` as well.  Environments that build
  their library from the declared dependency graph could therefore end up
  without `qs2` and fail to read objects stored while `qs2` was an allowed
  `rxode2.serialize.type` -- for example the `origData` slot of fits saved by
  earlier versions.  `qs2` is now only ever read, never written.

### Error models / transformations

- The first and second derivatives of the Yeo-Johnson transform (`rxTBSd()` and
  `rxTBSd2()`) had the wrong sign for negative values when `lambda` was exactly
  `2`.  There `yj(x) = -log(1 - x)`, so the derivatives are `1/(1 - x)` and
  `1/(1 - x)^2`, both positive; the special case returned them negated, which
  also contradicted the general formula's limit and made the derivative
  discontinuous in `lambda` at `2`.  Since Yeo-Johnson is monotone increasing,
  its first derivative must be positive everywhere.

- Review of the fix above found further errors in the same transform family
  (all pre-existing, none introduced by that fix):
  - `rxTBSd2()` returned a wrong second derivative for the `logit` transform
    (an algebra error in the closed form) and for the composed
    `logit + yeoJohnson` / `probit + yeoJohnson` transforms, where the chain
    rule used the first Yeo-Johnson derivative in place of the second and
    dropped the inner-transform curvature term.
  - `rxTBSi()` did not invert the composed `logit + yeoJohnson` /
    `probit + yeoJohnson` transforms: it applied the forward Yeo-Johnson
    transform (or skipped it entirely) instead of the inverse, so
    `rxTBSi(rxTBS(x))` did not return `x` for `lambda != 1`.  This affected
    simulation back-transforms of those error models.
  - The `lambda` gradient of the transform log-Jacobian (`powerDL`, used by
    estimation routines) was wrong on the negative Yeo-Johnson branch
    (`-log1p(x)` instead of `-log1p(-x)`, `NaN` for `x < -1`), returned a
    spurious `0` at exactly `lambda == 1` for `boxCox`/`yeoJohnson`, was
    missing the `probit + yeoJohnson` case (returned `NA`), and returned a
    spurious `log(x)` (instead of `0`) for the lambda-free `lnorm` transform.
    The log-Jacobian itself (`powerL`) clamped the wrong term in its `logit`
    guard, giving an unprotected `log(0)` at the upper bound.
  - For `boxCox`/`lnorm`, `rxTBSd()` and `rxTBSd2()` returned the clamp
    constant `sqrt(.Machine$double.eps)` itself for `x` at or below the clamp
    instead of clamping `x` and evaluating the derivative formula, making the
    derivatives discontinuous (and ~15 orders of magnitude too small) at the
    boundary.  The clamp now feeds the usual formula, matching how every other
    transform in the family handles the guard.

### Estimation / symengine translation

- The symbolic derivatives of the relational operators (`>`, `<`, `>=`, `<=`)
  are now centered on the discontinuity `a == b`: the `atanh(2*tol - 1)` shift
  that placed the smoothed nascent-delta bump at `a - b ~ +/-0.46` was removed.
  Since the forward pass evaluates relationals as hard booleans, the shifted
  bump gave sensitivity/exact-gradient consumers (e.g. FOCEI's analytic
  gradient paths) a spurious derivative in a band next to the threshold; the
  centered rule makes the derivative consistent with the forward value.  This
  also makes the first derivatives of `abs()`, `min()`, and `max()` exact away
  from the boundary (#1159).

### Solving

- Fixed heap corruption when `OMP_NUM_THREADS` is set below the number of
  cores a solve asks for -- as it is on CRAN check machines, which set
  `OMP_NUM_THREADS=2`.  The extra-dosing pools were sized once when the package
  loaded, from `omp_get_max_threads()` (which honors `OMP_NUM_THREADS`), but
  they are indexed by the solving thread id, which is bounded by `op$cores`;
  `rxSolve(cores=)` overrides `OMP_NUM_THREADS` through OpenMP's `num_threads`
  clause.  Every thread past the first `OMP_NUM_THREADS` therefore wrote off
  the end of those arrays, corrupting the heap and crashing the session later
  in an unrelated allocation.  The pools now grow to cover `op$cores` at solve
  setup, like the other per-thread pools.

- Fixed an out-of-bounds thread index that could segfault a solve.  The
  internal thread id used to slice the per-thread solving buffers was not
  bounded by the number of threads those buffers were allocated for
  (`op$cores`).  A larger id read past the end of `gInfusionRate[]` -- an
  array of pointers -- and the resulting garbage pointer crashed
  `iniSubject()`; the flat per-thread arrays were silently overrun in the
  same way.  The id is now clamped to the last valid slot, matching what
  `rx_get_thread()` already did.

- Fixed a cross-subject leak in batched multi-subject `linCmt()` solves: the
  per-thread inter-event amount buffer was never cleared between subjects, so
  with `cores < nSub` every subject after the first on a thread could start
  from the previous subject's compartment amounts (surfaced by a modeled
  `alag()`) (#1153; by Hidde van de Beek).

- `delay()`/`past()` models containing an `if`/`else` block failed to solve
  with `unexpected 'else'`: the DDE helpers parsed the `rxNorm()` text
  directly, which puts `}` and `else` on separate top-level lines; the
  normalized text is now parsed wrapped in a `{ }` block.  In addition, a
  `past()` history inside an `if`/`else` branch is now rejected with a clear
  error (it was invisible to validation), and delay-duration root-variable
  resolution now sees assignments made inside `if`/`else` branches (#1151).

### Event tables

- `ev$id` on an event table now returns the per-row `id` column (matching
  `as.data.frame(ev)$id`) instead of the unique subject ids, so idiomatic
  subsets like `ev[ev$id == 3, ]` and per-subject assignments like
  `ev$wt <- 50 + 20 * ev$id` no longer silently recycle a short vector; the
  unique ids remain available via `ev$env$ids`.  `[.rxEt` now errors on a
  logical row index whose length matches neither 1 nor the number of rows,
  and columns assigned with `ev$col <- value` (new covariates as well as
  previously hidden canonical columns such as `cmt`) now round-trip through
  `as.data.frame(ev)` (#1154).

- Columns assigned explicitly on an event table (`ev$wt <- 70`) are now shown in
  the tibble printed by `print(ev)`, in `ev$get.EventTable()`, and in the
  compressed preview printed for `ev$get.dosing()`/`ev$get.sampling()`, matching
  `as.data.frame(ev)`.  They were kept and used when solving, but never
  displayed, so they looked like they had disappeared (#1154).

- `ev$get.dosing()` and `ev$get.sampling()` now print the same columns
  `print(ev)` does regardless of how the event table is stored internally.
  Previously an un-grouped table printed every internal column, including
  hidden ones such as `low`/`high`/`dur` and covariates that only rode along
  with an imported data frame, while a compressed one printed only the shown
  columns.  Every column is still present on the returned data frame for
  programmatic access, a column added or renamed on the returned frame still
  prints, and `dplyr` verbs turn it back into a plain data frame the way they
  already did for `rxEt` -- including the column verbs (`select()`,
  `relocate()`), which subset with `[` rather than going through
  `dplyr_reconstruct()`.

- Explicitly assigned columns now survive a round trip through a data frame.
  `as.data.frame()` tags them in a `rxEtExtraCols` attribute that `et()`,
  `as.et()` and `$import.EventTable()`/`$importEventTable()` read back, so
  `et(as.data.frame(ev))` keeps showing `wt` instead of demoting it to a hidden
  imported covariate.  A data frame built by hand carries no tag, so its
  covariate columns stay hidden as before.

- `as.data.frame()` on an event table still hides covariate columns that simply
  rode along with an imported data frame (`et(data)`), while showing columns
  assigned explicitly on the event table (`ev$wt <- 70`, #1154).  The covariate
  is still used when solving.  Showing every non-canonical column broke code
  that imports events and then joins its own covariates back onto
  `as.data.frame(ev)`, since the join produced `wt.x`/`wt.y` and the model
  parameter disappeared.

### Model compilation

- The `parsed_md5` of a model no longer depends on how many models were built
  before it in the session.  `linCmtSens` was folded into the hash but only
  assigned *after* the model was parsed, so the first build of a session hashed
  with an unset value and every later build hashed with the *previous* call's
  value.  Because the compiled DLL is named from `parsed_md5`, the same model
  could get two different cache keys (and hence a redundant recompile) depending
  on build order.  It is now set before the parse.

### Installation / linking

- `RcppParallel` is now a runtime import (added to `Imports` with an
  `importFrom`), so its shared library is loaded into the process before
  `rxode2`'s.  `rxode2` links against `RcppParallel` (`-lRcppParallel`); with
  `RcppParallel` only in `LinkingTo` its DLL was not guaranteed to be loaded
  first, so on Windows `library(rxode2)` could fail with `LoadLibrary failure:
  The specified module could not be found`.  This surfaced with RcppParallel
  6.0.0, which statically links TBB and no longer ships the `tbb.dll` stub that
  previously happened to pull the library in.

- On Windows with RcppParallel >= 6.0.0 (which statically links TBB through
  Rtools and no longer loads `tbb.dll`), the stale `-ltbb`/`-ltbbmalloc` flags
  and the `-L` path to RcppParallel's old dynamic TBB directory that
  `StanHeaders::LdFlags()` still emits are stripped at configure time, so the
  rxode2 DLL no longer records an unresolvable runtime dependency on
  `tbb.dll`.  The strip is keyed to that stale `-L<RcppParallel/lib>`
  signature, so a future StanHeaders that emits corrected flags -- or a
  user-supplied TBB via `TBB_LINK_LIB`/`TBB_LIB` -- is left untouched (#1161).

- The vendored SUNDIALS `*NewEmpty` constructors now allocate with `calloc`
  instead of `malloc`, so any struct fields added by a newer SUNDIALS
  release are NULL (and safely ignored) rather than uninitialized (#1155).

# rxode2 5.1.4

## Bug fixes

### Model piping

- Model piping no longer shares the `meta` environment by reference between
  the original and the piped model.  `.newModelAdjust()` assigned the previous
  model's `meta` env directly (to retain sticky items), so both models shared
  one env -- including the cached simulation model (`$meta$.simModelBase`).
  Whichever model was solved first cached its simulation model for both, so a
  piped model could silently drop an appended compartment/state (e.g. a
  `nonmem2rx` import: `mod %>% model(d/dt(AUC) <- f, append=TRUE)`) or the
  original model could silently gain the piped model's states/estimates.  The
  meta env is now copied via `.copyEnv()` (which drops `.simModelBase`), so
  each model keeps its own cache.

### Compilation

- Silenced the CRAN `-Wlto-type-mismatch` warnings seen with LTO/gcc builds.
  The `rxSolveWarnPush()` forward declaration in `src/init.c` was missing the
  variadic `...` of its definition, and the ODEPACK `/DLS001/` common block was
  declared with two inconsistent (but memory-equivalent) layouts across the
  LSODE/LSODA step routines.  Both are now declared consistently; the fixes are
  layout-preserving and the Fortran solvers produce identical results.

# rxode2 5.1.3

## New features

- `rxOptExpr()` gains `chunkLines` and `parallel`, to optimize a large
  machine-generated model (a sensitivity- or Jacobian-augmented model) in
  contiguous cost-balanced chunks rather than in a single pass.

- Delay differential equations: `delay(state, T)` evaluates an ODE state at
  `t - T` (Monolix semantics), with `past(state, T) <- expr` defining the
  pre-history.  Delayed states are interpolated from the solver's dense output;
  delay models default to the `"dop853+ros4"` composite and cap the step size
  to the smallest delay.  The dense-output/history machinery is adapted from
  the 'dde' package (Rich FitzJohn, Wes Hinsley, Imperial College), whose
  authors are added as contributors.

- Forward sensitivities for delay models, so `delay()` models estimate with
  gradient-based methods such as FOCEi.  Parameter-dependent delays are
  supported at first order (`rxDelayD()`); second/third order are generated for
  constant delays (`rxDelayD2()`/`rxDelayD3()`) and rejected for
  parameter-dependent delays (use a numeric or Gauss-Newton Hessian there).

- Many new ODE solver methods: a large suite of explicit Runge-Kutta tableaus
  (orders 3-14), stiff Rosenbrock and implicit Runge-Kutta methods (`"ros43"`,
  `"ros6"`, `"radauiia5"`, `"gauss6"`, `"sdirk43"`, `"backwardEuler"`, ...),
  symplectic steppers, SUNDIALS CVODE (`"cvode"`, linear solver selectable via
  `cvodeLinSolver=`), and LSODE/BDF.  Implicit methods auto-generate an
  analytic Jacobian.  New helpers `rxIsStiff()`, `rxIsNonStiff()`,
  `rxIsImplicit()`, `rxIsDense()`, and `rxIsAutoSwitch()` classify methods; see
  the new "ODE solvers" article.

- AutoSwitch composite methods written `"primary+secondary"` (e.g.
  `"dop853+ros4"`): a non-stiff primary with reactive fallback to a stiff
  secondary, in both the standard and dense-output paths.

- Adjoint sensitivity solving: `rxSolveAdjoint()` and `rxSolveAdjointRk4()`
  return the same `rx__sens_<state>_BY_<param>__` output as forward
  sensitivities via a backward sweep.  Exact discrete adjoints exist for the
  one-step methods (`"s"` suffix, e.g. `"dop853s"`), `"liblsodaadj"`, and
  `"cvodesadj"`, including event jumps (dose/reset/replace/multiply), modeled
  `alag`/`rate`/`dur`, and steady state.  Stiff adjoint and forward-sensitivity
  solvers integrate the augmented system with its analytic Jacobian.

- Jump sensitivities for dosing events (based on
  https://github.com/dkaschek/EventSensitivities), replacing finite differences
  as the default (`rxode2.eventSens` option: `"jump"`, `"fd"`, `"both"`).
  Hybrid jump sensitivities are used for matrix exponential and `linCmt()`
  models (up to 3rd order for the ODE/matrix exponential cases).

- Automatic conversion of linear ODE models to `linCmt()` at solve time
  (`rxSolve(..., useLinCmt=TRUE)`, the default), passing detected PK parameters
  explicitly.  Handles a central sub-system with an output-only peripheral
  observable; systems `linCmt()` cannot represent stay explicit ODEs, and a
  conversion that will not compile falls back to the ODE (only rxode2).

- Adaptive dosing helpers (`bolus()`, `infuse()`, `replace()`, etc.) now work
  inside `linCmt()` and mixed `linCmt()`+ODE models, with Jacobian handling of
  the dosing events; `odeToLin()` preserves and renames them when converting.

- `linCmt()` sensitivity (`linCmtB`) solves now run in parallel across subjects
  on the default forward-mode AD Jacobian path (`linCmtSensType="AD"`), which is
  stack-local with no shared Stan arena.  The reverse-mode AD (`"ADr"`) and
  finite-difference paths remain single threaded.

- Inductive linearization and matrix exponentials rewritten with a more
  NONMEM-like interface (automatic ODE->syntax translation retained) and
  symbolic-differentiation gradients.

- Added a forward automatic-derivative linear compartment model.

- `ar(cor)` residual term simulating continuous-time AR(1) residuals for
  normal, t, and cauchy error models, addable per endpoint alongside any
  transform; `cor` is in `[0, 1)` and the lag correlation decays as
  `cor^(time gap)` (Karlsson, Beal and Sheiner 1995).  Estimation is supported
  in nlmixr2est (nlm and focei families).

- `lag0()`/`lead0()`/`diff0()`: like `lag()`/`lead()`/`diff()` but return `0`
  instead of `NA` when there is no prior/following record.  A calculated
  variable may now reference itself through `lag()`/`lag0()`/`diff()` (a
  first-order recurrence); a non-lag self-reference is still a required input
  parameter.

- `rxOmegaVarCovDeriv()`: non-Cholesky `Omega` path returning `Omega^{-1}`,
  `log|Omega|`, and their first/second derivatives with respect to each free
  variance-covariance element.

- `rxExpandSens3_()` generates analytic third-order forward sensitivity
  equations; `.rxSens()` gained a `vars3` argument.

- For downstream packages: `rxSetSolveAtolRtol()`/`rxGetSolveAtolRtol()` in the
  C function-pointer API, and `setRxThreadId()` so a package can drive the
  per-subject solve from its own OpenMP team.

- `rxTest()` test blocks now muffle stray progress messages (e.g. "calculate
  sensitivities"); set `options(rxode2.test.verbose = TRUE)` to see them.
  Messages asserted with `expect_message()` are unaffected.

- `coef()` methods for `rxUi` models (and model functions).  By default
  `coef()` returns the fixed-effect (`theta`) estimates; `coef(model,
  level = "omega")` returns the random-effect variability matrix and
  `coef(model, level = "all")` returns both.  `nlme::fixef()` continues to
  return the fixed effects.

## Bug fixes

- The C accessors exposed through the function-pointer API (`getRxNsub()`,
  `getSolvingOptions()`, `getSolvingOptionsInd()`, and the other `rx_solve*`
  accessors) no longer segfault when handed a `NULL` or uninitialized solve.
  They fall back to the global solve; a scalar counter/flag accessor (`nsub`,
  `nall`, `nobs`, `npars`, ...) simply reports zero before any solve, exactly as
  before, so downstream code that probes those counts at load time keeps working
  (for example babelmixr2's PopED integration, which queries them from
  `.onLoad`).  An accessor that must dereference a per-subject record
  (`getSolvingOptionsInd()`) instead raises a normal catchable R error stating
  that the solving environment is not set up, rather than dereferencing a `NULL`
  pointer and crashing the R process.  This hardens downstream packages that call
  an accessor before their solve pointer has been populated (for example a cold
  first `nls`/`nlm` fit in `nlmixr2est`).

- A Jacobian entry `df(state)/dy(THETA[n])` or `df(state)/dy(ETA[n])` (a
  bracketed parameter reference, which the grammar accepts) no longer segfaults.
  The synthetic `_THETA_n_`/`_ETA_n_` symbol was never registered, so its index
  stayed `-2` and the model validator read `tb.ss.line[-2]` out of bounds.  This
  crashed `nlm`/FOCEi fits that re-parse their generated `calcJac` model (whose
  parameters are `THETA[n]`) in the residual/table step -- notably for a
  delay-differential-equation model whose delay parameter appears in a product
  of delayed states.

- `past(state, tau)` on a state with no `d/dt(state)` now reports that cleanly
  instead of corrupting the heap.  The error path appended nothing to the
  message buffer and then trimmed a trailing `', ` that was never written,
  moving the write offset before the start of the buffer; the damage surfaced
  as a `double free or corruption` abort on a *later*, unrelated parse rather
  than at the offending model.  The message now names the property
  (`'past(G)' present, but d/dt(G) not defined`), and a property with no
  message branch can no longer underflow the buffer.

- `rxOptExpr()` no longer fails on a model that uses `past(state, tau)` and is
  long enough to be optimized in chunks.  A `past()` line only parses in a
  chunk that also holds the matching `d/dt()`, and sensitivity augmentation
  appends `past()` after every `d/dt()` -- so it reliably landed in a chunk of
  its own.  It is now disguised for the duration of the optimization like any
  other compartment-scoped left-hand side, and restored byte-exactly
  afterwards.  Together with the fix above this unblocks estimating a
  non-constant-history DDE (e.g. the rheumatoid arthritis model of Koch et al.
  2014, J Pharmacokinet Pharmacodyn 41:291-318, Example 6).

- `rxAppendModel()` now warns (instead of erroring) when the appended models
  have no variables in common, so the combined model is still returned; use
  `common=FALSE` to suppress the warning (#520).

- `rxFixPop()` no longer tries to literally substitute a fixed mixture
  proportion (`mix()`).  A mixture proportion must stay a named model-block
  variable, so substituting its value made the re-parse throw from `mix()`
  ("the probabilities in a mixture must be in the model block ..."); a downstream
  caller wrapping `rxFixPop()` in `try()` leaked that error to the console during
  otherwise-successful mixture fits.  Fixed mixture proportions are now excluded
  from the substitution.

- Tests that use datasets from the suggested `nlmixr2data` package (`theo_sd`,
  `warfarin`, `nmtest`) now guard their use with
  `skip_if_not_installed("nlmixr2data")`, so the test suite runs cleanly when
  `nlmixr2data` is not installed (#95).

### Estimation / symengine translation (`rxFromSE()`)

- Convert raw R comparison/logical operators (`>`, `==`, `&`, ...), not only
  their `rxGt()`/`rxEq()` symengine forms; fixes "user function '>' requires 0
  arguments" in FOCEi models with inter-occasion variability
  (nlmixr2/nlmixr2#390).

- Recognize bare relationals on the second conversion pass of a `Subs()` over a
  `Derivative()`; unblocks FOCEi IOV models that also have a between-subject
  eta on a parameter without IOV.

- The numeric-constant canonicalization now evaluates operands in `baseenv()`
  only and guards zero-length results, fixing an "argument is of length zero"
  error and silent substitution of user-workspace variables (#1109).

- A trig function (`sin`/`cos`/`tan`) whose argument is a compound expression
  divided by something (for example `sin(2 * 3.14 * (time - mtime1) / period)`)
  no longer drops its whole argument.  The division branch fell through without
  returning when the numerator was not a single token, so the argument became
  `NULL` and the emitted C code was `sin()` -- which failed to compile with "too
  few arguments to function 'sin'".  Such models (for example an enterohepatic
  gallbladder model with a sinusoidal release) now build and fit
  (nlmixr2/nlmixr2est#513).

### Model parsing / mu-referencing

- Summing two or more population parameters in an expression that has no
  random effect (for example a combined residual error
  `W <- sqrt(sigma.1. + sigma.2.)`) is no longer misreported as
  "2+ single population parameters in a single mu-referenced expression".
  That check now fires only for a genuine mu-referenced expression (one that
  also contains an eta), and the message names the parameters that were
  actually summed instead of the first parameters in the model (#471).

### Delay models

- `calcJac=TRUE` rewriting (also used by the stiff `ros4`/`dop853+ros4` path)
  no longer breaks delay models declaring literal `THETA_n_`/`ETA_n_`
  parameters: constant `~` intermediates stay bound, the literal names are
  restored, and `past()` history lines are re-emitted.

- A state read by `delay()` is always kept as a real ODE, so delayed states
  named like sensitivities (`rx__sens_*`) keep their defining `d/dt()` and can
  use the stiff/dense composite directly.

- Delay models whose analytic Jacobian cannot be generated now fall back to
  `dop853` (dense) instead of `liblsoda`, which recorded no delay history and
  silently returned pre-history values.

- An lhs reading `delay()` is now reported correctly in the output data frame
  (#1140).  The dense delay history was freed at the end of each subject's
  solve, so the post-solve lhs recalculation returned the constant pre-history
  (0) at every record even though the delayed value drove the ODE.  The history
  is now kept until `rxSolveFree()` releases the subject, which also plugs a
  leak on the discrete-adjoint (`rk4s`) path where it was never freed.

### `linCmt()` models

- Fixed a compartment-indexing bug where a model with both an error model and
  an in-equation compartment reference (e.g. `Cp <- peripheral1 / vp`) read an
  unwritten slot.

- `tad(<state>)`/`tlast(<state>)` no longer return `NA` or the wrong value when
  the model also declares an extra `cmt()` for an algebraic observable
  (nlmixr2est#685).

- The automatic `linCmt()` conversion no longer fires on a nonlinear model
  whose nonlinearity is written through a state-derived observable (e.g.
  Michaelis-Menten via `Cc <- central / vc`).

- The automatic `linCmt()` conversion no longer changes results when the event
  data addresses a compartment (in a dose or an observation record) by the
  *name* of an ODE compartment the conversion renames (e.g. an ODE `centre`
  compartment addressed as `CMT = "centre"`, which the conversion renames to
  `central`).  Such a solve now falls back to the original ODE model instead of
  routing the record nowhere and returning all-zero predictions.

- Fixed the automatic `linCmt()` conversion cache reusing the first model's
  initial estimates for a later model that shares the same `model({})`
  equations but has a different `ini({})` block, which made structurally
  identical models with different parameters return identical predictions.

- Fixed the string form of the compartment argument in the adaptive dosing
  helpers (e.g. `bolus(50, cmt = "depot")`).

### Solving

- Zero the LSODA solver work memory on allocation (`alloc_mem`, `calloc` instead
  of `malloc`).  The shared work block (Nordsieck history `yh`, Jacobian
  workspace `wm`, `acor`/`savf`, ...) was left uninitialised and parts are read
  before the integrator writes them on some paths (e.g. a first stiff/BDF step at
  an extreme point), making a solve non-deterministic.  Surfaced by valgrind as
  reads of uninitialised LSODA memory inside FOCEi/impmap inner solves, and
  downstream as an occasional blown-up importance-sampling fit run after a prior
  (parallel) fit.  Solving is otherwise unchanged.

- `lag()`/`diff()` (and `first()`/`last()`) previously returned a constant
  instead of the prior record's value for calculated variables and time-varying
  covariates; they now read the prior record (`NA` on each individual's first
  record) and work through the estimation/symengine path.  Only
  `lag(x, 1)`/`diff(x, 1)` are supported for calculated variables.

- Bug fix for `mix()` models and `iCov` models.

- The `rxMemoryEstimate()` RAM detection no longer calls the defunct
  `utils::memory.limit()` (which warned on every Windows solve); total RAM is
  now queried natively in C (`GlobalMemoryStatusEx` on Windows,
  `sysctl` on macOS, `sysconf` on Linux) and available memory reuses the
  allocator preflight estimate (`rxAvailableMemoryBytes()`).  This also drops
  the `memuse` suggested dependency and the shell-command fallbacks.

- Fixed out-of-bounds heap reads (AddressSanitizer-confirmed; results
  unchanged): `rxSolve()` parameter setup when subjects share one event table
  in an `nsim > 1` sorted solve; `syncIdx()` dose-index lookup; `cvPost()` with
  a 1x1 `omega`; `linCmt.h` `linCmtStan2ssInf8`; `etTran()` `combineDvid`;
  `rxDerived()` `derived1`.

# rxode2 5.1.2

- `geom_cens()` / `stat_cens()` no longer emit "Ignoring unknown
  aesthetics" warnings when censoring aesthetics are mapped.
  Documentation corrected to describe the two supported lowercase
  forms: `lower`/`upper` (both required) or `cens` (with optional
  `limit`). The two forms cannot be mixed, `lower` and `upper` are
  now required together, and `limit` without `cens` is rejected
  rather than silently ignored.

- Checks for `is.loaded()` before loading a rxode2 model.  This helps fix
  the m1 ODR issue shown in nlmixr2est.

- Moved `dim.rxEt()` here instead of in nlmixr2est

# rxode2 5.1.1

- Various low level fixes to allow `nlmixr2est` to have parallelized
  focei.

- Parallelized the `rxode2` data.frame creation.

- Added parallel solving `mirai` for clusters and HPC support.

- Added out of memory solve using `arrow`/`duckdb`.  These
  out-of-memory (`rxSolveOom`) solves behave like a standard
  solved object: it prints the `$params` and `$inits` (mirroring the
  `rxSolve` console output), supports `$`, `head()`, `nrow()`,
  `ncol()`/`dim()` and the usual `as.data.frame()`/`as_tibble()`/
  `as.data.table()` coercions, and exposes the per-subject parameter
  table and initial conditions that are now persisted alongside the
  chunked data.  A DuckDB query layer over the parquet chunks is used
  for lazy access (`head()`, single-column extraction, schema) when
  available.  The chunks can also be queried lazily with `dplyr` (via
  `as.arrow()` or `arrow::to_duckdb()`) so that filtering and
  aggregation are pushed down to the on-disk chunks and a possibly
  out-of-memory result never has to be fully materialized.  The
  storage/query engine can be pinned with the
  `rxode2.oom.backend` option (`"auto"`, `"duckdb"`, `"arrow"` or
  `"rds"`); the option is also forwarded to parallel (`mirai`)
  workers.

- Use ALTREP for `id`, `sim.id`, repeated simulation event columns
  (`evid`, `cmt`, `ss`, `amt`, `rate`, `dur`, `ii`, `time`),
  covariates and kept variables when blocks are identical across
  simulations; falls back to filled out columns when runtime event
  mutation is detected (`evid_()` push growth / per-individual event
  reallocation). Also factors cannot currently be represented by
  altrep, so they are forced to be fully represented.

- Change compile flags and compiler directives for rxode2 models to
  speed up how they run.

- Have a pre-allocated context pool for lsoda in both liblsoda and
  lsoda (faster because memory doesn't need to allocated and
  deallocated so often)

- Change OMP scheduling to dynamic to try to help load-balance the ode
  solving per subject.

- Simulation normal random numbers before integrating them into your
  solve.

- Add `evid_()` function to allow arbitrary doses and observations in
  a rxode2 model.

- Add `splitBolus()` function to split or relocate doses in the final
  output.  This is done at translation time (but is respected by
  `evid_()`) so in general is a bit faster then arbitrary doses in an
  estimation step for `nlmixr2`

- Add `%%` operator to valid rxode2 syntax

- Create per-individual ODE solving tolerances for use in focei.

- Fix potential security and memory-management issues that could lead
  to crashes or undefined behavior including integer overflow

- Change `dop853` to allow per state tolerances and parallel solving
  like `liblsoda`.

- Change `dop853` to be able to use `dense=TRUE` for the 8th order
  dense polynomial interpolation between dosing events.

- Now `dop853` can be parallelized per thread.

- Change mtime state-based dosing to use less memory.

- Add `plogis()` translation inside `rxode2` to it's c-based `expit()`
  functions

- Refactored `et()` to be mostly in R, fixing many issues (#722 , #725, #858,
  #732, #723, #721, and #724) and allowing dosing/sampling windows to
  use `ii`, `addl` and `until` (realized immediately)

- Add `linToOde()` convert `linCmt()` models to ODEs.

- Fix IOV simulation issue observed in #982.

- Fix sticky variable calculation (#1013, #1025)

- More easily identify initial conditions (#948)

- Fix sensitivities in the `linCmt()` that did not match the ODE (#1018, #1012)

- Added in-solve addition of observations (`obs()`), bolus doses
  `bolus()`, infusion doses `infuse()` or `infuseDur()`, system resets
  `reset()`, compartment replacement `replace()`, multiplicaton events
  `multiply()`, and phantom/transit compartment events `phantom()`.
  For more granular control you can also use `evid_()`.

- Refactor string comparison in `rxode2` so that it is actually doing
  an integer comparison when running the ODE solving routine
  (simulation and estimation) instead of using a string comparison.
  It makes using strings like (sex == "male") run faster.

- Add `rxMemoryEstimate()` and `rxMemSummary()` to estimate the amount
  of memory that is required for a rxode2 solve.

- Add `tolFactor`, a per individual change of the tolerances to be
  used in solving. This is used have individualized tolerances from
  `nlmixr2est`.

- Add `serializeFile` as an option to save the rxode2 C fitting data and
  then restore as needed.

- Add out of memory solve capabilities

# rxode2 5.0.2

- Allow state-dependent `dur()`, `rate()`, `alag()`, `mtime()` now
  allow states to modify their behavior.  The state value at the time
  of the event is used to calculate any changes.

- Fix: all six ODE solve loops now use precomputed `timeThread` values for
  event times instead of recomputing via `getTime_()` with `ypNA`, preventing
  NA propagation for any state-dependent lag scenario.

- Export the internal `.rxGetSeed()` and `.rxSetSeed()` for use in the
  `nlmixr2save` package.

- Bug fix for `.copyUi()` with the new format (5.0+) of rxode2 ui models

- With new versions of R, `getOption()` is no longer a bottleneck, so
  syncing to local variables is no longer done internally

- Allow transforms to return `NA`.

- Drop `magrittr` and use `|>` instead of `%>%` in the examples
  (requires R 4.1)

- Change default model serialization to `bzip2` and move binary code
  generation inside of C.

- Fix where getting seed saves/modifies the RNG scope, as well as a bug fix
  for restoring the random seed state

# rxode2 5.0.1

- Change random number generation to always return doubles internally
  as well as no longer take a rxode2 individual structure, this is inferred
  by the thread number.

- Change string representation of model variables to internal binary C
  code (to avoid macOS M1 sanitizer issues with strings).

- Allow user to change the internal serialization type with
  `options("rxode2.serialize.type")`; Currently can be one of "qs2",
  "qdata", "base", "bzip2" and "xz".  This option must be set before
  `rxode2` is loaded, once loaded it keeps the option initially
  set. This is set to `xz` which is from base R, but could be sped up
  with either `"qs2"` (more future proof) or `"qdata"` (a bit faster).

- Removed lsoda `CDIR$ IVDEP` directive, as requested by CRAN.

# rxode2 5.0.0

- Better error for `tad(depot)` when `linCmt()` doesn't include a
  depot compartment.

- Remove `qs` dependency; For rxode2 ui objects, use lists instead of
  serialized objects. The internal C++ code still generates `qs2`
  sterilization objects (#950)

- Fixed translation for censoring/limit to account for a possible
  `CMT` variable before the `CENS` / `LIMIT` column (#951, #952)

- Added `dmexpit()` for getting the diagonal Jacobian.

- Added special handling of `mixest` and `mixunif`.

# rxode2 4.1.1

- Stacking for multiple-endpoint `ipredSim` now matches
  multiple-endpoint `sim`; Issue #929

- Fix occasional `$props` that threw an error with empty properties
  (when using properties like `tad0()`); Issue #924

- Allow mixture models `mix()` to be loaded with `rxS()` as a step to
  support mixtures in nlmixr2's focei; Issue #933.

- Identify the correct transformation type for `iov` variables (#936)

- Fix multiple compartment simulation edge cases where simulations
  were not being performed (#939)

- When referencing `cmt` in models, the variable is forced to be `CMT`
  (related to #939)

- Added ability to use `mixest` or `mixunif` to preserve the selected
  mixture estimates when performing a table step for a nlmixr2 mixture
  model (#942)

# rxode2 4.1.0

- Change rxui `$` evaluation when completing in rstudio, fixes strange
  calculations popping up in `rstudio` (#909)

- Add orphan `rxode2` model unloading when using `rxUnloadAll()`, and
  change the return type to always be a boolean.

- Add `assertRxUiIovNoCor` to assert IOVs have no correlations in them.

- Handle the levels for inter-occasion variability in the ui better (#614)

- Create a new function `mix()` that will allow mixture models to be
    simulated in preparation of mixture support in `nlmixr2`.  This
    allows mixture models to be specified as: `v = mix(v1, p1, v2, p2,
    v3)` where the probability of having `v=v1` is modeled by `p1`,
    `v=v2` is modeled by `p2`, and `v=v3` is modeled by probability
    `1-p1-p2`.

- Created new functions `mlogit()` and `mexpit()` to convert
  probabilities used in mixture models to log-scaled values.
  `mlogit()` converts the probabilities to log-scaled values (using
  root-finding) and `mexpit()` converts the log values into
  probabilities.  The equation for the conversion of log to
  probabilities is $p_i = \frac{exp(x_i)}{1+\sum_{j=1}^{N-1}exp(x_j)}$

- Added new assertion `assertRxUiNoMix` which throws an error when a
  mixture model is present (ie `mix()`)

- Fix for label processing when calling `rxode2(uiModel)`

# rxode2 4.0.3

- For CRAN's m1 ASAN checks of nlmixr2est, loading and unloading the
  same dll or by deleting the dll and recreating the exact same code,
  and then loading the dll will cause the ASAN check to flag an odr
  violation.  Because of this, a mechanism to not unload dlls has been
  added.  This allows the next version of `nlmixr2est` to not have
  issues with Mac m1 san checks.

# rxode2 4.0.2

- At the request of CRAN, be a bit more careful so that names are not
  duplicated.  Now include the md5 hash, a global counter and random 4
  digit and number combination. In addition add the name of the
  original function so it will be easier to debug in the future.

- Fall back to data.frame `rbind` when `rbind.rxSolve()` fails

# rxode2 4.0.1

- Add the ability to use `rbind` for solved `rxode2` frames.

- Fix `LTO` issue for `_rxode2_calcDerived`

# rxode2 4.0.0

- Add more information errors about `NA`s during solving.

- Fix `rxDerived()` for mixed vector and non-vector input.

- Fix model variables for `alag(cmt)` when they are defined before
  `d/dt()` or `linCmt()`

- Just in time use of `state.ignore` in the model variables, fixes
  negative length error observed in #857.

- Fix steady state bug with time-varying covariates.  Now the
  covariates are inferred at the time of the steady state (instead of
  searching through the subject based on the projected time).

- Rework the linear solved systems to use the wnl solutions, and
  threaded linear systems solve (for non-gradient solutions). This new
  method closes a variety of linear compartment model bugs (#261,
  #272, #441, #504, #564, #717, #728, #827, and #855)

- Added new types of bounds for event tables:

  - 3 point bounds `et(list(c(low, mid, high)))` when specified this way,
    they will not change. Perfect for use with `babelmixr2`'s `PopED` (#862,
    #863, #854)

  - Intervals simulated by normal values instead of uniform.  In this
    case the first seen interval will be 3 elements with NA at the end
    `et(list(c(mean, sd, NA), c(mean, sd)))`, and the other elements
    can simply be 2 declaring the `c(mean, sd)`

  - Of course the uniform windows of `et(list(c(low, high)))` still work

  - Currently these different types of windows cannot be mixed.

- Add ability to pipe a list or named numeric as an eta with
  `%>% ini(~eta)`

- Added a fix for event tables where expanding IDs in non-sequential
  order.  In particular if the first ID is not the minimum ID when expanding
  the first event table, the smallest ID was not in the output table. Now
  the smallest ID is in the event table. (Fixes #878, #869, #870)

- Added ability to pipe `ini()` or `lotri()`, or any other expression
  that can be converted to an ini with `as.ini()`. Also allows `ini()`
  expressions to be converted to lotri with `as.lotri()`. Fixes #871

- Added new type of variability expression for simulation and
  estimation with focei and likelihood related methods: `+var()`. This
  changes standard deviation parameters to variance parameters.

- Added new type of endpoint expression for focei estimation
  `+dv()`. This only transforms the data and not the predictions. I
  can only see it being useful in model linearization.

- Bug fix for parameters that are in both input (`$params`) and output
  (`$lhs`) that respects the order of the `$lhs` declaration (Fixes
  #876)

- Add `rxFixRes` to literally fix the residual estimates in a model (#889)

- Now modeled duration of 0 is treated as a bolus dose (#892)

# rxode2 3.0.4

- Add stable hashes for rxUi objects (#838, #689)

- Fix for iov simulation (#842)

- Fix for `rxnbinom()` called directly from R (#847) and expand it to
  match more close with R's `rnbinom()` including allowing named `mu=`
  calls.  In rxode2 ui, these are also now allowed.

# rxode2 3.0.3

- Add `logit`/`expit` named expressions, that is `logit(x, high=20)`
  becomes `logit(x, 0, 20)` in ui models.

- Updated random ui models like `rxnorm(sd=10)` to accept complex
  numeric expressions like `rxnorm(sd=10+1)`.

- Updated random ui models to accept complex non-numeric expressions
  like `rxnorm(sd=a+b)`

- Rework the `tad()` and related functions so they use the same
  interface as compartments (this way they do not depend on the order
  of compartments); See #815.  For mu-referencing, Also allow dummy
  variables to ignore state requirements (ie `podo(depot)` in a single
  line will not error when parsing mu-referenced equations).

- Add `getRxNpars` to api.  This allows the development version of
  `babelmixr2` to better check what model is loaded and unload/reload
  as necessary.

- Add `rxUdfUiControl()` to rxode2 user function to get control
  information from something like `nlmixr2`

- Bug fix for tracking time after dose when dosing to 2 compartments
  occur at the exact same time (#804, #819)

- Change `transit()` model so that it uses `tad0()`, `podo0()` and
  related functions for a bit more stable simulation and estimation

- Fix compile flags to work with BH 1.87 (#826)

# rxode2 3.0.2

- Bug fix for `api`, the censoring function pointer has been updated
  (#801).

- Query `rxode2.verbose.pipe` at run time instead of requiring it to
  be set before loading `rxode2`.

- Have correct values at boundaries for `logit`, `expit`, `probit`,
  and `probitInv` (instead of `NA`). For most cases this does not
  break anything.

- Add a new style of user function that modifies the `ui` while
  parsing or just before using the function (in the presence of
  `data`).

- Used the new user function interface to allow all random functions
  in `rxode2` ui functions to be named.  For example, you can use
  `rxnorm(sd=3)` instead of having to use `rxnorm(0, 3)`, although
  `rxnorm()` still works.

# rxode2 3.0.1

- Explicitly initialize the order vector to stop valgrind warning
  (requested from CRAN)

# rxode2 3.0.0

## Breaking Changes

- The model properties was moved from `$params` to `$props` so it does
  not conflict with the low level `rxode2` model `$params`

- Error when specifying `wd` without `modName`

- With Linear and midpoint of a time between two points, how `rxode2`
  handles missing values has changed.  When the missing value is lower
  than the requested time, it will look backward until it finds the
  first non-missing value (or if all are missing start looking
  forward).  When the missing value is higher than the requested time,
  the algorithm will look forward until it finds the first non-missing
  value (or if all are missing, start looking backward).

- The order of ODEs is now only determined by the order of `cmt()` and
  `d/dt()`. Compartment properties, `tad()` and other compartment
  related variables no no longer affect compartment sorting.  The
  option `rxode2.syntax.require.ode.first` no longer does anything.

- The handling of zeros "safely" has changed (see #775)

  - when `safeZero=TRUE` and the denominator of a division expression
    is zero, use the Machine's small number/`eps` (you can see this
    value with `.Machine$double.eps`)

  - when `saveLog=TRUE` and the x in the `log(x)` is less than or
    equal to zero, change this to `log(eps)`

  - when `safePow=TRUE` and the expression `x^y` has a zero for `x`
    and a negative number for `y` replace `x` with `eps`.

  Since the protection for divide by zero has changed, the results
  will also change. This is a more conservative protection mechanism
  than was applied previously.

- Random numbers from `rxode2` are different when using `dop853`,
  `lsoda` or `indLin` methods.  These now seed the random numbers in
  the same way as `liblsoda`, so the random number provided will be
  the same with different solving methods.

- The arguments saved in the `rxSolve` for items like `thetaMat` will
  be the reduced matrices used in solving, not the full matrices (this
  will likely not break very many items)

## Possible breaking changes (though unlikely)

- `iCov` is no longer merged to the event dataset.  This makes solving
  with `iCov` slightly faster (#743)


## New features

- You can remove covariances for every omega by piping with `%>%
  ini(diag())` you can be a bit more granular by removing all
  covariances that have either `eta.ka` or `eta.cl` by: `%>%
  ini(diag(eta.ka, eta.cl))` or anything with correlations with
  `eta.cl` with `%>% ini(diag(eta.cl))`

- You can also remove individual covariances by `%>% ini(-cov(a, b))`
  or `%>% ini(-cor(a,b))`.

- You can specify the type of interpolation applied for added dosing
  records (or other added records) for columns that are kept with the
  `keep=` option in `rxSolve()`. This new option is
  `keepInterpolation` and can be `locf` for last observation carried
  forward, `nocb` which is the next observation carried backward, as
  well as `NA` which puts a `NA` in all imputed data rows. See #756.

   - Note: when interpolation is linear/midpoint for
     factors/characters it changes to locf with a warning (#759)

   - Also note, that the default keep interpolation is `na`

- Now you can specify the interpolation method per covariate in the model:

  - `linear(var1, var2)` says both `var1` and `var2` would use linear
    interpolation when they are a time-varying covariate. You could
    also use `linear(var1)`

  - `locf()` declares variables using last observation carried forward

  - `nocb()` declares variables using next observation carried backward

  - `midpoint()` declares variables using midpoint interpolation

- `linear()`, `locf()`, `locb()`, `midpoint()`, `params()`, `cmt()`
  and `dvid()` declarations are now ignored when loading a `rxode2`
  model with `rxS()`

- Strings can be assigned to variables in `rxode2`.

- Strings can now be enclosed with a single quote as well as a double
  quote.  This limitation was only in the rxode2 using string since
  the R-parser changes single quotes to double quotes. (This has no
  impact with `rxode2({})` and ui/function form).

- More robust string encoding for symengine (adapted from
  `utils::URLencode()` and `utils::URLdecode()`)

- Empty arguments to `rxRename()` give a warning (#688)

- Promoting from covariates to parameters with model piping (via `ini()`) now
  allows setting bounds (#692)

 - Added `assertCompartmentName()`, `assertCompartmentExists()`,
  `assertCompartmentNew()`, `testCompartmentExists()`,
  `assertVariableExists()` `testVariableExists()`,
  `assertVariableNew()`, `assertVariableName()`, and
  `assertParameterValue()` to verify that a value is a valid nlmixr2
  compartment name, nlmixr2 compartment/variable exists in the model,
  variable name, or parameter value (#726; #733)

- Added `assertRxUnbounded()`, `testRxUnbounded()`, `warnRxBounded()`
  to allow `nlmixr2` warn about methods that ignore boundaries #760

- Added functions `tad0()`, `tafd0()`, `tlast0()` and `tfirst0()` that
  will give `0` instead of `NA` when the dose has not been
  administered yet.  This is useful for use in ODEs since `NA`s will
  break the solving (so can be used a bit more robustly with models
  like Weibull absorption).

- `rxode2` is has no more binary link to `lotri`, which means that
  changes in the `lotri` package will not require `rxode2` to be
  recompiled (in most cases) and will not crash the system.

- `rxode2` also has no more binary linkage to `PreciseSums`

- The binary linkage for `dparser` is reduced to C structures only,
  making changes in dparser less likely to cause segmentation faults
  in `rxode2` if it wasn't recompiled.

- A new model property has been added to `$props$cmtProp` and
  `$statePropDf`.  Both are data-frames showing which compartment has
  properties (currently `ini`, `f`, `alag`, `rate` and `dur`)
  in the `rxode2` ui model.  This comes from the lower
  level model variable `$stateProp` which has this information
  encoded in integers for each state.

- A new generic method `rxUiDeparse` can be used to deparse meta
  information into more readable expressions; This currently by
  default supports lower triangular matrices by lotri, but can be
  extended to support other types of objects like 'nlmixr2's
  `foceiControl()` for instance.

## Bug fixes

- Fix `ui$props$endpoint` when the ui endpoint is defined in terms of
  the ode instead of lhs. See #754

- Fix `ui$props` when the ui is a linear compartment model without `ka` defined.

- Model extraction `modelExtract()` will now extract model properties.  Note that the model property of `alag(cmt)` and `lag(cmt)` will give the same value. See #745

- When assigning reserved variables, the parser will error. See #744

- Linear interpolation will now adjust the times as well as the values
  when `NA` values are observed.

- Fix when keeping data has `NA` values that it will not crash R; Also
  fixed some incorrect `NA` interpolations. See #756

- When using `cmt()` sometimes the next statement would be corrupted
  in the normalized syntax (like for instance `locf`); This bug was
  fixed (#763)

- `keep` will now error when trying to keep items that are in the
  rxode2 output data-frame and will be calculated (#764)

## Big change

- At the request of CRAN, combine `rxode2parse`, `rxode2random`, and
 `rxode2et` into this package; The changes in each of the packages are
 now placed here:

### rxode2et (no changes before merge)

#### rxode2et 2.0.13

* Fix import of data where there are NA times

#### rxode2et 2.0.12

* Fix formatting issues identified by m1mac, as requested by CRAN

#### rxode2et 2.0.11

* Make the stacking more flexible to help rxode2 have more types of plots

* Add `toTrialDuration` by Omar Elashkar to convert event data to trial duration data

* Fix Issue #23 and prefer variable values over NSE values

#### rxode2et 2.0.10

* Fix dollar sign accessing of objects (like data frames), as pointed
  out by @frbrz (issue #16)

* Use `rxode2parse` functions for internal event table creation (where
  they were moved to).

* Dropped C++14 and let the system decide.

#### rxode2et 2.0.9

* Split off `et()`, `eventTable()` and related functions.

* Also split off `rxStack()` and `rxCbindStudyIndividual()` in this
  package.

* Added a `NEWS.md` file to track changes to the package.

### rxode2random (before merge)

- Fix a bug when simulating nested variables (#25)

#### rxode2random 2.1.0

- **Breaking Change** changed distributions from the standard C++
  `<random>` to `boost::random`.  Since this is not dependent on the
  compiler, it makes the random numbers generated from Mac, Windows
  and Linux the same for every distribution.  Unfortunately with a new
  random number transformation, the simulation results will likely be
  different than they were before.  The exception to this is the
  uniform number, which was always the same between platforms.

#### rxode2random 2.0.13

- Fixed formatting issues (as requested by CRAN and identified on `m1mac`)

#### rxode2random 2.0.12

- Added function `dfWishart` which gives (by simulation) an
  approximation of the degrees of freedom of a Wishart to match a
  `rse` value.

- Added function `swapMatListWithCube` which swaps omegaList with
  omegaCube values

- Ensure that the outputs are integers (instead of long integers) as
  requested by CRAN for some checking functions.

#### rxode2random 2.0.11

- Fix qassert LTO

#### rxode2random 2.0.10

- Moved fast factor to `rxode2parse` to allow `etTrans` to be moved there

#### rxode2random 2.0.9

* Initial release of `rxode2random`, which separates the parallel
  safe, random number generation from 'rxode2' into a separate package to
  reduce 'rxode2' compilation time. This should make CRAN maintenance
  a bit easier.

* Added a `NEWS.md` file to track changes to the package.


### rxode2parse (fixed before merging)

* As requested by CRAN remove the C code `SET_TYPEOF` which is no
  longer part of the C R API.

#### rxode2parse 2.0.19

* Added a evid suffix of 60 for cases where evid=2 adds an on event
  (fixes tad() calculation in certain edge cases)

* Initialize all variables to `NA`

#### rxode2parse 2.0.18

* Removed linear compartment solutions with gradients from rxode2parse
  (and rxode2) when compiled with intel c++ compiler (since it crashes
  while compiling).

* Fixed `m1mac` string issues as requested by CRAN

#### rxode2parse 2.0.17

* Added ability to query R user functions in a rxode2 model (will
  force single threaded solve)

* Moved core `rxFunParse` and `rxRmFunParse` here so that C and R user
  function clashes can be handled

* Model variables now tracks which compartments have a lag-time
  defined

* For compartment with steady state doses (NONMEM equivalent SS=1,
  SS=2), an additional tracking time-point is added at to track the
  time when the lagged dose is given.  As an upshot, the lagged dose
  will start at the steady state concentration shifted by + ii - lag
  in `rxode2` (currently for ode systems only)

* This release calculates non bio-availability adjusted duration for
  all rates instead of trying to figure the rate duration during
  solving.

* Make double assignment an error, ie  `a <- b <-`

* `NA` times are ignored (with warning)

* Steady state bolus doses with `addl` are treated as non steady state
  events (like what is observed in `NONMEM`)

* Timsort was upgraded; drop radix support in rxode2 structure

* `etTrans` now supports keeping logical vectors (with the appropriate
  version of `rxode2`).

* Security fixes were applied as requested by CRAN

#### rxode2parse 2.0.16

* Import `data.table` explicitly in the R code (before was imported only in C/C++ code)

#### rxode2parse 2.0.15

* Updates the make flags to support CXX17.

#### rxode2parse 2.0.14

* 'linCmt()' translations of 'alpha', 'beta', 'gamma', 'k21', 'k31',
  'vc' now error instead of ignoring 'gamma' and 'k31' to give 2 cmt
  solution

* transit compartment internal code now changes dose to 0.0 when no
  dose has been administered to the depot compartment. This way dosing
  to the central compartment (without dosing to the transit
  compartment) will not give a `NA` for the depot compartment (and
  consequently for the central compartment)

* Moved `rxDerived` here and added tests for it here as well.

* Moved `etTransParse` here and added tests for it here as well (makes
  up most of `etTrans`). In addition the following changes were made
  to `etTransParse()`/`etTrans()`:

  * The internal translation (`etTrans()`) will not drop times when
    infusions stop. Before, if the infusion stopped after the last
    observation the time when the infusion stopped would be dropped.
    This interferes with `linCmt()` models.

  * Breaking change/bug fix `evid=2` are considered observations when
    translating data to internal `rxode2` event structure

  * Fix edge case to find infusion duration when it is the first item
    of the dosing record at time 0.

 * Fixed a bug for certain infusions where the `rate`, `ii` and/or
   `ss` data items were dropped from the output when `addDosing=TRUE`


* Also have internal functions to convert between classic NONMEM
  events and rxode2 events

* Have an internal function that gives information on the linear
  compartmental model translation type, which could be useful for
  babelmixr2

* 'time' in model is now case insensitive

* Use function declaration in `rxode2parseGetTranslation()` to
  determine thread safety of functions available to rxode2

* Add check for correct number of function arguments to parser.

* Like R, known functions can be assigned as a variable and the
  function can still be called (while not changing the variable
  value).  For example you can have a variable `gamma` as well as a
  function `gamma()`.

* Fix garbled error messages that occur with certain messages.

* Fixed errors that occurred when using capitalized AMT variables in
  the model.

#### rxode2parse 2.0.13

* Version bump for dparser (so binaries will be built correctly)

#### rxode2parse 2.0.12

* Bug fix for strict prototypes

* Removed `sprintf` as noted by CRAN

* Made `rxode2parse` dll binary independent of `rxode2()`

#### rxode2parse 2.0.11

* Bug fix for strict aliasing as requested by CRAN

#### rxode2parse 2.0.10

* Use strict aliasing as requested by CRAN

#### rxode2parse 2.0.9

* Initial release to split of rxode2parse from rxode2 to reduce
  compilation time of 'rxode2'


# rxode2 2.1.3

## Bug fixes

- Make sure that the object is a uncompressed rxode2 ui for solving with `rxSolve` (See #661)

- Fix #670 by using the last simulated observation residual when there
  are trailing doses.

## New features

- Create a function to see if a rxode2 solve is loaded in memory
  (`rxode2::rxSolveSetup()`)

- Create a new function that fixes the rxode2 population values in the
  model (and drops them in the initial estimates); `rxFixPop()`

## Other changes

- Pendantic no-remap (as requested by CRAN)

- gcc USBAN fix (as requested by CRAN)

# rxode2 2.1.2

## Other changes

- `rxUi` compression now defaults to fast compression

- Fixes String literal formatting issues as identified by CRAN (#643)

- Removes linear compartment solutions with gradients for intel c++
  compiler (since they crash the compiler).

# rxode2 2.1.0

## Breaking changes

- Steady state with lag times are no longer shifted by the lag time
  and then solved to steady state by default.  In addition the steady
  state at the original time of dosing is also back-calculated. If you
  want the old behavior you can bring back the option with
  `ssAtDoseTime=FALSE`.

- "dop853" now uses the `hmax`/`h0` values from the `rxControl()` or
  `rxSolve()`.  This may change some ODE solving using "dop853"

- When not specified (and xgxr is available), the x axis is no longer
  assumed to be in hours

## New features

- User defined functions can now be R functions.  For many of these R
  functions they can be converted to C with `rxFun()` (you can see the
  C code afterwards with `rxC("funName")`)

- Parallel solving of models that require sorting (like modeled lag
  times, modeled duration etc) now solve in parallel instead of downgrading
  to single threaded solving

- Steady state infusions with a duration of infusions greater than the
  inter-dose interval are now supported.

- Added `$symengineModelNoPrune` and `$symengineModelPrune` for
  loading models into rxode2 with `rxS()`

- When plotting and creating confidence intervals for multiple
  endpoint models simulated from a rxode2 ui model, you can
  plot/summarize each endpoint with `sim`. (ie. `confint(model,
  "sim")` or `plot(model, sim)`).

  If you only want to summarize a subset of endpoints, you can focus
  on the endpoint by pre-pending the endpoint with `sim.`  For example
  if you wanted to plot/summarize only the endpoint `eff` you would
  use `sim.eff`. (ie `confint(model, "sim.eff")` or `plot(model,
  sim.eff)`)

- Added `model$simulationIniModel` which prepend the initial
  conditions in the `ini({})` block to the classic `rxode2({})` model.

- Now `model$simulationModel` and `model$simulationIniModel` will save
  and use the initialization values from the compiled model, and will
  solve as if it was the original ui model.

- Allow `ini(model) <- NULL` to drop ini block and `as.ini(NULL)`
  gives `ini({})` (Issue #523)

- Add a function `modelExtract()` to extract model lines to allow
  modifying them and then changing the model by piping or simply
  assigning the modified lines with `model(ui) <- newModifiedLines`

- Add Algebraic mu-referencing detection (mu2) that allows you to
  express mu-referenced covariates as:

``` r
cl <- exp(tcl + eta.cl + wt_cl * log(WT/70.5))
```

Instead of the

``` r
cl <- exp(tcl + eta.cl + wt_cl * log.WT.div.70.5)
```

That was previously required (where `log.WT.div.70.5` was calculated
in the data) for mu expressions.  The `ui` now has more information to
allow transformation of data internally and transformation to the old
mu-referencing style to run the optimization.

- Allow steady state infusions with a duration of infusion greater than
  the inter-dose interval to be solved.

- Solves will now possibly print more information when issuing a
  "could not solve the system" error

- The function `rxSetPipingAuto()` is now exported to change the way you
  affect piping in your individual setup

- Allow covariates to be specified in the model piping, that is `mod
  %>% model(a=var+3, cov="var")` will add `"var"` as a covariate.

- When calculating confidence intervals for `rxode2` simulated objects
  you can now use `by` to stratify the simulation summary.  For
  example you can now stratify by gender and race by: `confint(sim,
  "sim", by=c("race", "gender"))`

- When calculating the intervals for `rxode2` simulated objects you
  can now use `ci=FALSE` so that it only calculates the default
  intervals without bands on each of the percentiles; You can also
  choose not to match the secondary bands limits with `levels` but use
  your own `ci=0.99` for instance

- A new function was introduced `meanProbs()` which calculates the
  mean and expected confidence bands under either the normal or t
  distribution

- A related new function was introduced that calculates the mean and
  confidence bands under the Bernoulli/Binomial distribution
  (`binomProbs()`)

- When calculating the intervals for `rxode2` simulated objects you
  can also use `mean=TRUE` to use the mean for the first level of
  confidence using `meanProbs()`. For this confidence interval you can
  override the `n` used in the confidence interval by using `n=#`. You
  can also change this to a prediction interval instead using
  `pred=TRUE`.

- Also when calculating the intervals for `rxode2` simulated object
  you can also use `mean="binom"` to use the binomial distributional
  information (and ci) for the first level of confidence using
  `binomProbs()`.  For this confidence interval you can override the
  `n` used in the confidence interval by using `n=#`. You can also
  change this to a prediction interval instead using `pred=TRUE`. With
  `pred=TRUE` you can override the number of predicted samples with
  `m=#`

- When plotting the `confint` derived intervals from an `rxode2`
  simulation, you can now subset based on a simulated value like
  `plot(ci, Cc)` which will only plot the variable `Cc` that you
  summarized even if you also summarized `eff` (for instance).

- When the rxode2 ui is a compressed ui object, you can modify the ini
  block with `$ini <-` or modify the model block with `$model <-`.
  These are equivalent to `ini(model) <-` and `model(model) <-`,
  respectively. Otherwise, the object is added to the user defined
  components in the function (ie `$meta`).  When the object is
  uncompressed, it simply assigns it to the environment instead (just
  like before).

- When printing meta information that happens to be a `lotri`
  compatible matrix, use `lotri` to express it instead of the default
  R expression.

- Allow character vectors to be converted to expressions for piping
  (#552)

- `rxAppendModel()` will now take an arbitrary number of models and
  append them together; It also has better handling of models with
  duplicate parameters and models without `ini()` blocks (#617 / #573
  / #575).

- `keep` will now also keep attributes of the input data (with special
  handling for `levels`); This means a broader variety of classes will
  be kept carrying more information with it (for example ordered
  factors, data frame columns with unit information, etc)

- Piping arguments `append` for `ini()` and `model()` have been
  aligned to perform similarly.  Therefore `ini(append=)` now can take
  expressions instead of simply strings and `model(append=)` can also
  take strings.  Also model piping now can specify the integer line
  number to be modified just like the `ini()` could.  Also
  `model(append=FALSE)` has been changed to `model(append=NULL)`.
  While the behavior is the same when you don't specify the argument,
  the behavior has changed to align with `ini()` when piping.  Hence
  `model(append=TRUE)` will append and `model(append=FALSE)` will now
  pre-pend to the model.  `model(append=NULL)` will modify lines like
  the behavior of `ini(append=NULL)`.  The default of `model(line)`
  modifying a line in-place still applies.  While this is a breaking
  change, most code will perform the same.

- Labels can now be dropped by `ini(param=label(NULL))`. Also
  parameters can be dropped with the idiom `model(param=NULL)` or
  `ini(param=NULL)` changes the parameter to a covariate to align with
  this idiom of dropping parameters

- `rxRename` has been refactored to run faster

## Internal new features

- Add `as.model()` for list expressions, which implies `model(ui) <-
  ui$lstExpr` will assign model components.  It will also more
  robustly work with character vectors

- Simulated objects from `rxSolve` now can access the model variables
  with `$rxModelVars`

- Simulation models from the UI now use `rxerr.endpoint` instead of
  `err.endpoint` for the `sigma` residual error.  This is to align
  with the convention that internally generated variables start with
  `rx` or `nlmixr`

- Sorting only uses timsort now, and was upgraded to the latest
  version from Morwenn

## Bug fixes

- Simulating/solving from functions/ui now prefers params over `omega`
  and `sigma` in the model (#632)

- Piping does not add constants to the initial estimates

- When constants are specified in the `model({})` block (like `k <- 1`), they will not
  be  to the `ini` block

- Bug fix for `geom_amt()` when the `aes` transformation has `x`

- Bug fix for some covariate updates that may affect multiple compartment
  models (like issue #581)

## Maintenance fixes

- Modify plot code to work with development `xgxr`

# rxode2 2.0.14

- CRAN requested that FORTRAN `kind` be changed as it was not portable;
  This was commented code, and simply removed the comment.

- Bug-fix for `geom_amt()`; also now uses `linewidth` and at least `ggplot2 3.4.0`

- Some documentation was cleaned up from `rxode2` 2.0.13

# rxode2 2.0.13

## Bug fixes

- A bug was fixed so that the `zeroRe()` function works with correlated omega
  values.

- A bug was fixed so that the `rename()` function works with initial
  conditions for compartments (`cmt(0)`)

## New features

- A new function `zeroRe()` allows simple setting of omega and/or sigma values
  to zero for a model (#456)

- Diagonal zeros in the `omega` and `sigma` matrices are treated as
  zeros in the model. The corresponding `omega` and `sigma` matrices
  drop columns/rows where the diagonals are zero to create a new
  `omega` and `sigma` matrix for simulation.  This is the same idiom
  that NONMEM uses for simulation from these matrices.

- Add the ability to pipe model estimates from another model by
  `parentModel %>% ini(modelWithNewEsts)`

- Add the ability to append model statements with piping using `%>%
  model(x=3, append=d/dt(depot))`, still supports appending with
  `append=TRUE` and pre-pending with `append=NA` (the default is to
  replace lines with `append=FALSE`)

- rxSolve's keep argument will now maintain character and factor classes from
  input data with the same class (#190)

- Parameter labels may now be modified via `ini(param = label("text"))` (#351).

- Parameter order may be modified via the `append` argument to `ini()`
  when piping a model.  For example, `ini(param = 1, append = 0)` or
  `ini(param = label("text"), append = "param2")` (#352).

## Internal changes

- If lower/upper bounds are outside the required bounds, the
  adjustment is displayed.

- When initial values are piped that break the model's boundary
  condition reset the boundary to unbounded and message which boundary
  was reset.

- Added `as.rxUi()` function to convert the following objects to
  `rxUi` objects: `rxode2`, `rxModelVars`, `function`.  Converting
  nlmixr2 fits to `rxUi` will be placed in the `s3` method in the
  corresponding package.

- `assertRxUi(x)` now uses `as.rxUi()` so that it can be extended
  outside of `rxode2`/`nlmixr2`.

- `rxode2` now supports `addl` with `ss` doses

- Moved `rxDerived` to `rxode2parse` (and re-exported it here).

- Added test for transit compartment solving in absence of dosing to the
  transit compartment (fixed in `rxode2parse` but solving tested
  here)

- Using `ini()` without any arguments on a `rxode2` type function will
  return the `ini()` block.  Also added a method `ini(mod) <-
  iniBlock` to modify the `ini` block is you wish.  `iniBlock` should
  be an expression.

- Using `model()` without any arguments on a `rxode2` type function
  will return the `model()` block.  Also added a new method
  `model(mod) <- modelBlock`

- Added a new method `rxode2(mod) <- modFunction` which allows
  replacing the function with a new function while maintaining the
  meta information about the ui (like information that comes from
  `nonmem2rx` models).  The `modFunction` should be the body of the
  new function, the new function, or a new `rxode2` ui.

- `rxode2` ui objects now have a `$sticky` item inside the internal
  (compressed) environment.  This `$sticky` tells what variables to
  keep if there is a "significant" change in the ui during piping or
  other sort of model change.  This is respected during model piping,
  or modifying the model with `ini(mod)<-`, `model(mod)<-`,
  `rxode2(mod)<-`.  A significant change is a change in the model
  block, a change in the number of estimates, or a change to the value
  of the estimates.  Estimate bounds, weather an estimate is fixed or
  estimate label changes are not considered significant.

- Added `as.ini()` method to convert various formats to an ini
  expression.  It is used internally with `ini(mod)<-`.  If you want to
  assign something new that you can convert to an ini expression, add
  a method for `as.ini()`.

- Added `as.model()` method to convert various formats to a model
  expression.  It is used internally with `model(mod)<-`.  If you want to
  assign something new that you can convert to a model expression, add
  a method for `as.model()`.

# rxode2 2.0.11

- Give a more meaningful error for 'rxode2' ui models with only error
  expressions

- Break the ABI requirement between `roxde2()` and `rxode2parse()`

- The new `rxode2parse` will fix the `sprintf` exclusion shown on CRAN.

# rxode2 2.0.10

- Time invariant covariates can now contain 'NA' values.

- When a column has 'NA' for the entire id, now 'rxode2' warns about
  both the id and column instead of just the id.

- To fix some CRAN issues in 'nlmixr2est', make the version dependency
  explicit.

# rxode2 2.0.9

- Remove log likelihoods from 'rxode2' to reduce compilation time and
  increase maintainability of 'rxode2'. They were transferred to
  'rxode2ll' (requested by CRAN).

- Remove the parsing from 'rxode2' and solved linear compartment code
  and move to 'rxode2parse' to reduce the compilation time (as requested
  by CRAN).

- Remove the random number generation from 'rxode2' and move to
  'rxode2random' to reduce the compilation time (as requested by
  CRAN).

- Remove the event table translation and generation from 'rxode2' and
  move to 'rxode2et' to reduce the compilation time (as requested by
  CRAN).

- Change the `rxode2` ui object so it is a compressed, serialized
  object by default.  This could reduce the `C stack size` problem
  that occurs with too many environments in R.

- Warn when ignoring items during simulations

- Export a method to change 'rxode2' solve methods into internal integers

- Bug fix for time invariant covariates identified as time variant
  covariate when the individual's time starts after `0`.

# rxode2 2.0.8

## Breaking changes

- `rxgamma` now only allows a `rate` input.  This aligns with the
  internal `rxode2` version of `rxgamma` and clarifies how this will
  be used. It is also aligned with the `llikGamma` function used for
  generalized likelihood estimation.

- ui `cauchy` simulations now follow the ui for `normal` and `t`
  distributions, which means you can combine with transformations.
  This is because the `cauchy` is a `t` distribution with one degree
  of freedom.

- ui `dnorm()` and `norm()` are no longer equivalent to `add()`.  Now
  it allows you to use the loglik `llikNorm()` instead of the standard
  `nlmixr2` style focei likelihood.  This is done by adding `dnorm()`
  at the end of the line.  It also means `dnorm()` now doesn't take
  any arguments.

- Vandercorput normal removed (non-random number generator)

## New features

- Allow models in the `nlmixr2` form without an `ini({})` block

- Allow model piping of an omega matrix by `f %>% ini(omegaMatrix)`

- Standard models created with `rxode2()` can no be piped into a model function

- Families of log-likelihood were added to `rxode2` so that mixed
  likelihood nonlinear mixed effects models may be specified and run.

- The memory footprint of a `rxode2` solving has been reduced

- Piping now allow named strings (issue #249)

## Bug fixes

- `rxode2`'s symengine would convert `sqrt(2)` to `M_SQRT_2` when it
  should be `M_SQRT2`.  This has been fixed; it was most noticeable in
  nlmixr2 log-likelihood estimation methods

- `rxode2` treats `DV` as a non-covariate with `etTran` (last time it
  would duplicate if it is in the model).  This is most noticeable in
  the nlmixr2 log-likelihood estimation methods.

## New features

- A new flag (`rxFlag`) has been created to tell you where in the
  `rxode2` solving process you are.  This is useful for debugging. If
  outputting this variable it will always be `11` or calculating the
  left handed equations.  If you are using in conjunction with the
  `printf()` methods, it is a double variable and should be formatted
  with `"%f"`.

- An additional option of `fullPrint` has been added to `rxode2()`
  which allows `rprintf()` to be used in almost all of `rxode2()`
  steps (inductive linearization and matrix exponential are the
  exception here) instead of just the integration `ddt` step.  It
  defaults to `FALSE`.

# rxode2 2.0.7

- Removed accidental `^S` from news as requested by CRAN.

- Bug fix for more complicated mu-referencing.

- Change rxode2 md5 to only depend on the C/C++/Fortran code and
  headers not the R files.  That way if there is binary compatibility
  between `nlmixr2est` and `rxode2`, a new version of `nlmixr2est`
  will not need to be submitted to CRAN.

# rxode2 2.0.6

## Breaking changes

### Solving controls

* The options for `rxControl` and `rxSolve` are more strict.
  `camelCase` is now always used.  Old options like `add.cov` and
  `transit_abs` are no longer supported, only `addCov` is supported.

* A new option, `sigdig` has been added to `rxControl()`, which
  controls some of the more common significant figure options like
  `atol`, `rtol`, `ssAtol`, `ssRtol`, with a single option.

### Simulations

* For simulations, `$simulationSigma` now assumes a diagonal matrix.
  The sigma values are assumed to be standard normal, and uncorrelated
  between endpoints.  Simulation with uncertainty will still draw from
  this identity diagonal matrix

* Parallel solving now seeds each simulation per each individual based
    on the initial seed plus the simulation id.  This makes the
    simulation reproducible regardless of the number of cores running
    the simulation.

### Other breaking changes

* Solved objects now access the underlying rxode model with `$rxode2`
  instead of `$rxode`

* Since this change names, `rxode2`, `rxode` and `RxODE` all perform
  the same function.

* Options were changed from `RxODE.syntax` to `rxode2.syntax`.

* Assigning states with `rxode2.syntax.assign.state` (was
  `RxODE.syntax.assign.state`) is no longer supported.

* Enforcing "pure" assignment syntax with `=` syntax is no longer
  supported so `rxode2.syntax.assign` is no longer supported (was
  `RxODE.syntax.assign`).

* Since R supports `**` as an exponentiation operator, the pure syntax
  without `**` can no longer be enabled. Hence
  `rxode2.syntax.star.pow` (was `RxODE.syntax.star.pow`) no longer has
  any effect.

* The "pure" syntax that requires a semicolon can no longer be
  enabled.  Therefore `rxode2.syntax.require.semicolon` (was
  `RxODE.syntax.require.semicolon`) no longer has any effect.

* The syntax `state(0)` can no longer be turned
  off. `rxode2.syntax.allow.ini0` (was `RxODE.syntax.allow.ini0`) has
  been removed.

* Variable with dots in variable and state names like
  `state.name` works in R. Therefore, "pure" syntax of excluding `.` values
  from variables cannot be enforced with `rxode2.syntax.allow.dots`
  (was `RxODE.syntax.allow.dots`).

* The mnemonic `et(rate=model)` and `et(dur=model)` mnemonics have
  been removed.  `rate` needs to be set to `-1` and `-2` manually instead.

* The function `rxode2Test()` has been removed in favor of using testthat
  directly.

* Transit compartments need to use a new `evid`, `evid=7`.  That being
  said, the `transitAbs` option is no longer supported.

* `ID` columns in input parameter data frames are not sorted or merged
  with original dataset any more; The underlying assumption of ID
  order should now be checked outside of `rxode2()`.  Note that the
  event data frame is still sorted.

## Additional features

* The UI functions of `nlmixr` have been ported to work in `rxode2`
  directly.

* `rxModelVars({})` is now supported.

* You may now combine 2 models in `rxode2` with `rxAppendModel()`. In
  fact, as long as the first value is a rxode2 evaluated ui model, you can
  use  `c`/`rbind` to bind 2 or more models together.

* You may now append model lines with piping using `%>% model(lines,
  append=TRUE)` you can also pre-pend lines by `%>% model(lines,
  append=NA)`

* You may now rename model variables, states and defined parameters
  with `%>% rxRename(new=old)` or if `dplyr` is loaded: `%>%
  rename(new=old)`

* You can fix parameters with `%>% ini(tcl=fix)` or `%>% ini(fix(tcl))` as well as unfix parameters with
  `%>% ini(tcl=unfix)` or `%>% ini(unfix(tcl))`

## Internal changes

* Strict R headers are enforced more places

* Since there are many changes that could be incompatible, this
  version has been renamed to `rxode2`

* `rxode2()` printout no longer uses rules and centered headings to
  make it display better on a larger variety of systems.

## Bug fixes

* `tad()` and related time features only reset at the start of an
  infusion (as opposed to starting at the beginning and end of an
  infusion)

# RxODE 1.1.3

* Change handling of missing covariates while interpolating "nocb" so
  that the time-varying covariates use "nocb" interpolation (#469)

# RxODE 1.1.2

* Fix subject initialization of `focei` problem (#464)

* Fix LHS offset to allow internal threading and more parallel
  processing in the future.

* Remove warnings for duration and rate

* Don't export pillar methods any more (simply register at load if present)

* As requested by CRAN, change fortran and C binding for BLAS an LINPACK

# RxODE 1.1.1

* Fix the LTO issue that CRAN identified.

* Move the omp files so they come first to support clang13, as identified by CRAN.

* For now, be a little more conservative in `dur()` and `rate()`
  warnings because `linCmt()` models in `nlmixr` currently produce
  irrelevant warnings.

# RxODE 1.1.0

* Always calculate "nolhs" for using numeric differences when the
  inner problem. This allows the inner problem to fallback to a finite
  difference approximation to the focei objective function.

* Updated the parser C code grammar using latest dparser CRAN package

* Added a new cbind function that is used to mix data frame input with
  simulated individual parameters and residual parameters,
  `rxCbindStudyIndividual()`.

* Now data frame input can be mixed with simulating from omega and
  sigma matrices (though not yet in nested simulations)

* Race conditions when simulating random numbers is solved by chunking
  each simulation into groups that will always be performed per each
  thread.  This way the simulation is now reproducible regardless of
  load.  Because of the chunking, simulations with random numbers generated
  inside of it are now threaded by default (though a warning is
  produced about the simulation only be reproducible when run with the
  same number of threads)

* Simulations were double checked and made sure to use the engine
  reserved for each core run in parallel; Some of the random
  generators were not taking random numbers from the correct engine,
  which was corrected.  Therefore, simulations from this version are
  expected to be different (in parallel) than previous versions.

* Added function `rxSetSeed()` to set the internal RxODE seed instead
  of grabbing it from a uniform random number tied to the original R
  seed.  This will avoid the possibility of [duplicate
  seeds](https://www.johndcook.com/blog/2016/01/29/random-number-generator-seed-mistakes/)
  and is the best practice.

* Updating parameter pointers is done once per ID and locked based on
  ID to remove the recursion in #399, but still have the correct
  behavior see #430

* Parsing updated to retain "param()" in normalized model, #432.

* Handle edge case of interpolation at first index correctly, fixes #433

* Instead of storing each dose information sequentially, store dose
  information at the same index of the `evid` defining the dose.  This
  memory rewrite is to fix the issue #435.

* Start using strict headers as it is required for the forthcoming
  release of `Rcpp`.  Thanks to Dirk Eddelbuettel for some of the
  fixes and alerting us to this change.

* Check arguments for `add.dosing()` more strictly. See Issue #441

* Issue a warning when either `dur()` or `rate()` is in the model but
  the modeled rate and duration is not included in the event table.

* When the data requires a modeled rate and modeled duration but it is
  not in the model, warn about the mismatch in data

* Added a back-door for debugging. If you specify
  `options(RxODE.debug=TRUE)` then each solve saves the solving
  information to the file `"last-rxode.qs"` before actually solving
  the system.

* Only will try to solve RxODE problems on compatible models; If the
  model is not supported it will throw an error instead of crashing
  (See #449)

* Turn off parallel ODE solving whenever the system needs to sort
  times based on model dosing.  Currently this type of solving is not
  thread safe.

* Update timsort headers to latest version.

# RxODE 1.0.9

* At the request of CRAN, stripping the debugging symbols for the CRAN
  release is no longer performed.  This means a larger binary size for
  RxODE in this release.

* At the request of CRAN the `liblsoda` code has been changed so that
  the memory in C defined by `_C()` is now defined by `_rxC()`. This
  will be seen in some of the error messages, which will no longer
  match the error messages of unmodified liblsoda.

* `iCov` behavior has shifted to merge on the input event dataset.
  See Issue #409; This is more in line with expectations of `iCov`
  behavior, and reduces the amount of code needed to maintain `iCov`.

  The `iCov` in the pipeline is no longer supported because it simply
  is a merge with the event dataset.

  This can be a breaking change depending on the code you use.  Note
  that clinical trial simulations, resampling is likely better than
  trying to fill out `iCov` for every individual which was the prior
  use.

* Bug fix for crashes with string covariates or factor covariates,
  issue #410. Also factor column names are compared with case
  insensitivity just like the rest of the column names for event
  tables or data sets in `RxODE`.

# RxODE 1.0.8

* Fix issue #399

# RxODE 1.0.7

* Change syntax vignette to use markdown option
  `screenshot.force=FALSE`.  This should get rid of the `webshot`
  error

* Change to depend on dparser 1.3.0, which has some memory fixes

# RxODE 1.0.6

* RxODE imports but does not link to `checkmate` any longer.  This change
   should make recompilation of RxODE to work with different releases
   of `checkmate` unnecessary.

* Default Solaris solver changed back to "lsoda"

* Fix Bug #393, where in certain circumstances `rxSolve(...,theta=)`
  did not solve for all subjects.

* Will not ignore NEWS and README when building the package so that
  they will show up on CRAN.  You can also access the news by
  `news(package="RxODE")`

* Changed `ODR` model names from time id to `_rx` followed by the
  `md5` hash id and a per-session counter id; For packages the id is
  `_rxp` followed by the `md5` hash and a per-session counter id.

* Changed `qs` to be more conservative in hash creation. Add a check
  hash as well as NOT using altrep stringfish representation.

# RxODE 1.0.5

* Maintenance release -- use `std::floor` and cast variables to
  `double` for internal C functions.  This should allow a successful
  compile on Solaris CRAN.

* Changed `units` from an Imports to a Suggests to allow testing on
  Solaris rhub

* Changed `ODR` model names from time id to `_rx` followed by the
  `md5` hash id; For packages the id is `_rxp` followed by the `md5`
  hash.

* Removed AD linear compartment solutions for Windows R 3.6, though
  they still work for Windows R 4.0 (You can get them back for Windows
  R 3.6 if you install `BH` 1.66.0-1 and then recompile from source).

   - This will cause `nlmixr` to fail with solved systems on Windows 3.6.
     Currently the Stan Headers do not compile on this system so they are
     disabled at this time.

 * RxODE imports but does not link to `qs` any longer; This change
   should make recompilation of RxODE to work with different releases
   of `qs` unnecessary.

 * RxODE now checks for binary compatibility for `Rcpp`, `dparser`,
   `checkmate`, and `PreciseSums`

# RxODE 1.0.4
## Breaking changes

* RxODE can only use supported functions (could be breaking); You may
  add your own functions with `rxFun` and their derivatives with `rxD`

* RxODE now uses its own internal truncated multivariate normal
  simulations based on the threefry sitmo library.  Therefore random
  numbers generated within `RxODE` like providing
  `rxSolve(...,omega=)` will have different results with this new
  random number generator.  This was done to allow internal re-sampling
  of sigmas/etas with thread-safe random number generators (calling R
  through `mvnfast` or R's simulation engines are not thread safe).

* `RxODE` now moved the precise sum/product type options for `sum()`
  and `prod()` to `rxSolve` or `rxControl`

* `cvPost` now will returned a named list of matrices if the input
  matrix was named

* `rxSolve` will now return an integer `id` instead of a factor `id`
  when `id` is integer or integerish (as defined by checkmate).
  Otherwise a factor will be returned.

* When mixing ODEs and `linCmt()` models, the `linCmt()` compartments
  are 1 and possibly 2 instead of right after the last internal ODE.
  This is more aligned with how PK/PD models are typically defined.

* `EVID=3` and `EVID=4` now (possibly) reset time as well.  This
  occurs when the input dataset is sorted before solving.

* When `EVID=2` is present, an `evid` column is output to distinguish
  `evid=0` and `evid=2`

## New features

* Add the ability to order input parameters with the `param()`
  pseudo-function

* Add the ability to resample covariates with `resample=TRUE` or
  `resample=c("SEX", "CRCL")`.  You can resample all the covariates by
  `ID` with `resampleID=TRUE` or resample the covariates without
  respect to `ID` with `resampleID=FALSE`

* Comparison of factors/strings is now supported in `RxODE`; Therefore
  ID=="Study-1" is now allowed.

* Completion for elements of `rxSolve()` objects, and `et()`
  objects have been added (accessed through `$`)

* Completion of `rxSolve()` arguments are now included since they are
  part of the main method

* Allow simulation with zero matrices, that provide the simulation
  without variability.  This affects `rxSolve` as well as `rxMvnrnd` and
  `cvPost` (which will give a zero matrix whenever one is specified)

* `et()` can dose with `length(amt) > 1` as long as the other
  arguments can create a event table.

* Rstudio notebook output makes more sense

* Printing upgraded to cli 2.0

* Caching of internal C data setup is now supported increasing speed
  of `optim` code when:
  - Event Table doesn't change
  - The size of the parameters doesn't change
  - `inits` do not change (though you can specify them as `cmt(0)=...`
    in the model and change them by parameters)
  - See Issue #109

* Allow `while(logical)` statements with ability to break out if them
  by `break`. The while has an escape valve controlled by `maxwhere`
  which by default is 10000 iterations. It can be change with
  `rxSolve(..., maxwhere = NNN)`

* Allow accessing different time-varying components of an input
  dataset for each individual with:

  - `lag(var, #)`
  - `lead(var, #)`
  - `first(var)`
  - `last(var)`
  - `diff(var)`

Each of these are similar to the R `lag`, `lead`, `first`, `last` and
`diff`.  However when undefined, it returns `NA`

* Allow sticky left-handed side of the equation; This means for an
  observation the left handed values are saved for the next
  observations and then reassigned to the last calculated value.

  This allows NONMEM-style of calculating parameters like tad:

```r
mod1 <-RxODE({
    KA=2.94E-01;
    CL=1.86E+01;
    V2=4.02E+01;
    Q=1.05E+01;
    V3=2.97E+02;
    Kin=1;
    Kout=1;
    EC50=200;
    C2 = centr/V2;
    C3 = peri/V3;
    d/dt(depot) =-KA*depot;
    d/dt(centr) = KA*depot - CL*C2 - Q*C2 + Q*C3;
    d/dt(peri)  =                    Q*C2 - Q*C3;
    d/dt(eff)  = Kin - Kout*(1-C2/(EC50+C2))*eff;
    if (!is.na(amt)){
        tdose <- time
    } else {
        tad <- time - tdose
    }
})
```

It is still simpler to use:

```r
mod1 <-RxODE({
    KA=2.94E-01;
    CL=1.86E+01;
    V2=4.02E+01;
    Q=1.05E+01;
    V3=2.97E+02;
    Kin=1;
    Kout=1;
    EC50=200;
    C2 = centr/V2;
    C3 = peri/V3;
    d/dt(depot) =-KA*depot;
    d/dt(centr) = KA*depot - CL*C2 - Q*C2 + Q*C3;
    d/dt(peri)  =                    Q*C2 - Q*C3;
    d/dt(eff)  = Kin - Kout*(1-C2/(EC50+C2))*eff;
    tad <- time - tlast
})
```
If the `lhs` parameters haven't been defined yet, they are `NA`

* Now the NONMEM-style `newind` flag can be used to initialize `lhs`
  parameters.

* Added `tad()`, `tad(cmt)` functions for time since last dose and time
  since last dose for a compartment; Also added time after first dose
  and time after first dose for a compartment `tafd()`, `tafd(cmt)`;
  time of last dose `tlast()`, `tlast(cmt)` and dose number
  `dosenum()` (currently not for each compartment)

* Changed linear solved systems to use "advan" style `linCmt()`
  solutions, to allow correct solutions of time-varying covariates
  values with solved systems; As such, the solutions may be slightly
  different.  Infusions to the depot compartment are now supported.


* Added sensitivity auto-differentiation of `linCmt()` solutions.
  This allows sensitivities of `linCmt()` solutions and enables
  `nlmixr` focei to support solved systems.
  - One solution is to use Stan's auto-differentiation which requires
    `C++14`

* When calculating the empirical Bayesian estimates for with `rxInner`
  (used for nlmixr's 'focei') ignore any variable beginning with `rx_`
  and `nlmixr_` to hide internal variables from table output.  This
  also added `tad=tad()` and `dosenum=dosenum()` to the `ebe` output
  allowing grouping by id, dose number and use TAD for individual plot
  stratification.

* Added ability to prune branching with `rxPrune`. This converts
  `if`/`else` or `ifelse` to single line statements without any
  `if`/`then` branching within them.

* Added ability to take more complex conditional expressions, including:
  - `ifelse(expr, yes, no)`
  - `x = (x==1)*1 + (!(x==1))*2`
  - `if (logic){ expr} else if (logic) {expr} else {}`.  The preferred
    syntax is still only `if`/`else` and the corresponding parsed code
    reflects this preference.
    - Note `ifelse` is not allowed as an ODE compartment or a variable.

* Switched to `symengine` instead of using `sympy`
  - Remove dependence on python.
  - Since symengine is C-based and doesn't require the python
    interface it is much faster than `sympy`, though some functions in
    `sympy` are no longer accessible.
  - Also symengine requires R 3.6, so now RxODE requires R 3.6

* Added new ODE solving method "indLin", or inductive linearization.
  When the full model is a linear ODE system this becomes simply the
  matrix exponential solution.  Currently this requires a different
  setup.

* Added arbitrary function definition to RxODE using `rxFun`
  - Requires function, arguments and corresponding C-code
  - Derivatives (if required) can be added to the derivative table
    `rxD`.  When taking deviates without a derivative function, RxODE
    will use numerical differences.

* Will error if RxODE does not know of a function that you are trying
  to use; This could be a breaking change.  Currently:
  - C's functions from `math.h` are supported
  - R's function returning and taking doubles are supported
  - Other functions can be added using `rxFun` and `rxD`

* Added `NA`, `NaN`, `Inf` and `+Inf` handling to a RxODE model.  Can
  be useful to diagnose problems in models and provide alternate
  solutions. In addition, added R-like functions `is.nan`, `is.na`,
  `is.finite` and `is.infinite` which can be called within the RxODE
  block.

* Allowed the following data variables can be accessed (but not
  assigned or used as a state):
  - `cmt`
  - `dvid`
  - `addl`
  - `ss`
  - `amt`
  - `rate`
  - `id` which requires calling the id as factor `ID=="1"` for
    instance.

* Kept `evid` and `ii` as restricted items since they are not part of
  the covariate table and are restricted in use.

* Added the following random number generators; They are thread safe
  (based on `threefry` `sitmo` and c++11) and your simulations with
  them will depend on the number of cores used in your simulation (Be
  careful about reproducibility with large number of threads; Also
  use parallel-solve type of RxODE simulations to avoid the [birthday
  problem](https://www.johndcook.com/blog/2016/01/29/random-number-generator-seed-mistakes/)).


  During ODE solving, the values of these are `0`, but while
  calculating the final output the variable is randomized at least for
  every output. These are:

  - `rxnorm()` and `rxnormV()` (low discrepancy normal)
  - `rxcauchy()`
  - `rxchisq()`
  - `rxexp()`
  - `rxf()`
  - `rxgamma()`
  - `rxbeta()`
  - `rxgeom()`
  - `rxpois()`
  - `rxt()`
  - `rxunif()`
  - `rxweibull()`

  In addition, while initializing the system, the following values are
  simulated and retained for each individual:

  - `rinorm()` and `rinormV()` (low discrepancy normal)
  - `ricauchy()`
  - `richisq()`
  - `riexp()`
  - `rif()`
  - `rigamma()`
  - `ribeta()`
  - `rigeom()`
  - `ripois()`
  - `rit()`
  - `riunif()`
  - `riweibull()`

* Added `simeta()` which simulates a new `eta` when called based
  on the possibly truncated normal `omega` specified by the original
  simulation.  This simulation occurs at the same time as the ODE is
  initialized or when an ODE is missing, before calculating the final
  output values.  The `omega` will reflect whatever study is being simulated.

*  Added `simeps()` which simulates a new `eps` from the possibly
  truncated normal `sigma` at the same time as calculating the final
  output values. Before this time, the `sigma` variables are zero.

  All these change the solving to single thread by default to make sure the
  simulation is reproducible. With high loads/difficult problems the
  random number generator may be on a different thread and give a
  different number than another computer/try.

  Also please note that the `clang` and `gcc` compiler use different
  methods to create the more complex random numbers.  Therefore
  `MacOS` random numbers will be different than `Linux`/`Windows` at
  this time (with the exception of uniform numbers).

  These numbers are still non-correlated random numbers (based on the
  sitmo test) with the exception of the vandercorput distributions, so
  if you increase the number of threads (cores=...) the results should
  still be valid, though maybe harder to reproduce.  The faster the
  random number generation, the more likely these results will be
  reproduced across platforms.

* Added the ability to integrate standard deviations/errors of omega
  diagonals and sigma diagonals.  This is done by specifying the omega
  diagonals in the theta matrix and having them represent the
  variabilities or standard deviations. Then these standard deviations
  are simulated along with the correlations using the IJK correlation
  matrix (omega dimension < 10) or a correlation matrix or Inverse
  Wishart-based correlation matrix (omega dimension > 10).  The
  information about how to simulate this is in the variability
  simulation vignette.

* Now have a method to use `lotri` to simulate between occasion
  variability and other levels of nesting.

* Added lower gamma functions See Issue #185

* Upgraded comparison sort to timsort 2.0.1

* Changed in-place sort to a modified radix sort from
  `data.table`.  The radix search was modified to:
 - Work directly with `RxODE` internal solved structures
 - Assume no infinite values or `NA`/`NaN` values of time
 - Always sort time in ascending order
 - Changed sorting to run in a single thread instead of taking over
   all the threads like data.table

* Changed method for setting/getting number of threads based on
  `data.table`'s method

* Added function `rxDerived` which will calculate derived parameters
  for 1, 2, and 3 compartment models

* More descriptive errors when types of input are different than expected

## Engine changes

* Moved many C functions to C++.  CRAN OpenMP support requires C++
  only when C and C++ are mixed.  See:

  https://stackoverflow.com/questions/54056594/cran-acceptable-way-of-linking-to-openmp-some-c-code-called-from-rcpp

* No longer produces C code that create the model variables. Instead,
  use `qs` to serialize, compress and encode in base91 and then write
  the string into the C file. The `qs` package then decodes all of
  that into the model variables.  This also increases the compilation
  speed for models in RxODE.

* Pre-compile RxODE headers once (if cache is enabled), which
  increases compilation speed for models in RxODE

* `RxODE`'s translation from the mini-language to C has been refactored

## Bug fixes:
 - Occasionally RxODE misidentified dual `lhs`/`param` values.  An
   additional check is performed so that this does not happen.

 - For solved matrices with similar names (like "tadd" and "tad")
   RxODE will now prefer exact matches instead of the first match
   found when accessing the items with `$tad`.

 - A fix where all ID information is kept with `keep=c(""..."")`

 - Transit compartment models using the `transit` ODE or variable are
   now allowed.  Also check for more internally parsed items (see
   Issue #145).

 - Bug fix for `etSeq` and `etRep` where greater than 2 items were
   mis-calculated

# RxODE v0.9.2-0
* New plotting engine
* Various bug fixes for upcoming R 4.0 release:
  - Dropped some imports for 21 imports restriction
  - Fixed incompatibility with new `ggplot2` 3.3.0
  - Fixed allowing `NA`s in RxODE dataset
  - Fixed setting all compartment default values for bioavailability, rate, etc.
  - Added additional protection against floating point -> NaN for power functions

# RxODE v0.9.1-9
* Minor namespace/documentation changes for R 4.0 compatibility

# RxODE v0.9.1-8
* Added the ability to have an input parameter to be assigned to a new
  value (Issue #135)
* Added LINPACK authors as contributors
* Added a `NEWS.md` file to track changes to the package

<!--  LocalWords:  resample covariates Rstudio NONMEM advan focei
 -->
<!--  LocalWords:  nlmixr's symengine linearization RxODE
 -->
<!--  LocalWords:  reproducibility
 -->
