# Independent reference solver and fuzzer

`reference.R` is a second implementation of what rxode2 computes -- solving,
event handling and derivatives -- in base R.  `fuzz.R` draws random models, dose
histories and solver settings, solves them with both, and reports every
difference.  Neither file is part of the built package.

## Rules

1. **The reference is written from the documentation, never from the source.**
   Its specification is `vignettes/` and `?rxSolve`, and NONMEM's documented
   EVID 0-4 behavior.  Do not open `src/` or `inst/include/` to decide what the
   reference should do.  A reference fitted to the engine finds nothing.
2. **A disagreement is settled by the documentation or by NONMEM output**, not
   by which side is easier to change.  Each one ends as a fix with a regression
   test, a documented intentional difference, or an open decision listed below.
3. A change to `reference.R` names the documentation it follows.

## Method

- Integration: Gragg-Bulirsch-Stoer extrapolation between events, or an
  extrapolated linearly implicit Euler for stiff models, at `rtol = 1e-11`.
  Steady states are solved as fixed points of the dosing cycle by Newton's
  method, not by repeating doses.
- Derivatives: complex-step differentiation of the whole solve, so moving event
  times (`alag()`, modeled `dur()`) are differentiated exactly and there is no
  finite-difference error.

## Run it

```sh
Rscript tests/reference/run.R              # fixed seeds, a few minutes
Rscript tests/reference/run.R --seed=random --n=200
```

A failing case prints its id (`family-seed-case`).  `fzShrink()` reduces it to
the fewest records that still disagree.

CI runs it through `.github/workflows/_reference.yaml`: fixed seeds on every
pull request, a new random seed (printed in the log) each night.

## Open decisions

rxode2 does these and its documentation does not say so.  The fuzzer models
them exactly rather than skipping them, so any other difference in the same
records is still caught.  Once decided, change the engine or the documentation
and drop the argument.

- **K1, `modAsDose`**: `f()` and `alag()` also change replace and multiply
  events (`evid` 5 and 6).
- **K2, `ssInfWaits`**: a constant-infusion steady state (`ss = 1`, `ii = 0`)
  into a compartment with `alag()` starts only once the lag has passed; an
  interval dose at steady state with a lag starts at its record.
