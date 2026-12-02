## The GPU methods' subject-level model lines computed once per subject (#1901)
## against computing them at every derivative evaluation
## (options(rxode2.subjConst = FALSE)); the results must be identical.
##
## Rscript bench/subj-const-gpu.R [backend] [nsub] [reps]
##   backend  "cpu" (default), "opencl" or "auto"
##   nsub     subjects (default 2000)
##   reps     timed rounds of each variant, alternated; the fastest is kept
##            (default 3)
##
##   pk2cov  two-compartment oral PK, allometric weight and sex effects, a
##           time-varying (locf) creatinine clearance read by one line
##   emax    one-compartment PK with an indirect-response PD whose
##           parameters come through if/else blocks on covariates
if (!exists("rxSolve")) {
  suppressMessages(library(rxode2))
}
args <- commandArgs(TRUE)
backend <- if (length(args) >= 1) args[1] else "cpu"
nsub <- if (length(args) >= 2) as.integer(args[2]) else 2000L
reps <- if (length(args) >= 3) as.integer(args[3]) else 3L

pk2cov <- function() {
  ini({
    tka <- log(1.1)
    tcl <- log(4)
    tv <- log(30)
    tq <- log(2)
    tvp <- log(60)
    eta.ka ~ 0.2
    eta.cl ~ 0.1
    eta.v ~ 0.1
  })
  model({
    ka <- exp(tka + eta.ka)
    cl0 <- exp(tcl + eta.cl)
    if (sex == 1) {
      fsex <- 0.85
    } else {
      fsex <- 1
    }
    cl <- cl0 * (wt / 70)^0.75 * fsex * (crcl / 100)^0.4
    v <- exp(tv + eta.v) * (wt / 70)
    q <- exp(tq) * (wt / 70)^0.75
    vp <- exp(tvp) * (wt / 70)
    k10 <- cl / v
    k12 <- q / v
    k21 <- q / vp
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - (k10 + k12) * center + k21 * periph
    d/dt(periph) <- k12 * center - k21 * periph
    cp <- center / v
  })
}

emax <- function() {
  ini({
    tka <- log(1)
    tcl <- log(3)
    tv <- log(25)
    tkin <- log(5)
    tkout <- log(0.2)
    temax <- log(0.8)
    tec50 <- log(2)
    eta.cl ~ 0.1
    eta.ec50 ~ 0.2
  })
  model({
    ka <- exp(tka)
    cl <- exp(tcl + eta.cl) * (wt / 70)^0.75
    v <- exp(tv) * (wt / 70)
    ec50i <- exp(tec50 + eta.ec50)
    if (sex == 1) {
      emax <- exp(temax) * 1.2
      ec50 <- ec50i * 0.9
    } else {
      emax <- exp(temax)
      ec50 <- ec50i
    }
    kin <- exp(tkin)
    kout <- exp(tkout)
    e0 <- kin / kout
    resp(0) <- e0
    d/dt(depot) <- -ka * depot
    d/dt(center) <- ka * depot - cl / v * center
    cp <- center / v
    d/dt(resp) <- kin * (1 - emax * cp / (ec50 + cp)) - kout * resp
  })
}

events <- function(n) {
  set.seed(42)
  .ev <- et(amt = 100, ii = 24, addl = 6) |>
    et(seq(0, 168, by = 2)) |>
    et(id = seq_len(n)) |>
    as.data.frame()
  .id <- seq_len(n)
  .wt <- stats::setNames(stats::rlnorm(n, log(70), 0.2), .id)
  .sex <- stats::setNames(stats::rbinom(n, 1, 0.5), .id)
  .ev$wt <- .wt[as.character(.ev$id)]
  .ev$sex <- .sex[as.character(.ev$id)]
  ## creatinine clearance changes once, on day 4
  .ev$crcl <- 100 - 30 * (.ev$time >= 96) * (.ev$id %% 2)
  .ev
}

ev <- events(nsub)
variants <- list(off = list(rxode2.subjConst = FALSE), on = list(rxode2.subjConst = TRUE))
res <- NULL
for (.mn in c("pk2cov", "emax")) {
  .m <- get(.mn)()
  for (.meth in c("gpuVern76", "gpuT54+gpuRos54p")) {
    .solve <- function() {
      rxSolve(
        .m,
        ev,
        method = .meth,
        gpuBackend = backend,
        covsInterpolation = "locf",
        seed = 7,
        returnType = "data.frame"
      )
    }
    .out <- list()
    .tm <- list()
    for (.v in names(variants)) {
      .out[[.v]] <- withr::with_options(variants[[.v]], suppressMessages(.solve()))
    }
    if (!identical(.out$off, .out$on)) {
      stop(.mn, " ", .meth, ": the results differ", call. = FALSE)
    }
    for (.r in seq_len(reps)) {
      for (.v in names(variants)) {
        .t <- withr::with_options(variants[[.v]], system.time(suppressMessages(.solve()))[["elapsed"]])
        .tm[[.v]] <- min(.tm[[.v]], .t)
      }
    }
    res <- rbind(
      res,
      data.frame(
        model = .mn,
        method = .meth,
        off = .tm$off,
        on = .tm$on,
        speedup = .tm$off / .tm$on
      )
    )
  }
}
cat(sprintf("backend %s, %d subjects, fastest of %d (seconds)\n", backend, nsub, reps))
print(res, digits = 3, row.names = FALSE)
