## Subject-level model lines computed once per subject (#1726 section 3).
##
## Rscript bench/subj-const.R [label] [variants] [saem]
##   label     tag printed with the results (eg the build)
##   variants  which codegen options to time against each other:
##             "subjConst" (default): off / key / nokey, ie
##               rxode2.subjConst = FALSE, the subject-level values with the
##               time-varying covariate key, and without it
##               (rxode2.subjConstCovKey = FALSE);
##             "hoistPar": off / hoist, rxode2.hoistPar on a build of #1879;
##             "none": the build as it is (eg main)
##   saem      also time the nlmixr2est SAEM reproducer of the issue
##
## Every variant of a build runs in one process, its timing rounds alternated,
## and the fastest round is kept; compare builds through their own "off" row.
args <- commandArgs(TRUE)
label <- if (length(args) >= 1) args[1] else "run"
variantSet <- if (length(args) >= 2) args[2] else "subjConst"
doSaem <- length(args) >= 3 && args[3] == "saem"
suppressMessages(library(rxode2))
setRxThreads(1L)

variants <- switch(
  variantSet,
  subjConst = list(
    off = list(rxode2.subjConst = FALSE),
    key = list(rxode2.subjConst = TRUE, rxode2.subjConstCovKey = TRUE),
    nokey = list(rxode2.subjConst = TRUE, rxode2.subjConstCovKey = FALSE)
  ),
  hoistPar = list(
    off = list(rxode2.hoistPar = FALSE),
    hoist = list(rxode2.hoistPar = TRUE)
  ),
  none = list(run = list()),
  stop("unknown variants '", variantSet, "'", call. = FALSE)
)

.withOpts <- function(opts, expr) {
  if (length(opts) == 0L) {
    return(force(expr))
  }
  .old <- options(opts)
  on.exit(options(.old))
  force(expr)
}

set.seed(42)
n <- 120
p <- data.frame(
  id = 1:n,
  lcl = log(2),
  lv = log(20),
  lka = log(1),
  lq = log(3),
  lvp = log(40),
  eta.cl = rnorm(n, 0, 0.3),
  eta.v = rnorm(n, 0, 0.3),
  eta.ka = rnorm(n, 0, 0.3)
)
ev <- as.data.frame(et(amt = 100, ii = 24, addl = 3) |> et(seq(2, 96, by = 2)) |> et(id = 1:n))
wt0 <- 70 * exp(rnorm(n, 0, 0.2))

two <- "d/dt(depot) <- -ka * depot
        d/dt(central) <- ka * depot - (k10 + k12) * central + k21 * peri
        d/dt(peri) <- k12 * central - k21 * peri
        cp <- central / v"
models <- list(
  ode1 = "cl <- exp(lcl + eta.cl); v <- exp(lv + eta.v)
          d/dt(central) <- -cl / v * central
          cp <- central / v",
  ode2 = paste0(
    "ka <- exp(lka + eta.ka); cl <- exp(lcl + eta.cl); v <- exp(lv + eta.v)
     q <- exp(lq); vp <- exp(lvp)
     k10 <- cl / v; k12 <- q / v; k21 <- q / vp\n",
    two
  ),
  cf1 = "cl <- exp(lcl + eta.cl); v <- exp(lv + eta.v)
         cp <- linCmt()",
  # a weight covariate read by the subject-level lines
  ode2wt = paste0(
    "ka <- exp(lka + eta.ka); cl <- exp(lcl + eta.cl) * (wt / 70)^0.75
     v <- exp(lv + eta.v) * wt / 70; q <- exp(lq) * (wt / 70)^0.75
     vp <- exp(lvp) * wt / 70
     k10 <- cl / v; k12 <- q / v; k21 <- q / vp\n",
    two
  )
)

# user functions: a C function (rxFun()) and an R function computing the
# individual parameters; pure unless registered with rxImpureFun()
suppressMessages(rxFun(
  "bcFun",
  c("a", "b"),
  "double bcFun(double a, double b) {\n  return exp(a + b);\n}\n"
))
bcR <- function(a, b) exp(a + b)
.udfTwo <- function(f) {
  paste0(
    "ka <- exp(lka + eta.ka); cl <- ",
    f,
    "(lcl, eta.cl); v <- ",
    f,
    "(lv, eta.v)
     q <- exp(lq); vp <- exp(lvp)
     k10 <- cl / v; k12 <- q / v; k21 <- q / vp\n",
    two
  )
}
models$udfC <- .udfTwo("bcFun")
models$udfR <- .udfTwo("bcR")

# the weight changing never (constant per subject), once a dose (24 h),
# every 4th record or at every record; locf
.wt <- function(every) {
  d <- ev
  d$wt <- wt0[d$id]
  if (every == "dose") {
    d$wt <- d$wt * (1 + 0.02 * floor(d$time / 24))
  } else if (every == "rec4") {
    d$wt <- d$wt * (1 + 0.005 * (ave(d$time, d$id, FUN = seq_along) %/% 4))
  } else if (every == "rec") {
    d$wt <- d$wt * (1 + 0.001 * ave(d$time, d$id, FUN = seq_along))
  }
  d
}
cases <- list(
  ode1 = list(model = "ode1", data = ev),
  ode2 = list(model = "ode2", data = ev),
  cf1 = list(model = "cf1", data = ev),
  "wt-none" = list(model = "ode2wt", data = .wt("none")),
  "wt-dose" = list(model = "ode2wt", data = .wt("dose")),
  "wt-rec4" = list(model = "ode2wt", data = .wt("rec4")),
  "wt-rec" = list(model = "ode2wt", data = .wt("rec")),
  "udf-c" = list(model = "udfC", data = ev),
  "udf-r" = list(model = "udfR", data = ev, reps = 2L)
)

## The case of #1879: two-compartment oral warfarin with a weight covariate,
## 200 subjects (the 32 of nlmixr2data::warfarin repeated), liblsoda and dop853
if (requireNamespace("nlmixr2data", quietly = TRUE)) {
  w <- nlmixr2data::warfarin
  w <- w[w$evid != 0 | w$dvid == "cp", c("id", "time", "amt", "evid", "wt")]
  # renumber the subjects 1, 2, ... (warfarin's ids have gaps), repeat to 200
  w$id <- match(w$id, unique(w$id))
  nw <- max(w$id)
  wd <- do.call(rbind, lapply(0:ceiling(200 / nw), function(k) transform(w, id = id + nw * k)))
  wd <- wd[wd$id <= 200L, ]
  set.seed(42)
  wp <- data.frame(
    id = 1:200,
    tka = log(1.2),
    tcl = log(0.13),
    tv = log(8),
    tq = log(0.4),
    tvp = log(20),
    wtcl = 0.75,
    wtv = 1,
    eta.ka = rnorm(200, 0, 0.3),
    eta.cl = rnorm(200, 0, 0.3),
    eta.v = rnorm(200, 0, 0.2)
  )
  models$warf <- "ka <- exp(tka + eta.ka)
    cl <- exp(tcl + eta.cl) * (wt / 70)^wtcl
    v <- exp(tv + eta.v) * (wt / 70)^wtv
    q <- exp(tq) * (wt / 70)^0.75
    vp <- exp(tvp) * (wt / 70)
    d/dt(depot) <- -ka * depot
    d/dt(central) <- ka * depot - cl / v * central - q / v * central + q / vp * peri
    d/dt(peri) <- q / v * central - q / vp * peri
    cp <- central / v"
  cases[["warf-lsoda"]] <- list(model = "warf", data = wd, params = wp, method = "liblsoda")
  cases[["warf-dop853"]] <- list(model = "warf", data = wd, params = wp, method = "dop853")
}

mods <- lapply(variants, function(o) .withOpts(o, lapply(models, rxode2)))
.solve <- function(m, cs) {
  rxSolve(
    m,
    cs$data,
    params = if (is.null(cs$params)) p else cs$params,
    method = if (is.null(cs$method)) "liblsoda" else cs$method,
    covsInterpolation = "locf",
    returnType = "data.frame"
  )
}
out <- lapply(names(cases), function(k) {
  lapply(names(variants), function(b) .solve(mods[[b]][[cases[[k]]$model]], cases[[k]])$cp)
})
names(out) <- names(cases)

reps <- 40
rounds <- 5
tm <- array(
  NA_real_,
  c(length(variants), length(cases), rounds),
  dimnames = list(names(variants), names(cases), NULL)
)
for (r in seq_len(rounds)) {
  for (k in names(cases)) {
    for (b in names(variants)) {
      m <- mods[[b]][[cases[[k]]$model]]
      cs <- cases[[k]]
      # a case can set fewer solves per round (an R user function per call)
      .reps <- if (is.null(cs$reps)) reps else cs$reps
      tm[b, k, r] <- system.time(
        for (i in seq_len(.reps)) {
          .solve(m, cs)
        }
      )[["elapsed"]] /
        .reps
    }
  }
}
best <- apply(tm, c(1, 2), min)
cat(sprintf(
  "# %s (%s): ms per solve, fastest of %d alternated rounds of %d\n",
  label,
  variantSet,
  rounds,
  reps
))
for (k in names(cases)) {
  ref <- best[1, k]
  cells <- vapply(
    names(variants),
    function(b) {
      if (b == rownames(best)[1]) {
        sprintf("%s %.2f", b, 1000 * best[b, k])
      } else {
        sprintf("%s %.2f (%+.1f%%)", b, 1000 * best[b, k], 100 * (best[b, k] / ref - 1))
      }
    },
    character(1)
  )
  same <- all(vapply(out[[k]], identical, logical(1), out[[k]][[1]]))
  cat(sprintf("%-8s %-8s %s  identical %s\n", label, k, paste(cells, collapse = "  "), same))
}
saveRDS(list(best = best, out = out), file.path(tempdir(), paste0("subj-const-", label, ".rds")))

if (doSaem && requireNamespace("nlmixr2est", quietly = TRUE)) {
  suppressMessages(library(nlmixr2est))
  sim <- rxode2({
    cl <- exp(lcl + eta.cl)
    v <- exp(lv + eta.v)
    cp <- linCmt()
    y <- cp * (1 + prop.sd * err)
  })
  set.seed(42)
  s <- rxSolve(
    sim,
    et(amt = 100, ii = 24, addl = 3) |> et(seq(2, 96, by = 2)) |> et(id = 1:120),
    params = c(lcl = log(2), lv = log(20), prop.sd = 0.1),
    omega = lotri::lotri(eta.cl ~ 0.09, eta.v ~ 0.09),
    sigma = lotri::lotri(err ~ 1),
    returnType = "data.frame",
    addDosing = TRUE
  )
  dat <- data.frame(
    ID = s$id,
    TIME = s$time,
    EVID = ifelse(s$evid == 0, 0, 1),
    AMT = ifelse(is.na(s$amt), 0, s$amt),
    DV = ifelse(s$evid == 0, s$y, NA)
  )
  ode <- function() {
    ini({
      lcl <- log(1.5)
      lv <- log(15)
      eta.cl ~ 0.1
      eta.v ~ 0.1
      prop.sd <- 0.2
    })
    model({
      cl <- exp(lcl + eta.cl)
      v <- exp(lv + eta.v)
      d / dt(central) <- -cl / v * central
      cp <- central / v
      cp ~ prop(prop.sd)
    })
  }
  ctl <- saemControl(
    nBurn = 300,
    nEm = 100,
    nmc = 1,
    nu = c(2, 2, 2),
    print = 0,
    covMethod = "",
    calcTables = FALSE,
    logLik = FALSE
  )
  warm <- saemControl(nBurn = 2, nEm = 1, print = 0, covMethod = "", calcTables = FALSE)
  .fit <- function(b, control) {
    .withOpts(
      variants[[b]],
      suppressMessages(suppressWarnings(nlmixr2(ode, dat, est = "saem", control = control)))
    )
  }
  for (b in names(variants)) {
    invisible(.fit(b, warm))
  } # compile and warm up
  st <- matrix(NA_real_, 3, length(variants), dimnames = list(NULL, names(variants)))
  th <- list()
  for (r in 1:3) {
    for (b in names(variants)) {
      f <- .fit(b, ctl)
      st[r, b] <- f$time$saem
      th[[b]] <- f$theta
    }
  }
  sb <- apply(st, 2, min)
  cat(sprintf(
    "%-8s saem-ode %s  identical theta %s\n",
    label,
    paste(sprintf("%s %.2f s (%+.1f%%)", names(sb), sb, 100 * (sb / sb[1] - 1)), collapse = "  "),
    all(vapply(th, identical, logical(1), th[[1]]))
  ))
}
