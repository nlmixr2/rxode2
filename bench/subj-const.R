## Subject-level model lines computed once per subject (#1726 section 3).
##
## Rscript bench/subj-const.R [label] [saem]
##   label  tag printed with the results (eg "main" or "branch")
##   saem   also time the nlmixr2est SAEM reproducer from the issue
##
## Run it once against each build (eg R_LIBS=<lib with main> Rscript ...); on a
## build that has the change, options(rxode2.subjConst = FALSE) gives the
## before numbers from the same build and both rows are printed.
args <- commandArgs(TRUE)
label <- if (length(args) >= 1) args[1] else "run"
doSaem <- length(args) >= 2 && args[2] == "saem"
suppressMessages(library(rxode2))
setRxThreads(1L)
# builds with the change carry the classifier used by its tests
hasOpt <- exists(".rxSubjConstInfo", envir = asNamespace("rxode2"))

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
ev <- et(amt = 100, ii = 24, addl = 3) |>
  et(seq(2, 96, by = 2)) |>
  et(id = 1:n)

modTxt <- list(
  ode1 = "cl <- exp(lcl + eta.cl); v <- exp(lv + eta.v)
          d/dt(central) <- -cl / v * central
          cp <- central / v",
  ode2 = "ka <- exp(lka + eta.ka); cl <- exp(lcl + eta.cl); v <- exp(lv + eta.v)
          q <- exp(lq); vp <- exp(lvp)
          k10 <- cl / v; k12 <- q / v; k21 <- q / vp
          d/dt(depot) <- -ka * depot
          d/dt(central) <- ka * depot - (k10 + k12) * central + k21 * peri
          d/dt(peri) <- k12 * central - k21 * peri
          cp <- central / v",
  cf1 = "cl <- exp(lcl + eta.cl); v <- exp(lv + eta.v)
         cp <- linCmt()"
)

reps <- 40
rounds <- 5

benchOne <- function(subjConst) {
  if (!is.na(subjConst)) {
    options(rxode2.subjConst = subjConst)
  }
  mods <- lapply(modTxt, rxode2)
  out <- lapply(mods, function(m) {
    rxSolve(m, ev, params = p, returnType = "data.frame")$cp
  })
  tm <- sapply(seq_len(rounds), function(r) {
    sapply(names(mods), function(k) {
      system.time(
        for (i in seq_len(reps)) {
          rxSolve(mods[[k]], ev, params = p, returnType = "data.frame")
        }
      )[["elapsed"]] /
        reps
    })
  })
  list(best = apply(tm, 1, min), out = out)
}

res <- list()
if (hasOpt) {
  res[["before"]] <- benchOne(FALSE)
  res[["after"]] <- benchOne(TRUE)
} else {
  res[[label]] <- benchOne(NA)
}

for (k in names(res)) {
  cat(
    sprintf(
      "%-8s %-7s %.5f s per solve (fastest of %d rounds of %d)\n",
      label,
      names(res[[k]]$best),
      res[[k]]$best,
      rounds,
      reps
    ),
    sep = ""
  )
}
if (hasOpt) {
  cat(
    "identical output:",
    identical(res$before$out, res$after$out),
    "\n"
  )
  cat(
    sprintf(
      "%-7s %+.1f%%\n",
      names(res$after$best),
      100 * (res$after$best / res$before$best - 1)
    ),
    sep = ""
  )
}
saveRDS(
  lapply(res, `[[`, "out"),
  file.path(tempdir(), paste0("subj-const-", label, ".rds"))
)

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
  saemOne <- function(subjConst) {
    if (!is.na(subjConst)) {
      options(rxode2.subjConst = subjConst)
    }
    invisible(suppressMessages(suppressWarnings(nlmixr2(
      ode,
      dat,
      est = "saem",
      control = saemControl(
        nBurn = 2,
        nEm = 1,
        print = 0,
        covMethod = "",
        calcTables = FALSE
      )
    ))))
    fits <- lapply(1:3, function(i) {
      suppressMessages(suppressWarnings(nlmixr2(
        ode,
        dat,
        est = "saem",
        control = ctl
      )))
    })
    list(
      time = min(vapply(fits, function(f) f$time$saem, numeric(1))),
      theta = fits[[1]]$theta
    )
  }
  sv <- if (hasOpt) list(before = FALSE, after = TRUE) else list(run = NA)
  for (k in names(sv)) {
    r <- saemOne(sv[[k]])
    cat(sprintf(
      "%-8s saem-ode %-6s %.2f s  theta %s\n",
      label,
      k,
      r$time,
      paste(sprintf("%.6g", r$theta), collapse = " ")
    ))
  }
}
