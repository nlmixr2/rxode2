# Shared setup of test-time-switch-sens.R and test-time-switch-coincident.R:
# a two-compartment model whose elimination switches at a time (`sw`), its
# parameters, events and Richardson differences.  `list2env()` the result.
.tswSetup <- function() {
  .tswModel <- function(sw) {
    paste0(
      "ka <- exp(lka); cl <- exp(lcl); v <- exp(lv)\n",
      sw,
      "\n",
      "d/dt(depot) <- -ka * depot\n",
      "d/dt(center) <- ka * depot - (cl / v + kx) * center\n"
    )
  }
  .th <- c(lka = 0.45, lcl = 1, lv = 3.45, ltsw = log(2))
  .obs <- c(0.5, 1, 1.9, 2.5, 4, 8, 12)
  .ev <- et(amt = 320, cmt = "depot") |> et(.obs)
  .ps <- c("lka", "lcl", "ltsw")
  .rich <- function(f, nm, h = 1e-3) {
    .g <- function(h) {
      .a <- .th
      .b <- .th
      .a[nm] <- .a[nm] + h
      .b[nm] <- .b[nm] - h
      (f(.a) - f(.b)) / (2 * h)
    }
    (4 * .g(h / 2) - .g(h)) / 3
  }
  .rel <- function(a, f) max(abs(a - f) / pmax(abs(f), 1e-6))
  as.list(environment(), all.names = TRUE)
}
