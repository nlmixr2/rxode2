# Builders shared by test-etTrans-obs-density.R and test-etTrans-sparse-rich.R
.srMod <- function() {
  rxode2parse(
    "
    ka = 1
    d/dt(depot) = -ka * depot
  "
  )
}

# one dose then n observations for each subject
.srData <- function(nobs) {
  do.call(
    rbind,
    lapply(seq_along(nobs), function(i) {
      data.frame(
        id = i,
        time = c(0, seq_len(nobs[i])),
        amt = c(100, rep(NA, nobs[i])),
        evid = c(1, rep(0, nobs[i]))
      )
    })
  )
}
