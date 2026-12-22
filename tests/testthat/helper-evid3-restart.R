# Shared by the test-evid3-restart*.R files.
# An evid = 3 record that restarts time starts a new occasion: it solves as the
# same records do in a subject of their own (rxode2#2821)
.evid3Occ <- list(
  data.frame(
    time = c(0, 0, 1, 3, 24),
    evid = c(1, 0, 0, 1, 0),
    amt = c(10, 0, 0, 20, 0),
    w = c(60, 60, 63, 65, 70)
  ),
  data.frame(
    time = c(0.5, 1, 1.5, 2, 5, 30),
    evid = c(1, 0, 1, 0, 0, 0),
    amt = c(50, 0, 20, 0, 0, 0),
    w = c(60, 63, 65, 66, 75, 80)
  ),
  data.frame(time = c(1, 2, 40), evid = c(1, 0, 0), amt = c(10, 0, 0), w = c(60, 66, 90))
)
.evid3Reset <- data.frame(time = 0, evid = 3, amt = 0, w = 60)
.evid3Restart <- cbind(id = 1, cmt = 1, rbind(.evid3Occ[[1]], .evid3Reset, .evid3Occ[[2]], .evid3Reset, .evid3Occ[[3]]))
.evid3Apart <- cbind(id = rep(1:3, vapply(.evid3Occ, nrow, 1L)), cmt = 1, do.call(rbind, .evid3Occ))

.evid3ExpectSame <- function(m, cols, tolerance = 1e-5, ..., info = NULL) {
  .solve <- function(d) {
    as.data.frame(rxSolve(m, d, ..., atol = 1e-9, rtol = 1e-9))[, c("time", cols)]
  }
  expect_equal(.solve(.evid3Restart), .solve(.evid3Apart), tolerance = tolerance, info = info)
}
