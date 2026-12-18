# Closed-form fixtures shared by test-rosenbrock-time.R and
# test-rosenbrock-time-adjoint.R: y' = t - y with y(0) = 0 gives
# t - 1 + exp(-t), with t read directly or from a linearly interpolated
# covariate x.
rosTimes <- seq(0.25, 4, by = 0.25)
rosLinExact <- function(t) t - 1 + exp(-t)
rosCovData <- data.frame(id = 1L, time = c(0, rosTimes), evid = 0L, x = c(0, rosTimes))
