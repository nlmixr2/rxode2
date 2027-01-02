# Shared by the delay() breaking-point jump tests (test-dde-tau-jump-*.R)
.ddeTauTxt <- "d/dt(central) <- -k * delay(central, tau)"
.ddeTauP <- c(k = 0.3, tau = 2)
.ddeTauDoseT0 <- function() et(amt = 10, cmt = "central") |> et(c(0.7, 2.4, 4.1, 5.8, 7.5))
