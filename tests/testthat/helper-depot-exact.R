# depot (eliminated at 1/h) after zero-order inputs of amt over dur starting at
# s, at the times tt
.depotExact <- function(tt, s, dur, amt = rep(100, length(s))) {
  vapply(
    tt,
    function(t) {
      sum(mapply(
        function(s, D, a) {
          R <- a / D
          if (t <= s) {
            0
          } else if (t < s + D) {
            R * (1 - exp(-(t - s)))
          } else {
            R * (1 - exp(-D)) * exp(-(t - s - D))
          }
        },
        s,
        dur,
        amt
      ))
    },
    numeric(1)
  )
}
