rxTest({
  # Jump sensitivities of two co-timed steady-state doses into one compartment with a
  # modeled rate() or dur(): each pushed window takes its own dose's amount, not the
  # first co-timed dose's (rxode2#2738).  Reference: Richardson central differences.
  .mod <- function(kind, sens) {
    .txt <- paste0(
      if (kind == "rate") "rate(central) = exp(tr)*50\n" else "dur(central) = exp(tr)*2\n",
      "d/dt(central) = -exp(lcl-lv)*central\n"
    )
    if (sens) rxode2(.txt, calcSens = "tr", eventSens = "jump") else rxode2(.txt)
  }
  .p <- c(lcl = log(1), lv = log(10), tr = 0.1)
  .ev <- function(ss, r) {
    rbind(
      data.frame(
        id = 1,
        time = 0,
        amt = c(100, 40),
        ss = ss,
        ii = c(24, 12),
        evid = 1,
        cmt = "central",
        rate = r
      ),
      data.frame(
        id = 1,
        time = seq(0.5, 30, by = 0.5),
        amt = 0,
        ss = 0,
        ii = 0,
        evid = 0,
        cmt = "central",
        rate = 0
      )
    )
  }
  .sv <- function(m, p, d) {
    suppressWarnings(rxSolve(
      m,
      p,
      d,
      returnType = "data.frame",
      atol = 1e-12,
      rtol = 1e-12,
      ssAtol = 1e-12,
      ssRtol = 1e-12,
      ssAtolSens = 1e-12,
      ssRtolSens = 1e-12,
      cores = 1,
      method = "liblsoda"
    ))
  }
  for (.kind in c("rate", "dur")) {
    .m <- .mod(.kind, TRUE)
    .m0 <- .mod(.kind, FALSE)
    .r <- if (.kind == "rate") -1 else -2
    for (.ss in list(c(2, 2), c(1, 2), c(2, 1), c(1, 1))) {
      .d <- .ev(.ss, .r)
      .fd <- function(h) {
        .u <- .dn <- .p
        .u["tr"] <- .p["tr"] + h
        .dn["tr"] <- .p["tr"] - h
        (.sv(.m0, .u, .d)$central - .sv(.m0, .dn, .d)$central) / (2 * h)
      }
      .ref <- (4 * .fd(1e-3) - .fd(2e-3)) / 3
      .s <- .sv(.m, .p, .d)$rx__sens_central_BY_tr__
      expect_equal(.s, .ref, tolerance = 1e-6, label = paste(.kind, paste(.ss, collapse = ",")))
    }
  }
})
