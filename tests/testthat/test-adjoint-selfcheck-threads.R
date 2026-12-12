rxTest({
  test_that("the liblsodaadj self-check reports every subject solved on worker threads (#2270)", {
    .txt <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center\nf(depot) <- fd\nalag(depot) <- lg"
    .p <- c(ka = 1.2, k = 0.14, fd = 0.7, lg = 0.7)
    .ev <- et(amt = 100, cmt = "depot") |> et(c(1, 2, 4, 8, 12)) |> et(id = 1:6)
    # compile the model first: compiling inside capture.output() loses the sink
    invisible(rxSolveAdjointRk4(.txt, .ev, params = .p, calcSens = names(.p), method = "liblsodaadj", cores = 1))
    withr::local_envvar(RX_LSADJ_SELFCHECK = "1")
    .out <- utils::capture.output(
      invisible(rxSolveAdjointRk4(.txt, .ev, params = .p, calcSens = names(.p), method = "liblsodaadj", cores = 2)),
      type = "message"
    )
    .line <- grep("max\\|adjoint - discrete_forward_sens\\|", .out, value = TRUE)
    expect_length(.line, 6L)
    .err <- as.numeric(sub("^.*discrete_forward_sens\\| = ([^ ]+) .*$", "\\1", .line))
    expect_true(all(.err < 1e-8))
  })
})
