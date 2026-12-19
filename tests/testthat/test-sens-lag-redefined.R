## A variable that lag() reads stays a symbol in the sensitivity model, so the
## d/dt(), f(), alag(), rate() and dur() lines that read it must come after its
## definition (formerly: "redefined 'bio': 'lag', ... not legal").
test_that("a lagged variable read by f()/alag()/rate()/dur()/d/dt() compiles in the sensitivity model", {
  skip_if_not_installed("symengine")
  .ev <- et(amt = 100, cmt = "depot") |> et(c(0.5, 1.5, 3, 6))
  .p <- c(tb = 0.2, ka = 1.1, cl = 0.8, v = 5)
  .tail <- "\nd/dt(depot) <- -ka*depot*bio\nd/dt(cen) <- ka*depot*bio - cl/v*cen\ncp <- cen/v + 0*prev"
  for (.d in c("f(depot) <- bio", "alag(depot) <- 0.1*bio", "rate(depot) <- 50*bio", "dur(depot) <- 2*bio")) {
    .m <- paste0("bio <- exp(tb)\nprev <- lag(bio, 1)\n", .d, .tail)
    .m0 <- paste0("bio <- exp(tb)\nprev <- bio\n", .d, .tail)
    .r0 <- rxSolve(.m0, .p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame", checkModeledRateDur = FALSE)
    for (.pr in c(TRUE, FALSE)) {
      withr::with_options(list(rxode2.sensPrune = .pr), {
        ## the sensitivity model itself, with its plain states unchanged
        .g <- expect_no_error(rxode2(.m, calcSens = "tb"), message = .d)
        .l <- strsplit(rxNorm(.g), "\n")[[1]]
        expect_lt(grep("^bio=", .l)[1], grep("^d/dt\\(depot\\)=", .l)[1])
        .dl <- grep("^(f|alag|rate|dur)\\(depot\\)=", .l)
        expect_true(all(.dl > grep("^bio=", .l)[1]), info = .d)
      })
    }
    ## the model without sensitivities is unchanged
    .r <- rxSolve(.m, .p, .ev, atol = 1e-12, rtol = 1e-12, returnType = "data.frame", checkModeledRateDur = FALSE)
    expect_equal(.r$cen, .r0$cen, tolerance = 1e-8, info = .d)
  }
})

test_that("a lagged variable assigned twice and a calcJac model keep the definitions first", {
  skip_if_not_installed("symengine")
  .m <- paste0(
    "bio <- exp(tb)\nprev <- lag(bio, 1)\nbio <- bio*2\nf(depot) <- bio\n",
    "d/dt(depot) <- -ka*depot\ncp <- depot + prev"
  )
  for (.a in list(list(calcSens = "tb"), list(calcJac = TRUE))) {
    .l <- strsplit(rxNorm(do.call(rxode2, c(list(.m), .a))), "\n")[[1]]
    .f <- grep("^f\\(depot\\)=", .l)
    expect_true(all(grep("^bio=", .l) < .f))
  }
})
