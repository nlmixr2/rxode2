rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The seeded sweep of cvodesadj and abs (#1933): each observation's backward starts at
  # the caller's covector, so the gradient equals the cover contracted with the
  # per-observation rows of the same method, with or without output slots.
  .base <- "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*depot - k*center"
  .obs <- c(0.5, 1, 2, 4, 6, 8, 12, 16, 24)
  .scen <- list(
    plain = list(txt = .base, p = c(ka = 1.2, k = 0.14), ev = et(amt = 100, cmt = "depot") |> et(.obs)),
    fLag = list(
      txt = paste0(.base, "\nf(depot) <- fd\nalag(depot) <- lg"),
      p = c(ka = 1.2, k = 0.14, fd = 0.7, lg = 0.7),
      ev = et(amt = 100, cmt = "depot", ii = 6, addl = 2) |> et(.obs)
    ),
    rate = list(
      txt = paste0(.base, "\nrate(center) <- rt"),
      p = c(ka = 1.2, k = 0.14, rt = 30),
      ev = et(amt = 100, rate = -1, cmt = "center") |> et(.obs)
    ),
    reset = list(
      # depot(0) depends on d0, so the observation just after the reset at 5 has a nonzero row
      txt = paste0(.base, "\nf(depot) <- fd\ndepot(0) <- d0"),
      p = c(ka = 1.2, k = 0.14, fd = 0.7, d0 = 5),
      ev = et(amt = 100, cmt = "depot") |>
        et(c(1, 2, 4, 5)) |>
        et(time = 5, evid = 3) |>
        et(amt = 80, time = 6, cmt = "depot") |>
        et(c(7, 8, 12, 20))
    ),
    # a delay() whose length is a sensitivity parameter: each sweep keeps its own costate history
    delay = list(
      txt = "d/dt(depot) <- -ka*depot\nd/dt(center) <- ka*delay(depot, tau) - k*center",
      p = c(ka = 1.2, k = 0.14, tau = 0.5),
      ev = et(amt = 100, cmt = "depot") |> et(.obs)
    )
  )
  .nsub <- 3L
  .evOf <- function(s) {
    .d <- as.data.frame(s$ev)
    do.call(
      rbind,
      lapply(seq_len(.nsub), function(i) {
        .e <- .d
        .e$id <- i
        .e$amt <- .e$amt * (1 + 0.2 * i)
        .e
      })
    )
  }
  # sum_o cover_o . d state(t_o) / d p from the per-observation rows
  .contract <- function(full, cover, cs) {
    t(vapply(
      seq_len(.nsub),
      function(i) {
        .f <- full[full$id == i, , drop = FALSE]
        .f <- .f[order(.f$time), , drop = FALSE]
        vapply(
          cs,
          function(p) {
            sum(
              cover[[i]][, 1] *
                .f[[paste0("rx__sens_depot_BY_", p, "__")]] +
                cover[[i]][, 2] * .f[[paste0("rx__sens_center_BY_", p, "__")]]
            )
          },
          0
        )
      },
      numeric(length(cs))
    ))
  }

  # abs: no modeled rate() (refused for abs); its transpose is exact, so a tighter tolerance
  .meths <- list(
    cvodesadj = list(scen = names(.scen), tol = 1e-6),
    abs = list(scen = setdiff(names(.scen), "rate"), tol = 1e-9)
  )
  test_that("seeded cvodesadj and abs equal the contracted per-observation rows", {
    for (.meth in names(.meths)) {
      .tol <- .meths[[.meth]]$tol
      for (.nm in .meths[[.meth]]$scen) {
        .s <- .scen[[.nm]]
        .cs <- names(.s$p)
        .ev <- .evOf(.s)
        .nObs <- sum(is.na(.ev$evid) | .ev$evid == 0) / .nsub
        .cov <- withr::with_seed(3, {
          lapply(1:2, function(k) lapply(seq_len(.nsub), function(i) matrix(rnorm(.nObs * 2), .nObs, 2)))
        })
        .xs <- .rxAdjointExpand(.s$txt, .cs)
        .ms <- rxode2(.xs$text)
        .full <- as.data.frame(rxSolve(.ms, .s$p, .ev, method = .meth, atol = 1e-10, rtol = 1e-10))
        .full <- .full[.full$time %in% .ev$time[is.na(.ev$evid) | .ev$evid == 0], , drop = FALSE]
        .x <- .rxAdjointExpand(.s$txt, .cs, slots = FALSE)
        .m <- rxode2(.x$text)
        for (.mod in list(list(m = .m, np = .x$np, lab = "slot-less"), list(m = .ms, np = .xs$np, lab = "slots"))) {
          .r <- .rxAdjointSeeded(
            .mod$m,
            .s$p,
            .ev,
            NULL,
            .mod$np,
            passes = list(.cov),
            method = .meth,
            atol = 1e-10,
            rtol = 1e-10
          )
          expect_equal(.r$ok, rep(1L, .nsub), label = paste(.meth, .nm, .mod$lab))
          for (.k in 1:2) {
            .ref <- .contract(.full, .cov[[.k]], .cs)
            expect_equal(
              unname(.r$grad[[1]][[.k]]),
              unname(.ref),
              tolerance = .tol,
              label = paste(.meth, .nm, .mod$lab, .k)
            )
          }
        }
        # the scalar callback gives the same gradient as one K-set
        .r1 <- .rxAdjointSeeded(.m, .s$p, .ev, .cov[[1]], .x$np, method = .meth, atol = 1e-10, rtol = 1e-10)
        expect_equal(.r1$ok, rep(1L, .nsub), label = paste(.meth, .nm))
        expect_equal(
          unname(.r1$grad),
          unname(.contract(.full, .cov[[1]], .cs)),
          tolerance = .tol,
          label = paste(.meth, .nm)
        )
      }
    }
  })

  test_that("rxSolveAdjointSeeded() runs cvodesadj and matches forward sensitivities", {
    .s <- .scen$fLag
    .cs <- names(.s$p)
    .ev <- .evOf(.s)
    .nObs <- sum(is.na(.ev$evid) | .ev$evid == 0) / .nsub
    .cov <- withr::with_seed(7, lapply(seq_len(.nsub), function(i) matrix(rnorm(.nObs * 2), .nObs, 2)))
    .fwd <- as.data.frame(rxSolve(
      rxode2(.s$txt, calcSens = .cs),
      .s$p,
      .ev,
      method = "dop853",
      atol = 1e-12,
      rtol = 1e-12
    ))
    .fwd <- .fwd[.fwd$time %in% .obs, , drop = FALSE]
    .r <- rxSolveAdjointSeeded(.s$txt, .ev, .s$p, .cs, list(.cov), method = "cvodesadj", atol = 1e-10, rtol = 1e-10)
    expect_equal(.r$ok, rep(1L, .nsub))
    expect_equal(unname(.r$grad[[1]]), unname(.contract(.fwd, .cov, .cs)), tolerance = 1e-5)
  })

  test_that("a subject the seed callback refuses is declined alone", {
    .s <- .scen$plain
    .cs <- names(.s$p)
    .ev <- .evOf(.s)
    .x <- .rxAdjointExpand(.s$txt, .cs, slots = FALSE)
    .cov <- withr::with_seed(9, lapply(seq_len(.nsub), function(i) matrix(rnorm(length(.obs) * 2), length(.obs), 2)))
    # a cover with one row too few: the callback refuses that subject
    .cov[[2]] <- .cov[[2]][-1, , drop = FALSE]
    .bad <- .cov
    # a covector with a missing entry (and no other nonzero one) declines its subject too
    .bad[[2]] <- rbind(c(0, NA_real_), .cov[[2]])
    for (.meth in names(.meths)) {
      for (.c in list(.cov, .bad)) {
        .r <- .rxAdjointSeeded(rxode2(.x$text), .s$p, .ev, .c, .x$np, method = .meth)
        expect_equal(.r$ok, c(1L, 0L, 1L), label = .meth)
      }
    }
  })

  test_that("a small cover gives the scaled gradient at the default tolerances", {
    .s <- .scen$fLag
    .cs <- names(.s$p)
    .ev <- .evOf(.s)
    .x <- .rxAdjointExpand(.s$txt, .cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .cov <- withr::with_seed(4, lapply(seq_len(.nsub), function(i) matrix(rnorm(length(.obs) * 2), length(.obs), 2)))
    .g1 <- .rxAdjointSeeded(.m, .s$p, .ev, .cov, .x$np, method = "cvodesadj")$grad
    # 2^-30 (about 1e-9) scales the cover without rounding; 1e-9 rounds its entries, which can change the
    # solver's steps and move the gradient within its error at the default tolerances
    .g9 <- .rxAdjointSeeded(.m, .s$p, .ev, lapply(.cov, function(c) c * 2^-30), .x$np, method = "cvodesadj")$grad
    expect_equal(.g9 * 2^30, .g1, tolerance = 1e-10)
  })
})
