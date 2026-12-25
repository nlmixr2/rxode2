rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)

  # The seeded sweep of the discrete (`s`) methods: ONE backward pass over the recorded steps of the
  # solver the user chose adds each cover set at its observations.  It is the same backward as the
  # per-observation sweep, so its gradient equals the cover contracted with the per-observation rows of
  # the same model and method to round-off.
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
      txt = paste0(.base, "\nf(depot) <- fd"),
      p = c(ka = 1.2, k = 0.14, fd = 0.7),
      ev = et(amt = 100, cmt = "depot") |>
        et(c(1, 2, 4)) |>
        et(time = 5, evid = 3) |>
        et(amt = 80, time = 6, cmt = "depot") |>
        et(c(7, 8, 12, 20))
    ),
    ssBolus = list(
      txt = paste0(.base, "\nf(depot) <- fd"),
      p = c(ka = 1.2, k = 0.14, fd = 0.7),
      ev = et(amt = 100, cmt = "depot", ii = 12, ss = 1) |> et(c(1, 2, 4, 8, 12, 24))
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
        if (!is.null(.e$amt)) {
          .e$amt <- .e$amt * (1 + 0.2 * i)
        }
        .e
      })
    )
  }
  .covers <- function(nb, nObs, K) {
    set.seed(11)
    lapply(seq_len(K), function(k) lapply(seq_len(.nsub), function(i) matrix(rnorm(nObs * nb), nObs, nb)))
  }
  # sum_o cover_o . d state(t_o) / d p from the per-observation rows of the same model and method
  .contract <- function(full, cover, st, cs) {
    t(vapply(
      seq_len(.nsub),
      function(i) {
        .f <- full[full$id == i, , drop = FALSE]
        .f <- .f[order(.f$time), , drop = FALSE]
        vapply(
          cs,
          function(p) {
            sum(vapply(
              seq_along(st),
              function(k) {
                sum(cover[[i]][, k] * .f[[sprintf("rx__sens_%s_BY_%s__", st[k], p)]])
              },
              0
            ))
          },
          0
        )
      },
      numeric(length(cs))
    ))
  }

  test_that("the seeded sweep equals the contracted per-observation rows for every fill and event", {
    for (.nm in names(.scen)) {
      .s <- .scen[[.nm]]
      .cs <- names(.s$p)
      .ev <- .evOf(.s)
      for (.meth in c("dop853s", "rk4s", "liblsodaadj", "ros4s", "radauiia5s", "dop853s+ros4s")) {
        .x <- .rxAdjointExpand(.s$txt, .cs, stiff = .rxAdjointMethodStiff(.meth))
        .m <- rxode2(.x$text)
        .nObs <- sum(is.na(.ev$evid) | .ev$evid == 0) / .nsub
        .cov <- .covers(length(.x$st[!startsWith(.x$st, "rx__")]), .nObs, 2L)
        .full <- as.data.frame(rxSolve(
          .m,
          .s$p,
          .ev,
          method = .meth,
          atol = 1e-9,
          rtol = 1e-9,
          hmin = if (.meth == "rk4s") 0.01 else 0
        ))
        .full <- .full[.full$time %in% .ev$time[is.na(.ev$evid) | .ev$evid == 0], , drop = FALSE]
        .r <- .rxAdjointSeeded(
          .m,
          .s$p,
          .ev,
          NULL,
          .x$np,
          passes = list(.cov),
          method = .meth,
          atol = 1e-9,
          rtol = 1e-9,
          hmin = if (.meth == "rk4s") 0.01 else 0
        )
        expect_equal(.r$ok, rep(1L, .nsub), label = paste(.nm, .meth))
        for (.k in 1:2) {
          .ref <- .contract(.full, .cov[[.k]], .x$st[!startsWith(.x$st, "rx__")], .cs)
          expect_equal(unname(.r$grad[[1]][[.k]]), unname(.ref), tolerance = 1e-9, label = paste(.nm, .meth, .k))
        }
      }
    }
  })

  test_that("the seeded sweep matches forward sensitivities and several sets share one pass", {
    .s <- .scen$fLag
    .cs <- names(.s$p)
    .ev <- .evOf(.s)
    .fwd <- as.data.frame(rxSolve(
      rxode2(.s$txt, calcSens = .cs),
      .s$p,
      .ev,
      method = "dop853",
      atol = 1e-12,
      rtol = 1e-12
    ))
    for (.meth in c("dop853s", "liblsodaadj")) {
      .x <- .rxAdjointExpand(.s$txt, .cs, slots = FALSE)
      .m <- rxode2(.x$text)
      .nObs <- sum(is.na(.ev$evid) | .ev$evid == 0) / .nsub
      .cov <- .covers(2L, .nObs, 3L)
      .r3 <- .rxAdjointSeeded(.m, .s$p, .ev, NULL, .x$np, passes = list(.cov), method = .meth, atol = 1e-9, rtol = 1e-9)
      for (.k in 1:3) {
        .r1 <- .rxAdjointSeeded(
          .m,
          .s$p,
          .ev,
          NULL,
          .x$np,
          passes = list(.cov[.k]),
          method = .meth,
          atol = 1e-9,
          rtol = 1e-9
        )
        expect_equal(.r3$grad[[1]][[.k]], .r1$grad[[1]][[1]], tolerance = 1e-11)
        .o <- .fwd[!is.na(.fwd$depot) & .fwd$time %in% .obs, , drop = FALSE]
        .g <- vapply(
          seq_len(.nsub),
          function(i) {
            .f <- .o[.o$id == i, , drop = FALSE]
            vapply(
              .cs,
              function(p) {
                sum(
                  .cov[[.k]][[i]][, 1] *
                    .f[[paste0("rx__sens_depot_BY_", p, "__")]] +
                    .cov[[.k]][[i]][, 2] * .f[[paste0("rx__sens_center_BY_", p, "__")]]
                )
              },
              0
            )
          },
          numeric(length(.cs))
        )
        expect_equal(unname(t(.r3$grad[[1]][[.k]])), unname(.g), tolerance = 1e-5, label = paste(.meth, .k))
      }
    }
  })

  test_that("the seeded sweep gives the same result on one and four threads", {
    .s <- .scen$plain
    .cs <- names(.s$p)
    .ev <- do.call(
      rbind,
      lapply(1:8, function(i) {
        .e <- as.data.frame(.s$ev)
        .e$id <- i
        .e$amt <- .e$amt * (1 + 0.1 * i)
        .e
      })
    )
    .x <- .rxAdjointExpand(.s$txt, .cs, slots = FALSE)
    .m <- rxode2(.x$text)
    set.seed(5)
    .cov <- list(lapply(1:8, function(i) matrix(rnorm(length(.obs) * 2), length(.obs), 2)))
    for (.meth in c("dop853s", "liblsodaadj")) {
      .a <- .rxAdjointSeeded(.m, .s$p, .ev, NULL, .x$np, passes = list(.cov), method = .meth, cores = 1L)
      .b <- .rxAdjointSeeded(.m, .s$p, .ev, NULL, .x$np, passes = list(.cov), method = .meth, cores = 4L)
      expect_identical(.a$grad, .b$grad)
      expect_identical(.a$ok, .b$ok)
    }
  })

  test_that("the cached wrapper runs the user's method and a solve without output slots stays forward only", {
    .s <- .scen$plain
    .cs <- names(.s$p)
    .ev <- .evOf(.s)
    .cov <- .covers(2L, length(.obs), 2L)
    .r <- rxSolveAdjointSeeded(.s$txt, .ev, .s$p, .cs, .cov, method = "liblsodaadj")
    expect_equal(.r$ok, rep(1L, .nsub))
    expect_length(.r$grad, 2L)
    expect_equal(dim(.r$grad[[1]]), c(.nsub, 2L))
    # the forward of the solve is the plain liblsoda solve (same model, same tolerance)
    .x <- .rxAdjointExpand(.s$txt, .cs)
    .m <- rxode2(.x$text)
    .p <- as.data.frame(rxSolve(.m, .s$p, .ev, method = "liblsoda"))
    .a <- as.data.frame(rxSolve(.m, .s$p, .ev, method = "liblsodaadj"))
    expect_identical(.p[, c("depot", "center")], .a[, c("depot", "center")])
  })
})
