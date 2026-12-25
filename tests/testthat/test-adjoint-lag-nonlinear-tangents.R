rxTest({
  # A modeled lag time moves a bolus: the state after it moves by f(y-) - f(y+) per unit of lag, which is
  # -J[, c] times the dose only where the right-hand side is linear in the dosed compartment.  Saturable
  # elimination from the dosed compartment, observations away from the landing times.
  .mm <- "
    param(lvm, lkm, lq, tlag)
    d/dt(central) = -exp(lvm)*central/(exp(lkm) + central) - exp(lq)*central + 0.1*peri
    d/dt(peri) = exp(lq)*central - 0.1*peri
    alag(central) = exp(tlag)
  "
  .p <- c(lvm = log(8), lkm = log(5), lq = log(0.05), tlag = log(0.7))
  .tob <- c(1.13, 2.31, 4.07, 6.45, 9.29, 11.83, 15.61)
  .evs <- list(
    single = et(amt = 100, cmt = "central"),
    repeated = et(amt = 100, cmt = "central", ii = 8, addl = 1),
    # two and three boluses landing at one time
    together = et(amt = 70, cmt = "central") |>
      et(amt = 30, cmt = "central") |>
      et(time = 8, amt = 50, cmt = "central") |>
      et(time = 8, amt = 20, cmt = "central") |>
      et(time = 8, amt = 10, cmt = "central"),
    # an infusion runs across the second landing
    infusion = et(amt = 100, cmt = "central") |>
      et(time = 7, amt = 60, rate = 12, cmt = "peri") |>
      et(time = 8, amt = 50, cmt = "central")
  )
  # Richardson differences of fun(p) in every parameter
  .fd <- function(fun, p, nm = names(p)) {
    sapply(nm, function(.n) {
      .d <- function(h) {
        .a <- .b <- p
        .a[[.n]] <- .a[[.n]] + h
        .b[[.n]] <- .b[[.n]] - h
        (fun(.a) - fun(.b)) / (2 * h)
      }
      (4 * .d(5e-4) - .d(1e-3)) / 3
    })
  }
  .relCol <- function(g, ref) max(abs(g - ref) / rep(apply(abs(ref), 2, max), each = nrow(ref)))

  test_that("the lag column of a bolus into a compartment with saturable elimination", {
    .m <- rxode2(.mm)
    for (.n in names(.evs)) {
      .ev <- .evs[[.n]] |> et(.tob)
      .ref <- .fd(
        function(q) {
          as.data.frame(rxSolve(.m, q, .ev, method = "dop853", atol = 1e-13, rtol = 1e-13))$central
        },
        .p
      )
      .s <- as.data.frame(rxSolveAdjointRk4(
        .m,
        .ev,
        .p,
        calcSens = names(.p),
        method = "liblsodaadj",
        atol = 1e-11,
        rtol = 1e-11
      ))
      .g <- as.matrix(.s[, sprintf("rx__sens_central_BY_%s__", names(.p))])
      expect_lt(.relCol(.g, .ref), 1e-7, label = .n)
    }
  })

  # z = (x, dx/deta_d) as plain states, an eta on the saturation and one on the peripheral clearance; the lag
  # reads no eta, so the tangents do not jump at the dose, but their equations read x nonlinearly
  .f <- c(
    central = "-exp(lvm+e1)*central/(exp(lkm) + central) - exp(lq+e2)*central + 0.1*peri",
    peri = "exp(lq+e2)*central - 0.1*peri"
  )
  .eta <- c("e1", "e2")
  .dp <- function(.e) paste(deparse(.e, width.cutoff = 500L), collapse = "")
  .z <- local({
    .ex <- lapply(.f, function(.r) parse(text = .r)[[1]])
    .l <- c("param(lvm, lkm, lq, tlag, e1, e2)", sprintf("d/dt(%s) = %s", names(.f), .f))
    for (.e in .eta) {
      for (.c in names(.f)) {
        .t <- .dp(D(.ex[[.c]], .e))
        for (.j in names(.f)) {
          .t <- sprintf("%s + (%s)*rx_as_%s_%s", .t, .dp(D(.ex[[.c]], .j)), .j, .e)
        }
        .l <- c(.l, sprintf("d/dt(rx_as_%s_%s) = %s", .c, .e, .t))
      }
    }
    paste(c(.l, "alag(central) = exp(tlag)"), collapse = "\n")
  })
  .pz <- c(.p, e1 = 0.1, e2 = -0.2)
  .zst <- c("central", "peri", "rx_as_central_e1", "rx_as_peri_e1", "rx_as_central_e2", "rx_as_peri_e2")

  test_that("first-order and pair rows together, with parameters in the layout", {
    .cs <- c("lvm", "lkm", "tlag")
    .x <- .rxAdjointExpand(.z, .cs, slots = FALSE, jac = FALSE, hvp = .eta, hess = 2L, outputs = c(o1 = "central"))
    .mx <- rxode2(.x$text)
    .jac <- c(list(model = .rxAdjointVjpModel(.mx, .x$jacComp$text)), .x$jacComp[c("row", "col", "val", "h2")])
    expect_identical(.x$st, .zst)
    .tan <- cbind(rbind(2:3, 4:5), matrix(-1L, 2, 4))
    .blk <- .tan
    .m <- rxode2(.z)
    .m2 <- rxode2(.z, calcSens = .eta)
    .nz <- length(.zst)
    .no <- length(.tob)
    for (.n in names(.evs)) {
      .ev <- .evs[[.n]] |> et(.tob)
      set.seed(11)
      .cv <- lapply(1:3, function(k) matrix(rnorm(.no * .nz), .no, .nz))
      # the pair rows are the second derivatives of x alone: those sets are seeded on x
      .cx <- lapply(.cv, function(.c) cbind(.c[, 1:2], matrix(0, .no, .nz - 2L)))
      .go <- function(cv, pairs = TRUE, blk = FALSE, cores = 1L) {
        .rxAdjointSeeded(
          .mx,
          .pz,
          .ev,
          NULL,
          .x$np,
          method = "liblsodaadj",
          atol = 1e-11,
          rtol = 1e-11,
          cores = cores,
          passes = list(cv),
          jac = if (blk) c(.jac, list(blk = .blk)) else .jac,
          pairs = if (pairs) {
            list(tan = .tan, par = 0:1, all = TRUE, outSeed = list(lapply(cv, function(k) matrix(0, .no, 1))))
          }
        )
      }
      .sol <- function(q) {
        as.matrix(as.data.frame(rxSolve(.m, q, .ev, method = "dop853", atol = 1e-13, rtol = 1e-13))[, .zst])
      }
      .ref <- t(.fd(function(q) vapply(.cv, function(.c) sum(.c * .sol(q)), 0), .pz, .cs))
      for (.b in c(FALSE, TRUE)) {
        .r <- .go(.cv, blk = .b)
        expect_true(all(.r$ok == 1))
        .g <- do.call(cbind, lapply(.r$grad[[1]], as.vector))
        expect_lt(max(abs(.g - .ref) / apply(abs(.ref), 1, max)), 1e-7, label = paste(.n, "gradient, blocks", .b))
      }
      .s <- as.data.frame(rxSolve(
        .m2,
        .pz,
        .ev,
        method = "liblsoda",
        atol = 1e-13,
        rtol = 1e-13,
        atolSens = 1e-13,
        rtolSens = 1e-13
      ))
      .pr <- list(c("e1", "e1"), c("e1", "e2"), c("e2", "e2"))
      .r2 <- t(vapply(
        .cx,
        function(.c) {
          vapply(
            .pr,
            function(.ab) {
              sum(.c[, 1] * .s[[sprintf("rx__sens_rx_as_central_%s_BY_%s__", .ab[1], .ab[2])]]) +
                sum(.c[, 2] * .s[[sprintf("rx__sens_rx_as_peri_%s_BY_%s__", .ab[1], .ab[2])]])
            },
            0
          )
        },
        numeric(3)
      ))
      for (.b in c(FALSE, TRUE)) {
        .pk <- do.call(rbind, .go(.cx, blk = .b)$pairK[[1]])
        expect_lt(max(abs(.pk - .r2)) / max(abs(.r2)), 1e-8, label = paste(.n, "pair rows, blocks", .b))
      }
    }
  })
})
