rxTest({
  withr::local_options(rxode2.useLinCmt = FALSE)
  # A model whose right-hand side reads the dose history (tad(), tad0(), tafd(), tlast(), dosenum(), podo()) with several
  # doses, ADDL or a lagged dose: the seeded gradient of liblsodaadj equals fourth-order differences of the plain solve
  # (the reversal evaluates the model with the dose history of each record, not of the end of the solve), 1 and 4 threads
  # identical.
  .fac <- c(
    plain = "1",
    tad = "(1+0.03*tad())",
    tad0 = "(1+0.03*tad0())",
    tafd = "(1+0.03*tafd())",
    tlast = "(1+0.01*tlast())",
    dosenum = "(1+0.1*dosenum())",
    podo = "(1+0.002*podo(depot))"
  )
  .p0 <- c(lka = log(1.2), lcl = log(3), lv = log(30))
  .mk <- function(f, lag = FALSE) {
    .txt <- paste0(
      "d/dt(depot) = -exp(lka)*depot\nd/dt(central) = exp(lka)*depot - exp(lcl-lv)*central*",
      f,
      if (lag) "\nalag(depot) = exp(tlag)" else ""
    )
    .cs <- c(names(.p0), if (lag) "tlag")
    .x <- .rxAdjointExpand(.txt, .cs, slots = FALSE)
    .m <- rxode2(.x$text)
    .jm <- .rxAdjointVjpModel(.m, .x$jacComp$text)
    list(
      txt = .txt,
      cs = .cs,
      p = c(.p0, if (lag) c(tlag = log(0.9))),
      x = .x,
      m = .m,
      plain = rxode2(.txt),
      jl = list(model = .jm, row = .x$jacComp$row, col = .x$jacComp$col, val = .x$jacComp$val)
    )
  }
  .d3 <- function() {
    et(amt = 320, cmt = "depot") |>
      et(time = 11.5, amt = 200, cmt = "depot") |>
      et(time = 25.2, amt = 250, cmt = "depot")
  }
  .ev <- list(
    d1 = function() et(amt = 320, cmt = "depot"),
    d3 = .d3,
    addl = function() et(amt = 320, cmt = "depot", ii = 12.5, addl = 2),
    lag3 = .d3
  )
  .obs <- c(0.2, 0.45, 1.1, 2.2, 4.3, 6.7, 8.1, 11.3, 14.4, 16.4, 23.2, 27.7, 30.3, 36.1)
  .fd <- function(S, ev, cv, obs) {
    .f <- function(p) {
      .s <- as.data.frame(rxSolve(
        S$plain,
        p,
        ev,
        atol = 1e-13,
        rtol = 1e-13,
        ssAtol = 1e-13,
        ssRtol = 1e-13,
        maxSS = 100000L
      ))
      .s <- .s[.s$time %in% obs, ]
      sum(cv * as.matrix(.s[, c("depot", "central")]))
    }
    vapply(
      S$cs,
      function(n) {
        .h <- 1e-4 * max(1, abs(S$p[[n]]))
        .d <- function(h) {
          .a <- S$p
          .b <- S$p
          .a[n] <- .a[n] + h
          .b[n] <- .b[n] - h
          (.f(.a) - .f(.b)) / (2 * h)
        }
        (4 * .d(.h / 2) - .d(.h)) / 3
      },
      numeric(1)
    )
  }
  .grad <- function(S, ev, cv, cores = 1L) {
    suppressWarnings(.rxAdjointSeeded(
      S$m,
      S$p,
      ev,
      NULL,
      S$x$np,
      method = "liblsodaadj",
      atol = 1e-10,
      rtol = 1e-10,
      ssAtol = 1e-10,
      ssRtol = 1e-10,
      maxSS = 100000L,
      cores = cores,
      passes = list(list(rep(list(cv), length(unique(ev$id))))),
      jac = S$jl
    ))
  }
  .check <- function(mn, en) {
    .S <- .mk(.fac[[mn]], lag = en == "lag3")
    .e <- as.data.frame(.ev[[en]]() |> et(if (en == "lag3") .obs[.obs > 1] else .obs))
    .e$id <- 1L
    .obs1 <- .e$time[.e$evid == 0]
    set.seed(2)
    .cv <- matrix(rnorm(length(.obs1) * 2), length(.obs1), 2)
    .r <- .grad(.S, .e, .cv)
    expect_equal(as.integer(.r$ok), 1L, info = paste(mn, en))
    .ref <- .fd(.S, .e, .cv, .obs1)
    expect_lt(max(abs(as.numeric(.r$grad[[1]][[1]]) - .ref)) / max(abs(.ref)), 1e-7, label = paste(mn, en))
    # four subjects with the same records: 1 and 4 threads identical
    .e4 <- do.call(rbind, lapply(1:4, function(i) transform(.e, id = i)))
    .g1 <- .grad(.S, .e4, .cv, 1L)
    .g4 <- .grad(.S, .e4, .cv, 4L)
    expect_identical(.g4$grad, .g1$grad, info = paste(mn, en, "threads"))
  }
  test_that("liblsodaadj: a model reading the dose history, one dose, several doses and addl", {
    for (.mn in names(.fac)) {
      for (.en in c("d1", "d3", "addl")) {
        .check(.mn, .en)
      }
    }
  })
  test_that("liblsodaadj: a lagged dose (dosenum() and tad0() read the history the lag moves)", {
    for (.mn in c("plain", "tad0", "dosenum")) {
      .check(.mn, "lag3")
    }
  })
})
