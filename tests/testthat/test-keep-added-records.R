rxTest({
  # a record the solve adds (bolus(), evid_()) has no data behind it: a kept
  # column belongs to its data record and must not move to another row

  .m <- function() {
    ini({
      k <- 0.2
    })
    model({
      d/dt(central) <- -k * central
      cp <- central / 10
      if (t > 1 & t < 3) bolus(30, central)
    })
  }

  .d <- do.call(
    rbind,
    lapply(1:3, function(i) {
      data.frame(
        id = i,
        time = c(0, 1, 2, 4, 6),
        evid = c(1, 0, 0, 0, 0),
        amt = c(100, 0, 0, 0, 0),
        num = 10 * i + 0:4
      )
    })
  )
  .d$chr <- paste0("c", .d$num)
  .d$fct <- factor(.d$chr)
  .d$lgl <- .d$num %% 2 == 0
  .d$int <- as.integer(.d$num)
  .keep <- c("num", "chr", "fct", "lgl", "int")

  .solve <- function(...) {
    rxSolve(rxode2(.m)$simulationModel, c(k = 0.2), .d, keep = .keep, returnType = "data.frame", ...)
  }

  test_that("kept columns stay on their data rows after the model's own doses", {
    .r <- .solve()
    .o <- .d[.d$evid == 0, ]
    for (.n in .keep) {
      expect_equal(.r[[.n]], .o[[.n]])
    }
  })

  test_that("a record the solve adds has no kept value unless keepInterpolation gives one", {
    for (.i in c("na", "locf", "nocb")) {
      .r <- .solve(addDosing = TRUE, keepInterpolation = .i)
      expect_equal(nrow(.r), nrow(.d) + 3L)
      .added <- which(.r$time == 2 & !is.na(.r$amt) & .r$amt == 30)
      expect_length(.added, 3L)
      for (.n in .keep) {
        expect_equal(.r[[.n]][-.added], .d[[.n]], info = paste(.i, .n))
      }
      .want <- switch(.i, na = rep(NA_real_, 3), locf = .r$num[.added - 1L], nocb = .r$num[.added + 1L])
      expect_equal(.r$num[.added], .want, info = .i)
      .wantChr <- switch(.i, na = rep(NA_character_, 3), paste0("c", .want))
      expect_equal(.r$chr[.added], .wantChr, info = .i)
      expect_equal(as.character(.r$fct[.added]), .wantChr, info = .i)
    }
  })

  test_that("a missing kept value is interpolated within its subject after added records", {
    .d$num[.d$time == 6] <- NA
    for (.i in c("locf", "nocb")) {
      .r <- rxSolve(
        rxode2(.m)$simulationModel,
        c(k = 0.2),
        .d,
        keep = "num",
        keepInterpolation = .i,
        returnType = "data.frame"
      )
      expect_equal(.r$num, rep(c(11, 12, 13, 13), 3) + rep(c(0, 10, 20), each = 4), info = .i)
    }
  })
})
