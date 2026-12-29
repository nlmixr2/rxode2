rxTest({
  # The solved output's columns are allocated without being zeroed first, since
  # the parallel fill writes every row of every one of them.  A row that is not
  # written would hold whatever was in the memory, so these check the values
  # themselves rather than only the shape: a wrong fill shows as a wrong number,
  # not as a zero that looks plausible.

  .m <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(cent) <- ka * depot - (cl / v) * cent
    cp <- cent / v
  })
  .p <- c(ka = 1, cl = 4, v = 70)
  .evOne <- function(id) {
    data.frame(
      id = id,
      time = c(0, 1, 2, 4, 8),
      amt = c(100, NA, NA, NA, NA),
      evid = c(1L, 0L, 0L, 0L, 0L)
    )
  }
  .tab <- function(ids) do.call(rbind, lapply(ids, .evOne))

  test_that("the id column is right for every kind of id, with and without several studies", {
    # the id slot takes an ALTREP for some of these and a written vector for the
    # rest, and the two decisions are made from one set of flags
    for (.ids in list(1:4, c(5L, 2L, 9L, 11L), c("a", "b", "c", "d"))) {
      .d <- .tab(.ids)
      .s <- as.data.frame(rxSolve(.m, .p, .d))
      .want <- .d$id[.d$evid == 0L]
      if (is.character(.ids)) {
        expect_identical(as.character(.s$id), as.character(.want))
      } else {
        expect_identical(as.integer(as.character(.s$id)), as.integer(.want))
      }
      expect_identical(nrow(.s), length(.want))
    }
  })

  test_that("the id column is right over several studies", {
    .mEta <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(cent) <- ka * depot - (cl / (v * exp(eta.v))) * cent
      cp <- cent / (v * exp(eta.v))
    })
    for (.ids in list(1:4, c(5L, 2L, 9L, 11L))) {
      .d <- .tab(.ids)
      .s <- as.data.frame(rxSolve(.mEta, .p, .d, omega = lotri::lotri(eta.v ~ 0.01), nStud = 3, seed = 17))
      .perStud <- as.integer(as.character(.s$id))[.s$sim.id == 1L]
      expect_identical(.perStud, rep(as.integer(.ids), each = 4L))
      for (.k in 2:3) {
        expect_identical(as.integer(as.character(.s$id))[.s$sim.id == .k], .perStud)
      }
    }
  })

  test_that("kept columns of every type carry the data's own values", {
    .d <- .tab(1:4)
    .d$wt <- rep(c(70, 80, 90, 100), each = 5)
    .d$occ <- rep(c(1L, 2L, 3L, 4L), each = 5)
    .d$male <- rep(c(TRUE, FALSE, TRUE, FALSE), each = 5)
    .d$sex <- factor(rep(c("M", "F", "M", "F"), each = 5))
    .d$grp <- rep(c("a", "b", "c", "d"), each = 5)
    .s <- as.data.frame(rxSolve(.m, .p, .d, keep = c("wt", "occ", "male", "sex", "grp")))
    .obs <- .d[.d$evid == 0L, ]
    expect_identical(.s$wt, .obs$wt)
    expect_identical(.s$occ, .obs$occ)
    expect_identical(.s$male, .obs$male)
    expect_identical(as.character(.s$sex), as.character(.obs$sex))
    expect_identical(levels(.s$sex), levels(.obs$sex))
    expect_identical(as.character(.s$grp), as.character(.obs$grp))
    # dropping a column leaves the rest as they were
    .sd <- as.data.frame(rxSolve(.m, .p, .d, keep = c("wt", "sex"), drop = "depot"))
    expect_false("depot" %in% names(.sd))
    expect_identical(.sd$wt, .obs$wt)
    expect_equal(.sd$cp, .s$cp)
  })

  test_that("the solved values themselves match the analytic solution", {
    # every state and lhs row, not just the first: an unwritten row would not
    # follow the curve
    .d <- .tab(1:3)
    .s <- as.data.frame(rxSolve(.m, .p, .d, addDosing = TRUE))
    .obs <- .s[!is.na(.s$cp), ]
    .ka <- 1
    .ke <- 4 / 70
    .ana <- 100 * .ka / (70 * (.ka - .ke)) * (exp(-.ke * .obs$time) - exp(-.ka * .obs$time))
    expect_equal(.obs$cp, .ana, tolerance = 1e-5)
    expect_equal(.obs$depot, 100 * exp(-.ka * .obs$time), tolerance = 1e-5)
  })

  test_that("the nonmem-style dose columns are written on every row", {
    .d <- .tab(1:3)
    .s <- as.data.frame(rxSolve(.m, .p, .d, addDosing = TRUE, subsetNonmem = FALSE))
    expect_true(all(c("evid", "amt") %in% names(.s)))
    expect_identical(sum(.s$evid != 0L), 3L)
    expect_equal(sum(.s$amt, na.rm = TRUE), 300)
    # an observation row carries no amount, a dose row carries one
    expect_true(all(is.na(.s$amt[.s$evid == 0L])))
    expect_true(all(!is.na(.s$amt[.s$evid != 0L])))
  })

  test_that("a reset and a dense grid fill every row", {
    .ev <- et(amt = 100) |>
      et(seq(0, 24, by = 0.5)) |>
      et(time = 12, evid = 3)
    .s <- as.data.frame(rxSolve(.m, .p, .ev))
    expect_identical(nrow(.s), 49L)
    expect_true(all(is.finite(.s$cp)))
    expect_true(all(is.finite(.s$depot)))
    # the reset empties the compartments, so the curve restarts at 12
    expect_equal(.s$depot[.s$time == 12.5], 0)
  })

  test_that("every return type gives the same values", {
    .d <- .tab(1:3)
    .d$wt <- rep(c(70, 80, 90), each = 5)
    .ref <- as.data.frame(rxSolve(.m, .p, .d, keep = "wt"))
    for (.rt in c("data.table", "tbl", "matrix")) {
      .x <- rxSolve(.m, .p, .d, keep = "wt", returnType = .rt)
      if (.rt == "matrix") {
        expect_equal(unname(.x[, "cp"]), .ref$cp)
        expect_equal(unname(.x[, "wt"]), .ref$wt)
      } else {
        expect_equal(as.data.frame(.x)$cp, .ref$cp)
        expect_equal(as.data.frame(.x)$wt, .ref$wt)
      }
    }
  })
})
