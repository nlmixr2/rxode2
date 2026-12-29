rxTest({
  # returnType="matrix" is filled column by column from the solved data frame.
  # Every column kind has to come across with the values the data frame has, and
  # a column that cannot be a double has to fail the way it always did.

  .m <- rxode2({
    d / dt(depot) <- -ka * depot
    d / dt(cent) <- ka * depot - (cl / v) * cent
    cp <- cent / v
  })
  .p <- c(ka = 1, cl = 4, v = 70)
  .tab <- function(ids) {
    do.call(
      rbind,
      lapply(ids, function(.i) {
        data.frame(
          id = .i,
          time = c(0, 1, 2, 4, 8),
          amt = c(100, NA, NA, NA, NA),
          evid = c(1L, 0L, 0L, 0L, 0L)
        )
      })
    )
  }
  .d <- .tab(1:4)
  .d$wt <- rep(c(70, 80, 90, 100), each = 5)
  .d$occ <- rep(1:4, each = 5)
  .d$male <- rep(c(TRUE, FALSE, TRUE, FALSE), each = 5)
  .d$sex <- factor(rep(c("M", "F", "M", "F"), each = 5))

  # the matrix equals as.matrix() of the same solve's data frame, which is what
  # the column conversion has always produced
  .same <- function(..., .data = .d) {
    .mat <- rxSolve(.m, .p, .data, returnType = "matrix", ...)
    .df <- as.data.frame(rxSolve(.m, .p, .data, ...))
    expect_true(is.matrix(.mat))
    expect_identical(dim(.mat), c(nrow(.df), ncol(.df)))
    expect_identical(colnames(.mat), names(.df))
    expect_null(rownames(.mat))
    for (.j in seq_along(.df)) {
      .want <- .df[[.j]]
      if (is.factor(.want)) {
        .want <- as.integer(.want)
      }
      expect_equal(unname(.mat[, .j]), as.numeric(.want))
    }
    invisible(.mat)
  }

  test_that("every column kind reaches the matrix with its data frame's values", {
    .same()
    .same(keep = "wt")
    .same(keep = "occ")
    .same(keep = "male")
    .same(keep = "sex")
    .same(keep = c("wt", "occ", "male", "sex"))
    .same(drop = "depot")
    .same(addDosing = TRUE)
    .same(addDosing = TRUE, subsetNonmem = FALSE)
    .same(cores = 1L)
  })

  test_that("a factor column carries its codes, not its levels", {
    .mat <- rxSolve(.m, .p, .d, keep = "sex", returnType = "matrix")
    .df <- as.data.frame(rxSolve(.m, .p, .d, keep = "sex"))
    expect_true(is.factor(.df$sex))
    expect_equal(unname(.mat[, "sex"]), as.numeric(unclass(.df$sex)))
  })

  test_that("a logical column carries 1, 0 and NA", {
    .dna <- .d
    .dna$male[.dna$id == 2] <- NA
    .mat <- rxSolve(.m, .p, .dna, keep = "male", returnType = "matrix")
    .df <- as.data.frame(rxSolve(.m, .p, .dna, keep = "male"))
    expect_equal(unname(.mat[, "male"]), as.numeric(.df$male))
    expect_true(any(is.na(.mat[, "male"])))
  })

  test_that("a character column still cannot be a matrix", {
    .dchr <- .d
    .dchr$grp <- rep(c("a", "b", "c", "d"), each = 5)
    expect_error(
      rxSolve(.m, .p, .dchr, keep = "grp", returnType = "matrix"),
      "not compatible with requested type",
      ignore.case = TRUE
    )
  })

  test_that("ids of every kind reach the matrix", {
    for (.ids in list(1:4, c(5L, 2L, 9L, 11L), c("a", "b", "c", "d"))) {
      .data <- .tab(.ids)
      .mat <- rxSolve(.m, .p, .data, returnType = "matrix")
      .df <- as.data.frame(rxSolve(.m, .p, .data))
      expect_equal(unname(.mat[, "id"]), as.numeric(unclass(.df$id)))
    }
  })

  test_that("several studies reach the matrix", {
    .mEta <- rxode2({
      d / dt(depot) <- -ka * depot
      d / dt(cent) <- ka * depot - (cl / (v * exp(eta.v))) * cent
      cp <- cent / (v * exp(eta.v))
    })
    .om <- lotri::lotri(eta.v ~ 0.01)
    .mat <- rxSolve(.mEta, .p, .d, omega = .om, nStud = 3, seed = 7, keep = "wt", returnType = "matrix")
    .df <- as.data.frame(rxSolve(.mEta, .p, .d, omega = .om, nStud = 3, seed = 7, keep = "wt"))
    expect_identical(dim(.mat), c(nrow(.df), ncol(.df)))
    for (.j in seq_along(.df)) {
      expect_equal(unname(.mat[, .j]), as.numeric(unclass(.df[[.j]])))
    }
  })

  test_that("a one row solve gives a one row matrix", {
    .mat <- rxSolve(.m, .p, data.frame(id = 1L, time = 0, amt = 0, evid = 0L), returnType = "matrix")
    expect_identical(nrow(.mat), 1L)
    expect_true(all(is.finite(.mat[1, c("time", "depot", "cent")])))
  })
})
