## A bare comparison argument of a variadic function used to compile to
## `(double) a==2`, an int read by va_arg() as a double (#1671).
rxTest({
  .d <- data.frame(
    id = 1:14,
    time = 1,
    evid = 0,
    a = rep(1:2, 7),
    b = rep(c(-3, -1, 0, 0.5, 2, 3, 7), each = 2)
  )

  .funs <- c(
    "prod(%s, b)",
    "prod(b, %s)",
    "sum(b, %s)",
    "sum(%s, b)",
    "max(%s, b)",
    "max(b, %s)",
    "min(b, %s)",
    "min(%s, b)",
    "sign(%s)",
    "sign(b, %s)",
    "rxord(%s)",
    "rxord(0, %s)",
    "mix(10, %s, 20)"
  )
  .cmps <- c("a == 2", "a > 1", "b <= 0 && a == 2")
  .grid <- expand.grid(f = .funs, cmp = .cmps, stringsAsFactors = FALSE)

  ## one model per form; a statement before each call so a stale register
  ## cannot hide the fault
  .solveAll <- function(wrap) {
    .lines <- vapply(
      seq_len(nrow(.grid)),
      function(i) {
        .arg <- if (wrap) paste0("(", .grid$cmp[i], ")") else .grid$cmp[i]
        sprintf("z%d = b * 3.25 + %d\ny%d = %s", i, i, i, sprintf(.grid$f[i], .arg))
      },
      character(1)
    )
    .s <- as.data.frame(rxSolve(rxode2(paste(.lines, collapse = "\n")), .d))
    .s[, paste0("y", seq_len(nrow(.grid)))]
  }

  test_that("a bare comparison argument matches its parenthesized form (#1671)", {
    .bare <- .solveAll(FALSE)
    .paren <- .solveAll(TRUE)
    for (i in seq_len(nrow(.grid))) {
      expect_equal(.bare[[i]], .paren[[i]], label = sprintf(.grid$f[i], .grid$cmp[i]))
    }
  })

  test_that("prod() of a bare comparison is the indicator product (#1671)", {
    .m <- rxode2({
      y = prod(a == 2, b)
    })
    .y <- as.data.frame(rxSolve(.m, .d))$y
    expect_equal(.y, (.d$a == 2) * .d$b)
    expect_true(any(grepl("(double)(a==2)", readLines(rxC(.m)), fixed = TRUE)))
  })

  test_that("an R user function takes a bare comparison argument (#1671)", {
    udfmul <- function(x, y) x * y
    .m <- rxode2({
      z = b * 3.25 + 1.5
      y = udfmul(a == 2, b)
    })
    expect_warning(.s <- rxSolve(.m, .d), "not thread safe")
    .y <- as.data.frame(.s)$y
    expect_equal(.y, (.d$a == 2) * .d$b)
  })

  test_that("obs() as a statement takes a bare comparison argument (#1671)", {
    .one <- function(arg) {
      .m <- rxode2(paste0(
        "d/dt(central) <- -central\nz = a * 3.25\n",
        "if (t < 1) {\n  obs(", arg, ", 3)\n}"
      ))
      .ev <- as.data.frame(et(amt = 100, time = 0) |> et(c(0, 12)) |> et(id = 1:2))
      .ev$a <- ifelse(.ev$id == 2, 2, 1)
      as.data.frame(rxSolve(.m, .ev))[, c("id", "time")]
    }
    .bare <- .one("a == 2")
    expect_equal(.bare, .one("(a == 2)"))
    expect_equal(sort(unique(.bare$time[.bare$id == 2])), c(0, 1, 3, 12))
  })
})
