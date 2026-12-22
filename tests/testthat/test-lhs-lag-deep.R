rxTest({
  test_that("lag(x, k)/diff(x, k) with k > 1 of an lhs variable (#2775)", {
    m <- rxode2(paste(
      "v=t^2",
      "a=lag(v,3)",
      "b=lag(v,1)",
      "c=diff(v,2)",
      "d=lag0(v,2)",
      "e=diff0(v,3)",
      "f=lag(v,0)",
      "g=lead(v,-2)",
      sep = "\n"
    ))
    # the helper slots come after every variable of the model
    expect_equal(rxLhs(m), c("v", "a", "b", "c", "d", "e", "f", "g", "rx_hist1_v", "rx_hist2_v"))
    expect_false(grepl("rx_hist", rxNorm(m), fixed = TRUE))
    r <- rxSolve(m, et(1:6) |> et(id = 1:3), returnType = "data.frame")
    .v <- (1:6)^2
    for (.id in 1:3) {
      .s <- r[r$id == .id, ]
      expect_equal(.s$a, c(NA, NA, NA, .v[1:3]))
      expect_equal(.s$b, c(NA, .v[1:5]))
      expect_equal(.s$c, c(NA, NA, diff(.v, 2)))
      expect_equal(.s$d, c(0, 0, .v[1:4]))
      expect_equal(.s$e, c(.v[1:3], diff(.v, 3)))
      expect_equal(.s$f, .v)
      expect_equal(.s$g, c(NA, NA, .v[1:4]))
    }
  })

  test_that("lag(x, k) of an lhs is k nested lag(x, 1), with doses too (#2775)", {
    m <- rxode2(paste(
      "d/dt(central) = -0.1*central",
      "cp = central/10",
      "a = lag(cp, 3)",
      "l1 = lag(cp)",
      "l2 = lag(l1)",
      "l3 = lag(l2)",
      "b = 0.5*lag0(b, 2) + 1",
      sep = "\n"
    ))
    e <- et(amt = 100, ii = 3, addl = 2) |> et(0:8)
    for (.dosing in c(FALSE, TRUE)) {
      r <- rxSolve(m, e, returnType = "data.frame", addDosing = .dosing)
      expect_equal(r$a, r$l3)
      expect_true(any(!is.na(r$a)))
    }
    r <- rxSolve(m, et(1:6), returnType = "data.frame")
    expect_equal(r$b, c(1, 1, 1.5, 1.5, 1.75, 1.75))
  })

  test_that("lag slots stay together after `~` reassignments of other variables (#2775)", {
    m <- rxode2("a=t\nb=t\nv=t^2\nw=lag(v,3)\na~t\nb~t")
    expect_equal(rxLhs(m), c("v", "w", "rx_hist1_v", "rx_hist2_v"))
    r <- rxSolve(m, et(1:6), returnType = "data.frame")
    expect_equal(r$w, c(NA, NA, NA, 1, 4, 9))
  })

  test_that("the lag helper columns are not in a ui model's output (#2775)", {
    f <- function() {
      ini({
        k <- 2
      })
      model({
        v <- k * t^2
        a <- diff(v, 3)
      })
    }
    r <- rxSolve(f, et(1:5), returnType = "data.frame")
    expect_equal(names(r), c("time", "v", "a"))
    expect_warning(r2 <- rxSolve(f, et(1:5), params = data.frame(k = c(2, 3))), NA)
    expect_false(any(grepl("rx_hist", names(r2), fixed = TRUE)))
    # a fit solves through .rxSolveFromUi() too
    .ctl <- .rxSolveFromUi(rxode2(f), events = et(1:5))[[2]]
    expect_equal(.ctl$drop, c("rx_hist1_v", "rx_hist2_v"))
    expect_equal(r$a, c(NA, NA, NA, 30, 42))
  })

  test_that("unsupported lags of an lhs variable are syntax errors (#2775)", {
    expect_error(rxode2("v=t;a=lag(v,1001)"), "syntax errors")
    expect_error(rxode2("rx_hist1_v=3;v=t;a=lag(v,2)"), "syntax errors")
    expect_error(rxode2("v=t;a=lead(v,2)"), "syntax errors")
    # whichever call comes last
    expect_error(rxode2("v=t;a=lead(v,2);b=lag(v,3)"), "syntax errors")
    expect_error(rxode2("v=t;b=lag(v,3);a=lead(v,2)"), "syntax errors")
    expect_error(rxode2("v=t;a=first(v);b=lag(v,3);d=lag(v,1)"), "syntax errors")
  })
})
