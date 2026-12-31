rxTest({
  # the subject-level parts of the lines computed at every call (subjConstHoist.h)
  .fma <- Sys.info()[["sysname"]] == "Linux" &&
    grepl("^(aarch64|arm64)", Sys.info()[["machine"]])
  .both <- function(txt) {
    lapply(c(on = TRUE, off = FALSE), function(o) {
      withr::with_options(list(rxode2.subjConstPart = o), rxode2(txt))
    })
  }
  .same <- function(m, ...) {
    .r <- lapply(m, function(x) rxSolve(x, ..., returnType = "data.frame"))
    expect_true(all(is.finite(as.matrix(.r$on))))
    if (.fma) {
      expect_equal(.r$on, .r$off, tolerance = 1e-12)
    } else {
      expect_identical(.r$on, .r$off)
    }
  }
  .ddt <- function(m, state = 0L) {
    .l <- readLines(rxC(m))
    grep(sprintf("^ *__DDtStateVar__\\[__DDT%d__\\] =", state), .l, value = TRUE)[1]
  }
  .e <- as.data.frame(et(amt = 100, ii = 12, addl = 2) |> et(seq(0.5, 36, by = 1.5)) |> et(id = 1:4))
  .e <- .e[, c("id", "time", "amt", "ii", "addl", "evid")]
  .e$WT <- 60 + 5 * .e$id
  .v <- .e
  .v$WT <- .v$WT + floor(.v$time / 5)

  test_that("a costly subject-level call in d/dt() is kept, a product or plain quotient is not", {
    .m <- .both("cl <- exp(tcl)\nd/dt(x) <- -cl/v*x - km^g*x/(km + x) - cl*km*x - exp(g)/v*x")
    .on <- .ddt(.m$on)
    expect_match(.on, ": (Rx_pow(km,g)))*x", fixed = TRUE)
    expect_match(.on, ": (exp(g)/_div0(v)))*x", fixed = TRUE)
    expect_match(.on, "-cl/_div0(v)*x", fixed = TRUE)
    expect_match(.on, "-cl*km*x", fixed = TRUE)
    expect_false(grepl("_sc[", .ddt(.m$off), fixed = TRUE))
    # the text computed in place is the line's own
    .re <- "\\(\\(_sc != NULL && _sc\\[[0-9]+\\] != 0.0\\) \\? _sc\\[[0-9]+\\] : \\((Rx_pow\\(km,g\\)|exp\\(g\\)/_div0\\(v\\))\\)\\)"
    expect_identical(gsub(.re, "\\1", .on), .ddt(.m$off))
    .same(.m, c(tcl = 0.1, v = 10, km = 2, g = 0.7), .e)
  })

  test_that("the parts of a sigmoid effect model solve bitwise the same", {
    .m <- .both(
      "cl <- exp(tcl + eta)*(WT/70)^0.75
v <- exp(tv)
d/dt(x) <- -cl/v*x - exp(tvm)*x/v/(km + x/v)
cp <- x/v
eff(0) <- 20
d/dt(eff) <- kin*(1 - cp^g/(km^g + cp^g)) - log(kout)*eff
r <- eff*sqrt(kin)/v"
    )
    .p <- c(tcl = 1, tv = 3, tvm = 1, km = 2, g = 1.7, kin = 2, kout = 1.2)
    .i <- data.frame(id = 1:4, eta = c(-0.2, 0, 0.1, 0.3))
    for (.mt in c("liblsoda", "lsoda", "dop853")) {
      .same(.m, .p, .e, iCov = .i, method = .mt)
      for (.ci in c("linear", "locf", "nocb", "midpoint")) {
        .same(.m, .p, .v, iCov = .i, method = .mt, covsInterpolation = .ci)
      }
    }
    .same(.m, .p, .v, iCov = .i, covsInterpolation = "locf", cores = 2)
  })

  test_that("a value assigned again between two uses gives two parts", {
    .m <- .both(
      "k <- a/b
d/dt(x) <- -exp(-k)*x
k <- k*2
d/dt(y) <- exp(-k)*x - exp(-k)*y"
    )
    expect_false(identical(
      sub(".*\\? (_sc\\[[0-9]+\\]).*", "\\1", .ddt(.m$on, 0L)),
      sub(".*\\? (_sc\\[[0-9]+\\]).*", "\\1", .ddt(.m$on, 1L))
    ))
    .same(.m, c(a = 1, b = 3, v = 4), .e)
  })

  test_that("a value assigned inside the block that reads it is not a part", {
    .m <- .both(
      "k <- a/b
if (x > 50) {
  z <- exp(-k)*x
  k <- a*x
  w <- exp(-k) + exp(a)*x
} else {
  z <- 0
  w <- exp(a)*x
}
d/dt(x) <- -a/(v*100)*x
o <- z + w"
    )
    .l <- readLines(rxC(.m$on))
    expect_true(any(grepl("w =.*\\? _sc.*: \\(exp\\(a\\)\\)", .l)))
    expect_false(any(grepl(": (exp(-k)", .l, fixed = TRUE)))
    .same(.m, c(a = 1, b = 3, v = 4), .e)
  })

  test_that("a model with a loop keeps no parts", {
    .m <- .both(
      "n <- 0
s <- 0
while (n < 3) {
  s <- s + exp(-a)*x
  n <- n + 1
}
d/dt(x) <- -exp(-a)/b*x"
    )
    expect_false(grepl("_sc[", .ddt(.m$on), fixed = TRUE))
    .same(.m, c(a = 1, b = 3), .e)
  })

  test_that("time, states and drawn values are never part of one", {
    .m <- rxode2("d/dt(x) <- -exp(t*a)*x/b - exp(-tad())/b*x + exp(rxnorm(0, 1))/b*0")
    expect_false(any(grepl("_rxScGet", readLines(rxC(.m)), fixed = TRUE)))
  })

  test_that("a zero denominator and a zero base follow the solve options", {
    .m <- .both("d/dt(x) <- -0.1*x + exp(1/b*1e-20)*1e-20 + b^(-p)*1e-20 + log(b)*1e-20")
    for (.sf in c(TRUE, FALSE)) {
      .r <- lapply(.m, function(x) {
        rxSolve(x, c(b = 0, p = 0.5), .e, safeZero = .sf, safePow = .sf, returnType = "data.frame")
      })
      expect_identical(.r$on, .r$off)
    }
  })

  test_that("a user Jacobian and a function cut into parts read them", {
    .txt <- "d/dt(x) <- -exp(a)/b*x
d/dt(y) <- exp(a)/b*x - exp(c)*y
df(x)/dy(x) <- -exp(a)/b
df(x)/dy(y) <- 0
df(y)/dy(x) <- exp(a)/b
df(y)/dy(y) <- -exp(c)"
    .p <- c(a = 1, b = 3, c = -1)
    .m <- .both(.txt)
    .same(.m, .p, .e)
    .ck <- withr::with_options(
      list(rxode2.chunk.bytes = 1),
      rxode2(.txt, modName = "scPartChunk", wd = withr::local_tempdir())
    )
    expect_true(any(grepl("^_rxCk_dydt_1\\(", readLines(rxC(.ck)))))
    .same(list(on = .ck, off = .m$off), .p, .e)
  })

  test_that("the block size counts the parts", {
    .f <- function(o) {
      withr::with_options(
        list(rxode2.subjConstPart = o),
        unname(rxode2parse("cl <- exp(tcl)\nd/dt(x) <- -cl*exp(v)*x")$flags["subjConst"])
      )
    }
    # owner tag, one key (value and flag), one line (flag and value)
    expect_equal(.f(FALSE), 5L)
    # and a second key, one part
    expect_equal(.f(TRUE), 9L)
  })
})
