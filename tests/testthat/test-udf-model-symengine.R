rxTest({
  test_that("a model user function kept in R is translated to and from symengine (#3163)", {
    skip_if_not_installed("symengine")
    mk <- function() {
      udfStop3163 <- function(x) {
        if (x > 100) {
          stop("too large")
        }
        x
      }
      function() {
        ini({
          t1 <- 2
        })
        model({
          y <- 3 * udfStop3163(t1)
        })
      }
    }
    f <- suppressMessages(mk()())
    .meta <- .udfModelMeta(f)
    # only the model knows the function
    .none <- new.env(parent = emptyenv())
    .to <- function() rxToSE("udfStop3163(t1)", parent = .none)
    .from <- function() rxFromSE("udfStop3163(t1)", parent = .none)
    .udfEnvReset()
    expect_error(.to(), "udfStop3163")
    expect_error(.from(), "udfStop3163")
    for (.weak in c(FALSE, TRUE)) {
      local({
        .udfModelLocal(.meta, weak = .weak)
        expect_equal(.to(), "udfStop3163(t1)")
        expect_equal(.from(), "udfStop3163(t1)")
      })
    }
    # the model's function wins over the caller's, as it does in the parser
    .other <- new.env(parent = emptyenv())
    .other$udfStop3163 <- function(x, y) x
    local({
      .udfModelLocal(.meta)
      expect_equal(rxToSE("udfStop3163(t1)", parent = .other), "udfStop3163(t1)")
      expect_equal(rxFromSE("udfStop3163(t1)", parent = .other), "udfStop3163(t1)")
    })
    # a weak scope never shadows it
    local({
      .udfModelLocal(.meta, weak = TRUE)
      expect_error(rxToSE("udfStop3163(t1)", parent = .other), "requires 2 arguments")
      expect_error(rxFromSE("udfStop3163(t1)", parent = .other), "requires 2 arguments")
    })
  })
})
