rxTest({
  test_that("ini() in a function called through a pipe does not loop (#2800)", {
    # magrittr lists such a function as its own parent in sys.parents()
    .gen <- function(x) UseMethod(".gen")
    .gen.default <- function(x) {
      ini({
        tka <- 0.45
      })
      model({
        ka <- exp(tka)
      })
    }
    .ui <- 1 %>% .gen()
    expect_equal(.ui$iniDf$name, "tka")
    # the frames recorded past it still hand the ini() on and drop it
    .pipedIni <- function(x) UseMethod(".pipedIni")
    .pipedIni.default <- function(x) {
      ini({
        tka <- 0.45
      })
      invisible(x)
    }
    .pipedThenModel <- function() {
      1 %>% .pipedIni()
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.pipedThenModel()$iniDf$name, "tka")
    .pipedThenError <- function() {
      1 %>% .pipedIni()
      stop("after the pipe")
    }
    expect_error(.pipedThenError(), "after the pipe")
    .noIni <- function() {
      model({
        b <- 1
      })
    }
    expect_equal(nrow(.noIni()$iniDf), 0L)
  })
})
