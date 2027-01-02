rxTest({
  e <- et(0:1)
  .y <- function(m) {
    suppressWarnings(suppressMessages(rxSolve(m, e)))$y
  }

  # both ways to run a written model
  .expectWritten <- function(ui, y) {
    .fun <- ui$fun
    expect_equal(.y(suppressMessages(.fun())), rep(y, 2))
    expect_equal(.y(suppressMessages(rxode2(.fun))), rep(y, 2))
  }

  test_that("a written model function still reads its enclosing variables (#3163)", {
    mk <- function() {
      k <- 5
      # also the name of an argument in rxode2's own frames
      x <- 10
      udfHelp3163 <- function(a) {
        if (a > 100) {
          stop("too large")
        }
        a + k
      }
      udfRead3163 <- function(a) {
        b <- udfHelp3163(a)
        b + x
      }
      function() {
        ini({
          t1 <- 2
        })
        model({
          y <- udfRead3163(t1)
        })
      }
    }
    f <- suppressMessages(mk()())
    expect_equal(.y(f), rep(17, 2))
    .expectWritten(f, 17)
    .expectWritten(suppressMessages(f |> ini(t1 = 3)), 18)
    # written again and again, with no growing chain of environments
    .depth <- function(ui) length(.udfModelClosure(environment(.udfModelMeta(ui)$udfRead3163)))
    f1 <- suppressMessages(f$fun())
    f3 <- suppressMessages(suppressMessages(f1$fun())$fun())
    expect_equal(.y(f3), rep(17, 2))
    expect_equal(.depth(f3), .depth(f1))
  })

  test_that("state outside a written model function is shared, not copied (#3163)", {
    .cnt <- new.env()
    .cnt$n <- 0L
    udfCount3163 <- function(a) {
      .cnt$n <- .cnt$n + 1L
      a
    }
    m <- function() {
      ini({
        t1 <- 2
      })
      model({
        y <- udfCount3163(t1)
      })
    }
    .expectWritten(suppressMessages(m()), 2)
    expect_gt(.cnt$n, 0L)
  })

  test_that("functions of a written model keep sharing its variables (#3163)", {
    mk <- function() {
      k <- 5
      function() {
        n <- 0
        # only the writer reads outside the model function
        udfWrite3163 <- function(a) {
          n <<- n + k
          a
        }
        udfNow3163 <- function(a) {
          r <- n
          a * r
        }
        ini({
          t1 <- 1
        })
        model({
          x <- udfWrite3163(t1)
          y <- udfNow3163(t1)
        })
      }
    }
    f <- suppressMessages(suppressMessages(mk()())$fun())
    .meta <- .udfModelMeta(f)
    expect_equal(.meta$udfNow3163(1), 0)
    .meta$udfWrite3163(1)
    expect_equal(.meta$udfNow3163(1), 5)
    f2 <- suppressMessages(f$fun())
    expect_true(all(diff(.y(f2)) > 0))
  })

  test_that("an object without source defined in the model function is kept (#3163)", {
    m <- function() {
      .cnt <- new.env()
      .cnt$add <- 4
      udfEnv3163 <- function(a) {
        r <- .cnt$add
        a + r
      }
      ini({
        t1 <- 2
      })
      model({
        y <- udfEnv3163(t1)
      })
    }
    f <- suppressMessages(m())
    .expectWritten(f, 6)
    .expectWritten(suppressMessages(f$fun()), 6)
  })

  test_that("a variable set to NULL in a written model function stays NULL (#3163)", {
    mk <- function() {
      k <- 5
      function() {
        off <- 7
        udfNull3163 <- function(a) {
          if (is.null(off)) {
            return(a + k)
          }
          a + k + off
        }
        ini({
          t1 <- 2
        })
        model({
          y <- udfNull3163(t1)
        })
      }
    }
    f <- suppressMessages(mk()())
    .expectWritten(f, 14)
    .fun <- f$fun
    .w <- which(vapply(as.list(body(.fun)), function(l) identical(l, quote(off <- 7)), logical(1)))
    expect_length(.w, 1L)
    body(.fun)[[.w]] <- quote(off <- NULL)
    expect_equal(.y(suppressMessages(.fun())), rep(7, 2))
  })

  test_that("edits to a written model function count (#3163)", {
    mk <- function() {
      k <- 5
      function() {
        m <- 2
        udfEdit3163 <- function(a) {
          if (a > 100) {
            stop("too large")
          }
          m * a + k
        }
        ini({
          t1 <- 2
        })
        model({
          y <- udfEdit3163(t1)
        })
      }
    }
    f <- suppressMessages(mk()())
    .expectWritten(f, 9)
    .fun <- f$fun
    .w <- which(vapply(as.list(body(.fun)), function(l) identical(l, quote(m <- 2)), logical(1)))
    expect_length(.w, 1L)
    body(.fun)[[.w]] <- quote(m <- 3)
    expect_equal(.y(suppressMessages(.fun())), rep(11, 2))
  })
})
