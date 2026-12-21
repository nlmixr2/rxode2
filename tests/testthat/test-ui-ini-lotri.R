rxTest({
  test_that("ini will strip covariances and renumber if needed", {
    one.cmt <- function() {
      ini({
        tka <- 0.45
        tcl <- log(c(0, 2.7, 100))
        tv <- 3.45
        eta.ka ~ 0.6
        eta.cl ~ 0.3
        eta.v ~ 0.1
        add.sd <- 0.7
      })
      model({
        ka <- exp(tka + eta.ka)
        cl <- exp(tcl + eta.cl)
        v <- exp(tv + eta.v)
        linCmt() ~ add(add.sd)
      })
    }

    suppressMessages(
      f <- rxode2(one.cmt) |>
        ini(eta.v + eta.ka + eta.cl ~ c(1,
                                        0.01, 1,
                                        -0.01, 0.01, 1))
    )
    expect_equal(dimnames(f$omega)[[1]], c("eta.v", "eta.ka", "eta.cl"))

    suppressMessages(
      f <- rxode2(one.cmt) |>
        ini(eta.v + eta.cl ~ c(1,
                               0.01, 1))
    )
    expect_equal(dimnames(f$omega)[[1]], c("eta.ka", "eta.v", "eta.cl"))
  })

  test_that("a stale ini() does not leak into a later model without one (#2703)", {
    # an ini() whose model() never ran, eg the model block errored first
    .bad <- function() {
      ini({
        tka <- 0.45
        eta.cl ~ 0.1
      })
      stop("before model")
    }
    expect_error(.bad(), "before model")
    .noIni <- function() {
      model({
        b <- 1
      })
    }
    .ui <- .noIni()
    expect_s3_class(.ui, "rxUi")
    expect_equal(nrow(.ui$iniDf), 0L)
    # an ini() evaluated in another environment still belongs to its caller
    .withEnvir <- function() {
      ini(
        {
          tka <- 0.45
        },
        envir = globalenv()
      )
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.withEnvir()$iniDf$name, "tka")
    # an ini() run by a helper of the model function belongs to it too
    .iniHelper <- function() {
      ini({
        tka <- 0.45
      })
    }
    .withHelper <- function() {
      .iniHelper()
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.withHelper()$iniDf$name, "tka")
    # model() run by a helper of the function that called ini()
    .modelHelper <- function() {
      model({
        ka <- exp(tka)
      })
    }
    .withModelHelper <- function() {
      ini({
        tka <- 0.45
      })
      .modelHelper()
    }
    expect_equal(.withModelHelper()$iniDf$name, "tka")
    # an abandoned ini() caught inside a model function does not leak into it
    .tryBad <- function() {
      try(.bad(), silent = TRUE)
      model({
        b <- 1
      })
    }
    expect_equal(nrow(.tryBad()$iniDf), 0L)
    # an error after a helper ran ini() drops it too
    .helperBad <- function() {
      .iniHelper()
      stop("after the helper")
    }
    expect_error(.helperBad(), "after the helper")
    expect_equal(nrow(.noIni()$iniDf), 0L)
    # an inner ini() abandoned by an error gives back the outer one
    .outer <- function() {
      ini({
        tv <- 1
      })
      try(.bad(), silent = TRUE)
      model({
        v <- exp(tv)
      })
    }
    expect_equal(.outer()$iniDf$name, "tv")
    # two ini() calls in one function that errors both unwind
    .twoBad <- function() {
      ini({
        a <- 1
      })
      ini({
        b <- 2
      })
      stop("two")
    }
    expect_error(.twoBad(), "two")
    expect_equal(nrow(.noIni()$iniDf), 0L)
    # and so do two ini() calls of a helper whose caller errors
    .twoHelper <- function() {
      ini({
        a <- 1
      })
      ini({
        b <- 2
      })
    }
    .twoHelperBad <- function() {
      .twoHelper()
      stop("two helper")
    }
    expect_error(.twoHelperBad(), "two helper")
    expect_equal(nrow(.noIni()$iniDf), 0L)
  })

  test_that("ini() in a function called through a pipe does not loop (#2703)", {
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
  })

  test_that("ini() run under eval() or local() is kept (#2802)", {
    .wrapped <- list(
      eval = function() {
        eval(quote(ini({
          tka <- 0.45
        })))
        model({
          ka <- exp(tka)
        })
      },
      local = function() {
        local(ini({
          tka <- 0.45
        }))
        model({
          ka <- exp(tka)
        })
      },
      evalq = function() {
        evalq(ini({
          tka <- 0.45
        }))
        model({
          ka <- exp(tka)
        })
      },
      source = function() {
        source(
          exprs = quote(ini({
            tka <- 0.45
          })),
          local = TRUE
        )
        model({
          ka <- exp(tka)
        })
      },
      with = function() {
        with(
          list(a = 0.45),
          ini({
            tka <- a
          })
        )
        model({
          ka <- exp(tka)
        })
      },
      helper = function() {
        .helper <- function() {
          eval(quote(ini({
            tka <- 0.45
          })))
        }
        .helper()
        model({
          ka <- exp(tka)
        })
      },
      localModel = function() {
        local(ini({
          tka <- 0.45
        }))
        local(model({
          ka <- exp(tka)
        }))
      },
      localModelHelper = function() {
        .model <- function() {
          model({
            ka <- exp(tka)
          })
        }
        local(ini({
          tka <- 0.45
        }))
        .model()
      },
      evalHelperModelHelper = function() {
        .ini <- function() {
          eval(quote(ini({
            tka <- 0.45
          })))
        }
        .model <- function() {
          model({
            ka <- exp(tka)
          })
        }
        .ini()
        .model()
      },
      plainHelper = function() {
        .ini <- function() {
          ini({
            tka <- 0.45
          })
        }
        .model <- function() {
          model({
            ka <- exp(tka)
          })
        }
        .ini()
        .model()
      }
    )
    for (.n in names(.wrapped)) {
      expect_equal(.wrapped[[.n]]()$iniDf$name, "tka", info = .n)
    }
  })

  test_that("ini() run under eval() or local() does not leak (#2802)", {
    .noIni <- function() {
      model({
        ka <- exp(THETA_KA)
      })
    }
    .evalBad <- function() {
      eval(quote(ini({
        tka <- 0.45
      })))
      stop("eval")
    }
    .localBad <- function() {
      local(ini({
        tka <- 0.45
      }))
      stop("local")
    }
    .inside <- function() {
      local({
        ini({
          tka <- 0.45
        })
        stop("inside")
      })
    }
    .helperBad <- function() {
      .ini <- function() {
        ini({
          tka <- 0.45
        })
      }
      local(.ini())
      stop("helper")
    }
    for (.f in list(.evalBad, .localBad, .inside, .helperBad)) {
      expect_error(.f())
      expect_equal(nrow(.noIni()$iniDf), 0L)
    }
    # an outer ini() is restored after an inner one is abandoned in try(),
    # including one whose error is raised inside the eval() itself
    .outer <- function(.bad) {
      ini({
        tv <- 1
      })
      try(.bad(), silent = TRUE)
      .model <- function() {
        model({
          v <- exp(tv)
        })
      }
      .model()
    }
    .nested <- function() {
      eval(quote(eval(quote(ini({
        tv <- 9
      })))))
      stop("nested")
    }
    .inEval <- function() {
      eval(quote({
        ini({
          tv <- 9
        })
        stop("in eval")
      }))
    }
    .inSource <- function() {
      source(
        exprs = quote({
          ini({
            tv <- 9
          })
          stop("in source")
        }),
        local = TRUE
      )
    }
    for (.f in list(.evalBad, .localBad, .nested, .inEval, .inSource)) {
      expect_equal(.outer(.f)$iniDf$est, 1)
    }
  })

  test_that("ini() ends when a calling frame is its own parent (#2802)", {
    skip_if_not_installed("rlang")
    .tidy <- function() {
      rlang::eval_tidy(quote(ini({
        tka <- 0.45
      })))
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.tidy()$iniDf$name, "tka")
    .late <- function() {
      .delay <- function(x) function() x
      .force <- .delay(ini({
        tka <- 0.45
      }))
      .force()
      model({
        ka <- exp(tka)
      })
    }
    expect_equal(.late()$iniDf$name, "tka")
  })
})
