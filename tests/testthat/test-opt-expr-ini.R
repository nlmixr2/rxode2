rxTest({
  test_that("rxOptExpr() keeps an expression x(0) from every form of input", {
    .has <- function(x, state, rhs) {
      .o <- suppressMessages(rxOptExpr(x))
      expect_equal(
        sub(";$", "", grep(paste0("^", state, "\\(0\\)="), strsplit(.o, "\n")[[1]], value = TRUE)),
        paste0(state, "(0)=", rhs)
      )
    }
    # `<-`, also after another statement of the line
    .has("d/dt(r)=-k*r\nr(0)<-2*3", "r", "2*3")
    .has("d/dt(r) <- -k*r; r(0) <- exp(0)", "r", "exp(0)")
    .has("d/dt(r)=-k*r\nr(0)<- -5", "r", "-5")
    .txt <- "d/dt(r)=-k*r\nr(0)=0*k"
    .f <- tempfile(fileext = ".txt")
    on.exit(unlink(.f))
    writeLines(.txt, .f)
    .has(.f, "r", "0*k")
    # a model function is evaluated once
    .fun <- function() {
      options(rxode2.test.evals = getOption("rxode2.test.evals") + 1L)
      ini({
        k <- 1
      })
      model({
        d/dt(r) <- -k * r
        r(0) <- 0 * k
      })
    }
    # (ini() and model() are read from the global environment's search path)
    environment(.fun) <- globalenv()
    .old <- options(rxode2.test.evals = 0L)
    on.exit(options(.old), add = TRUE)
    .has(.fun, "r", "0*k")
    .n <- getOption("rxode2.test.evals")
    options(rxode2.test.evals = 0L)
    invisible(rxNorm(.fun))
    expect_equal(.n, getOption("rxode2.test.evals"))
    expect_gt(.n, 0L)
  })

  # the x(0) lines of an optimized text, without the final `;`
  .iniLines <- function(x, ...) {
    .o <- suppressMessages(rxOptExpr(x, ...))
    sub(";$", "", grep("\\(0\\)=", strsplit(.o, "\n")[[1]], value = TRUE))
  }

  test_that("rxOptExpr() keeps an expression x(0) of a model it optimizes in chunks", {
    .old <- options(rxode2.optExprChunkChars = 0L)
    on.exit(options(.old))
    .pad <- paste(sprintf("v%d=exp(k+%d)", 1:50, 1:50), collapse = "\n")
    expect_equal(.iniLines(paste("d/dt(was)=0\nwas(0)=0*k", .pad, sep = "\n")), "was(0)=0*k")
    # with a space, which the chunks write under another name
    expect_equal(.iniLines(paste("d/dt(was)=0\nwas (0)=1+0.0", .pad, sep = "\n")), "was (0)=1+0.0")
  })

  test_that("rxOptExpr() keeps each of two x(0) lines of one state", {
    expect_equal(
      .iniLines("d/dt(r)=-k*r\nr(0)=exp(tb)\nr(0)=0*k"),
      c("r(0)=exp(tb)", "r(0)=0*k")
    )
    expect_equal(
      .iniLines("d/dt(r)=-k*r\nd/dt(s)=-k*s\nr(0)=5\ns(0)=r+1\nr(0)=exp(tb)"),
      c("r(0)=5", "s(0)=r+1", "r(0)=exp(tb)")
    )
  })
})
