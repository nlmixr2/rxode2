rxTest({
  test_that("a later steady-state dose restarts the tangents with their states", {
    # r + rc/V is conserved, so the steady state depends on where its search
    # starts.  An x(0) that is an expression is applied there again; a numeric
    # x(0) is not, and that state and its tangents are kept.
    body <- "d/dt(depot)=-ka*depot
      d/dt(central)=ka*depot-k*central-kon*central*r*V+koff*rc
      d/dt(r)=-kon*central*r+koff*rc/V
      d/dt(rc)=kon*central*r*V-koff*rc
      "
    mods <- list(
      expr = paste0(body, "r(0)=exp(tb)"),
      numeric_rc = paste0(body, "r(0)=exp(tb)\nrc(0)=0"),
      numeric_r = paste0(body, "r(0)=7.389056\nd/dt(z)=-k*z\nz(0)=exp(tb)")
    )
    p <- c(ka = 1.2, k = 0.3, tb = 2, kon = 0.02, koff = 0.5, V = 3)
    second <- c("k", "tb", "kon")
    ob <- c(4, 8, 12, 20)
    pre <- function(...) {
      et(amt = 50, cmt = "depot") |> et(time = 3, cmt = "depot", ...) |> et(ob)
    }
    ev <- list(
      ss1 = pre(amt = 100, ii = 12, ss = 1),
      ss2 = pre(amt = 100, ii = 12, ss = 2),
      inf = pre(amt = 100, rate = 50, ii = 12, ss = 1),
      cont = pre(amt = 0, rate = 5, ss = 1)
    )
    solve <- function(mod, e, q, method) {
      as.data.frame(rxSolve(
        mod,
        e,
        params = q,
        method = method,
        atol = 1e-12,
        rtol = 1e-12,
        ssAtol = 1e-11,
        ssRtol = 1e-11,
        maxSS = 5000,
        maxsteps = 1e6
      ))
    }
    central <- function(mod, e, n, col) {
      h <- 3e-5 * p[[n]]
      u <- d <- p
      u[n] <- u[n] + h
      d[n] <- d[n] - h
      (solve(mod, e, u, "dop853")[[col]] - solve(mod, e, d, "dop853")[[col]]) / (2 * h)
    }
    sens <- function(...) paste0("rx__sens_central_BY_", paste(c(...), collapse = "_BY_"), "__")
    for (mn in names(mods)) {
      m <- rxode2(mods[[mn]])
      ms <- rxode2(mods[[mn]], calcSens = names(p))
      ms2 <- rxode2(mods[[mn]], calcSens = second, calcSens2 = second)
      for (e in names(ev)) {
        fd <- lapply(setNames(names(p), names(p)), function(n) central(m, ev[[e]], n, "central"))
        fd2 <- list()
        for (a in second) {
          for (b in second) {
            fd2[[sens(a, b)]] <- central(ms, ev[[e]], b, sens(a))
          }
        }
        for (method in c("liblsoda", "dop853")) {
          info <- paste(mn, e, method)
          s <- solve(ms, ev[[e]], p, method)
          for (n in names(p)) {
            expect_equal(s[[sens(n)]], fd[[n]], tolerance = 1e-4, info = paste(info, n))
          }
          s2 <- solve(ms2, ev[[e]], p, method)
          for (col in names(fd2)) {
            expect_equal(s2[[col]], fd2[[col]], tolerance = 1e-4, info = paste(info, col))
          }
        }
      }
    }
  })

  test_that("an adjoint expansion keeps an initial value of zero that is an expression", {
    # `was` stands for the tangent of a state with an initial value: a base state of the expansion.  Set to zero again
    # at the steady-state dose, unlike a numeric x(0)
    .txt <- "d/dt(depot)=-ka*depot
      d/dt(central)=ka*depot*(1+was+num)-k*central
      d/dt(was)=0
      d/dt(num)=0
      was(0)=0*k
      num(0)=0"
    .x <- .rxAdjointExpand(.txt, c("ka", "k"))
    expect_match(.x$text, "was\\(0\\)=0\\+0")
    # in every route a text takes: normalized, optimized (also twice), pruned
    .routes <- list(
      norm = rxNorm(rxModelVars(.x$text)),
      opt = suppressMessages(rxOptExpr(.x$text)),
      opt2 = suppressMessages(rxOptExpr(suppressMessages(rxOptExpr(.txt)))),
      prune = rxPrune(.txt)
    )
    .ev <- et(amt = 1, cmt = "was") |>
      et(amt = 1, cmt = "num") |>
      et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = 1) |>
      et(c(2, 4, 8))
    .s <- as.data.frame(rxSolve(rxode2(.txt), .ev, params = c(ka = 1.2, k = 0.3)))
    .a <- as.data.frame(rxSolve(rxode2(.x$text), .ev, params = c(ka = 1.2, k = 0.3), method = "liblsodaadj"))
    expect_equal(.s$was, c(1, 0, 0))
    for (.r in names(.routes)) {
      .q <- as.data.frame(rxSolve(rxode2(.routes[[.r]]), .ev, params = c(ka = 1.2, k = 0.3)))
      expect_equal(.q$was, .s$was, info = .r)
      expect_equal(.q$num, .s$num, info = .r)
    }
    expect_equal(.s$num, c(1, 1, 1))
    expect_equal(.a$was, .s$was)
    expect_equal(.a$num, .s$num)
    expect_equal(.a$central, .s$central, tolerance = 1e-5)
  })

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

  test_that("the adjoint guard of a constant x(0) needs no parameter and no finite one", {
    # `z` is the first parameter and only the constant x(0) reads it
    .x <- .rxAdjointExpand("param(z, k)\nd/dt(central)=-k*central\nd/dt(was)=0\nwas(0)=0*z", "k")
    .s <- as.data.frame(rxSolve(rxode2(.x$text), et(c(0, 1)), params = c(z = Inf, k = 1), method = "liblsodaadj"))
    expect_equal(.s$was, c(0, 0))
    .x <- .rxAdjointExpand("d/dt(central)=-central\nd/dt(was)=0\nwas(0)=exp(0)", character(0))
    expect_match(.x$text, "was\\(0\\)=1\\+0")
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

  test_that("the adjoint guard sees every x(0) line, and `+0` as the expression it is", {
    for (.ini in c("was(0)=0\nwas(0)=0*k", "was(0)=+0")) {
      .txt <- paste("d/dt(depot)=-ka*depot\nd/dt(central)=ka*depot*(1+was)-k*central\nd/dt(was)=0", .ini, sep = "\n")
      .x <- .rxAdjointExpand(.txt, c("ka", "k"))
      expect_match(.x$text, "was\\(0\\)=0\\+0")
      .ev <- et(amt = 1, cmt = "was") |>
        et(time = 3, amt = 100, cmt = "depot", ii = 12, ss = 1) |>
        et(c(2, 4, 8))
      .s <- rxSolve(rxode2(.txt), .ev, params = c(ka = 1.2, k = 0.3), returnType = "data.frame")
      expect_equal(.s$was, c(1, 0, 0))
      .o <- rxSolve(
        rxode2(suppressMessages(rxOptExpr(.txt))),
        .ev,
        params = c(ka = 1.2, k = 0.3),
        returnType = "data.frame"
      )
      expect_equal(.o$was, .s$was)
    }
  })
})
