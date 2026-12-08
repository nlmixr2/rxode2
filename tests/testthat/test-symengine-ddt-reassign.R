rxTest({
  test_that("rxS() d/dt() reads a reassigned variable's value at its position (#2144)", {
    m <- rxode2({
      k <- 0.1
      d/dt(a) <- -k * a
      k <- 0.5
      d/dt(b) <- k * a - k * b
    })
    s <- rxS(m)
    expect_equal(s$..ddt, c("d/dt(a)=-0.1*a", "d/dt(b)=0.5*a-0.5*b"))
    expect_equal(
      .rxJacobian(rxS(m), FALSE),
      c("df(a)/dy(a)=-0.1", "df(b)/dy(a)=0.5", "df(a)/dy(b)=0", "df(b)/dy(b)=-0.5")
    )
    # constants kept symbolic: the earlier value is substituted only where read
    s <- rxS(m, FALSE)
    expect_equal(s$..ddt, c("d/dt(a)=-0.1*a", "d/dt(b)=a*k-b*k"))
  })

  test_that("rxS() d/dt() reassignment snapshots cover expressions, ~ and df/dy (#2144)", {
    s <- rxS(rxode2("k <- 0.1*tk; k <- k*2; d/dt(a) <- -exp(k)*a; k <- 0.5; d/dt(b) <- k*a"))
    expect_equal(s$..ddt, c("d/dt(a)=-a*exp(0.2*tk)", "d/dt(b)=0.5*a"))
    s <- rxS(rxode2("k ~ tk; d/dt(a) <- -k*a; k ~ tv; d/dt(b) <- k*a"))
    expect_equal(s$..ddt, c("d/dt(a)=-a*tk", "d/dt(b)=a*tv"))
    s <- rxS(rxode2("k <- tk; ke <- k*2; d/dt(a) <- -ke*a; k <- tv; d/dt(b) <- k*a+ke"))
    expect_equal(s$..ddt, c("d/dt(a)=-2*a*tk", "d/dt(b)=2*tk+a*tv"))
    s <- rxS(rxode2("k <- tk; d/dt(a) <- -k*a; df(a)/dy(a) <- -k; k <- tv; d/dt(b) <- k*a"))
    expect_equal(s$..ddt, c("d/dt(a)=-a*tk", "d/dt(b)=a*tv"))
    expect_equal(s$..jac0, "df(a)/dy(a)=-tk")
  })

  test_that("rxS() dose properties and initial conditions read the positional value (#2144)", {
    s <- rxS(rxode2("k <- tk; f(a) <- k; alag(a) <- k; a(0) <- k; d/dt(a) <- -k*a; k <- tv; d/dt(b) <- k*a"))
    expect_equal(s$..ddt, c("f(a)=tk", "alag(a)=tk", "a(0)=tk", "d/dt(a)=-a*tk", "d/dt(b)=a*tv"))
  })

  test_that("rxS(doConst = FALSE) binds an earlier constant of a reassigned variable (#2144)", {
    s <- rxS(rxode2("k <- 0.1; ke <- k*2; d/dt(a) <- -ke*a; k <- 0.5; d/dt(b) <- k*a"), FALSE)
    expect_equal(s$..ddt, c("d/dt(a)=-a*ke", "d/dt(b)=a*k"))
    expect_equal(unname(s$..lhs0), c("k=0.1", "ke=0.2", "k=0.5"))
  })
})

test_that("rxToSE() assigns a constant into an environment rxS() did not build (#2144)", {
  e <- new.env()
  expect_error(rxToSE("k=3", envir = e), NA)
})
