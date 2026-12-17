rxTest({
  test_that("more df()/dy() pairs than symbol slots translates (no overflow)", {
    ## The df()/dy() tables are indexed by the number of pairs, not the number
    ## of symbols.  A long Jacobian text (76000 pairs in a q=2, p=20 FOCEi
    ## model) used to write past the end of tb.df/tb.dy/tb.sdfdy and corrupt
    ## the heap.  Here 90 * 90 pairs force the tables to grow.
    n <- 90L
    st <- paste0("s", seq_len(n))
    txt <- c(
      paste0("d/dt(", st, ") = -", st),
      unlist(lapply(st, function(a) paste0("df(", a, ")/dy(", st, ") = ", ifelse(a == st, "-1", "0"))))
    )
    mv <- rxModelVars(paste(txt, collapse = "\n"))
    expect_equal(length(mv$state), n)
    expect_equal(length(mv$dfdy), n * n)
  })
})

rxTest({
  test_that("a repeated df()/dy() pair is stored once; dy(parameter) is kept", {
    mv <- rxModelVars(paste(
      "d/dt(a) = -ka * a",
      "d/dt(b) = ka * a - kel * b",
      "df(a)/dy(a) = -ka",
      "df(a)/dy(ka) = -a",
      "df(b)/dy(kel) = -b",
      "df(a)/dy(a) = -ka",
      "df(a)/dy(ka) = -a",
      sep = "\n"
    ))
    expect_equal(
      mv$dfdy,
      c("df(a)/dy(a)", "df(a)/dy(ka)", "df(b)/dy(kel)")
    )
  })
})
