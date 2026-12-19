test_that(".rxShlibDirect() builds the make command R CMD SHLIB would run", {
  skip_on_os("windows")
  withr::local_options(rxode2.compile.direct = TRUE)
  withr::local_envvar(R_MAKEVARS_USER = NA, R_ARCH = "")
  .d <- rxode2:::.rxShlibDirect("a.so", "a.c")
  skip_if(is.null(.d), "this R installation needs R CMD SHLIB (Makevars.site or a platform Makevars)")
  expect_true(all(c("SHLIB=a.so", "OBJECTS=a.o") %in% .d$args))
  expect_equal(basename(.d$args[which(.d$args == "-f") + 1L][1]), "Makevars")
  expect_true(any(grepl("shlib.mk$", .d$args)))
  withr::local_options(rxode2.compile.direct = FALSE)
  expect_null(rxode2:::.rxShlibDirect("a.so", "a.c"))
})

test_that("a model built with make directly equals one built with R CMD SHLIB", {
  skip_on_cran()
  skip_on_os("windows")
  .mod <- "d/dt(c) = -k*c; k = 0.2; f = c"
  .ev <- et(amt = 100)
  .ev <- et(.ev, c(1, 2, 4))
  withr::local_dir(withr::local_tempdir())
  .sol <- function(.direct) {
    withr::local_options(rxode2.compile.direct = .direct, rxode2.compile.async = FALSE)
    .m <- rxode2(paste0(.mod, "\n# ", .direct), modName = paste0("direct", .direct))
    as.data.frame(rxSolve(.m, .ev))
  }
  expect_identical(.sol(TRUE), .sol(FALSE))
})
