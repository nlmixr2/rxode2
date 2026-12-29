# the makefiles of a command line, in order
.makefiles <- function(args) args[which(args == "-f") + 1L]

# the makefiles `R CMD SHLIB` would give make in this directory
.shlibMakefiles <- function() {
  .out <- sys::exec_internal(file.path(R.home("bin"), "R"), c("CMD", "SHLIB", "-n", "-o", "a.so", "a.c"), error = FALSE)
  .cmd <- grep("^ *make .*-f ", strsplit(rawToChar(.out$stdout), "\n")[[1]], value = TRUE)[1]
  gsub("-f |'", "", regmatches(.cmd, gregexpr("-f '[^']*'", .cmd))[[1]])
}

# a directory holding what .rxShlibDirect() is run on
.localSource <- function(env = parent.frame()) {
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  writeLines("int rxF(void){return 1;}", "a.c")
  writeLines("PKG_CPPFLAGS=-DRX_DIR_MAKEVARS", "Makevars")
}

# a model text no cache can hold yet, so it is really compiled
.newModel <- function() {
  sprintf("d/dt(c) = -k*c; k = 0.2; f = c + 0*%.0f%04d", as.numeric(Sys.time()) * 1000, sample.int(9999L, 1L))
}

.ev <- function() et(et(amt = 100), c(1, 2, 4))

test_that(".rxShlibDirect() gives make the makefiles of R CMD SHLIB, in order", {
  skip_on_cran()
  skip_on_os("windows")
  withr::local_options(rxode2.compile.direct = TRUE)
  .localSource()
  writeLines("PKG_CPPFLAGS=-DRX_USER_MAKEVARS", "user.mk")
  # unset, a user file, and set but empty (no user Makevars at all, ~/.R included)
  for (.user in list(NA, file.path(getwd(), "user.mk"), "")) {
    withr::local_envvar(R_MAKEVARS_USER = .user)
    .d <- .rxShlibDirect("a.so", "a.c")
    skip_if(is.null(.d), "this R installation needs R CMD SHLIB")
    expect_identical(.makefiles(.d$args), .shlibMakefiles())
    expect_true(all(c("SHLIB=a.so", "OBJECTS=a.o") %in% .d$args))
  }
  withr::local_options(rxode2.compile.direct = FALSE)
  expect_null(.rxShlibDirect("a.so", "a.c"))
})

test_that("the library make builds is the one R CMD SHLIB builds", {
  skip_on_cran()
  skip_on_os("windows")
  withr::local_options(rxode2.compile.direct = TRUE)
  .localSource()
  .d <- .rxShlibDirect("a.so", "a.c")
  skip_if(is.null(.d), "this R installation needs R CMD SHLIB")
  expect_equal(sys::exec_internal(.d$cmd, .d$args, error = FALSE)$status, 0L)
  .make <- unname(tools::md5sum("a.so"))
  unlink(c("a.so", "a.o"))
  sys::exec_internal(file.path(R.home("bin"), "R"), c("CMD", "SHLIB", "-o", "a.so", "a.c"))
  expect_identical(unname(tools::md5sum("a.so")), .make)
})

test_that(".rxShlibDirect() leaves a set-up it cannot reproduce to R CMD SHLIB", {
  skip_on_os("windows")
  withr::local_options(rxode2.compile.direct = TRUE)
  .localSource()
  writeLines("PKG_CPPFLAGS=-DRX_USER_MAKEVARS", "user.mk")
  # a relative path is resolved in the build directory, not the session's
  withr::with_envvar(c(R_MAKEVARS_USER = "user.mk"), expect_null(.rxShlibDirect("a.so", "a.c")))
  # variables bin/R exports, which an embedded R may not have
  for (.v in c("R_INCLUDE_DIR", "R_SHARE_DIR")) {
    withr::with_envvar(stats::setNames(NA, .v), expect_null(.rxShlibDirect("a.so", "a.c")))
  }
})

test_that("a model is built by make directly and solves as with R CMD SHLIB", {
  skip_on_cran()
  skip_on_os("windows")
  skip_if(is.null(.rxShlibDirect("a.so", "a.c")), "this R installation needs R CMD SHLIB")
  .txt <- .newModel()
  .sol <- function(.direct) {
    withr::local_options(rxode2.compile.direct = .direct, rxode2.compile.async = FALSE)
    .rxCompileEnv$route <- NULL
    .m <- rxode2(paste0(.txt, " + 0*", as.integer(.direct)))
    expect_identical(.rxCompileEnv$route, if (.direct) "make" else "SHLIB")
    as.data.frame(rxSolve(.m, .ev()))
  }
  expect_identical(.sol(TRUE), .sol(FALSE))
})

test_that("a model is built in a session without bin/R's R_INCLUDE_DIR", {
  skip_on_cran()
  skip_on_os("windows")
  withr::local_options(rxode2.compile.direct = TRUE, rxode2.compile.async = FALSE)
  withr::local_envvar(R_INCLUDE_DIR = NA)
  .m <- rxode2(.newModel())
  expect_equal(nrow(rxSolve(.m, .ev())), 3L)
})

test_that("a failed direct make is built again with R CMD SHLIB", {
  skip_on_cran()
  skip_on_os("windows")
  testthat::local_mocked_bindings(.rxShlibDirect = function(dll, cFile) list(cmd = "false", args = character(0)))
  for (.async in c(FALSE, TRUE)) {
    withr::local_options(rxode2.compile.async = .async, rxode2.compile.jobs = 1L)
    .rxCompileEnv$route <- NULL
    .tok <- .rxCompileAsyncBegin()
    .m <- rxode2(.newModel())
    .rxCompileAsyncEnd(.tok)
    expect_identical(.rxCompileEnv$route, "SHLIB")
    expect_equal(nrow(rxSolve(.m, .ev())), 3L)
  }
})
