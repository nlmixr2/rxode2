rxTest({
  # linCmtB(which1 = -37, which2 < 0) gives rxode2lincmt d parameter / d direction (nlmixr2/rxode2lincmt#86)
  .lin <- function(w1, w2, p = "0") {
    sprintf("linCmtB(rx__PTR__,t,0,1,0,%d,%d,1,cl,v,%s,0,0,0,0.0)", w1, w2, p)
  }
  .mod <- function() {
    rxode2(paste(
      c(
        "alag(central)=exp(tl+bl*WT)",
        paste0("w1=", .lin(-37, -17, "exp(tl+bl*WT)")),
        paste0("w2=", .lin(-37, -18, "exp(tl+bl*WT)*WT")),
        paste0("cp=", .lin(-1, -1)),
        paste0("s1=", .lin(-16, 135)),
        paste0("s2=", .lin(-16, 143))
      ),
      collapse = "\n"
    ))
  }

  test_that("the dose functions run the dose weights and no other linCmtB()", {
    .c <- rxC(.mod())
    if (length(.c) == 1L && file.exists(.c)) {
      .c <- readLines(.c)
    }
    .c <- unlist(strsplit(.c, "\n"))
    .fun <- function(name) {
      .i <- grep(paste0("^double [A-Za-z0-9_]+__?", name, "\\("), .c)[1L]
      .c[.i + seq_len(which(.c[-seq_len(.i)] == "}")[1L])]
    }
    for (.n in "Lag") {
      .b <- grep("linCmtB(", .fun(.n), fixed = TRUE, value = TRUE)
      expect_length(.b, 2L)
      expect_true(all(grepl("-37,-1[78]", .b)))
    }
  })

  test_that("the dose functions run none of the weights when one is beside a solving linCmtB()", {
    .m <- rxode2(paste(
      c(
        "alag(central)=exp(tl)*WT",
        paste0("w1=", .lin(-37, -17, "exp(tl)*WT")),
        paste0("cp=", .lin(-37, -18, "WT"), "*0+", .lin(-1, -1))
      ),
      collapse = "\n"
    ))
    .c <- rxC(.m)
    if (length(.c) == 1L && file.exists(.c)) {
      .c <- readLines(.c)
    }
    .c <- unlist(strsplit(.c, "\n"))
    .i <- grep("__Lag\\(int", .c)[1L]
    .b <- .c[.i + seq_len(which(.c[-seq_len(.i)] == "}")[1L])]
    expect_false(any(grepl("linCmtB(", .b, fixed = TRUE)))
  })

  test_that("the weights of one model leave the next one's sorting flags alone", {
    .txt <- function(k) {
      paste(
        c(
          paste0("if (WT>", k, ") {\nalag(central)=exp(tl)"),
          paste0("w1=", .lin(-37, -17, "exp(tl)")),
          "} else {\nalag(central)=2*exp(tl)",
          paste0("w1=", .lin(-37, -17, "2*exp(tl)")),
          paste0("}\ncp=", .lin(-1, -1))
        ),
        collapse = "\n"
      )
    }
    .sort <- function(k) rxModelVars(rxode2(.txt(k)))$needSort
    rxode2("d/dt(a)=-k*a")
    .first <- .sort(0.51)
    expect_type(.first, "integer")
    expect_equal(.sort(0.52), .first)
  })

  test_that("rxode2lincmt finds the record a running infusion is read again at", {
    expect_identical(names(.rxode2ptrs())[158L], "rxode2LinCmtReread")
  })

  test_that("a covariate step inside the lag window leaves the derivatives of the dose", {
    skip_if_not("doseCov" %in% rxode2lincmt::.linCmtCapabilities(), "needs a newer rxode2lincmt")
    .m <- .mod()
    .e <- data.frame(
      time = c(0, 0.2, 1, 4, 4.3, 6),
      evid = c(1, 0, 0, 1, 0, 0),
      amt = c(100, 0, 0, 50, 0, 0),
      cmt = "central",
      WT = c(1, 0.4, 0.4, 0.7, 1.3, 1.3)
    )
    .p <- c(cl = 0.4, v = 3, tl = -0.5, bl = 0.3)
    .z <- rxSolve(.m, .p, .e, returnType = "data.frame")
    .fd <- function(n) {
      .f <- function(d) rxSolve(.m, base::replace(.p, n, .p[[n]] + d), .e, returnType = "data.frame")$cp
      (.f(1e-5) - .f(-1e-5)) / 2e-5
    }
    expect_equal(.z$s1, .fd("tl"), tolerance = 1e-6)
    expect_equal(.z$s2, .fd("bl"), tolerance = 1e-6)
  })
})
