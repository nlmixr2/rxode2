test_that("linCmtA() in the branches of ifelse() runs on every row (same as the blend form)", {
  skip_on_cran()
  .lc <- paste0("linCmtA(rx__PTR__,t,2,1,1,-1,1,rx_expr_1,rx_expr_0,0,0,0,0,rx_expr_2)")
  .pre <- paste0("param(tka,tcl,tv,WT);\nrx_expr_0~exp(tv);\nrx_expr_1~exp(tcl);\n", "rx_expr_2~exp(tka);\n")
  .post <- ";\ncmt(cp);\ncmt(eff);\ndvid(3,4);\n"
  .tern <- rxode2(paste0(.pre, "rx_pred_=ifelse((CMT==4),5*", .lc, ",ifelse((CMT==3),700*", .lc,
                         "/WT,0))", .post))
  .blend <- rxode2(paste0(.pre, "rx_pred_=(CMT==4)*5*", .lc, "+(CMT==3)*700*", .lc, "/WT", .post))
  .d <- rbind(
    data.frame(id = 1, time = 0, evid = 1, amt = 320, cmt = 1, WT = 70),
    data.frame(id = 1, time = c(1, 2, 4), evid = 0, amt = 0, cmt = 3, WT = 70),
    data.frame(id = 1, time = c(1, 2, 4), evid = 0, amt = 0, cmt = 4, WT = 70)
  )
  .d <- .d[order(.d$time, -.d$evid), ]
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .s1 <- rxSolve(.tern, .d, .p, returnType = "data.frame")
  .s2 <- rxSolve(.blend, .d, .p, returnType = "data.frame")
  expect_true(all(.s2$rx_pred_ > 0))
  expect_equal(.s1$rx_pred_, .s2$rx_pred_)
})

test_that("linCmt() reached in one branch of an if/else statement runs on every row", {
  skip_on_cran()
  .d <- rbind(
    data.frame(id = 1, time = 0, evid = 1, amt = 320, cmt = 1, WT = 70),
    data.frame(id = 1, time = c(1, 2, 4), evid = 0, amt = 0, cmt = 3, WT = 70),
    data.frame(id = 1, time = c(1, 2, 4), evid = 0, amt = 0, cmt = 4, WT = 70)
  )
  .d <- .d[order(.d$time, -.d$evid), ]
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .pre <- "ka=exp(tka);cl=exp(tcl);v=exp(tv);\n"
  .hoist <- rxode2(paste0(.pre, "lc <- linCmt(); if (CMT==4) { y <- 5*lc } else { y <- 0 }"))
  .one <- rxode2(paste0(.pre, "if (CMT==4) { y <- 5*linCmt() } else { y <- 0 }"))
  .s1 <- rxSolve(.hoist, .d, .p, returnType = "data.frame")
  .s2 <- rxSolve(.one, .d, .p, returnType = "data.frame")
  expect_true(all(.s1$y[.d$cmt[-1] == 4] > 0))
  expect_equal(.s2$y, .s1$y)
  .lc <- "linCmtA(rx__PTR__,t,2,1,1,-1,1,rx_expr_1,rx_expr_0,0,0,0,0,rx_expr_2)"
  .raw <- paste0("param(tka,tcl,tv,WT);\nrx_expr_0~exp(tv);\nrx_expr_1~exp(tcl);\nrx_expr_2~exp(tka);\n")
  .m1 <- rxode2(paste0(.raw, "y=0;\nif(CMT==3){y=700*", .lc, "/WT}else if(CMT==4){y=5*", .lc, "}"))
  .m2 <- rxode2(paste0(.raw, "lc=", .lc, ";\nif(CMT==3){y=700*lc/WT}else if(CMT==4){y=5*lc}else{y=0}"))
  .r1 <- rxSolve(.m1, .d, .p, returnType = "data.frame")
  expect_true(all(.r1$y[.r1$time > 0] > 0))
  expect_equal(.r1$y, rxSolve(.m2, .d, .p, returnType = "data.frame")$y)
})

.lcData <- function() {
  .d <- rbind(
    data.frame(id = 1, time = 0, evid = 1, amt = 320, cmt = 1, WT = 70),
    data.frame(id = 1, time = c(1, 2, 4), evid = 0, amt = 0, cmt = 3, WT = 70),
    data.frame(id = 1, time = c(1, 2, 4), evid = 0, amt = 0, cmt = 4, WT = 70),
    data.frame(id = 1, time = c(3, 5), evid = 0, amt = 0, cmt = 5, WT = 70)
  )
  .d[order(.d$time, -.d$evid), ]
}

test_that("linCmt() in conditional code gives the hoisted result for every branch layout", {
  skip_on_cran()
  .d <- .lcData()
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .pre <- "ka=exp(tka);cl=exp(tcl);v=exp(tv);\n"
  .run <- function(.m) rxSolve(rxode2(paste0(.pre, .m)), .d, .p, returnType = "data.frame")$y
  .ref <- .run("lc <- linCmt(); y <- 0; if (CMT==4) { y <- 5*lc } else if (CMT==3) { y <- 7*lc/WT }")
  expect_true(all(.ref[.d$cmt[-1] == 4] > 0))
  # one call in a branch, the other branches and rows taking no branch
  expect_equal(.run("y <- 0; if (CMT==4) { y <- 5*linCmt() }")[.d$cmt[-1] == 4], .ref[.d$cmt[-1] == 4])
  expect_equal(.run("y <- ifelse(CMT==4, 5*linCmt(), 0)")[.d$cmt[-1] == 4], .ref[.d$cmt[-1] == 4])
  expect_equal(.run("y <- ifelse(CMT==4, 5, ifelse(CMT==3, 7/WT, 0))*linCmt()"), .ref)
  # while: the loop is skipped on some rows
  .w <- .run("y <- 0; i <- 0; while (i < 1 && CMT==4) { y <- 5*linCmt(); i <- i + 1 }")
  expect_equal(.w[.d$cmt[-1] == 4], .ref[.d$cmt[-1] == 4])
  # else-if chain written with the raw call in two places
  .lc <- "linCmtA(rx__PTR__,t,2,1,1,-1,1,cl,v,0,0,0,0,ka)"
  .m <- paste0("y=0;\nif(CMT==4){y=5*", .lc, "}else if(CMT==3){y=7*", .lc, "/WT}")
  expect_equal(.run(.m), .ref)
})

test_that("linCmt() in a branch with an ODE that reads its amount", {
  skip_on_cran()
  .d <- .lcData()
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .pre <- "ka=exp(tka);cl=exp(tcl);v=exp(tv);\nd/dt(eff) <- -0.3*eff + 0.1*central;\n"
  .run <- function(.m) rxSolve(rxode2(paste0(.pre, .m)), .d, .p, returnType = "data.frame")
  .a <- .run("lc <- linCmt(); if (CMT==4) { y <- 5*lc } else { y <- eff }")
  .b <- .run("if (CMT==4) { y <- 5*linCmt() } else { y <- eff }")
  expect_equal(.b$y, .a$y)
  expect_equal(.b$eff, .a$eff)
})

test_that("linCmt() in a branch with arguments assigned by an earlier if/else statement", {
  skip_on_cran()
  .d <- .lcData()
  .d <- rbind(.d, transform(.d, id = 2, WT = 90))
  .d <- .d[order(.d$id, .d$time, -.d$evid), ]
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .run <- function(.m) rxSolve(rxode2(.m), .d, .p, returnType = "data.frame")$y
  .pre <- "ka=exp(tka);v=exp(tv);\n"
  .iel <- "if (WT > 70) { cl <- exp(tcl) } else { cl <- 2*exp(tcl) }\n"
  .ref <- .run(paste0(.pre, .iel, "lc <- linCmt(); y <- 0; if (CMT==4) { y <- 5*lc }"))
  .on4 <- .d$cmt[.d$evid == 0] == 4
  expect_true(all(.ref[.on4] > 0))
  expect_false(isTRUE(all.equal(.ref[.on4 & .d$id[.d$evid == 0] == 1], .ref[.on4 & .d$id[.d$evid == 0] == 2])))
  expect_equal(.run(paste0(.pre, .iel, "y <- 0; if (CMT==4) { y <- 5*linCmt() }"))[.on4], .ref[.on4])
  # an argument changed by an if statement without else, then a call in a nested branch
  .m <- paste0(.pre, "cl <- 2*exp(tcl); if (WT > 70) cl <- exp(tcl)\ny <- 0; if (CMT==4) { y <- 5*linCmt() }")
  expect_equal(.run(.m)[.on4], .ref[.on4])
  # the call in an ifelse() after the same if/else statement
  .m <- paste0(.pre, .iel, "y <- ifelse(CMT==4, 5*linCmt(), 0)")
  expect_equal(.run(.m)[.on4], .ref[.on4])
})

test_that("linCmt() in a branch that assigns its own argument is refused", {
  skip_on_cran()
  .pre <- "ka=exp(tka);v=exp(tv);\n"
  expect_error(rxode2(paste0(.pre, "y <- 0; if (CMT==4) { cl <- exp(tcl); y <- 5*linCmt() }")), "'cl'")
  expect_error(
    rxode2(paste0(.pre, "cl <- exp(tcl); y <- 0; ",
                             "if (CMT==4) { cl <- 2*cl; y <- 5*linCmt() }")),
    "'cl'"
  )
  # assigned above the conditional: fine
  expect_s3_class(rxode2(paste0(.pre, "cl <- exp(tcl); y <- 0; if (CMT==4) { y <- 5*linCmt() }")), "rxode2")
})

test_that("linCmt() behind a short-circuit && runs the row solve on every row", {
  skip_on_cran()
  .d <- .lcData()
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .pre <- "ka=exp(tka);cl=exp(tcl);v=exp(tv);\n"
  .run <- function(.m) rxSolve(rxode2(paste0(.pre, .m)), .d, .p, returnType = "data.frame")$y
  .ref <- .run("lc <- linCmt(); y <- 0; if (CMT==4 && lc > 0) { y <- 5*lc }")
  .on4 <- .d$cmt[-1] == 4
  expect_true(all(.ref[.on4] > 0))
  .lc <- "linCmtA(rx__PTR__,t,2,1,1,-1,1,cl,v,0,0,0,0,ka)"
  expect_equal(.run(paste0("y=0;\nif(CMT==4 && ", .lc, " > 0){y=5*", .lc, "}"))[.on4], .ref[.on4])
})

test_that("linCmt() in a later branch that assigns its own argument is refused", {
  skip_on_cran()
  .pre <- "ka=exp(tka);v=exp(tv);cl=exp(tcl);\n"
  .lc <- "linCmtA(rx__PTR__,t,2,1,1,-1,1,cl,v,0,0,0,0,ka)"
  expect_error(
    rxode2(paste0(.pre, "y=0;\nif(CMT==3){y=7*", .lc, "}else if(CMT==4){cl=2*cl;\ny=5*", .lc, "}")),
    "'cl'"
  )
  # the refusal leaves the parser ready for the next model
  expect_s3_class(rxode2(paste0(.pre, "y <- 0; if (CMT==4) { y <- 5*linCmt() }")), "rxode2")
})

test_that("linCmt() in a branch below an ODE that reads its amount above an argument", {
  skip_on_cran()
  .d <- .lcData()
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .pre <- "ka=exp(tka);v=exp(tv);\nd/dt(eff) <- -0.3*eff + 0.1*central;\ncl=exp(tcl);\n"
  .run <- function(.m) {
    suppressWarnings(rxSolve(rxode2(paste0(.pre, .m)), .d, .p, returnType = "data.frame"))
  }
  .a <- .run("lc <- linCmt(); y <- 0; if (CMT==4) { y <- 5*lc }")
  .b <- .run("y <- 0; if (CMT==4) { y <- 5*linCmt() }")
  expect_equal(.b$y, .a$y)
  expect_equal(.b$eff, .a$eff)
})

test_that("a covariate around a linCmt() call that d/dt() does not use does not restart the solver", {
  skip_on_cran()
  .d <- .lcData()
  .p <- c(tka = 0.4, tcl = 1, tv = 3.4)
  .pre <- "ka=exp(tka);v=exp(tv);cl=exp(tcl);\n"
  .vars <- function(.m) {
    attr(rxModelVars(rxode2(paste0(.pre, .m)))$flags, "solveVars")
  }
  .ode <- "d/dt(eff) <- -0.3*eff + 0.1*central;\n"
  expect_false("CMT" %in% .vars(paste0(.ode, "y <- 0; if (CMT==4) { y <- 5*linCmt() }")))
  expect_false("CMT" %in% .vars(paste0(.ode, "y <- ifelse(CMT==4, 5*linCmt(), 0)")))
  # here d/dt() reads what the branch assigns
  expect_true("CMT" %in% .vars(paste0("y <- 0; if (CMT==4) { y <- 5*linCmt() }\nd/dt(eff) <- -0.3*eff + y;")))
  # here the line that calls linCmt() is itself a d/dt()
  expect_true("CMT" %in% .vars("d/dt(eff) <- -0.3*eff + (CMT==4)*linCmt();"))
  # here the branches make different calls, so CMT changes the amounts
  .lc <- function(.cl) paste0("linCmtA(rx__PTR__,t,2,1,1,-1,1,", .cl, ",v,0,0,0,0,ka)")
  expect_true(
    "CMT" %in% .vars(paste0("cl2=2*cl;\ny=0;\nif(CMT==4){y=5*", .lc("cl"), "}else{y=", .lc("cl2"), "}\n", .ode))
  )
})
