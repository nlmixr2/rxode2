rxTest({
  skip_on_cran()

  # The eta-space carry (rxode2lincmt which1 = -30 .. -38) follows what the
  # parameter-space Hessian cannot: parameters that change between records,
  # and a modeled bioavailability on boluses.  The sentinels are written by
  # hand here (an estimator's code generation emits them).
  .etaCarryModel <- function(withF) {
    L <- function(w1, w2, p2 = "0") {
      sprintf("linCmtB(rx__PTR__,t,1,1,1,%d,%d,1,cl,v,%s,0,0,0,ka)", w1, w2, p2)
    }
    E <- 16
    lines <- c(
      "cl <- exp(tcl + eta.cl) * (1 + 0.5 * wt)",
      "v <- exp(tv)",
      "ka <- exp(tka)",
      "fd <- 0.8 * exp(eta.f)",
      paste0("cp <- ", L(-1, -1)),
      paste0("z1 ~ ", L(-30, 0 * E + 0, "cl")), # dcl/deta.cl
      paste0("z2 ~ ", L(-31, (0 * E + 0) * E + 0, "cl")), # d2cl/deta.cl2
      if (withF) paste0("z3 ~ ", L(-37, 0 * E + 1, "fd")), # dF(depot)/deta.f
      if (withF) paste0("z4 ~ ", L(-38, (0 * E + 1) * E + 1, "fd")),
      paste0("z5 ~ ", L(-32, 0)),
      paste0("e1 <- ", L(-33, 0)),
      paste0("e2 <- ", L(-33, 1)),
      paste0("e11 <- ", L(-34, 0 * E + 0)),
      paste0("e12 <- ", L(-34, 0 * E + 1)),
      paste0("e22 <- ", L(-34, 1 * E + 1)),
      if (withF) "f(depot) <- fd"
    )
    rxode2(paste(lines, collapse = "\n"))
  }
  .etaCarryData <- data.frame(
    id = 1,
    time = c(0, 1, 2, 4, 6, 8, 10, 14, 16, 20, 24),
    amt = c(100, 0, 0, 0, 0, 0, 0, 0, 100, 0, 0),
    evid = c(1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0),
    cmt = "depot",
    wt = c(0, 0, 0, 0, 1, 1, 1, 1, 1, 0, 0)
  )
  .etaCarryCheck <- function(m, interp, pairs, data = .etaCarryData) {
    .solve <- function(e) {
      p <- c(tcl = log(2), tv = log(20), tka = log(0.8), eta.cl = e[1], eta.f = e[2])
      as.data.frame(rxSolve(m, p, data, covsInterpolation = interp, addDosing = FALSE))
    }
    e0 <- c(0.1, -0.2)
    h <- 1e-5
    r0 <- .solve(e0)
    .fd <- function(col, j) {
      ep <- e0
      em <- e0
      ep[j] <- ep[j] + h
      em[j] <- em[j] - h
      (.solve(ep)[[col]] - .solve(em)[[col]]) / (2 * h)
    }
    for (pr in pairs) {
      an <- r0[[pr[1]]]
      fd <- .fd(pr[2], as.integer(pr[3]))
      expect_false(anyNA(an))
      expect_lt(max(abs(an - fd)) / max(abs(fd)), 1e-7)
    }
  }

  test_that("eta-space carry: exact with a time-varying covariate, locf and nocb", {
    m <- .etaCarryModel(FALSE)
    for (interp in c("locf", "nocb")) {
      .etaCarryCheck(m, interp, list(c("e1", "cp", "1"), c("e11", "e1", "1")))
    }
  })

  test_that("eta-space carry: exact through a modeled bioavailability (the jump)", {
    m <- .etaCarryModel(TRUE)
    pairs <- list(
      c("e1", "cp", "1"),
      c("e2", "cp", "2"),
      c("e11", "e1", "1"),
      c("e12", "e1", "2"),
      c("e22", "e2", "2")
    )
    for (interp in c("locf", "nocb")) {
      .etaCarryCheck(m, interp, pairs)
    }
  })

  # replace (EVID 5) and multiply (EVID 6) records: the compartment is set to
  # F*amt (eta derivatives amt times F's) or scaled by the factor
  .etaCarryEvents <- function(evid, amt, cmt) {
    data.frame(
      id = 1,
      time = c(0, 1, 2, 4, 6, 8, 10, 10, 12, 14, 16, 20, 24),
      amt = c(100, 0, 0, 0, 0, 0, amt, 0, 0, 0, 100, 0, 0),
      evid = c(1, 0, 0, 0, 0, 0, evid, 0, 0, 0, 1, 0, 0),
      cmt = c(rep("depot", 6), cmt, rep("depot", 6)),
      wt = c(0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 0, 0)
    )
  }

  test_that("eta-space carry: exact through a replace record, with a modeled F", {
    m <- .etaCarryModel(TRUE)
    pairs <- list(
      c("e1", "cp", "1"),
      c("e2", "cp", "2"),
      c("e11", "e1", "1"),
      c("e12", "e1", "2"),
      c("e22", "e2", "2")
    )
    for (interp in c("locf", "nocb")) {
      .etaCarryCheck(m, interp, pairs, data = .etaCarryEvents(5, 50, "depot"))
    }
  })

  test_that("eta-space carry: exact through a multiply record", {
    m <- .etaCarryModel(FALSE)
    pairs <- list(c("e1", "cp", "1"), c("e11", "e1", "1"))
    .etaCarryCheck(m, "locf", pairs, data = .etaCarryEvents(6, 0.5, "central"))
  })

  test_that("eta-space carry: a multiply into a compartment with a modeled F reads NA from it on, or is exact", {
    m <- .etaCarryModel(TRUE)
    p <- c(tcl = log(2), tv = log(20), tka = log(0.8), eta.cl = 0.1, eta.f = -0.1)
    d <- .etaCarryEvents(6, 0.5, "depot")
    r <- as.data.frame(rxSolve(m, p, d, covsInterpolation = "locf", addDosing = FALSE))
    expect_false(anyNA(r$e1[r$time < 10]))
    if (anyNA(r$e1)) {
      expect_true(all(is.na(r$e1[r$time >= 10])))
      expect_true(all(is.na(r$e11[r$time >= 10])))
    } else {
      pairs <- list(
        c("e1", "cp", "1"),
        c("e2", "cp", "2"),
        c("e11", "e1", "1"),
        c("e12", "e1", "2"),
        c("e22", "e2", "2")
      )
      .etaCarryCheck(m, "locf", pairs, data = d)
    }
  })
})
