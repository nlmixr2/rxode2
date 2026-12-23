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
      as.data.frame(rxSolve(mod, e, params = q, method = method, atol = 1e-12, rtol = 1e-12,
                            ssAtol = 1e-11, ssRtol = 1e-11, maxSS = 5000, maxsteps = 1e6))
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
})
