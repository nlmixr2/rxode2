rxTest({
  test_that("a later steady-state dose restarts the tangents of states with initial conditions", {
    # r + rc/V is conserved, so the steady state depends on where its search
    # starts: r(0) is applied there again, rc and the other states are kept.
    txt <- "d/dt(depot)=-ka*depot
      d/dt(central)=ka*depot-k*central-kon*central*r*V+koff*rc
      d/dt(r)=-kon*central*r+koff*rc/V
      d/dt(rc)=kon*central*r*V-koff*rc
      r(0)=exp(tb)"
    p <- c(ka = 1.2, k = 0.3, tb = 2, kon = 0.02, koff = 0.5, V = 3)
    m <- rxode2(txt)
    ms <- rxode2(txt, calcSens = names(p))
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
    for (e in names(ev)) {
      fd <- sapply(names(p), function(n) {
        h <- 3e-5 * p[[n]]
        u <- d <- p
        u[n] <- u[n] + h
        d[n] <- d[n] - h
        (solve(m, ev[[e]], u, "dop853")$central - solve(m, ev[[e]], d, "dop853")$central) / (2 * h)
      })
      for (method in c("liblsoda", "dop853")) {
        s <- solve(ms, ev[[e]], p, method)
        for (n in names(p)) {
          expect_equal(s[[paste0("rx__sens_central_BY_", n, "__")]], fd[, n],
                       tolerance = 1e-4, info = paste(e, method, n))
        }
      }
    }
  })
})
