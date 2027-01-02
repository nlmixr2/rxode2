# One-step adjoints: the declared blocks of the base states (jac$blk) may lack states (pruned tangents)
# and stand in any order; the sweep on the model's own n x n Jacobian gives the gradients of the undeclared, dense one.
# rk4s and ros4s take the same steps with and without the declaration: equal to rounding.  dop853s tests the sensitivity
# of the plain states of a block model only, so its steps differ: equal to the accuracy of the solves.
.prunedCase <- list(
  list(method = "rk4s", tol = 1e-9, equal = 1e-12, nonlinear = FALSE),
  list(method = "ros4s", tol = 1e-8, equal = 1e-10, nonlinear = FALSE),
  list(method = "ros4s", tol = 1e-8, equal = 1e-10, nonlinear = TRUE),
  list(method = "dop853s", tol = 1e-12, equal = 1e-9, nonlinear = FALSE),
  list(method = "dop853s", tol = 1e-12, equal = 1e-9, nonlinear = TRUE)
)
for (.q in .prunedCase) {
  test_that(paste0(.q$method, ": declared blocks that lack states reverse to the dense sweep's gradients"), {
    skip_on_cran()
    .x <- list(
      depot = "-exp(tka+etaka)*depot",
      center = "exp(tka+etaka)*depot - exp(tcl+etacl)*center - exp(tq+etaq)*center + exp(tq+etaq-tvp)*p1",
      p1 = "exp(tq+etaq)*center - exp(tq+etaq-tvp)*p1"
    )
    if (.q$nonlinear) {
      # (dJ/dy and dJ/dtheta of a Rosenbrock step)
      .x$center <- sub("exp(tcl+etacl)*center", "0.02*exp(tcl+etacl)*center*center", .x$center, fixed = TRUE)
    }
    .et <- c("etaka", "etacl", "etaq")
    # the depot reads no eta but etaka: its other tangents are left out
    .has <- function(s, e) s != "depot" || e == "etaka"
    .sn <- function(s, e) sprintf("rx_as_%s_%s", s, e)
    .tan <- function(s, e) {
      .ex <- parse(text = .x[[s]])[[1]]
      .t <- deparse(D(.ex, e), width.cutoff = 500L)
      for (.j in names(.x)) {
        .dj <- deparse(D(.ex, .j), width.cutoff = 500L)
        if (.dj != "0" && .has(.j, e)) {
          .t <- c(.t, sprintf("(%s)*%s", .dj, .sn(.j, e)))
        }
      }
      sprintf("d/dt(%s) = %s", .sn(s, e), paste(.t, collapse = " + "))
    }
    .p <- c(tka = 0.2, tcl = -2, tq = -2.5, tvp = 0.7, trate = 3, etaka = 0.1, etacl = -0.05, etaq = 0.08)
    .grid <- expand.grid(s = names(.x), e = .et, stringsAsFactors = FALSE)
    .grid <- .grid[mapply(.has, .grid$s, .grid$e), ]
    .obs <- c(0.5, 1, 2, 4, 8, 13, 24)
    .events <- list(
      bolus = list(et(amt = 100, cmt = "depot", ii = 12, addl = 1), character(0)),
      # the infusion's forcing is read from the stage costates of the block sweep
      infusion = list(et(amt = 100, cmt = "center", rate = -1), "rate(center) = exp(trate)")
    )
    for (.case in names(.events)) {
      .ev <- as.data.frame(et(.events[[.case]][[1]], .obs))
      .ev$id <- 1L
      for (.rev in c(FALSE, TRUE)) {
        .g <- if (.rev) .grid[rev(seq_len(nrow(.grid))), ] else .grid
        .txt <- paste(
          c(
            sprintf("param(%s)", paste(names(.p), collapse = ", ")),
            sprintf("d/dt(%s) = %s", names(.x), unlist(.x)),
            .events[[.case]][[2]],
            mapply(.tan, .g$s, .g$e)
          ),
          collapse = "\n"
        )
        .cs <- c("tka", "trate"[.case == "infusion"], unique(.g$e)) # (the etas of the tangents last)
        .e <- .rxAdjointExpand(
          .txt,
          .cs,
          stiff = .rxAdjointMethodStiff(.q$method),
          stiffSp = .rxAdjointMethodStiff(.q$method),
          slots = FALSE,
          jac = FALSE
        )
        .mod <- rxode2(.e$text)
        .st <- .e$st
        if (is.null(.st)) {
          .st <- c(names(.x), mapply(.sn, .g$s, .g$e))
        }
        .blk <- t(vapply(.et, function(e) match(.sn(.st, e), .st, nomatch = 0L) - 1L, integer(length(.st))))
        expect_identical(sum(.blk < 0 & rep(.st %in% names(.x), each = 3L)), 2L)
        .jl <- list(
          model = .rxAdjointVjpModel(.mod, .e$jacComp$text),
          row = .e$jacComp$row,
          col = .e$jacComp$col,
          val = .e$jacComp$val,
          h2 = .e$jacComp$h2
        )
        set.seed(5)
        # one set on every state, one on the model states alone
        .m <- matrix(rnorm(length(.obs) * length(.st)), length(.obs))
        .m2 <- .m
        .m2[, !(.st %in% names(.x))] <- 0
        .run <- function(jac) {
          .rxAdjointSeeded(
            .mod,
            .p,
            .ev,
            NULL,
            .e$np,
            passes = list(list(list(.m), list(.m2))),
            method = .q$method,
            atol = .q$tol,
            rtol = .q$tol,
            jac = jac
          )
        }
        .d <- .run(.jl)
        .b <- .run(c(.jl, list(blk = .blk)))
        expect_equal(c(.d$ok, .b$ok), c(1L, 1L), label = paste(.case, .rev, "ok"))
        for (.k in 1:2) {
          .gd <- .d$grad[[1]][[.k]]
          expect_gt(max(abs(.gd)), 1e-3)
          expect_lt(max(abs(.b$grad[[1]][[.k]] - .gd)) / max(abs(.gd)), .q$equal, label = paste(.case, .rev, "set", .k))
        }
      }
    }
  })
}
