# The contracted second-order set of a seeded sweep (.rxAdjointExpand(contract = ), src/adjContract.h) against the
# forward sensitivities of the same model and data.  The solve is nlmixr2est's: x, S_d = dx/dh_d along every direction,
# s = sum_kl W_kl x_kl (k, l the etas) and the second-order tangents (eta, any).  The seeds are sum_o c_o . z(t_o) with
# z = S_1 .. S_q, x, s and S_q+1 ..; the pair rows of the first q + 1 are third- and second-order sensitivities, those of
# s the differences (order 6) of sum_kl W_kl x_kla.
.conSn <- function(x, ...) paste0("rx__sens_", x, "_BY_", paste(c(...), collapse = "_BY_"), "__")
.conAs <- function(x, d) sprintf("rx_as_%s_%s", x, d)
.conSg <- function(x) sprintf("rx_sg_%s", x)
.conDp <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = "")
# the total derivative of e along d; nm(x): the tangent of the state x along it
.conD <- function(e, st, d, nm) {
  .r <- .conDp(D(e, d))
  for (.j in st) {
    .g <- D(e, .j)
    if (!identical(.g, 0)) .r <- sprintf("%s + (%s)*%s", .r, .conDp(.g), nm(.j))
  }
  .r
}
# the contraction of e; nm(x, d): the tangent of x along d
.conSum <- function(e, st, eta, nm) {
  .r <- .conD(e, st, "no__", .conSg)
  for (.k in seq_along(eta)) {
    for (.l in seq_along(eta)) {
      .e1 <- str2lang(.conD(e, st, eta[.k], function(.j) nm(.j, eta[.k])))
      .w <- sprintf("w%d%d", min(.k, .l), max(.k, .l))
      .r <- sprintf("%s + %s*(%s)", .r, .w, .conD(.e1, st, eta[.l], function(.j) nm(.j, eta[.l])))
    }
  }
  .r
}
.conPar <- c("tka", "tcl", "tv", "eka", "ecl", "th")
.conEqs <- c(
  depot = "-exp(tka+eka)*depot",
  central = "exp(tka+eka)*depot - exp(tcl+ecl-tv)*central*(1 + central/(50 + central))"
)
# f: the equations; extra: dosing modifiers; ini: initial values; eta: the contracted directions; theta: the others;
# ref: with the model of .conRef(); G: an output of (x, parameters): the sets are then seeded on its derivatives dG/dh_d, on G and on its contraction
.conModel <- function(
  extra = character(0),
  f = .conEqs,
  ini = character(0),
  eta = c("eka", "ecl"),
  theta = character(0),
  G = NULL,
  ref = TRUE
) {
  .st <- names(f)
  .n <- length(.st)
  .dirs <- c(eta, theta)
  .w <- unlist(lapply(seq_along(eta), function(.l) sprintf("w%d%d", seq_len(.l), .l)))
  .ode <- function(s, r) sprintf("d/dt(%s) = %s", s, r)
  .i0 <- function(s, r) sprintf("%s(0) = %s", s, r)
  .prm <- function(w = NULL) sprintf("param(%s)", paste(c(.conPar, w), collapse = ", "))
  .ex <- lapply(f, str2lang)
  .ix <- lapply(ini, str2lang)
  .base <- paste(c(.prm(), .ode(.st, f), .i0(names(ini), ini), extra), collapse = "\n")
  .fw <- if (ref) rxode2(.base, calcSens = .dirs, calcSens2 = .dirs, calcSens3 = .dirs)
  # the solve's own model: the second-order states of (eta, any), each pair once
  .lines <- strsplit(rxNorm(rxode2(.base, calcSens = .dirs, calcSens2 = .dirs)), "\n", fixed = TRUE)[[1]]
  .of <- sub("^(d/dt\\()?(.*?)(\\)|\\(0\\)).*$", "\\2", .lines, perl = TRUE)
  .by <- lapply(strsplit(sub("__$", "", .of), "_BY_", fixed = TRUE), `[`, -1L)
  .keep <- vapply(
    .by,
    function(.b) length(.b) < 2L || (.b[2] %in% eta && (!(.b[1] %in% eta) || match(.b[1], eta) >= match(.b[2], eta))),
    TRUE
  )
  .isO <- startsWith(.lines, "d/dt(")
  .isI <- grepl("^[^=]*\\(0\\)=", .lines)
  .two <- lengths(.by) == 2L
  .sum <- function(nm) {
    c(
      .ode(.conSg(.st), vapply(.ex, .conSum, "", .st, eta, nm)),
      .i0(.conSg(names(ini)), vapply(.ix, .conSum, "", .st, eta, nm))
    )
  }
  .text <- paste(
    c(
      .prm(.w),
      .lines[!.isO & !.isI & !startsWith(.lines, "param")],
      .lines[.isO & !.two],
      .sum(.conSn),
      .lines[.isO & .two & .keep],
      .lines[.isI & .keep]
    ),
    collapse = "\n"
  )
  # z as plain states, for the companion
  .s1 <- function(e, d) vapply(e, function(.e) .conD(.e, .st, d, function(.j) .conAs(.j, d)), "")
  .z <- c(
    .prm(.w),
    .ode(.st, f),
    unlist(lapply(.dirs, function(.d) .ode(.conAs(.st, .d), .s1(.ex, .d)))),
    .sum(.conAs),
    extra,
    .i0(names(ini), ini),
    unlist(lapply(.dirs, function(.d) .i0(.conAs(names(ini), .d), .s1(.ix, .d))))
  )
  .out <- "0"
  if (!is.null(G)) {
    .g <- str2lang(G)
    .out <- c(.s1(list(.g), eta[1]), .s1(list(.g), eta[2]), G, .conSum(.g, .st, eta, .conAs))
    .out <- c(.out, unlist(lapply(theta, function(.d) .s1(list(.g), .d))))
  }
  .x <- .rxAdjointExpand(
    rxModelVars(paste(.z, collapse = "\n")),
    character(0),
    slots = FALSE,
    jac = FALSE,
    hvp = .dirs,
    outputs = stats::setNames(.out, paste0("o", seq_along(.out))),
    hess = TRUE,
    contract = list(sum = .conSg(.st), skip = as.vector(outer(.st, theta, .conAs)), over = .st)
  )
  .m <- rxode2(.text, eventSens = "jump")
  .state <- rxModelVars(.m)$state
  .zn <- c(.st, unlist(lapply(.dirs, function(.d) .conSn(.st, .d))), .conSg(.st))
  stopifnot(identical(.state[seq_along(.zn)], .zn))
  .tan <- matrix(-1L, length(.dirs), length(.zn))
  for (.a in seq_along(.dirs)) {
    .tan[.a, seq_len(.n)] <- match(.conSn(.st, .dirs[.a]), .state) - 1L
    for (.l in seq_along(eta)) {
      .tan[.a, .n * .l + seq_len(.n)] <- match(.conSn(.st, .dirs[max(.a, .l)], .dirs[min(.a, .l)]), .state) - 1L
    }
  }
  .blk <- t(vapply(
    seq_len(length(.dirs) + 1L),
    function(.b) c(seq_len(.n) + .b * .n - 1L, rep(-1L, length(.zn) - .n)),
    integer(length(.zn))
  ))
  list(
    m = .m,
    fw = .fw,
    st = .st,
    eta = eta,
    theta = theta,
    dirs = .dirs,
    tan = .tan,
    state = .state,
    G = G,
    h2 = .x$jacComp$h2,
    jac = c(
      list(model = .rxAdjointVjpModel(.m, .x$jacComp$text)),
      .x$jacComp[c("row", "col", "val", "h2")],
      list(blk = .blk)
    )
  )
}
.conP <- data.frame(
  tka = c(0.3, 0.1, 0.5),
  tcl = c(1, 1.2, 0.8),
  tv = 3,
  eka = c(0.1, -0.2, 0.05),
  ecl = c(-0.05, 0.15, 0.1),
  th = c(0.1, 0.2, -0.1)
)
.conW <- lapply(1:3, function(.i) matrix(c(0.45, 0.05, 0.05, 0.4) + 0.05 * (.i - 1) * c(1, -1, -1, 2), 2))
.conA <- function(M, W = .conW) {
  .q <- seq_along(M$eta)
  matrix(vapply(W, function(.w) as.vector(solve(2 * .w[.q, .q])), numeric(length(.q)^2)), ncol = length(W))
}
.conCtl <- function(tol) {
  list(
    atol = tol,
    rtol = tol,
    atolSens = tol,
    rtolSens = tol,
    ssAtol = tol,
    ssRtol = tol,
    ssAtolSens = tol,
    ssRtolSens = tol,
    maxSS = 100000L
  )
}
# dose records (columns as in the data) with the observations of `n` subjects
.conEv <- function(
  ...,
  n = 3L,
  obs = list(c(0.5, 1, 2, 4, 6, 8, 12, 16), c(0.25, 2, 4, 5, 9, 12, 14), c(1, 3, 4, 7, 10, 13))
) {
  .d <- data.frame(..., stringsAsFactors = FALSE)
  for (.v in setdiff(c("amt", "rate", "ii", "ss"), names(.d))) {
    .d[[.v]] <- 0
  }
  if (is.null(.d$evid)) {
    .d$evid <- 1
  }
  .c <- c("time", "amt", "rate", "ii", "ss", "cmt", "evid")
  do.call(
    rbind,
    lapply(seq_len(n), function(.i) {
      .o <- data.frame(time = obs[[.i]], amt = 0, rate = 0, ii = 0, ss = 0, cmt = "central", evid = 0)
      .x <- rbind(.d[, .c], .o)
      cbind(id = .i, .x[order(.x$time, .x$evid == 0), ])
    })
  )
}
# the covers' numbers: one matrix (observations x states) per subject
.conSeed <- function(M, ev) {
  .n <- table(ev$id[ev$evid == 0])
  lapply(.n, function(.k) matrix(sin(1.3 * seq_len(.k * (if (is.null(M$G)) length(M$st) else 1L))), .k))
}
# the sweep: list(pair = per set the rows, ok, warn, info)
# (warn: what the solve says of its subjects)
.conSweep <- function(M, ev, A = .conA(M, .conW[unique(ev$id)]), cores = 1L, tol = 1e-11, ...) {
  .cc <- .conSeed(M, ev)
  .ids <- unique(ev$id)
  .ns <- length(M$state)
  .q <- length(M$eta)
  .at <- c(lapply(M$eta, function(.e) .conSn(M$st, .e)), list(M$st), list(.conSg(M$st)))
  .at <- c(.at, lapply(M$theta, function(.e) .conSn(M$st, .e)))
  .cover <- lapply(.at, function(.a) {
    lapply(unname(.cc), function(.m) {
      .z <- matrix(0, nrow(.m), .ns)
      if (is.null(M$G)) {
        .z[, match(.a, M$state)] <- .m
      }
      .z
    })
  })
  .pairs <- list(tan = M$tan, par = seq_along(M$dirs) - 1L, all = TRUE, contract = A)
  if (!is.null(M$G)) {
    .pairs$outSeed <- list(lapply(seq_along(.at), function(.k) {
      lapply(unname(.cc), function(.m) {
        .z <- matrix(0, nrow(.m), length(.at))
        .z[, .k] <- .m
        .z
      })
    }))
    .pairs$seedCover <- TRUE
  }
  # the weights as parameters w<k><l>, k <= l
  .ut <- which(upper.tri(diag(.q), diag = TRUE), arr.ind = TRUE)
  .w <- matrix(vapply(.conW[.ids], function(.w) as.matrix(.w)[.ut], numeric(nrow(.ut))), ncol = nrow(.ut), byrow = TRUE)
  colnames(.w) <- sprintf("w%d%d", .ut[, 1], .ut[, 2])
  .warn <- utils::capture.output(
    .r <- do.call(
      .rxAdjointSeeded,
      c(
        list(
          M$m,
          cbind(.conP[.ids, ], .w),
          ev,
          NULL,
          0L,
          method = "liblsodaadj",
          allBase = TRUE,
          cores = cores,
          passes = list(.cover),
          jac = M$jac,
          pairs = .pairs
        ),
        .conCtl(tol),
        list(...)
      )
    )
  )
  .warn <- grep("^\\[", .warn, value = TRUE)
  list(pair = .r$pairK[[1]], ok = .r$ok, warn = .warn, info = .r$info)
}
# the same rows of the sets 1 .. q + 2 from the forward sensitivities
.conRef <- function(M, ev, h = 1.5e-3) {
  .cc <- .conSeed(M, ev)
  .ids <- unique(ev$id)
  .nd <- length(M$dirs)
  .q <- length(M$eta)
  .pr <- do.call(c, lapply(seq_len(.nd), function(.a) lapply(.a:.nd, function(.b) c(.a, .b))))
  # per subject the first derivative along a of every set's objective, at the parameters p
  .z <- c(M$st, unlist(lapply(M$dirs, function(.d) .conSn(M$st, .d))), .conSg(M$st))
  .g <- if (!is.null(M$G)) str2lang(M$G)
  .e <- if (!is.null(M$G)) {
    lapply(
      c(
        vapply(M$eta, function(.d) .conD(.g, M$st, .d, function(.j) .conSn(.j, .d)), ""),
        M$G,
        .conSum(.g, M$st, M$eta, .conSn)
      ),
      str2lang
    )
  } else {
    lapply(c(lapply(M$eta, function(.d) .conSn(M$st, .d)), list(M$st), list(.conSg(M$st))), function(.v) {
      lapply(.v, as.name)
    })
  }
  .first <- function(p) {
    .s <- as.data.frame(do.call(rxSolve, c(list(M$fw, p, ev, method = "liblsoda", addDosing = FALSE), .conCtl(1e-13))))
    if (is.null(.s$id)) {
      .s$id <- .ids
    }
    array(
      unlist(lapply(M$dirs, function(.a) {
        .nm <- function(.j) {
          if (.j %in% .conSg(M$st)) {
            paste0(.j, "_t")
          } else if (.j %in% M$st) {
            .conSn(.j, .a)
          } else {
            sub("__$", paste0("_BY_", .a, "__"), .j)
          }
        }
        .d <- lapply(.e, function(.x) {
          lapply(if (is.list(.x)) .x else list(.x), function(.y) str2lang(.conD(.y, .z, .a, .nm)))
        })
        lapply(.d, function(.x) {
          vapply(
            seq_along(.ids),
            function(.i) {
              .si <- .s[.s$id == .ids[.i], ]
              .v <- c(as.list(.si[match(ev$time[ev$id == .ids[.i] & ev$evid == 0], .si$time), ]), as.list(p[.i, ]))
              .w <- .conW[[.ids[.i]]]
              .v[c("w11", "w12", "w22")] <- .w[c(1, 3, 4)]
              for (.j in M$st) {
                .o <- 0
                .t <- 0
                for (.k in seq_len(.q)) {
                  for (.l in seq_len(.q)) {
                    .o <- .o + .w[.k, .l] * .v[[.conSn(.j, M$dirs[.k], M$dirs[.l])]]
                    .t <- .t + .w[.k, .l] * .v[[.conSn(.j, M$dirs[.k], M$dirs[.l], .a)]]
                  }
                }
                .v[[.conSg(.j)]] <- .o
                .v[[paste0(.conSg(.j), "_t")]] <- .t
              }
              sum(.cc[[.i]] * vapply(.x, function(.y) eval(.y, .v), numeric(nrow(.cc[[.i]]))))
            },
            0
          )
        })
      })),
      c(length(.ids), .q + 2L, .nd)
    )
  }
  .p <- .conP[.ids, ]
  .d2 <- lapply(M$dirs, function(.b) {
    .o <- 0
    for (.j in 1:3) {
      for (.s in c(1, -1)) {
        .x <- .p
        .x[[.b]] <- .x[[.b]] + .s * .j * h
        .o <- .o + .s * c(45, -9, 1)[.j] / 60 / h * .first(.x)
      }
    }
    .o
  })
  lapply(seq_len(.q + 2L), function(.k) {
    matrix(vapply(.pr, function(.ab) .d2[[.ab[2]]][, .k, .ab[1]], numeric(length(.ids))), length(.ids))
  })
}
# the largest difference, relative to the largest entry of the subject's row (absolute for a row of zeros)
.conErr <- function(r, ref) {
  max(vapply(
    seq_along(ref),
    function(.k) max(apply(abs(r$pair[[.k]] - ref[[.k]]), 1, max) / pmax(1e-2, apply(abs(ref[[.k]]), 1, max))),
    0
  ))
}
