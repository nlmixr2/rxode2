# The contracted second-order states sigma_j = sum_kl W_kl d2x_j/deta_k deta_l of the seeded adjoint (#2219):
# a reference model of x, its tangents rx_as_* and sigma rx_sg_* from rxode2's own first- and second-order
# sensitivity equations, with the dose jumps of .rxAdjointDoseTangents(contracted =).

.ctTan <- function(j, k) paste0("rx_as_", j, "_", k)
.ctSg <- function(j) paste0("rx_sg_", j)
.ctWn <- function(dirs) function(k, l) sprintf("rx_lw_%d_%d_", match(k, dirs), match(l, dirs))
.ctS1 <- function(j, k) sprintf("rx__sens_%s_BY_%s__", j, k)
.ctS2 <- function(j, k, l) sprintf("rx__sens_%s_BY_%s_BY_%s__", j, k, l)
.ctSub <- function(x, from, to) {
  for (.i in seq_along(from)) {
    x <- gsub(from[.i], to[.i], x, fixed = TRUE)
  }
  x
}

# x, its tangents and sigma, from rxode2's own first- and second-order sensitivity equations
.ctModel <- function(base, dirs, kind = "bolus") {
  .m2 <- rxode2(base, calcSens = dirs, calcSens2 = dirs)
  .st <- rxModelVars(rxode2(base))$state
  .l <- strsplit(rxNorm(.m2), "\n", fixed = TRUE)[[1]]
  .rhs <- function(nm) {
    .x <- .l[startsWith(.l, paste0("d/dt(", nm, ")="))]
    sub(";$", "", sub("^[^=]*=", "", .x))
  }
  .grid <- expand.grid(k = dirs, l = dirs, j = .st, stringsAsFactors = FALSE)
  .all2 <- .ctS2(.grid$j, .grid$k, .grid$l)
  .t1 <- unlist(lapply(.st, function(j) vapply(dirs, function(k) .ctS1(j, k), "")))
  .ren1 <- function(x) .ctSub(x, .t1, unlist(lapply(.st, function(j) .ctTan(j, dirs))))
  .w <- .ctWn(dirs)
  .sig <- vapply(
    .st,
    function(j) {
      # sum_kl W_kl g_jkl, plus J sigma read off the (1, 1) equation
      .g <- vapply(
        seq_len(nrow(.grid)),
        function(i) {
          if (.grid$j[i] != j) {
            return(NA_character_)
          }
          .k <- .grid$k[i]
          .lb <- .grid$l[i]
          .a <- min(match(c(.k, .lb), dirs))
          .b <- max(match(c(.k, .lb), dirs))
          sprintf("%s*(%s)", .w(dirs[.a], dirs[.b]), .ctSub(.rhs(.ctS2(j, .k, .lb)), .all2, rep("0", length(.all2))))
        },
        ""
      )
      .r11 <- .rhs(.ctS2(j, dirs[1], dirs[1]))
      .own <- .ctS2(.st, dirs[1], dirs[1])
      .jSig <- sprintf(
        "(%s)-(%s)",
        .ctSub(.ctSub(.r11, .own, .ctSg(.st)), .all2, rep("0", length(.all2))),
        .ctSub(.r11, .all2, rep("0", length(.all2)))
      )
      sprintf("d/dt(%s)=%s+%s", .ctSg(j), paste(.g[!is.na(.g)], collapse = "+"), .jSig)
    },
    ""
  )
  .one <- .ren1(.l[startsWith(.l, "d/dt(rx__sens_") & !grepl("^[^=]*_BY_[^=]*_BY_", .l)])
  .h <- .rxAdjointDoseTangents(base, dirs, .ctTan, kind, contracted = .ctSg, weight = .w)
  expect_null(.h$why)
  list(txt = paste(c(.h$lines, base, .one, .ren1(.sig)), collapse = "\n"), st = .st, h = .h)
}
