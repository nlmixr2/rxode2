# values of the text .rxSeShare() writes: its temporaries, then its expressions
.seShareEval <- function(defs, text, env) {
  .e <- list2env(c(env, list(Rx_pow_di = function(a, b) a^b, Rx_pow = function(a, b) a^b, M_E = exp(1), M_PI = pi)))
  for (.l in defs) {
    .p <- regmatches(.l, regexpr("[~=]", .l), invert = TRUE)[[1]]
    assign(.p[1], eval(parse(text = .p[2]), .e), .e)
  }
  vapply(text, function(.t) eval(parse(text = .t), .e), 0)
}
