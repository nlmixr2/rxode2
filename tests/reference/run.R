# Command line entry of the reference fuzzer; exits 1 on an unexplained
# disagreement.  Options: --seed=<int|random> --n=<cases per family>
# --families=a,b --methods=liblsoda,dop853 --cov=locf,nocb --tol=1e-5
.args <- commandArgs(TRUE)
.opt <- function(name, default) {
  .w <- grep(paste0("^--", name, "="), .args, value = TRUE)
  if (length(.w)) sub("^[^=]*=", "", .w[1L]) else default
}
.file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])
.dir <- dirname(normalizePath(.file))
suppressPackageStartupMessages(library(rxode2))
source(file.path(.dir, "reference.R"))
source(file.path(.dir, "fuzz.R"))
.seed <- .opt("seed", "1")
.seed <- if (.seed == "random") sample.int(1e6, 1L) else as.integer(.seed)
.n <- as.integer(.opt("n", "25"))
.fam <- strsplit(.opt("families", paste(names(.fzFamilies()), collapse = ",")), ",")[[1L]]
.met <- strsplit(.opt("methods", "liblsoda,dop853"), ",")[[1L]]
.cov <- strsplit(.opt("cov", "locf,nocb"), ",")[[1L]]
.tol <- as.numeric(.opt("tol", "1e-5"))
cat("reference fuzzer: seed", .seed, "n", .n, "\n")
.res <- do.call(
  rbind,
  lapply(.fam, function(f) {
    .m <- if (isTRUE(.fzFamilies()[[f]]$stiff)) setdiff(.met, "dop853") else .met
    .cm <- if (length(.fzFamilies()[[f]]$covs)) .cov else .cov[1L]
    if (!length(.m)) {
      return(NULL)
    }
    do.call(
      rbind,
      lapply(.cm, function(co) {
        fzRun(f, .seed, .n, methods = .m, tol = .tol, covMethod = co)
      })
    )
  })
)
.sum <- aggregate(ok ~ family + method + covMethod, .res, function(x) sprintf("%d/%d", sum(x), length(x)))
print(.sum, row.names = FALSE)
.bad <- .res[!.res$ok, ]
if (nrow(.bad)) {
  cat("\nDISAGREEMENTS\n")
  print(.bad[order(-.bad$diff), c("id", "method", "covMethod", "diff", "features", "msg")], row.names = FALSE)
  quit(status = 1L)
}
cat("\nno disagreements in", nrow(.res), "solves\n")
