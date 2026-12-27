## nocov start

genDefine <- function() {
  mod1 <- rxode2parse(
    "
    C2 = centr/V2
    C3 = peri/V3
    d/dt(depot) =-KA*depot
    alag(depot) = 3
    d/dt(centr) = KA*depot - CL*C2 - Q*C2 + Q*C3
    d/dt(peri)  =                    Q*C2 - Q*C3
    d/dt(eff)  = Kin - Kout*(1-C2/(EC50+C2))*eff
  "
  )

  mod <- rxode2parse(
    "
a = 6
b = 0.6
d/dt(intestine) = -a*intestine
d/dt(blood)     = a*intestine - b*blood
"
  )

  mv <- mod1

  .ctl <- rxode2::rxControl()

  .n <- gsub("[.]", "_", names(.ctl))
  sink(devtools::package_file("inst/include/rxode2parse_control.h")) # nolint
  cat("#pragma once\n")
  cat("#ifndef __rxode2parse_control_H__\n#define __rxode2parse_control_H__\n")
  cat(paste(paste0("#define ", "Rxc_", .n, " ", seq_along(.n) - 1), collapse = "\n"))

  .mv <- mod1

  .nmv <- gsub("[.]", "_", names(.mv))
  cat("\n")
  cat(paste(paste0("#define RxMv_", .nmv, " ", seq_along(.nmv) - 1), collapse = "\n"))
  .nmvf <- names(.mv$flag)
  cat("\n")
  cat(paste(paste0("#define RxMvFlag_", .nmvf, " ", seq_along(.nmvf) - 1), collapse = "\n"))
  cat("\n")

  .nmvt <- gsub("[.]", "_", names(.mv$trans))

  cat("\n")
  cat(paste(paste0("#define RxMvTrans_", .nmvt, " ", seq_along(.nmvt) - 1), collapse = "\n"))
  cat("\n")

  et <- structure(
    list(
      time = c(0, 0.05, 0.1, 0.2, 0.3, 0.5),
      cmt = c("(default)", "(obs)", "intestine", "-intestine", "intestine", "out"),
      amt = c(0.0833333333333333, NA, 3, NA, 3, 3),
      rate = c(2, 0, 0, 0, 0, 0),
      ii = c(1, 0, 3, 0, 3, 0),
      addl = c(9L, 0L, 0L, 0L, 0L, 0L),
      evid = c(1L, 2L, 1L, 2L, 1L, 1L),
      ss = c(0L, 0L, 1L, 0L, 2L, 0L)
    ),
    class = "data.frame",
    row.names = c(NA, -6L)
  )

  ett1 <- etTrans(et, mod, keepDosingOnly = TRUE)
  .n <- gsub("[.]", "_", names(attr(class(ett1), ".rxode2")))

  cat(paste(paste0("#define RxTrans_", .n, " ", seq_along(.n) - 1), collapse = "\n"))
  cat(paste0(
    "\n#define RxTransNames CharacterVector _en(",
    length(.n),
    ");",
    paste(paste0("_en[", seq_along(.n) - 1, ']="', .n, '";'), collapse = ""),
    "e.names() = _en;"
  ))
  cat("\n")
  cat("\n#endif // __rxode2parse_control_H__\n")
  sink() # nolint
}

.generateRandomUiFun <- function(fun, args, vals = NULL) {
  .ret <- as.call(c(
    quote(`{`),
    do.call(
      `c`,
      lapply(args, function(arg) {
        .dotArg <- str2lang(paste0(".", arg))
        .arg <- str2lang(arg)
        .ret <- bquote({
          .(.dotArg) <- as.character(substitute(.(.arg)))
          .dp <- deparse1(substitute(.(.arg)))
          .tmp <- suppressWarnings(try(force(.(.arg)), silent = TRUE))
          .(.dotArg) <- .uiArg(.(.dotArg), .tmp, .dp)
        })
        lapply(seq_along(.ret)[-1], function(i) {
          .ret[[i]]
        })
      })
    ),
    str2lang(paste0("list(replace=paste0('", fun, "(', ", paste(paste0(".", args), collapse = ", ', ', "), ", ')'))"))
  ))
  if (is.null(vals)) {
    .f <- paste0(
      ".",
      fun,
      " <- function(",
      paste(args, collapse = ", "),
      ") ",
      paste(deparse(.ret), collapse = "\n"),
      "\n"
    )
  } else {
    .f <- paste0(
      ".",
      fun,
      " <- function(",
      paste0(paste0(args, ifelse(is.na(vals), "", " = "), ifelse(is.na(vals), "", vals)), collapse = ", "),
      ") ",
      paste(deparse(.ret), collapse = "\n"),
      "\n"
    )
  }
  .f <- paste0(.f, "\n#'@export\nrxUdfUi.", fun, " <- rxUdfUi.rxpois\n\n")
  .f
}

.generateRandomUiFuns <- function() {
  .lst <- list(
    "rxnorm" = c("mean" = 0, "sd" = 1),
    "rxpois" = "lambda",
    "rxt" = "df",
    "rxunif" = c("min" = 0, "max" = 1),
    "rxweibull" = c("shape" = NA, "scale" = 1),
    "rxgeom" = "prob",
    "rxbeta" = c("shape1", "shape2"),
    "rxgamma" = c("shape" = NA, "rate" = 1),
    "rxf" = c("df1", "df2"),
    "rxexp" = "rate",
    "rxchisq" = "df",
    "rxcauchy" = c(location = 0, scale = 1),
    "rxbinom" = c("size", "prob"),
    "rxTnorm" = c("mean" = 0, "sd" = 1, "lower" = -Inf, "upper" = Inf),
    "rxTcauchy" = c("location" = 0, "scale" = 1, "lower" = -Inf, "upper" = Inf),
    "rxTt" = c("df" = NA, "mean" = 0, "sd" = 1, "lower" = -Inf, "upper" = Inf)
  )
  .lst2 <- .lst
  names(.lst2) <- gsub("rx", "ri", names(.lst2))
  .lst <- c(
    .lst,
    .lst2,
    list(
      "rxTnormAr" = c("mean" = 0, "sd" = 1, "lower" = -Inf, "upper" = Inf, "phi" = NA),
      "rxTtAr" = c("df" = NA, "mean" = 0, "sd" = 1, "lower" = -Inf, "upper" = Inf, "phi" = NA)
    ),
    list("logit" = c("x" = NA, "low" = 0, "high" = 1), "expit" = c("x" = NA, "low" = 0, "high" = 1)),
    ## eta shape transforms: named arguments become the positional call
    list(
      "etaBoxCox" = c("eta", "lambda"),
      "etaJohnDraper" = c("eta", "lambda"),
      "etaYeoJohnson" = c("eta", "lambda"),
      "etaHeavyTail" = c("eta", "theta"),
      "etaLogit" = c("eta", "theta1", "theta2"),
      "etaSinhAsinh" = c("eta" = NA, "eps" = 0, "delta" = 1),
      "etaTukeyGH" = c("eta" = NA, "g" = 0, "h" = 0)
    )
  )
  paste0(
    "# This file is generated by .generateRandomUiFuns() in build.R\n## nocov start\n",
    vapply(
      names(.lst),
      function(fun) {
        if (is.null(names(.lst[[fun]]))) {
          .generateRandomUiFun(fun, .lst[[fun]])
        } else {
          .generateRandomUiFun(fun, names(.lst[[fun]]), .lst[[fun]])
        }
      },
      character(1),
      USE.NAMES = FALSE
    ),
    "## nocov end"
  )
}


.rxodeBuildCode <- function() {
  # This builds the code needed for rxode2
  message("Generate rxode2 random named arguments option")

  .l <- .generateRandomUiFuns()
  .R <- file(devtools::package_file("R/rxrandomui.R"), "wb")
  writeLines(.l, .R)
  close(.R)

  message("done")
  message("Generate grammar include files")
  ## mkdparse() writes a .c; rxode2 #includes it as a .h instead, with the
  ## generated #line pointing at src/ rather than the build machine's path.
  .mkGrammar <- function(stem, ident) {
    dparser::mkdparse(
      devtools::package_file(paste0("inst/", stem, ".g")),
      devtools::package_file("src/"),
      grammar_ident = ident
    )
    .c <- devtools::package_file(paste0("src/", stem, ".g.d_parser.c"))
    l <- readLines(.c)
    .w <- which(grepl("#line ", l))
    if (length(.w) > 0L && .w[1L] > 1L) {
      .w <- .w[1L]
      l[.w] <- sub("[#]line([^\"]*\").*(src.*)", "#line\\1\\2", l[.w])
    }
    .h <- file(devtools::package_file(paste0("src/", stem, ".g.d_parser.h")), "wb")
    writeLines(l, .h)
    close(.h)
    unlink(.c)
  }
  .mkGrammar("tran", "rxode2parse")
  ## symengine printer output -> rxode2/C, walked by src/seFromSE.c
  .mkGrammar("seFromSE", "rxode2seFromSE")
  ## rxode2 -> symengine text, walked by src/rxToSE.c
  .mkGrammar("rxToSE", "rxode2rxToSE")
  ## one normalized rxode2 statement, walked by src/rxCse.c for common
  ## subexpression elimination
  .mkGrammar("rxCse", "rxode2cse")

  # generate control
  try(
    {
      message("generate defines")
      sink(devtools::package_file("inst/include/rxode2_control.h"))
      cat("#pragma once\n")
      cat("#ifndef __rxode2_control_H__\n#define __rxode2_control_H__\n")
      cat('#include "rxode2parse_control.h"\n')
      cat("\n#endif // __rxode2_control_H__\n")
      sink()
      message("Copy header to inst directory")
      file.copy(
        devtools::package_file("src/rxode2_types.h"),
        devtools::package_file("inst/include/rxode2_types.h"),
        overwrite = TRUE
      )
      .createRxUiBlessedList()
    },
    silent = TRUE
  )
  message("generate rxResidualError and update documentation")
  rxResidualError <- utils::read.csv(devtools::package_file("inst/residualErrors.csv"), check.names = FALSE)
  usethis::use_data(rxResidualError, overwrite = TRUE)
  .l <- readLines(devtools::package_file("R/rxResidualError.R"))
  .l <- sub(
    "[#][']\\s*@format\\s*.*",
    sprintf("#' @format A data frame with %d columns and %d rows", dim(rxResidualError)[2], dim(rxResidualError)[1]),
    .l
  )
  .R <- file(devtools::package_file("R/rxResidualError.R"), "wb")
  writeLines(.l, .R)
  close(.R)
  message("done")
  message("generate rxReservedKeywords and update documentation")
  rxReservedKeywords <- utils::read.csv(devtools::package_file("inst/reserved-keywords.csv"))
  names(rxReservedKeywords)[1] <- "Reserved Name"
  usethis::use_data(rxReservedKeywords, overwrite = TRUE)
  .l <- readLines(devtools::package_file("R/rxReservedKeywords.R"))
  .l <- sub(
    "[#][']\\s*@format\\s*.*",
    sprintf(
      "#' @format A data frame with %d columns and %d rows",
      dim(rxReservedKeywords)[2],
      dim(rxReservedKeywords)[1]
    ),
    .l
  )
  .R <- file(devtools::package_file("R/rxReservedKeywords.R"), "wb")
  writeLines(.l, .R)
  close(.R)
  message("generate rxSyntaxFunctions and update documentation")
  rxSyntaxFunctions <- utils::read.csv(devtools::package_file("inst/syntax-functions.csv"))
  usethis::use_data(rxSyntaxFunctions, overwrite = TRUE)
  .l <- readLines(devtools::package_file("R/rxSyntaxFunctions.R"))
  .l <- sub(
    "[#][']\\s*@format\\s*.*",
    sprintf(
      "#' @format A data frame with %d columns and %d rows",
      dim(rxSyntaxFunctions)[2],
      dim(rxSyntaxFunctions)[1]
    ),
    .l
  )
  .R <- file(devtools::package_file("R/rxSyntaxFunctions.R"), "wb")
  writeLines(.l, .R)
  close(.R)
  message("done")
  message("generate rxode2_control.h")
  .n <- gsub("[.]", "_", names(rxControl()))
  sink(devtools::package_file("inst/include/rxode2_control.h"))
  cat("#pragma once\n")
  cat("#ifndef __rxode2_control_H__\n#define __rxode2_control_H__\n")
  cat('#include "rxode2parse_control.h"\n')
  cat(paste(paste0("#define ", "Rxc_", .n, " ", seq_along(.n) - 1), collapse = "\n"))
  cat("\n#endif // __rxode2_control_H__\n")
  sink()
  message("done")
  invisible("")
}
#' This creates the list of "blessed" rxode2 items
#'
#' @return nothing, called for side effects
#' @noRd
#' @author Matthew L. Fidler
.createRxUiBlessedList <- function() {
  message("querying default rxode2 object contents")
  tka <- log(1.57)
  tcl <- log(2.72)
  tv <- log(31.5)
  tv2 <- 3
  eta.ka <- 0.6
  eta.cl <- 0.3
  eta.v <- 0.1
  add.sd <- 0.7
  depot <- center <- NULL
  `/<-` <- function(...) {} # nolint
  dt <- function(...) {} #nolint
  .f <- function() {
    ini({
      tka <- log(1.57)
      tcl <- log(2.72)
      tv <- log(31.5)
      tv2 <- 3
      eta.ka ~ 0.6
      eta.cl ~ 0.3
      eta.v ~ 0.1
      add.sd <- 0.7
    })
    model({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv + eta.v)
      v2 <- tv2
      d/dt(depot) = -ka * depot
      d/dt(center) = ka * depot - cl / v * center
      cp = center / v
      cp ~ add(add.sd)
    })
  }
  .f <- .f()
  .f <- rxUiDecompress(.f)
  .blessed <- sort(unique(c("model", "modelName", ls(.f, all.names = TRUE))))
  .blessed <- deparse(str2lang(paste0(".rxUiBlessed <- ", paste(deparse(.blessed), collapse = "\n"))))
  writeLines(
    c("## created by .createRxUiBlessedList() in ui-assign-parts.R edit there", .blessed),
    devtools::package_file("R/rxUiBlessed.R")
  )
  message("saved!")
  message("Generating parseFuns.R")
  .var <- deparse(rxSupportedFuns())
  ## the parser checks a function's argument count against this table
  .num <- .rxSEeq
  .num1 <- setdiff(names(.rxSEsingle), names(.num))
  .num2 <- setdiff(names(.rxSEdouble), c(names(.num), .num1))
  .num <- c(.num, setNames(rep(1, length(.num1)), .num1), setNames(rep(2, length(.num2)), .num2))
  .num <- deparse(.num)
  .var[1] <- paste0(".parseEnv$.parseFuns <- ", .var[1])
  .num[1] <- paste0(".parseEnv$.parseNum <- ", .num[1])
  .pf <- devtools::package_file("R/parseFuns.R")
  unlink(.pf)
  parseFuns.R <- file(.pf, "wb")
  writeLines(.var, parseFuns.R)
  writeLines(.num, parseFuns.R)
  close(parseFuns.R)

  message("rebuild rxode2parse_control.h")
  genDefine()
  message("done")
  invisible("")
}

## nocov end
