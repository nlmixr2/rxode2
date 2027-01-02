.addExpr <- function(.ret) {
  .new <- .rxOptEnv$.rep[[.ret]]
  if (!is.null(.new)) {
    if (length(.rxOptEnv$.exclude) != 1) {
      .rxOptEnv$.exclude <- ""
    }
    if (.new == .rxOptEnv$.exclude) {
      return(.ret)
    } else {
      .rxOptEnv$.new <- c(.rxOptEnv$.new, .new)
      return(.new)
    }
  } else {
    if (is.null(.rxOptEnv$.list[[.ret]])) {
      .rxOptEnv$.list[[.ret]] <- 1L
    } else {
      .rxOptEnv$.list[[.ret]] <- .rxOptEnv$.list[[.ret]] + 1L
    }
  }
  return(.ret)
}

.rxOptFn <- function(fn) {
  force(fn)
  function(...) {
    .ret <- paste0(fn, "(", paste(unlist(list(...)), collapse = ", "), ")")
    return(.addExpr(.ret))
  }
}
.rxOptBin <- function(sep) {
  force(sep)
  function(e1, e2) {
    .add <- TRUE
    if (missing(e2)) {
      if (sep == "+") {
        .ret <- paste0(e1)
      } else {
        .ret <- paste0(gsub(" ", "", sep), e1)
      }
      if (regexpr(rex::rex(start, any_spaces, regNum, any_spaces, end), .ret, perl = TRUE) != -1) {
        .add <- FALSE
      }
    } else {
      if (
        sep == "^" &&
          isTRUE(checkmate::checkIntegerish(suppressWarnings(as.numeric(e2)), lower = 2, any.missing = FALSE))
      ) {
        .ret <- paste0("(", paste(rep(paste0("(", e1, ")"), as.numeric(e2)), collapse = "*"), ")")
      } else {
        if (
          (regexpr(rex::rex(start, any_spaces, regNum, any_spaces, end), paste0(e1), perl = TRUE) != -1) &&
            (regexpr(rex::rex(start, any_spaces, regNum, any_spaces, end), paste0(e2), perl = TRUE) != -1)
        ) {
          .add <- FALSE
        }
        .ret <- paste0(e1, sep, e2)
      }
    }
    if (.add) {
      return(.addExpr(.ret))
    } else {
      return(.ret)
    }
  }
}

.rxOptMod <- function(e1, e2) {
  .ret <- paste0(.rxModOperand(e1), "%%", .rxModOperand(e2))
  .num <- rex::rex(start, any_spaces, regNum, any_spaces, end)
  if (
    regexpr(.num, paste0(e1), perl = TRUE) != -1 &&
      regexpr(.num, paste0(e2), perl = TRUE) != -1
  ) {
    # constants are left inline, as the other binary operators do; unlike them
    # `%%` is not folded here, since rxode2 truncates toward zero and R floors
    return(.ret)
  }
  .addExpr(.ret)
}

.rxOptEnv <- new.env(parent = emptyenv())
.rxOptEnv[["%%"]] <- .rxOptMod
.rxOptEnv[["^"]] <- .rxOptBin("^")
.rxOptEnv[["**"]] <- .rxOptBin("^")

.rxOptEnv[["*"]] <- .rxOptBin("*")
.rxOptEnv[["/"]] <- .rxOptBin("/")
.rxOptEnv[["+"]] <- .rxOptBin("+")
.rxOptEnv[["-"]] <- .rxOptBin("-")
.rxOptEnv[["&&"]] <- .rxOptBin("&&")
.rxOptEnv[["||"]] <- .rxOptBin("||")
.rxOptEnv[["|"]] <- .rxOptBin("|")
.rxOptEnv[["&"]] <- .rxOptBin("&")
.rxOptEnv[["<="]] <- .rxOptBin("<=")
.rxOptEnv[[">="]] <- .rxOptBin(">=")
.rxOptEnv[["<"]] <- .rxOptBin("<")
.rxOptEnv[[">"]] <- .rxOptBin(">")
.rxOptEnv[["=="]] <- .rxOptBin("==")
.rxOptEnv[["!="]] <- .rxOptBin("!=")
.rxOptEnv[["["]] <- function(name, val) {
  .n <- toupper(name)
  .err <- gettext("rxode2 only supports THETA[#] and ETA[#] numbers")
  if (any(.n == c("THETA", "ETA")) && is.numeric(val)) {
    if (round(val) == val && val > 0) {
      return(sprintf("%s[%s]", .n, val))
    } else {
      stop(.err, call. = FALSE)
    }
  } else {
    stop(.err, call. = FALSE)
  }
}
.rxOptEnv[["{"]] <- function(...) {
  return(sprintf("{\n%s\n}", paste(unlist(list(...)), collapse = "\n")))
}
.rxOptEnv[["["]] <- function(name, val) {
  .n <- toupper(name)
  .err <- gettext("rxode2 only supports THETA[#] and ETA[#] numbers")
  if (any(.n == c("THETA", "ETA")) && is.numeric(val)) {
    if (round(val) == val && val > 0) {
      return(sprintf("%s[%s]", .n, val))
    } else {
      stop(err, call. = FALSE)
    }
  } else {
    stop(err, call. = FALSE)
  }
}

.rxOptEnv[["("]] <- unaryOp("(", ")")

.rxOptEnv$.list <- list()
.rxOptEnv$.rep <- list()
.rxOptEnv$.exclude <- ""
.rxOptEnv$.new <- NULL
.rxOptEnv$.added <- NULL
.rxOptGetEnv <- function(expr) {
  ## Known functions
  .calls <- allCalls(expr)
  .callList <- setNames(lapply(.calls, .rxOptFn), .calls)
  .callEnv <- list2env(.callList)
  .currEnv <- cloneEnv(.rxOptEnv, .callEnv)
  .names <- allNames(expr)
  .n1 <- .names
  .n2 <- .names
  .symbolList <- setNames(as.list(.n2), .n1)
  .symbolEnv <- list2env(.symbolList, parent = .currEnv)
  return(.symbolEnv)
}

.rxOptExpr <- function(x) {
  x <- .convStr(x)
  .ret <- eval(x, .rxOptGetEnv(x))
  .ret <- eval(parse(text = paste0("quote(", .ret, ")")))
  return(..rxOpt(.ret))
}

..rxOptLhs <- function(x) {
  if (is.atomic(x) || is.name(x)) {
    return(as.character(x))
  } else if (is.call(x)) {
    if (identical(x[[1]], quote(`/`))) {
      return(paste0(..rxOptLhs(x[[2]]), "/", ..rxOptLhs(x[[3]])))
    } else if (identical(x[[1]], quote(`(`))) {
      return(paste0("(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`dt`))) {
      return(paste0("dt(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`f`))) {
      return(paste0("f(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`F`))) {
      return(paste0("F(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`rate`))) {
      return(paste0("rate(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`alag`))) {
      return(paste0("alag(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`lag`))) {
      return(paste0("alag(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`dur`))) {
      return(paste0("dur(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`mtime`))) {
      return(paste0("mtime(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`past`))) {
      ## The delay duration is an ordinary expression, not a left-hand side, so it
      ## is rendered by the right-hand-side optimizer rather than by this one --
      ## which only knows names and the dosing-property heads and would reject any
      ## `past(G, exp(lT))`.  Going through .rxOptExpr() also makes the duration
      ## pick up the SAME rx_expr_ temporary the matching delay(state, tau) calls
      ## do, which .rxValidatePast() requires (it matches the two by text).
      .tau <- .rxOptExpr(x[[3]])
      if (!is.character(.tau) || length(.tau) != 1L) {
        .tau <- deparse1(x[[3]])
      }
      paste0("past(", ..rxOptLhs(x[[2]]), ",", .tau, ")")
    } else if (identical(x[[1]], quote(`dy`))) {
      return(paste0("dy(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[1]], quote(`df`))) {
      return(paste0("df(", ..rxOptLhs(x[[2]]), ")"))
    } else if (identical(x[[2]], 0)) {
      return(paste0(as.character(x[[1]]), "(0)"))
    } else {
      stop("unsupported lhs in optimize expression: ", deparse1(x), call. = FALSE)
    }
  }
}

..rxOpt <- function(x, progress = FALSE) {
  if (is.atomic(x)) {
    return(as.character(x))
  } else if (is.name(x)) {
    return(.rxRepRxQ(as.character(x)))
  } else if (is.call(x)) {
    .x2 <- x[-1]
    if (identical(x[[1]], quote(`{`))) {
      if (progress) {
        rxProgress(length(.x2))
        on.exit(.rxProgressExit())
        .ret <- unlist(lapply(.x2, function(x) {
          rxTick()
          ..rxOpt(x)
        }))
        rxProgressStop()
        return(.ret)
      } else {
        return(unlist(lapply(.x2, ..rxOpt)))
      }
    } else if (identical(x[[1]], quote(`(`))) {
      .x2 <- x[[2]]
      .test <- TRUE
      while (.test) {
        if (length(.x2) == 2) {
          if (identical(.x2[[1]], quote(`(`))) {
            .x2 <- .x2[[2]]
          } else {
            .test <- FALSE
          }
        } else {
          .test <- FALSE
        }
      }
      return(paste0("(", ..rxOpt(.x2), ")"))
    } else if (identical(x[[1]], quote(`%%`))) {
      return(paste0(
        .rxModOperand(..rxOpt(x[[2]])),
        "%%",
        .rxModOperand(..rxOpt(x[[3]]))
      ))
    } else if (
      identical(x[[1]], quote(`*`)) ||
        identical(x[[1]], quote(`^`)) ||
        identical(x[[1]], quote(`+`)) ||
        identical(x[[1]], quote(`-`)) ||
        identical(x[[1]], quote(`/`)) ||
        identical(x[[1]], quote(`==`)) ||
        identical(x[[1]], quote(`>=`)) ||
        identical(x[[1]], quote(`<=`)) ||
        identical(x[[1]], quote(`>`)) ||
        identical(x[[1]], quote(`<`)) ||
        identical(x[[1]], quote(`!=`)) ||
        identical(x[[1]], quote(`&&`)) ||
        identical(x[[1]], quote(`||`)) ||
        identical(x[[1]], quote(`&`)) ||
        identical(x[[1]], quote(`|`))
    ) {
      if (length(x) == 3) {
        if (length(x[[2]]) == 2) {
          if (
            identical(x[[2]][[1]], quote(`-`)) &&
              is.atomic(x[[2]][[2]])
          ) {
            if (is.atomic(x[[3]])) {
              if (identical(x[[1]], quote(`/`))) {
                return(as.character(-x[[2]][[2]] / x[[3]]))
              } else if (identical(x[[1]], quote(`+`))) {
                return(as.character(-x[[2]][[2]] + x[[3]]))
              } else if (identical(x[[1]], quote(`-`))) {
                return(as.character(-x[[2]][[2]] - x[[3]]))
              } else if (identical(x[[1]], quote(`*`))) {
                return(as.character(-x[[2]][[2]] * x[[3]]))
              }
            }
          }
          if (
            identical(x[[2]][[1]], quote(`-`)) &&
              x[[2]][[2]] == 1 &&
              identical(x[[1]], quote(`*`))
          ) {
            return(paste0("-", ..rxOpt(x[[3]])))
          }
        }
        if (is.atomic(x[[2]]) && is.atomic(x[[3]])) {
          if (identical(x[[1]], quote(`/`))) {
            return(as.character(x[[2]] / x[[3]]))
          } else if (identical(x[[1]], quote(`+`))) {
            return(as.character(x[[2]] + x[[3]]))
          } else if (identical(x[[1]], quote(`-`))) {
            return(as.character(x[[2]] - x[[3]]))
          } else if (identical(x[[1]], quote(`*`))) {
            return(as.character(x[[2]] * x[[3]]))
          }
        }
        if (is.atomic(x[[2]])) {
          if (x[[2]] == 1) {
            if (identical(x[[1]], quote(`*`))) {
              return(..rxOpt(x[[3]]))
            }
          }
          if (x[[2]] == 0) {
            if (identical(x[[1]], quote(`*`))) {
              return("0")
            } else if (identical(x[[1]], quote(`+`))) {
              return(..rxOpt(x[[3]]))
            } else if (identical(x[[1]], quote(`-`))) {
              return(paste0("-", ..rxOpt(x[[3]])))
            } else if (identical(x[[1]], quote(`/`))) {
              return("0")
            }
          }
        }
        if (is.atomic(x[[3]])) {
          if (x[[3]] == 1) {
            if (identical(x[[1]], quote(`*`))) {
              return(..rxOpt(x[[2]]))
            }
          }
          if (x[[3]] == 0) {
            if (identical(x[[1]], quote(`*`))) {
              return("0")
            } else if (identical(x[[1]], quote(`+`))) {
              return(..rxOpt(x[[2]]))
            } else if (identical(x[[1]], quote(`-`))) {
              return(..rxOpt(x[[2]]))
            } else if (identical(x[[2]], quote(`/`))) {
              stop("cannot divide by zero", call. = FALSE)
            }
          }
        }
        return(paste0(
          ..rxOpt(x[[2]]),
          as.character(x[[1]]),
          ..rxOpt(x[[3]])
        ))
      } else {
        ## Unary Operators
        paste0(
          as.character(x[[1]]),
          ..rxOpt(x[[2]])
        )
      }
    } else if (
      identical(x[[1]], quote(`~`)) ||
        identical(x[[1]], quote(`=`)) ||
        identical(x[[1]], quote(`<-`))
    ) {
      .rxOptEnv$.new <- NULL
      .x3 <- .rxOptExpr(x[[3]])
      if (length(.x3) == 3) {
        if (any(.x3[1] == c("/", "*", "+", "-"))) {
          .x3 <- paste0(.x3[2], .x3[1], .x3[3])
        }
      }
      if (length(.x3) != 1) {
        stop("error optimizing expression, try 'optExpression=FALSE'")
      }
      if (length(.rxOptEnv$.rep) == 0L) {
        ## the counting pass: a whole right-hand side (see expensive=)
        .t <- .rxOptEnv$.top[[.x3]]
        .rxOptEnv$.top[[.x3]] <- if (is.null(.t)) 1L else .t + 1L
      }
      .ret <- paste0(
        ..rxOptLhs(x[[2]]),
        ifelse(identical(x[[1]], quote(`<-`)), "=", as.character(x[[1]])),
        .x3
      )
      .extra <- NULL
      if (length(.rxOptEnv$.new) > 0) {
        for (.i in seq_along(.rxOptEnv$.rep)) {
          if (
            any(.rxOptEnv$.rep[[.i]] == .rxOptEnv$.new) &&
              !any(.rxOptEnv$.rep[[.i]] == .rxOptEnv$.added)
          ) {
            .cur <- .rxOptEnv$.rep[[.i]]
            if (.i != 1) {
              for (.j in seq(1, .i - 1)) {
                while (
                  !any(.rxOptEnv$.rep[[.j]] == .rxOptEnv$.added) &&
                    regexpr(
                      rex::rex(or(.cur)),
                      names(.rxOptEnv$.rep)[.j]
                    ) !=
                      -1
                ) {
                  .extra <- c(
                    .extra,
                    paste0(
                      .rxOptEnv$.rep[[.j]],
                      "~",
                      names(.rxOptEnv$.rep)[.j]
                    )
                  )
                  .rxOptEnv$.added <- c(
                    .rxOptEnv$.added,
                    .rxOptEnv$.rep[.j]
                  )
                }
              }
            }
            .extra <- c(
              .extra,
              paste0(
                .rxOptEnv$.rep[[.i]],
                "~",
                ..rxOpt(eval(parse(text = paste0("quote(", names(.rxOptEnv$.rep)[.i], ")"))))
              )
            )
            .rxOptEnv$.added <- c(
              .rxOptEnv$.added,
              .rxOptEnv$.rep[.i]
            )
          }
        }
      }
      return(paste(c(.extra, .ret), collapse = "\n"))
    } else if (identical(x[[1]], quote(`[`))) {
      return(paste0(..rxOpt(x[[2]]), "[", ..rxOpt(x[[3]]), "]"))
    } else if (identical(x[[1]], quote(`if`)) || identical(x[[1]], quote(`while`))) {
      return(.rxOptBlock(x))
    } else if (identical(x[[1]], quote(`break`))) {
      return("break")
    } else {
      .ret0 <- lapply(x, ..rxOpt)
      .ret <- paste0(.ret0[[1]], "(")
      if (.ret == "((") {
        .ret <- "("
      }
      .ret0 <- .ret0[-1]
      .ret <- paste0(.ret, paste(unlist(.ret0), collapse = ", "), ")")
      return(.ret)
    }
  }
}

# An `if` / `else` or `while` statement, written as the blocks the parser reads
.rxOptBlock <- function(x) {
  # (the condition as written: nothing in it is shared, and a string keeps its quotes)
  .ret <- c(paste0(as.character(x[[1]]), " (", deparse1(x[[2]]), ") {"), .rxOptBody(x[[3]]))
  if (length(x) == 4L) {
    .ret <- c(.ret, "}", "else {", .rxOptBody(x[[4]]))
  }
  .rxOptHoist(c(.ret, "}"))
}

.rxOptBody <- function(x) {
  unlist(..rxOpt(if (identical(x[[1]], quote(`{`))) x else call("{", x)))
}

# A temporary is defined at its first use, which in a block only runs with the
# block; what follows would read it unset.  In a model with blocks a temporary
# reads nothing that changes (.rxOptChanging()), so each goes in front of its
# block.
.rxOptHoist <- function(lines) {
  .l <- unlist(strsplit(lines, "\n", fixed = TRUE))
  .up <- .rxOptSsaLhs(.l) %in% unlist(.rxOptEnv$.rep)
  c(.l[.up], .l[!.up])
}

# a line opening an if/while block
.rxOptBlockRe <- "(^|\n)[ \t}]*(if|while)[ \t]*\\("

# The variables of a model with if/while blocks whose value changes: assigned
# more than once, in a block, after a line that reads it, or by mtime().  A
# block that runs zero, one or many times leaves no place to say which value a
# line reads, so nothing that reads one of them is shared.
.rxOptChanging <- function(norm, ssa) {
  .mtime <- regmatches(norm, gregexpr("(?<=mtime\\()[^)]+", norm, perl = TRUE))[[1]]
  c(ssa$cand, .mtime)
}

# -- Chunked optimization ------------------------------------------------------

# Split the model into contiguous chunks of roughly `targetChars` characters.
# Optimizing a chunk is strongly superlinear in its size, so the largest chunk
# dominates the total; balancing on characters rather than lines minimizes it,
# since a sensitivity equation costs far more than a short assignment.
.rxBalancedChunks <- function(lines, targetChars) {
  .w <- pmax(1L, nchar(lines))
  .k <- max(1L, min(length(lines), as.integer(ceiling(sum(.w) / max(1, targetChars)))))
  if (.k <= 1L) {
    return(list(lines))
  }
  unname(split(lines, findInterval(cumsum(.w), seq_len(.k - 1L) * sum(.w) / .k)))
}

# A state initial condition (state(0)=), a dosing modifier (f/F/alag/lag/rate/dur(cmt)=)
# or a delay pre-history (past(cmt, tau)=)
# is a syntax error in a chunk that lacks the matching d/dt() ("'W(0)' present, but
# d/dt(W) not defined").  Such a line cannot simply be moved to the chunk that has the
# d/dt(): its right-hand side may read a variable that a later line reassigns, so its
# position is load-bearing.  Rewrite its left-hand side to a unique plain name *in place*
# instead -- which parses anywhere as an ordinary assignment -- and undo that with
# .rxRestoreCmt() once the chunks are optimized.  The line never moves, so semantics are
# preserved exactly.  Whitespace is kept verbatim (the caller's text need not be
# canonical, since the whole model is deliberately never normalized): a canonical
# left-hand side embeds the compartment name bare (readable), while a spacing variant
# the grammar also accepts (`depot (0)=`, `f( depot )=`) is hex-encoded whole, so the
# disguised name is always a valid identifier and the restore is byte-exact either way.
# past(cmt, tau)= always takes the hex form: its second argument is an arbitrary
# expression (`past(G, exp(THETA[8]))`), which no canonical bare-name form could carry.
# A construct not recognised here is left alone; its chunk then fails and falls back to
# the whole model.
.rxDisguiseCmt <- function(modTxt) {
  .ln <- strsplit(modTxt, "\n", fixed = TRUE)[[1]]
  .eq <- regexpr("=", .ln, fixed = TRUE)
  .raw <- ifelse(.eq > 0L, substr(.ln, 1L, .eq - 1L), "")
  .lhs <- trimws(.raw)
  .lead <- sub("^([ \t]*).*$", "\\1", .raw)
  .trail <- substr(.raw, nchar(.lead) + nchar(.lhs) + 1L, nchar(.raw))
  .rhs <- ifelse(.eq > 0L, substr(.ln, .eq, nchar(.ln)), "")
  .id <- "[a-zA-Z][a-zA-Z0-9_.]*"
  .icRe <- paste0("^(", .id, ")[ \t]*\\(0\\)$")
  .modRe <- paste0("^([fF]|alag|lag|rate|dur)[ \t]*\\([ \t]*(", .id, ")[ \t]*\\)$")
  .pastRe <- paste0("^past[ \t]*\\([ \t]*", .id, "[ \t]*,.*\\)$")
  .isIc <- .eq > 0L & grepl(.icRe, .lhs)
  .isMod <- .eq > 0L & grepl(.modRe, .lhs)
  .isPast <- .eq > 0L & grepl(.pastRe, .lhs)
  .icCan <- .isIc & grepl(paste0("^", .id, "\\(0\\)$"), .lhs)
  .modCan <- .isMod & grepl(paste0("^([fF]|alag|lag|rate|dur)\\(", .id, "\\)$"), .lhs)
  .hex <- (.isIc | .isMod | .isPast) & !(.icCan | .modCan)
  .new <- .lhs
  .new[.icCan] <- paste0("rx__disg_ic__", sub("\\(0\\)$", "", .lhs[.icCan]), "__")
  .mm <- regmatches(.lhs[.modCan], regexec("^([a-zA-Z]+)\\((.*)\\)$", .lhs[.modCan]))
  .new[.modCan] <- vapply(.mm, function(.m) paste0("rx__disg_mod__", .m[2L], "__", .m[3L], "__"), character(1))
  .new[.hex] <- vapply(
    .lhs[.hex],
    function(.l) {
      paste0("rx__disg_lhs__", paste(as.character(charToRaw(.l)), collapse = ""), "__")
    },
    character(1),
    USE.NAMES = FALSE
  )
  paste(ifelse(.isIc | .isMod | .isPast, paste0(.lead, .new, .trail, .rhs), .ln), collapse = "\n")
}

# Reverse .rxDisguiseCmt().  Only the left-hand side is rewritten (split at the first
# "="), so the optimized right-hand side is kept verbatim.  The rx__disg_lhs__ form is
# hex-decoded back to the original left-hand side, byte for byte.
.rxRestoreCmt <- function(txt) {
  .ln <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  .disg <- grepl("^[ \t]*rx__disg_(ic|mod|lhs)__", .ln)
  if (any(.disg)) {
    .eq <- regexpr("=", .ln[.disg], fixed = TRUE)
    .raw <- substr(.ln[.disg], 1L, .eq - 1L)
    .rest <- substr(.ln[.disg], .eq, nchar(.ln[.disg]))
    .lead <- sub("^([ \t]*).*$", "\\1", .raw)
    .tok <- trimws(.raw)
    .trail <- substr(.raw, nchar(.lead) + nchar(.tok) + 1L, nchar(.raw))
    .tok <- sub("^rx__disg_ic__(.*)__$", "\\1(0)", .tok)
    .tok <- sub("^rx__disg_mod__([a-zA-Z]+)__(.*)__$", "\\1(\\2)", .tok)
    .isHex <- grepl("^rx__disg_lhs__([0-9a-f][0-9a-f])+__$", .tok)
    .tok[.isHex] <- vapply(
      sub("^rx__disg_lhs__([0-9a-f]+)__$", "\\1", .tok[.isHex]),
      function(.h) {
        rawToChar(as.raw(strtoi(substring(.h, seq(1L, nchar(.h), 2L), seq(2L, nchar(.h), 2L)), 16L)))
      },
      character(1),
      USE.NAMES = FALSE
    )
    .ln[.disg] <- paste0(.lead, .tok, .trail, .rest)
  }
  paste(.ln, collapse = "\n")
}

# delay(state, T) -- and its sensitivity derivatives rxDelayD/rxDelayD2/rxDelayD3 --
# parses only where d/dt(state) is defined, so a chunk boundary separating the two makes
# the chunk a syntax error: the parser's :ERR: block prints mid-fit and the whole model
# falls back to the unchunked pass.  Unlike the left-hand sides above, a delay() call is
# a right-hand-side *expression* whose repeated occurrences are worth factoring (each is
# a dense-history interpolation at runtime), so it is only disguised where it must be:
# in a chunk that lacks the matching d/dt(), the whole call is replaced in place by a
# unique plain name -- which parses anywhere -- and restored verbatim by
# .rxRestoreDelay() once the chunks are reassembled.  A chunk holding both keeps the
# call and its factoring.  A call whose state has no d/dt() anywhere in the model is
# left alone, so a malformed model still fails its chunk and reaches the whole-model
# fallback, which raises exactly what the unchunked call raises.  Likewise a call this
# scan cannot delimit (spanning lines, or a non-name first argument) is left alone.
.rxDisguiseDelayChunks <- function(chunks) {
  .ddtRe <- "^[ \t]*d[ \t]*/[ \t]*dt[ \t]*\\([ \t]*([a-zA-Z][a-zA-Z0-9_.]*)[ \t]*\\)[ \t]*(=|<-|~)"
  .ddtOf <- function(.ln) {
    .m <- regmatches(.ln, regexec(.ddtRe, .ln))
    unique(vapply(.m[lengths(.m) == 3L], `[`, character(1), 2L))
  }
  .allDdt <- unique(unlist(lapply(chunks, .ddtOf)))
  .fnRe <- "(?<![a-zA-Z0-9_.])(rxDelayD3|rxDelayD2|rxDelayD|delay)[ \t]*\\("
  .map <- character(0) # id -> original call text, shared across chunks
  .oneLine <- function(.l, .ddt) {
    .pos <- 1L
    repeat {
      .m <- regexpr(.fnRe, substr(.l, .pos, nchar(.l)), perl = TRUE)
      if (.m == -1L) {
        break
      }
      .start <- .pos + as.integer(.m) - 1L
      .open <- .start + attr(.m, "match.length") - 1L
      .ch <- strsplit(substr(.l, .open, nchar(.l)), "", fixed = TRUE)[[1]]
      .rel <- which(cumsum((.ch == "(") - (.ch == ")")) == 0L)[1L]
      if (is.na(.rel)) {
        # no matching ")" on this line: leave the call alone
        .pos <- .open + 1L
        next
      }
      .end <- .open + .rel - 1L
      .inner <- substr(.l, .open + 1L, .end - 1L)
      .st <- regmatches(.inner, regexec("^[ \t]*([a-zA-Z][a-zA-Z0-9_.]*)[ \t]*,", .inner))[[1]]
      # keep scanning inside the arguments (nested calls) when this call stays
      if (length(.st) != 2L || .st[2L] %in% .ddt || !(.st[2L] %in% .allDdt)) {
        .pos <- .open + 1L
        next
      }
      .call <- substr(.l, .start, .end)
      .hit <- match(.call, .map)
      if (is.na(.hit)) {
        .id <- sprintf("rx__disg_delay_%d__", length(.map) + 1L)
        .map[[.id]] <<- .call
      } else {
        .id <- names(.map)[.hit]
      }
      .l <- paste0(substr(.l, 1L, .start - 1L), .id, substr(.l, .end + 1L, nchar(.l)))
      .pos <- .start + nchar(.id)
    }
    .l
  }
  .chunks <- lapply(chunks, function(.ln) {
    .ddt <- .ddtOf(.ln)
    vapply(.ln, .oneLine, character(1), .ddt = .ddt, USE.NAMES = FALSE)
  })
  list(chunks = .chunks, map = .map)
}

# Reverse .rxDisguiseDelayChunks(): each unique name is put back as the original call
# text, byte for byte, wherever the optimizer left it (in place, or hoisted into a
# rx_expr_ temporary's definition).
.rxRestoreDelay <- function(txt, map) {
  for (.id in names(map)) {
    txt <- gsub(.id, map[[.id]], txt, fixed = TRUE)
  }
  txt
}

# Index of the ")" matching the "(" at `open`, or NA when the line does not close it.
.rxMatchParen <- function(line, open) {
  .ch <- strsplit(substr(line, open, nchar(line)), "", fixed = TRUE)[[1]]
  .rel <- which(cumsum((.ch == "(") - (.ch == ")")) == 0L)[1L]
  if (is.na(.rel)) NA_integer_ else open + .rel - 1L
}

# Split "state, tau" at its top-level comma.  NULL when there is no such comma or the
# first argument is not a plain name (`delay(f(x), tau)` is not a state).  A state may
# lead with "." (`d/dt(.y.1)` parses), so a name is not required to start with a letter.
# `code` is the code-only form of `inner` (see .rxCodeOnly()); the comma is found in it,
# so a string holding one does not split the arguments, and the text is taken from
# `inner`, which still has the string.  The two agree column for column.
.rxSplitStateTau <- function(inner, code = inner) {
  .ch <- strsplit(code, "", fixed = TRUE)[[1]]
  .depth <- cumsum((.ch == "(") - (.ch == ")"))
  .at <- which(.ch == "," & .depth == 0L)[1L]
  if (is.na(.at)) {
    return(NULL)
  }
  .st <- trimws(substr(inner, 1L, .at - 1L))
  if (!grepl("^[a-zA-Z.][a-zA-Z0-9_.]*$", .st)) {
    return(NULL)
  }
  list(state = .st, tau = trimws(substr(inner, .at + 1L, nchar(inner))))
}

# Comparable form of a duration: whatever spacing the text carries, two durations that
# parse to the same expression compare equal.  Text that does not parse compares as itself.
.rxTauKey <- function(tau) {
  .e <- tryCatch(parse(text = tau)[[1L]], error = function(e) NULL)
  if (is.null(.e)) trimws(tau) else deparse1(.e)
}

# The code part of a line: the comment dropped, and the inside of every string literal
# blanked out.  Neither is code, so a delay() written in one is not a delay() call, and the
# scan below must neither read one nor be stopped by an unbalanced parenthesis in one.
# Blanking rather than removing keeps every column where it was, so what the scan does read
# it reads from the right place.
.rxCodeOnly <- function(line) {
  if (!grepl("[#\"']", line, perl = TRUE)) {
    return(line)
  }
  .ch <- strsplit(line, "", fixed = TRUE)[[1]]
  .q <- ""
  .i <- 1L
  while (.i <= length(.ch)) {
    .c <- .ch[.i]
    if (nzchar(.q)) {
      .ch[.i] <- " "
      if (.c == "\\") {
        # escaped: whatever follows is not a delimiter
        .i <- .i + 1L
        if (.i <= length(.ch)) .ch[.i] <- " "
      } else if (.c == .q) {
        .ch[.i] <- .c # keep the quote that closes it
        .q <- ""
      }
    } else if (.c == "\"" || .c == "'") {
      .q <- .c
    } else if (.c == "#") {
      return(paste(.ch[seq_len(.i - 1L)], collapse = ""))
    }
    .i <- .i + 1L
  }
  paste(.ch, collapse = "")
}

# Durations of every delay(state, tau) in `txt`, per state, in order of first appearance.
# Found by matching parentheses rather than by parsing, the way .rxDisguiseDelayChunks()
# already scans for the same calls: `txt` is reassembled optimizer output, which is rxode2
# syntax and not guaranteed to be valid R, and a scan that quietly stopped working on some
# model shape would silently leave a past() line unmatched.
#
# A call the scan cannot read -- one split over lines, say -- sets the "incomplete"
# attribute: the result is then a subset of the model's delay() calls, so neither the
# order of what it did read nor the absence of a duration from it says anything.
#
# A call is LOCATED on the code-only form of the line and READ off the line itself: a
# duration may legitimately hold a string (`delay(G, 1+(OCC=="first"))`), and the masking
# that keeps the scan out of a string exists only to say what is code, not to alter it.
# The two agree column for column, which is why .rxCodeOnly() blanks rather than removes.
.rxDelayDurs <- function(txt) {
  .re <- "(?<![a-zA-Z0-9_.])delay[ \t]*\\("
  .out <- list()
  .incomplete <- FALSE
  .lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  for (.i in seq_along(.lines)) {
    .raw <- .lines[.i]
    .l <- .rxCodeOnly(.raw)
    .pos <- 1L
    repeat {
      .m <- regexpr(.re, substr(.l, .pos, nchar(.l)), perl = TRUE)
      if (.m == -1L) {
        break
      }
      .open <- .pos + as.integer(.m) + attr(.m, "match.length") - 2L
      .end <- .rxMatchParen(.l, .open)
      if (is.na(.end)) {
        # no matching ")" on this line: skip it and keep scanning
        .incomplete <- TRUE
        .pos <- .open + 1L
        next
      }
      .a <- .rxSplitStateTau(substr(.raw, .open + 1L, .end - 1L), substr(.l, .open + 1L, .end - 1L))
      if (!is.null(.a)) {
        .prev <- .out[[.a$state]]
        if (!(.rxTauKey(.a$tau) %in% vapply(.prev, .rxTauKey, character(1)))) {
          .out[[.a$state]] <- c(.prev, .a$tau)
        }
      }
      .pos <- .open + 1L # keep scanning, including nested delay() calls
    }
  }
  attr(.out, "incomplete") <- .incomplete
  .out
}

# The parts of a `past(state, tau) = ...` line, or NULL when the line is not one.  The
# left-hand side is delimited by the parenthesis matching `past(`, NOT by the first "=" --
# a duration may itself contain one (`past(G, h(x)==1)`).  Delimited on the code-only form
# of the line, for the same reason .rxDelayDurs() scans that: a parenthesis inside a string
# does not close the call.  The duration text still comes from the line itself.
.rxPastLineParts <- function(line) {
  .m <- regexpr("^[ \t]*past[ \t]*\\(", line)
  if (.m == -1L) {
    return(NULL)
  }
  .code <- .rxCodeOnly(line)
  .open <- attr(.m, "match.length")
  .end <- .rxMatchParen(.code, .open)
  if (is.na(.end)) {
    return(NULL)
  }
  .rest <- substr(line, .end + 1L, nchar(line))
  if (!grepl("^[ \t]*(=|<-|~)", .rest)) {
    return(NULL)
  }
  .a <- .rxSplitStateTau(substr(line, .open + 1L, .end - 1L), substr(.code, .open + 1L, .end - 1L))
  if (is.null(.a)) {
    return(NULL)
  }
  c(.a, list(lead = sub("^([ \t]*).*$", "\\1", line), rest = .rest))
}

# Re-point a past() duration at the duration its delay() calls actually ended up with.
#
# On the whole-model path ..rxOptLhs() renders the past() duration through the optimizer,
# so it picks up the same rx_expr_ temporary the matching delay(state, tau) calls do.  The
# chunked path cannot: .rxDisguiseCmt() hides the whole past() left-hand side from the
# optimizer and restores it byte-exactly, so a duration factored out of the delay() calls
# would leave past(state, tau) naming an expression no delay(state, ...) uses any more --
# which .rxValidatePast() rejects at solve time.
#
# This is text only, and no model semantics are involved: the duration on a past() line is
# never evaluated (it exists so a history can be matched to its delay(); see
# src/parseCmtProperties.h).  Optimizing never reorders statements, so a state's delay()
# durations keep their order of first appearance, and `orig` -- the text before optimizing
# -- says which optimized duration each past() line meant.  It is required: without it a
# duration that stopped matching cannot be told from one that never matched.
#
# Only a duration that DID match a delay() before optimizing is ever re-pointed.  A
# duration that matched nothing then matches nothing now for a reason of the model's own --
# a typo, say -- and re-pointing it would turn a duration .rxValidatePast() rejects into
# one it accepts, which is the one thing this pass must not do.  And a state's durations
# are only matched up when the two texts agree on how many it has: optimizing can drop one
# (`0*delay(G,10)` folds to `0`), and the survivor is then not the one a history that named
# the dropped duration meant -- re-pointing it there would quietly hand a delay() term
# another one's history, and the model would solve, wrongly.  Nothing is guessed at: what
# does not line up is left for the validator to report.
.rxRealignPastTau <- function(txt, orig) {
  .ln <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  .parts <- lapply(.ln, .rxPastLineParts)
  .isPast <- which(!vapply(.parts, is.null, logical(1)))
  if (length(.isPast) == 0L) {
    return(txt)
  }
  .opt <- .rxDelayDurs(txt)
  # a delay() the scan could not read -- one split over lines, say -- leaves an incomplete
  # picture, and nothing can be concluded from it: the durations it did read are not the
  # same calls, in the same order, as the ones optimizing produced, and a duration missing
  # from it may be there in the model.  Leave every line alone, which is what this pass did
  # before it existed: the validator still says whatever it would have said.
  if (isTRUE(attr(.opt, "incomplete"))) {
    return(txt)
  }
  .org <- .rxDelayDurs(orig)
  if (isTRUE(attr(.org, "incomplete"))) {
    return(txt)
  }
  .did <- FALSE
  for (.i in .isPast) {
    .p <- .parts[[.i]]
    .o <- .opt[[.p$state]]
    if (is.null(.o)) {
      next
    }
    .key <- .rxTauKey(.p$tau)
    if (.key %in% vapply(.o, .rxTauKey, character(1))) {
      next
    } # already matches
    .g <- .org[[.p$state]]
    .gk <- if (is.null(.g)) character(0) else vapply(.g, .rxTauKey, character(1))
    # it did not match a delay() before optimizing either: not ours to rewrite
    if (!(.key %in% .gk)) {
      next
    }
    if (length(.g) != length(.o)) {
      next
    } # a duration was dropped: nothing lines up
    .j <- match(.key, .gk)
    if (is.na(.j)) {
      next
    }
    .new <- .o[[.j]]
    # keep the caller's spacing: only the duration inside past(...) is rewritten
    .ln[.i] <- paste0(.p$lead, "past(", .p$state, ",", .new, ")", .p$rest)
    .did <- TRUE
  }
  if (!.did) {
    return(txt)
  }
  paste(.ln, collapse = "\n")
}

# A chunk is itself a (smaller) model, so optimize it with rxOptExpr() and chunking off.
# Each chunk restarts its rx_expr_ counter at zero, so the names one chunk introduces would
# collide with another's once reassembled; prefix them per chunk.
#
# Only the names *this* call introduced may be renamed.  A rx_expr_ name already present in
# the chunk -- the model was optimized before, say -- must be left exactly as it is: its
# definition and its uses can sit in different chunks, and renaming them per chunk would
# rename them differently and pull them apart.  Matching whole words likewise keeps a
# variable that merely contains "rx_expr_" (say `my_rx_expr_var`) from being rewritten.
#
# Errors are deliberately not caught here: a chunk that cannot be optimized must reach
# .rxOptExprChunked(), which falls back to the whole model.
#' Does the model text already use a temporary named `prefix<digits>`?
#'
#' @param prefix Temporary prefix, eg "rx_expr_"
#' @param txt Model text
#' @return TRUE when an identifier `prefix<digits>` occurs in `txt`
#' @noRd
.rxOptHasTemps <- function(txt) {
  .rxOptPrefixUsed("rx_expr_(c[0-9]+_)?(cse_)*", txt)
}

#' Warn when rxOptExpr() is given text it has already optimized
#'
#' Only the outermost rxOptExpr() call warns, so a chunked call warns once.
#'
#' @param txt Model text
#' @return Nothing, called for the warning
#' @noRd
.rxOptWarnRepeat <- function(txt) {
  if (identical(.rxOptEnv$.depth, 1L) && !isTRUE(.rxOptEnv$.iterating) && .rxOptHasTemps(txt)) {
    warning(
      "'rxOptExpr()' input already has common subexpression temporaries ",
      "(rx_expr_*); the model was optimized more than once, so new ",
      "temporaries get a distinct prefix",
      call. = FALSE
    )
  }
  invisible()
}

.rxOptPrefixUsed <- function(prefix, txt) {
  any(grepl(
    # (.rxOptSsa() writes a reassigned temporary as rx__ssa<k>__<name>)
    paste0("(^|[^A-Za-z0-9_.]|rx__ssax*[0-9]+__)", prefix, "[0-9]+($|[^A-Za-z0-9_.])"),
    txt
  ))
}

#' Is a chunk result not a single optimized model string?
#'
#' @param r what optimizing a chunk returned: a string, or the error (a
#'   condition, or a mirai error value) it raised
#' @return TRUE when `r` is not a single non-NA string
#' @noRd
.rxOptChunkFailed <- function(r) {
  inherits(r, "miraiError") ||
    inherits(r, "errorValue") ||
    inherits(r, "condition") ||
    !is.character(r) ||
    length(r) != 1L ||
    is.na(r)
}

#' Why a mirai task's result is a failure, for a message
#'
#' A condition, or a `miraiError` (an error raised in the daemon), gives its
#' message; an `errorValue` (a connection or timeout failure, which carries only
#' an NNG error code) gives that code; anything else (a result of the wrong
#' type or length) gives its class and length.
#'
#' @param r a failed result from a mirai task, or from an `rxOptExpr()` chunk
#' @return a single string
#' @noRd
.miraiFailWhy <- function(r) {
  .m <- tryCatch(conditionMessage(r), error = function(e) NULL)
  if (is.character(.m) && length(.m) == 1L && !is.na(.m)) {
    return(.m)
  }
  if (inherits(r, "errorValue") && is.numeric(r) && length(r) == 1L) {
    return(sprintf("mirai errorValue %d", as.integer(r)))
  }
  paste0(class(r)[1], "[", length(r), "]")
}

#' The error a chunk raises in a mirai daemon for functions it lacks
#'
#' @param fun names of the functions the daemon's parse did not find: R user
#'   functions of the calling session, or names that are not functions at all
#' @return a condition of class `rxOptChunkUdfMissing`, carrying `fun`
#' @noRd
.rxOptChunkUdfMissing <- function(fun) {
  structure(
    class = c("rxOptChunkUdfMissing", "error", "condition"),
    list(
      message = sprintf("calls functions this process does not have: %s", paste(fun, collapse = ", ")),
      call = NULL,
      fun = fun
    )
  )
}

#' Optimize here the chunks a mirai daemon could not for want of R user functions
#'
#' Only a `.rxOptChunkUdfMissing()` result is optimized again.  Any other daemon
#' failure (an error, a lost connection, a timeout) is left for the caller's
#' check, which falls back to the whole model.
#'
#' @param res the chunk results collected from the daemons
#' @param chunks,msg,expensive as for `.rxOptExprChunk()`
#' @return `res`, with each such chunk replaced by its result here (or the error
#'   it raised here)
#' @noRd
.rxOptChunkRedo <- function(res, chunks, msg, expensive = FALSE) {
  .redo <- which(vapply(res, inherits, logical(1), what = "rxOptChunkUdfMissing"))
  if (length(.redo) == 0L) {
    return(res)
  }
  .fun <- unique(unlist(lapply(res[.redo], `[[`, "fun"), use.names = FALSE))
  .malert(sprintf(
    "%d of %d chunks call functions the daemons do not have (%s) and are optimized in this session",
    length(.redo),
    length(res),
    paste(.fun, collapse = ", ")
  ))
  for (.i in .redo) {
    res[[.i]] <- tryCatch(.rxOptExprChunk(.i, chunks, msg, expensive = expensive), error = function(e) e)
  }
  res
}

.rxOptExprChunk <- function(
  i,
  chunks,
  msg,
  impure = .rxImpureEnv$names,
  expensive = FALSE,
  depth = .rxOptEnv$.depth,
  udf = NULL
) {
  # A mirai daemon has its own rxImpureFun() and rxFun() registries, and starts
  # at depth 0, where rxOptExpr() makes every pass itself.  Use the caller's
  # registries and depth, so a chunk gets the one pass it gets serially; the
  # outer call makes the further passes.  `udf` (from .udfRegPortable()) also
  # switches on the recording of functions the parse cannot find; NULL keeps
  # this session's registries and records nothing.
  if (!is.null(udf)) {
    .savedUdf <- .udfRegLoad(udf)
    on.exit(.udfRegRestore(.savedUdf), add = TRUE)
    # R user functions are not sent: they live in the caller's session.  Note
    # the ones this parse cannot find, so the caller can tell that failure from
    # any other.
    .udfEnv$notFound <- character(0)
    on.exit(.udfEnv$notFound <- NULL, add = TRUE)
  }
  .oldImpure <- .rxImpureEnv$names
  .rxImpureEnv$names <- impure
  on.exit(.rxImpureEnv$names <- .oldImpure, add = TRUE)
  .oldDepth <- .rxOptEnv$.depth
  .rxOptEnv$.depth <- depth
  on.exit(.rxOptEnv$.depth <- .oldDepth, add = TRUE)
  .txt <- paste(chunks[[i]], collapse = "\n")
  .o <- tryCatch(
    suppressMessages(rxOptExpr(.txt, msg, chunkLines = 0L, expensive = expensive)),
    error = function(e) e
  )
  if (inherits(.o, "error")) {
    if (length(.udfEnv$notFound) > 0L) {
      stop(.rxOptChunkUdfMissing(unique(.udfEnv$notFound)))
    }
    stop(.o)
  }
  # whole identifiers only; `.` is part of a name, as in .rxOptPrefixUsed()
  .b <- function(re) paste0("(?<![A-Za-z0-9_.])", re, "(?![A-Za-z0-9_.])")
  .re <- .b("rx_expr_(cse_)*[0-9]+")
  .new <- setdiff(
    unique(regmatches(.o, gregexpr(.re, .o, perl = TRUE))[[1]]),
    unique(regmatches(.txt, gregexpr(.re, .txt, perl = TRUE))[[1]])
  )
  for (.v in .new) {
    .o <- gsub(.b(.v), sub("^rx_expr_", sprintf("rx_expr_c%d_", i), .v), .o, perl = TRUE)
  }
  .o
}

# Chunked (optionally parallel) common subexpression optimization.  Subexpressions are only
# shared within a chunk, so the optimized text is not the text the whole-model call would
# produce -- it carries more temporaries -- but it is an equivalent model, with the same
# states and parameters and the same solution, and a malformed model still raises the same
# error.  What is optimized changes; what the model *means* does not.
.rxOptExprChunked <- function(
  x,
  msg = "model",
  chunkLines = 40L,
  parallel = 0L,
  expensive = FALSE,
  stopIfNone = FALSE,
  normalized = FALSE
) {
  # Never rxNorm() the whole model here.  Normalizing (i.e. parsing) is itself strongly
  # superlinear in model size, and is what actually dominates optimizing a large model: on a
  # 275-line augmented model the whole-model call is ~113s, of which the common subexpression
  # search is only ~15s.  Chunking is fast precisely because rxOptExpr() normalizes each
  # chunk on its own, so normalizing the whole model here would pay the very cost this is
  # avoiding.  Text is already line-oriented and is split as-is; only an object needs rxNorm.
  #
  # Mirror how rxModelVars() reads a character, in its order: a length-1 string may be a
  # filename (the file holds the model text; read it) or a registered model name (it has no
  # "=", "<-" or "~"; only rxNorm() can resolve it); anything else is literal model text.
  if (
    is.character(x) &&
      length(x) == 1L &&
      isTRUE(tryCatch(file.exists(x), error = function(e) FALSE, warning = function(w) FALSE))
  ) {
    x <- readLines(x, warn = FALSE)
  } else if (is.character(x) && length(x) == 1L && !grepl("[=~]|<-", x)) {
    x <- rxNorm(x)
  }
  .txt <- if (is.character(x)) paste(x, collapse = "\n") else rxNorm(x)
  .rxOptWarnRepeat(.txt)
  .ln <- strsplit(.txt, "\n", fixed = TRUE)[[1]]
  # Chunk only when it will actually pay.  What chunking buys is amortizing the
  # PARSE, whose cost tracks the model's total CHARACTERS -- not its line count,
  # which is what `chunkLines` counts.  Measured, whole-model against chunked,
  # on second-order sensitivity models:
  #
  #    70 KB   0.39s vs  2.00s   chunking 5.1x WORSE
  #   261 KB   2.03s vs  2.16s            1.07
  #   636 KB   5.42s vs  5.61s            1.03
  #   975 KB   9.24s vs  8.60s            0.93
  #   1.39 MB 15.39s vs  4.42s            0.29
  #   3.14 MB 59.75s vs  6.70s   chunking 8.9x BETTER
  #
  # The knee is near 1 MB and the payoff is very asymmetric: at most ~7% lost
  # below it against 3-9x gained above, so the threshold sits below the knee.
  # A model with few but enormous lines is chunked; one with many short lines is
  # not, which is the opposite of what the line count would have decided.
  # A model with if/while blocks is not split: a chunk could hold part of a
  # block, and what changes in it is a property of the whole model.
  if (
    nchar(.txt) < getOption("rxode2.optExprChunkChars", 524288L) ||
      length(.ln) <= chunkLines ||
      grepl(.rxOptBlockRe, .txt)
  ) {
    return(.rxOptExprOnce(
      .txt,
      msg = msg,
      chunkLines = 0L,
      expensive = expensive,
      stopIfNone = stopIfNone,
      normalized = normalized
    ))
  }
  # Chunking introduces names of its own into the model's namespace: rx_expr_c<i>_ for the
  # temporaries a chunk contributes, and rx__disg_ while a compartment-scoped line or a
  # boundary-split delay() call is disguised.  A model that already uses such a name would
  # have it silently captured --
  # renaming or restoring would rewrite the model's own variable -- so do not chunk it.
  if (grepl("rx_expr_c[0-9]", .txt) || grepl("rx__disg_", .txt, fixed = TRUE)) {
    return(.rxOptExprOnce(
      .txt,
      msg = msg,
      chunkLines = 0L,
      expensive = expensive,
      stopIfNone = stopIfNone,
      normalized = normalized
    ))
  }

  # Disguise compartment-scoped left-hand sides so that every chunk parses standalone.
  .chunks <- .rxBalancedChunks(
    strsplit(.rxDisguiseCmt(.txt), "\n", fixed = TRUE)[[1]],
    mean(pmax(1L, nchar(.ln))) * chunkLines
  )
  # Disguise delay() calls that a chunk boundary separated from their d/dt().
  .delay <- .rxDisguiseDelayChunks(.chunks)
  .chunks <- .delay$chunks
  .nChunks <- length(.chunks)

  # `parallel` carries rxControl(cores=)'s semantics: 0 means the rxode2 thread setting
  # (rxCores(), which setRxThreads()/OMP_THREAD_LIMIT control -- so CRAN and users tune
  # this with the same knob as the solver), n > 0 means n.  Never use more daemons than
  # there are chunks, nor more than that thread setting; a single daemon has no
  # parallelism to offer, only dispatch overhead, so 1 runs serially.
  .nDaemons <- as.integer(parallel)
  if (is.na(.nDaemons) || .nDaemons < 0L) {
    .nDaemons <- 0L
  }
  if (.nDaemons == 0L) {
    .nDaemons <- max(1L, as.integer(rxCores()))
  }
  .nDaemons <- min(.nDaemons, .nChunks, max(1L, as.integer(rxCores())))
  .useMirai <- .nDaemons > 1L
  # A caller's existing mirai pool is used as-is and never shut down; a pool of our own
  # is only worth starting (a few seconds: each daemon loads rxode2) when there are
  # enough chunks for the parallel win to beat that startup.
  .ownDaemons <- FALSE
  if (.useMirai) {
    .have <- tryCatch(sum(mirai::status()$connections) > 0L, error = function(e) FALSE)
    if (!.have) {
      .ownDaemons <- .nChunks >= 4L
      .useMirai <- .ownDaemons
    }
  }
  .malert(sprintf(
    "optimizing duplicate expressions in %s (%d chunks%s)...",
    msg,
    .nChunks,
    if (.useMirai) sprintf(", %d daemons", .nDaemons) else ""
  ))

  # Collect the chunks, then check them ONCE.  The two routes used to carry their own
  # acceptance rule -- the serial one vapply(character(1)), the parallel one merely
  # is.character() -- so a chunk result that was character but not a single string was
  # rejected serially and pasted in parallel.  The two routes then returned DIFFERENT
  # MODELS from the same call, which is the one thing they must never do, and the
  # difference showed up only where that case arose (a Windows check, where the serial
  # route fell back to the whole model and the parallel route did not).  One rule now
  # decides for both, and it is applied after collection rather than inside it.
  .optRes <- tryCatch(
    {
      .res <- if (.useMirai) {
        if (.ownDaemons) {
          mirai::daemons(.nDaemons)
          on.exit(mirai::daemons(0), add = TRUE)
        }
        # `.rxOptExprChunk` is passed as an argument, carrying the rxode2 namespace as its
        # environment, so a chunk is optimized by the same code path serially and in parallel.
        .tasks <- mirai::mirai_map(
          seq_len(.nChunks),
          function(.i, .chunks, .msg, .optOne, .impure, .expensive, .depth, .udf) {
            library(rxode2)
            # returned rather than raised, so it keeps its class and its names
            tryCatch(
              .optOne(.i, .chunks, .msg, .impure, .expensive, .depth, .udf),
              rxOptChunkUdfMissing = function(e) e
            )
          },
          .args = list(
            .chunks = .chunks,
            .msg = msg,
            .optOne = .rxOptExprChunk,
            .impure = .rxImpureEnv$names,
            .expensive = expensive,
            .depth = .rxOptEnv$.depth,
            .udf = .udfRegPortable()
          )
        )
        # A chunk that failed in a daemon comes back as an error object rather than
        # throwing, so it reaches the check below as a value like any other.
        # An R user function exists only in this session, so a daemon cannot parse a
        # chunk that calls one; such a chunk is optimized here, as the serial route
        # does.  Every other daemon failure is left to the check below.
        .rxOptChunkRedo(
          lapply(seq_len(.nChunks), function(.i) .tasks[[.i]][]),
          .chunks,
          msg,
          expensive = expensive
        )
      } else {
        lapply(seq_len(.nChunks), function(.i) {
          tryCatch(.rxOptExprChunk(.i, .chunks, msg, expensive = expensive), error = function(e) e)
        })
      }
      vapply(
        seq_len(.nChunks),
        function(.i) {
          .r <- .res[[.i]]
          if (.rxOptChunkFailed(.r)) {
            stop(
              sprintf("chunk %d did not optimize to a single model string: %s", .i, .miraiFailWhy(.r)),
              call. = FALSE
            )
          }
          .r
        },
        character(1)
      )
    },
    error = function(e) e
  )
  .failed <- inherits(.optRes, "condition")
  .opt <- if (.failed) NULL else .optRes

  # A chunk is only a fragment of the model, so it can fail to optimize where the whole
  # model would not -- it may hold a compartment-scoped line the disguise did not recognise,
  # or only part of a statement.  It can equally fail because the model is malformed, and
  # the chunk alone cannot tell those apart.  The whole model can: it optimizes cleanly for
  # a mere fragment, and raises exactly what the unchunked call raises for a broken model.
  # (A chunk with nothing left to reduce returns its text and does not error, so an ordinary
  # model never lands here.)
  if (is.null(.opt)) {
    # Say why.  Falling back silently makes a chunked call that quietly stopped chunking
    # indistinguishable from one that never chunked, which is how the serial/parallel
    # divergence above went unnoticed until a platform surfaced it.
    if (.failed) {
      .malert(sprintf("chunked optimization fell back to the whole %s: %s", msg, conditionMessage(.optRes)))
    }
    return(.rxOptExprOnce(
      .txt,
      msg = msg,
      chunkLines = 0L,
      expensive = expensive,
      stopIfNone = stopIfNone,
      normalized = normalized
    ))
  }
  .out <- .rxRestoreCmt(.rxRestoreDelay(paste(.opt, collapse = "\n"), .delay$map))
  .rxRealignPastTau(.out, .txt)
}

#' Common subexpression elimination in C
#'
#' Hands the normalized model, one statement per element, to src/rxCse.c.  The
#' C pass counts subexpressions in a hash rather than a named R list, so it is
#' linear where the R walker is quadratic, and it counts each statement in an
#' OpenMP region.
#'
#' Returns `NA_character_` when the C pass declines -- an unsupported left-hand
#' side, `past()`, an `if`/`else` block, a numeric literal it will not render
#' exactly, or simply no repeated subexpression.  The caller then runs the R
#' implementation, so declining is always safe.
#'
#' @param norm normalized model text, as `rxNorm()` returns it
#' @param impure names of called functions that are never shared
#' @param expensive give a single expensive call its own temporary
#' @return optimized model text, or `NA_character_` to decline
#' @author Matthew L. Fidler
#' @noRd
.rxOptExprC <- function(norm, impure = character(0), expensive = FALSE) {
  if (!isTRUE(getOption("rxode2.optExprC", TRUE))) {
    return(NA_character_)
  }
  if (!is.character(norm) || length(norm) != 1L || is.na(norm)) {
    return(NA_character_)
  }
  .l <- strsplit(norm, "\n", fixed = TRUE)[[1]]
  .l <- .l[nzchar(trimws(.l))]
  if (length(.l) == 0L) {
    return(NA_character_)
  }
  .Call(`_rxode2_rxCse`, .l, as.character(impure), isTRUE(expensive))
}

# History calls (lag()/lead()/diff()/first()/last() and their 0 variants) are
# never hoisted: hoisting one could move a self-recursive `x = f(lag(x, 1))`
# reference above the assignment of x, which the parser rejects.  Nor is a
# d/dt() read (`dt(`): its value is set by the d/dt() lines, and its parts are
# not expressions.  A bare podo() or a transit() reads the compartment of the
# d/dt() it is written at, so it cannot move either (#3296).  Mirrored by
# csHasHistCall() in src/rxCseSel.h.
.rxOptHistRe <- paste0(
  "(^|[^A-Za-z0-9_.])(lag|lead|diff)0?\\(|(^|[^A-Za-z0-9_.])(first|last|dt)\\(|",
  "(^|[^A-Za-z0-9_.])(podo\\(\\)|transit\\()"
)

# Calls that are never shared, since each evaluation can differ: random draws,
# simeta()/simeps(), mixtures, and functions registered with rxImpureFun().
# Spelled as in the normalized model; R/rxFullOpt.R `.rxFullOptImpureBuiltin`
# is the C spelling.
.rxOptImpureBuiltin <- unique(c(
  sub("_$", "", sub("^_", "", .rxFullOptImpureBuiltin)),
  "rxord",
  "rxTteSim"
))

#' Impure function names called in a normalized model
#'
#' @param norm normalized model text
#' @return character vector of the impure names `norm` calls
#' @author Matthew L. Fidler
#' @noRd
.rxOptImpureCalls <- function(norm) {
  .calls <- unique(regmatches(norm, gregexpr("[A-Za-z_.][A-Za-z0-9_.]*(?=\\()", norm, perl = TRUE))[[1]])
  .calls[.calls %in% c(.rxOptImpureBuiltin, .rxImpureFunNames())]
}

# linCmtB() is listed in .rxOptImpureBuiltin, so the CSE never shares it: its
# value call computes the record and its sentinels change the kernel's state.
# Most of the calls a generated model makes only read the record's computed
# state: the value itself (which1 = which2 = -1, a memo hit after the first),
# the kernel's stored Jacobian, amounts and concentration gradient (its
# linCmtBread(): which1 >= 0 with which2 >= 0 or -2, and which1 = -2 with
# which2 >= 0), the second-order reads (-20/-21) and the eta-space carry's
# reads (-33 .. -36).  A FOCEi gradient model writes the same read many times
# per record, and each call pays the kernel's entry.  So a state read is
# renamed `linCmtBr<epoch>__(`, a name not in .rxOptImpureBuiltin, where the
# epoch counts the statements with a state-changing linCmtB() call so far: two
# reads with such a call between them are never merged, and a temporary is
# defined at its first use, after the calls before it.
# .rxOptLinCmtUnmarkStateReads() names them back.
#' Is a linCmtB() call with these selectors a state read?
#' @param w1,w2 the which1/which2 arguments (NA when not a number)
#' @return logical, one per call
#' @noRd
.rxOptLinCmtIsStateRead <- function(w1, w2) {
  !is.na(w1) &
    !is.na(w2) &
    ((w1 == -1 & w2 == -1) |
      (w1 >= 0 & (w2 >= 0 | w2 == -2)) |
      (w1 == -2 & w2 >= 0) |
      w1 %in% c(-20, -21, -33, -34, -35, -36))
}

#' Mark the linCmtB() state reads of a normalized model shareable
#' @param norm normalized model text
#' @return `norm` with each state read renamed `linCmtBr<epoch>__(`
#' @noRd
.rxOptLinCmtMarkStateReads <- function(norm) {
  if (!grepl("linCmtB(", norm, fixed = TRUE)) {
    return(norm)
  }
  .l <- strsplit(norm, "\n", fixed = TRUE)[[1]]
  .epoch <- 0L
  for (.i in seq_along(.l)) {
    if (!grepl("linCmtB(", .l[.i], fixed = TRUE)) {
      next
    }
    .nCalls <- lengths(gregexpr("linCmtB(", .l[.i], fixed = TRUE))
    .m <- gregexpr("linCmtB[(]([^,()]*,){7}", .l[.i], perl = TRUE)[[1]]
    if (.m[1] < 0 || length(.m) != .nCalls) {
      # a call whose selectors cannot be read may change state
      .epoch <- .epoch + 1L
      next
    }
    .calls <- regmatches(.l[.i], list(.m))[[1]]
    .a <- lapply(.calls, function(.c) {
      suppressWarnings(as.numeric(strsplit(.c, ",", fixed = TRUE)[[1]][6:7]))
    })
    .w1 <- vapply(.a, `[`, numeric(1), 1L)
    .w2 <- vapply(.a, `[`, numeric(1), 2L)
    if (all(.rxOptLinCmtIsStateRead(.w1, .w2))) {
      .l[.i] <- gsub("linCmtB(", sprintf("linCmtBr%d__(", .epoch), .l[.i], fixed = TRUE)
    } else {
      # a state-changing call: the statement stays whole and a new epoch starts
      .epoch <- .epoch + 1L
    }
  }
  paste(.l, collapse = "\n")
}

#' Undo .rxOptLinCmtMarkStateReads()
#' @param txt optimized model text
#' @return `txt` with every `linCmtBr<epoch>__(` named `linCmtB(` again
#' @noRd
.rxOptLinCmtUnmarkStateReads <- function(txt) {
  gsub("linCmtBr[0-9]+__[(]", "linCmtB(", txt, perl = TRUE)
}

# regular expression matching a call to any of `fns` (identifiers)
.rxOptCallRe <- function(fns) {
  paste0(
    "(^|[^A-Za-z0-9_.])(",
    paste(gsub(".", "\\.", fns, fixed = TRUE), collapse = "|"),
    ")\\("
  )
}

# Calls worth computing on their own line (rxOptExpr(expensive = TRUE))
.rxOptExpensiveFuns <- c(
  "exp",
  "log",
  "log10",
  "log2",
  "log1p",
  "expm1",
  "sqrt",
  "gamma",
  "lgamma",
  "lgamma1p",
  "digamma",
  "trigamma",
  "beta",
  "lbeta",
  "sin",
  "cos",
  "tan",
  "asin",
  "acos",
  "atan",
  "atan2",
  "sinh",
  "cosh",
  "tanh",
  "pnorm",
  "qnorm",
  "dnorm",
  "erf",
  "erfc",
  "expit",
  "logit",
  "probit",
  "probitInv",
  "pow",
  "R_pow"
)

#' Is the key one power `x^y`: a `^` at depth 0 and no other operator there?
#'
#' Mirrors csIsPowExpr() in src/rxCseSel.h.
#'
#' @param k subexpression text
#' @return logical
#' @noRd
.rxOptIsPowExpr <- function(k) {
  .ch <- strsplit(k, "", fixed = TRUE)[[1]]
  if (!length(.ch) || .ch[1] == "^") {
    return(FALSE)
  }
  .d <- cumsum((.ch %in% c("(", "[")) - (.ch %in% c(")", "]")))
  .o <- .ch %in% c("(", "[", ")", "]") == FALSE & .d == 0L
  .prev <- c("", .ch[-length(.ch)])
  .bad <- .o &
    .ch %in% c("+", "-", "*", "/", "%", "<", ">", "=", "!", "&", "|", ",") &
    !(.prev == "^" & .ch %in% c("-", "+"))
  !any(.bad) && any(.o & .ch == "^") && .d[length(.d)] == 0L
}

#' Is each key one call `f(...)` of a function in `.rxOptExpensiveFuns`?
#'
#' Mirrors csIsExpensiveCall() in src/rxCseSel.h: the function's opening
#' parenthesis closes at the last character, and no `delay()` is inside.
#'
#' @param keys subexpression texts
#' @return logical
#' @noRd
#' @author Matthew L. Fidler
.rxOptIsExpensiveCall <- function(keys) {
  vapply(
    keys,
    function(.k) {
      if (.rxOptIsPowExpr(.k)) {
        return(!grepl("delay(", .k, fixed = TRUE))
      }
      .m <- regexpr("^[A-Za-z_.][A-Za-z0-9_.]*[(]", .k)
      if (.m == -1L) {
        return(FALSE)
      }
      .fn <- substr(.k, 1L, attr(.m, "match.length") - 1L)
      if (!(.fn %in% .rxOptExpensiveFuns) || grepl("delay(", .k, fixed = TRUE)) {
        return(FALSE)
      }
      .ch <- strsplit(substring(.k, nchar(.fn) + 1L), "", fixed = TRUE)[[1]]
      .d <- cumsum((.ch == "(") - (.ch == ")"))
      .z <- which(.d == 0L)
      length(.z) > 0L && .z[1] == length(.ch)
    },
    logical(1),
    USE.NAMES = FALSE
  )
}

#' Optimize rxode2 for computer evaluation
#'
#' This optimizes rxode2 code for computer evaluation by only
#' calculating redundant expressions once.
#'
#' @param x rxode2 model that can be accessed by rxNorm
#'
#' @param msg This is the name of type of object that rxode2 is
#'     optimizing that will in the message when optimizing.  For
#'     example "model" will produce the following message while
#'     optimizing the model:
#'
#'  finding duplicate expressions in model...
#'
#' @param chunkLines Integer; when positive (the default is 40), a model
#'     longer than this many lines is optimized in contiguous
#'     cost-balanced chunks of roughly this many lines instead of in a
#'     single pass; `0` always optimizes the whole model at once.
#'     Chunking amortizes the strongly superlinear cost of normalizing a
#'     large machine-generated model, which is what dominates the
#'     optimization of a sensitivity- or Jacobian-augmented model.
#'     Subexpressions are then shared only within a chunk, so the result
#'     is an equivalent model -- the same states, parameters, solution
#'     and errors -- carrying more temporaries.  A chunk is a fragment,
#'     so if any chunk fails to optimize the whole model is optimized
#'     instead.
#'
#' @param parallel Integer; number of `mirai` daemons used to optimize
#'     the chunks in parallel, used only when the model is chunked.  It
#'     carries the same semantics as `rxControl(cores=)`: `0` (the
#'     default) means the rxode2 thread setting `rxCores()`
#'     (`setRxThreads()`, `OMP_THREAD_LIMIT`); `1` runs the chunks
#'     serially.  It is capped by the number of chunks and by
#'     `rxCores()`, so it will not oversubscribe.  An existing `mirai`
#'     daemon pool is used as-is and left running; otherwise a pool is
#'     started for the call and shut down when it returns, and only when
#'     the model splits into at least 4 chunks, where the parallel win
#'     covers the startup.
#'
#' @param expensive Logical; when `TRUE`, a call to an expensive function
#'     (such as `exp()`, `log()`, `sqrt()` or `pnorm()`) inside a larger
#'     expression gets its own temporary even when it appears only once; a
#'     call that is a whole right-hand side stays where it is.  A temporary
#'     that depends only on parameters is then a statement of its own, which
#'     the subject-level values (`options(rxode2.subjConst)`) compute once per
#'     subject even when the call sat inside `d/dt()`; the GPU methods compute
#'     such temporaries once per interval.  Defaults to
#'     `getOption("rxode2.optExprExpensive", TRUE)`, so estimation methods
#'     that call `rxOptExpr()` follow the option.
#'
#' @return Optimized rxode2 model text.  The order and type lhs and
#'     state variables is maintained while the evaluation is sped up.
#'     While parameters names are maintained, their order may be
#'     modified.
#'
#' @author Matthew L. Fidler
#' @export
#' @family Solver options and performance
#' @examples
#' \donttest{
#' pk <- function() {
#'   model({
#'     d/dt(depot) <- -exp(lka) * depot
#'     d/dt(central) <- exp(lka) * depot - exp(lcl) / exp(lv) * central
#'     cp <- central / exp(lv)
#'   })
#' }
#' # exp(lka) and exp(lv) are computed once
#' writeLines(rxOptExpr(pk))
#' }
rxOptExpr <- function(
  x,
  msg = "model",
  chunkLines = 40L,
  parallel = 0L,
  expensive = getOption("rxode2.optExprExpensive", TRUE)
) {
  force(x) # (a nested rxOptExpr() call is a call of its own, not a chunk of this one)
  .depth <- if (is.integer(.rxOptEnv$.depth)) .rxOptEnv$.depth else 0L
  if (.depth > 0L) {
    # a chunk of an outer call: one pass, the outer call iterates
    return(.rxOptExprOnce(x, msg = msg, chunkLines = chunkLines, parallel = parallel, expensive = expensive))
  }
  # One pass shares the innermost repeats only: an expression that repeats
  # once its own repeated parts are temporaries (`f(exp(a+b))` written three
  # times, a linCmtB() read whose arguments are expressions) is not a
  # candidate until the next pass.  So pass until the text stops changing.
  .cur <- .rxOptExprOnce(x, msg = msg, chunkLines = chunkLines, parallel = parallel, expensive = expensive)
  # the later passes read text this call optimized itself: no repeat warning
  .rxOptEnv$.iterating <- TRUE
  on.exit(.rxOptEnv$.iterating <- FALSE, add = TRUE)
  for (.i in seq_len(.rxOptMaxPasses - 1L)) {
    if (!is.character(.cur) || length(.cur) != 1L) {
      break
    }
    .nxt <- suppressMessages(.rxOptExprOnce(
      .cur,
      msg = msg,
      chunkLines = chunkLines,
      parallel = parallel,
      expensive = expensive,
      stopIfNone = TRUE,
      normalized = TRUE
    ))
    # keep a pass only when it shared something more; otherwise the text of
    # the last productive pass stands as written
    if (!is.character(.nxt) || .rxOptNTemps(.nxt) <= .rxOptNTemps(.cur)) {
      break
    }
    .cur <- .nxt
  }
  .cur
}

# a number as an initial condition: what the grammar reads as a numeric x(0) (ini_const in inst/tran.g).  Anything
# else, `+0` or `0*k` included, is an expression that the generated inis() assigns
.rxIsNumText <- function(txt) {
  grepl("^\\s*(-\\s*)?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][-+]?[0-9]+)?\\s*$", txt)
}

# the initial-condition lines of a normalized model text: `state(0)=`, also under the name .rxDisguiseCmt()
# gives it in a chunk (283029 is "(0)" in its hex form)
.rxIniLineRe <- paste0(
  "^\\s*([A-Za-z.][A-Za-z0-9_.]*\\(0\\)|rx__disg_ic__[A-Za-z0-9_.]*__|rx__disg_lhs__[0-9a-f]*283029__)",
  "\\s*="
)

# The optimizer never sees an initial condition: folding an expression to a number (`0*tb` to 0) would change what
# inis() assigns again when a steady-state dose starts its search.  Each line leaves a placeholder in its place,
# since it reads what is assigned before it, and comes back as it was written.
.rxIniHide <- function(norm) {
  .l <- strsplit(norm, "\n", fixed = TRUE)[[1]]
  .w <- grep(.rxIniLineRe, .l)
  .ini <- .l[.w]
  if (length(.w) > 0L) {
    .l[.w] <- sprintf("rx__ini%d__=1;", seq_along(.w))
  }
  list(txt = paste(.l, collapse = "\n"), ini = .ini)
}

.rxIniShow <- function(txt, ini) {
  if (length(ini) == 0L) {
    return(txt)
  }
  .l <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  .w <- grep("^rx__ini[0-9]+__=", .l)
  .i <- as.integer(sub("^rx__ini([0-9]+)__=.*$", "\\1", .l[.w]))
  .l[.w] <- paste0(sub(";\\s*$", "", ini[.i]), ifelse(endsWith(.l[.w], ";"), ";", ""))
  paste(.l, collapse = "\n")
}

# the most common-subexpression passes rxOptExpr() makes
.rxOptMaxPasses <- 6L

# how many common-subexpression temporaries a model text defines
.rxOptNTemps <- function(txt) {
  .m <- gregexpr("(?m)^rx_expr_[A-Za-z0-9_]*~", txt, perl = TRUE)[[1]]
  sum(.m > 0L)
}

.rxOptExprOnce <- function(
  x,
  msg = "model",
  chunkLines = 40L,
  parallel = 0L,
  expensive = FALSE,
  stopIfNone = FALSE,
  normalized = FALSE
) {
  .depth <- if (is.integer(.rxOptEnv$.depth)) .rxOptEnv$.depth else 0L
  .expensive <- isTRUE(expensive)
  .rxOptEnv$.depth <- .depth + 1L
  on.exit(.rxOptEnv$.depth <- .depth)
  .chunkLines <- as.integer(chunkLines)
  if (!is.na(.chunkLines) && .chunkLines > 0L) {
    return(.rxOptExprChunked(
      x,
      msg = msg,
      chunkLines = .chunkLines,
      parallel = parallel,
      expensive = .expensive,
      stopIfNone = stopIfNone,
      normalized = normalized
    ))
  }
  .oldOpts <- options()
  options(digits = 22)
  on.exit(options(.oldOpts), add = TRUE)
  .rxOptEnv$.list <- list()
  .rxOptEnv$.top <- list()
  .rxOptEnv$.rep <- list()
  .rxOptEnv$.added <- NULL
  .rxOptEnv$.exclude <- ""
  # (a later pass of rxOptExpr() runs under suppressMessages(): do not format what is dropped)
  .say <- !isTRUE(.rxOptEnv$.iterating)
  if (.say) {
    .malert(sprintf("finding duplicate expressions in %s...", msg))
  }
  # a later pass reads text the previous pass wrote in the normalized form
  # (no comments, one statement per line): parsing it again changes nothing
  .norm <- if (normalized && is.character(x)) paste(x, collapse = "\n") else rxNorm(x)
  .rxOptWarnRepeat(.norm)
  .ini <- .rxIniHide(.norm)
  .norm <- .ini$txt
  ## Version reassigned variables so no temporary outlives one of its inputs (#1782)
  .ssa <- .rxOptSsa(.norm)
  if (!is.null(.ssa)) {
    .norm <- .ssa$txt
  }
  # (with blocks, a temporary can read only what never changes; a linCmtB() state read does)
  .block <- grepl(.rxOptBlockRe, .norm)
  ## The C pass first; it returns NA when it will not reproduce the R walker
  ## exactly, and the R implementation below then runs.  Chunking calls this
  ## same whole-model path once per chunk, so chunks go through C too.
  if (!.block) {
    .norm <- .rxOptLinCmtMarkStateReads(.norm)
  }
  .impure <- .rxOptImpureCalls(.norm)
  .cse <- if (.block) NA_character_ else .rxOptExprC(.norm, .impure, .expensive)
  if (!is.na(.cse)) {
    return(.rxIniShow(.rxOptSsaUndo(.rxOptLinCmtUnmarkStateReads(.cse), .ssa), .ini$ini))
  }
  # nothing left to share and the caller drops a pass that shares nothing:
  # skip the R walker, which would only reprint the text
  if (stopIfNone && isTRUE(attr(.cse, "none"))) {
    return(x)
  }
  .p <- eval(parse(text = paste0("quote({", .norm, "})")))
  .lines <- ..rxOpt(.p, progress = TRUE)
  .cnt <- unlist(.rxOptEnv$.list)
  .keep <- .cnt > 1L
  if (.expensive && length(.cnt) > 0L) {
    .top <- vapply(
      names(.rxOptEnv$.list),
      function(.n) {
        .t <- .rxOptEnv$.top[[.n]]
        if (is.null(.t)) 0L else .t
      },
      integer(1),
      USE.NAMES = FALSE
    )
    .keep <- .keep | (.cnt > .top & .rxOptIsExpensiveCall(names(.rxOptEnv$.list)))
  }
  .rxOptEnv$.list <- .rxOptEnv$.list[which(.keep)]
  .exprs <- names(.rxOptEnv$.list)[order(nchar(names(.rxOptEnv$.list)))]
  .exprs <- .exprs[regexpr(rex::rex(start, regNum, end), .exprs, perl = TRUE) == -1]
  .thetaEtaR <- rex::rex(start, or("THETA[", "ETA["), any_numbers, "]", end)
  .exprs <- .exprs[regexpr(.thetaEtaR, .exprs, perl = TRUE) == -1]
  .exprs <- .exprs[!grepl(.rxOptHistRe, .exprs, perl = TRUE)]
  if (.block) {
    .txt <- .rxOptSsaUndo(.exprs, .ssa)
    .read <- regmatches(.txt, gregexpr(.rxOptSsaIdRe, .txt, perl = TRUE))
    .changing <- .rxOptChanging(.norm, .ssa)
    .exprs <- .exprs[!vapply(.read, function(.r) any(.r %in% .changing), logical(1))]
  }
  if (length(.impure) > 0L) {
    .exprs <- .exprs[!grepl(.rxOptCallRe(.impure), .exprs, perl = TRUE)]
  }
  if (length(.exprs) > 0) {
    ## Take out unary [-] that way
    ## expr1=-ka       #nolint
    ## expr2 = expr-ka #nolint
    ## will not become expr = exprka where exprka isn't defined.
    .exprs <- .exprs[regexpr("^[-]", .exprs) == -1]
    if (length(.exprs) == 0) {
      return(x)
    }
    .prefix <- "rx_expr_"
    while (.rxOptPrefixUsed(.prefix, .norm)) {
      .prefix <- paste0(.prefix, "cse_")
    }
    .rp <- rxOptRep_(.exprs, .prefix)
    .rxOptEnv$.rep <- as.list(.rp[[1]])
    .rxOptEnv$.exclude <- ""
    if (.say) {
      .malert(sprintf("optimizing duplicate expressions in %s...", msg))
    }
    .opt <- ..rxOpt(.p, progress = TRUE)
    .rxIniShow(.rxOptSsaUndo(.rxOptLinCmtUnmarkStateReads(paste(.opt, collapse = "\n")), .ssa), .ini$ini)
  } else {
    .rxIniShow(.rxOptSsaUndo(.rxOptLinCmtUnmarkStateReads(paste(.lines, collapse = "\n")), .ssa), .ini$ini)
  }
}
