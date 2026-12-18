test_that("rxSolveChunked is reproducible with the same seed", {
  rxTest({
    mod <- rxode2({
      k <- exp(lk + eta.k)
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:20)

    chnk1 <- rxSolveChunked(mod, c(lk = log(0.1)), et_pop, seed = 42, omega = lotri::lotri(eta.k ~ 0.09), chunkSize = 5)
    chnk2 <- rxSolveChunked(mod, c(lk = log(0.1)), et_pop, seed = 42, omega = lotri::lotri(eta.k ~ 0.09), chunkSize = 5)
    expect_s3_class(chnk1, "rxSolveOom")
    expect_equal(nrow(chnk1), 20L * 25L)

    got1 <- as.data.frame(chnk1)
    got2 <- as.data.frame(chnk2)
    expect_equal(got1$A, got2$A, tolerance = 1e-6)
  })
})

test_that("rxSolveChunked matches rxSolve with same rxSetSeed", {
  rxTest({
    mod <- rxode2({
      k <- exp(lk + eta.k)
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:20)

    rxSetSeed(42)
    full <- rxSolve(mod, c(lk = log(0.1)), et_pop, omega = lotri::lotri(eta.k ~ 0.09))
    chnk <- rxSolveChunked(mod, c(lk = log(0.1)), et_pop, seed = 42, omega = lotri::lotri(eta.k ~ 0.09), chunkSize = 5)

    full_df <- as.data.frame(full)
    chnk_df <- as.data.frame(chnk)
    full_df <- full_df[order(full_df$id, full_df$time), ]
    chnk_df <- chnk_df[order(chnk_df$id, chnk_df$time), ]
    expect_equal(full_df$A, chnk_df$A, tolerance = 1e-6)
  })
})

test_that("rxSolve with file returns rxSolveOom and manifest is written", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)

    .prefix <- tempfile("oomsim")
    out <- rxSolve(mod, c(k = 0.1), et_pop, file = .prefix, chunkSize = 5L)
    expect_s3_class(out, "rxSolveOom")
    expect_true(file.exists(paste0(.prefix, "_manifest.rds")))

    print_out <- capture.output(print(out))
    expect_true(any(grepl("rxSolveOom", print_out)))
  })
})

test_that("rxSolve with file creates a missing prefix directory (#1969)", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)

    .dir <- file.path(tempfile("oomdir"), "nested")
    on.exit(unlink(dirname(.dir), recursive = TRUE), add = TRUE)
    expect_false(dir.exists(.dir))
    .prefix <- file.path(.dir, "pk")
    out <- rxSolve(mod, c(k = 0.1), et_pop, file = .prefix, chunkSize = 5L)
    expect_s3_class(out, "rxSolveOom")
    expect_true(file.exists(paste0(.prefix, "_manifest.rds")))
    expect_equal(nrow(as.data.frame(out)), 10L * 25L)
  })
})

test_that("rxSolve with file creates a prefix directory given with a trailing slash (#1969)", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)

    .dir <- file.path(tempfile("oomslash"), "nested")
    on.exit(unlink(dirname(.dir), recursive = TRUE), add = TRUE)
    .prefix <- paste0(.dir, "/")
    out <- rxSolve(mod, c(k = 0.1), et_pop, file = .prefix, chunkSize = 5L)
    expect_s3_class(out, "rxSolveOom")
    expect_true(file.exists(file.path(.dir, "_manifest.rds")))
  })
})

test_that("rxSolve with file refuses an unwritable manifest before solving any chunk (#1969)", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    # nothing may appear in tempdir() when the solve is refused
    .refused <- function(prefix, msg) {
      .before <- list.files(tempdir())
      expect_error(
        rxSolve(mod, c(k = 0.1), et_pop, file = prefix, chunkSize = 5L),
        msg
      )
      expect_identical(setdiff(list.files(tempdir()), .before), character(0))
    }

    # a regular file where the directory should be cannot become a directory
    .notDir <- tempfile("oomfile")
    writeLines("x", .notDir)
    on.exit(unlink(.notDir), add = TRUE)
    .refused(file.path(.notDir, "sub", "pk"), "cannot create the directory")

    # a directory sitting at the manifest path
    .dirManifest <- tempfile("oomdm")
    dir.create(paste0(.dirManifest, "_manifest.rds"))
    on.exit(unlink(paste0(.dirManifest, "_manifest.rds"), recursive = TRUE), add = TRUE)
    .refused(.dirManifest, "is a directory")

    skip_on_os("windows")
    .ro <- tempfile("oomro")
    dir.create(.ro)
    on.exit(
      {
        Sys.chmod(.ro, "0755")
        unlink(.ro, recursive = TRUE)
      },
      add = TRUE
    )
    # an existing read-only manifest in a writable directory
    .roManifest <- file.path(.ro, "old")
    writeLines("x", paste0(.roManifest, "_manifest.rds"))
    Sys.chmod(paste0(.roManifest, "_manifest.rds"), "0444")
    skip_if(
      file.access(paste0(.roManifest, "_manifest.rds"), 2L) == 0L,
      "file still writable (running as root)"
    )
    .refused(.roManifest, "cannot write the manifest")
    # not truncated by the check
    expect_identical(readLines(paste0(.roManifest, "_manifest.rds")), "x")

    Sys.chmod(.ro, "0555")
    .refused(file.path(.ro, "pk"), "cannot write the manifest")
    expect_identical(list.files(.ro), "old_manifest.rds")

    # write bit but no search bit: file.access(dir, 2) alone passes this
    Sys.chmod(.ro, "0600")
    .refused(file.path(.ro, "pk"), "cannot write the manifest")
  })
})

test_that("rxSolve with file refuses a read-only directory the chunks cannot be written to (#1968)", {
  skip_on_os("windows")
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)

    .ro <- tempfile("oomrom")
    dir.create(.ro)
    on.exit(
      {
        Sys.chmod(.ro, "0755")
        unlink(.ro, recursive = TRUE)
      },
      add = TRUE
    )
    .prefix <- file.path(.ro, "pk")
    saveRDS(list(), paste0(.prefix, "_manifest.rds"))
    Sys.chmod(.ro, "0555")
    skip_if(file.access(.ro, 2L) == 0L, "directory still writable (running as root)")
    expect_error(
      rxSolve(mod, c(k = 0.1), et_pop, file = .prefix, chunkSize = 5L),
      "cannot write the chunk files"
    )
    expect_identical(list.files(.ro), "pk_manifest.rds")
    expect_identical(readRDS(paste0(.prefix, "_manifest.rds")), list())
  })
})

test_that("a failed chunked solve leaves the earlier solve at its prefix intact (#1968)", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    .dir <- tempfile("oomrerun")
    withr::defer(unlink(.dir, recursive = TRUE))
    .prefix <- file.path(.dir, "pk")
    .first <- as.data.frame(rxSolve(mod, c(k = 0.1), et_pop, file = .prefix, chunkSize = 5L))
    .files <- sort(list.files(.dir))
    .n <- 0L
    local_mocked_bindings(.rxOomChunkDf = function(result, ids) {
      .n <<- .n + 1L
      if (.n == 2L) {
        stop("chunk two failed")
      }
      as.data.frame(result)
    })
    expect_error(
      rxSolve(mod, c(k = 0.5), et_pop, file = .prefix, chunkSize = 5L),
      "chunk two failed"
    )
    # no staged file left, and the first solve's chunks are not overwritten
    expect_identical(sort(list.files(.dir, all.files = TRUE, no.. = TRUE)), .files)
    .m <- readRDS(paste0(.prefix, "_manifest.rds"))
    expect_equal(as.data.frame(.rxSolveOomFromManifest(.m)), .first)
  })
})

test_that("chunk files replace a symlink and refuse a directory in their place (#1968)", {
  .dir <- tempfile("oomdest")
  dir.create(.dir)
  withr::defer(unlink(.dir, recursive = TRUE))
  .base <- file.path(.dir, "pk")
  dir.create(paste0(.base, "_params_00002.rds"))
  .man <- paste0(.base, "_manifest.rds")
  expect_error(.rxOomChunkDestCheck(.base, 2L, "rds", .man), "pk_params_00002.rds' is a directory")
  expect_null(.rxOomChunkDestCheck(.base, 1L, "rds", .man))
  skip_on_os("windows")
  .target <- file.path(.dir, "other.rds")
  writeLines("keep", .target)
  file.symlink(.target, paste0(.base, "_chunk_00001.rds"))
  .staged <- .rxOomWriteChunk(data.frame(a = 1), FALSE, paste0(.base, "_chunk_00001.rxStage"))
  .st <- list(chunk = c(.staged, NA))
  .fin <- .rxOomChunkFinal(.st, .base)
  expect_identical(.fin, list(chunk = c(paste0(.base, "_chunk_00001.rds"), NA)))
  .rxOomChunkPublish(.st, .fin, .base, "rxStage", function() NULL)
  expect_identical(readLines(.target), "keep")
  expect_identical(readRDS(paste0(.base, "_chunk_00001.rds")), data.frame(a = 1))
  expect_identical(sort(list.files(.dir)), c("other.rds", "pk_chunk_00001.rds", "pk_params_00002.rds"))

  # a manifest linked to a chunk file would overwrite it when saved last
  file.symlink(paste0(.base, "_chunk_00001.rds"), .man)
  expect_error(.rxOomChunkDestCheck(.base, 1L, "rds", .man), "is the chunk file")

  # all or none: a rename that fails puts back the files already replaced
  .s1 <- .rxOomWriteChunk(data.frame(a = 2), FALSE, paste0(.base, "_chunk_00001.rxS2"))
  .s2 <- .rxOomWriteChunk(data.frame(a = 3), FALSE, paste0(.base, "_chunk_00002.rxS2"))
  unlink(.s2)
  unlink(.man)
  .st <- list(chunk = c(.s1, .s2))
  expect_error(
    .rxOomChunkPublish(.st, .rxOomChunkFinal(.st, .base), .base, "rxS2", function() NULL),
    "cannot write the chunk file"
  )
  expect_identical(readRDS(paste0(.base, "_chunk_00001.rds")), data.frame(a = 1))
  expect_false(any(grepl("\\.old$", list.files(.dir))))
  # and so does a manifest that cannot be saved; an earlier solve's extra
  # chunk files are moved aside with the rest, and removed on success
  .s1 <- .rxOomWriteChunk(data.frame(a = 2), FALSE, paste0(.base, "_chunk_00001.rxS4"))
  saveRDS(data.frame(a = 9), paste0(.base, "_chunk_00002.rds"))
  .st <- list(chunk = .s1)
  expect_error(
    .rxOomChunkPublish(.st, .rxOomChunkFinal(.st, .base), .base, "rxS4", function() stop("no manifest")),
    "no manifest"
  )
  expect_identical(readRDS(paste0(.base, "_chunk_00001.rds")), data.frame(a = 1))
  expect_identical(readRDS(paste0(.base, "_chunk_00002.rds")), data.frame(a = 9))
  .s1 <- .rxOomWriteChunk(data.frame(a = 2), FALSE, paste0(.base, "_chunk_00001.rxS4"))
  .rxOomChunkPublish(.st, .rxOomChunkFinal(.st, .base), .base, "rxS4", function() NULL)
  expect_identical(readRDS(paste0(.base, "_chunk_00001.rds")), data.frame(a = 2))
  expect_false(file.exists(paste0(.base, "_chunk_00002.rds")))
  expect_identical(sort(list.files(.dir)), c("other.rds", "pk_chunk_00001.rds", "pk_params_00002.rds"))

  # a "dir/" prefix stages and cleans up inside dir
  .slash <- paste0(file.path(.dir, "slash"), "/")
  dir.create(.slash)
  .rxOomWriteChunk(data.frame(a = 1), FALSE, paste0(.slash, "_chunk_00001.rxS3"))
  .rxOomChunkUnstage(.slash, "rxS3")
  expect_identical(list.files(.slash), character(0))
})

test_that("DuckDB is not used for chunk paths it would read as a glob (#1968)", {
  withr::local_options(rxode2.oom.backend = "auto")
  expect_false(.rxOomDuckOk(character(0)))
  expect_false(.rxOomDuckOk("/a/study[1]/pk_chunk_00001.parquet"))
  expect_false(.rxOomDuckOk("/a/b*/pk_chunk_00001.parquet"))
  expect_identical(.rxOomDuckOk("/a/study1/pk_chunk_00001.parquet"), .rxOomHasDuckdb())
})

test_that("rxSolve with file writes the chunks beside the prefix, not in tempdir() (#1968)", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    .dir <- tempfile("oompersist")
    withr::defer(unlink(.dir, recursive = TRUE))
    # a relative prefix, as in the article
    .solve <- function(...) {
      withr::with_dir(
        tempdir(),
        rxSolve(mod, c(k = 0.1), et_pop, file = file.path(basename(.dir), "pk"), chunkSize = 5L, ...)
      )
    }
    .check <- function(out) {
      force(out)
      .ext <- if (.rxOomHasArrow()) "parquet" else "rds"
      .want <- c(
        sprintf("pk_chunk_%05d.%s", 1:2, .ext),
        "pk_manifest.rds",
        sprintf("pk_params_%05d.%s", 1:2, .ext)
      )
      expect_identical(sort(list.files(.dir)), sort(.want))
      .m <- readRDS(file.path(.dir, "pk_manifest.rds"))
      .abs <- normalizePath(.dir)
      expect_identical(.m$chunks, file.path(.abs, sprintf("pk_chunk_%05d.%s", 1:2, .ext)))
      expect_identical(.m$paramChunks, file.path(.abs, sprintf("pk_params_%05d.%s", 1:2, .ext)))
      expect_equal(nrow(as.data.frame(out)), 10L * 25L)
    }
    .check(.solve())
    skip_if_not_installed("mirai")
    unlink(.dir, recursive = TRUE)
    .check(.solve(parallel = 2))
  })
})

test_that("the chunked solve's manifest check leaves no file behind (#1969)", {
  .root <- tempfile("oomprobe")
  dir.create(.root)
  on.exit(unlink(.root, recursive = TRUE), add = TRUE)

  # a new manifest is created to probe and removed again; a bracketed
  # directory is not globbed
  for (.dir in file.path(.root, c("plain", "study[1]"))) {
    .rxOomPrefixDir(file.path(.dir, "pk"))
    expect_true(dir.exists(.dir))
    expect_identical(list.files(.dir), character(0))
  }

  # an existing manifest is checked without truncating it
  .old <- file.path(.root, "plain", "old")
  writeLines("x", paste0(.old, "_manifest.rds"))
  .rxOomPrefixDir(.old)
  expect_identical(readLines(paste0(.old, "_manifest.rds")), "x")

  # nor is a manifest left behind when the solve stops after the check
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    .prefix <- file.path(.root, "nsub", "pk")
    expect_error(
      rxSolve(mod, c(k = 0.1), et_pop, file = .prefix, chunkSize = 5L, nSub = 20L),
      "nSub"
    )
    expect_true(dir.exists(dirname(.prefix)))
    expect_identical(list.files(dirname(.prefix)), character(0))
  })

  # a failed check removes the directories it created
  .long <- file.path(.root, "made", "nested")
  expect_error(
    .rxOomPrefixDir(file.path(.long, strrep("a", 300))),
    "cannot write the manifest"
  )
  expect_false(dir.exists(file.path(.root, "made")))

  # including a missing directory a ".." passes through (#2001)
  .dotdot <- file.path(.root, "dd", "missing", "..", "out")
  expect_error(
    .rxOomPrefixDir(file.path(.dotdot, strrep("a", 300))),
    "cannot write the manifest"
  )
  expect_false(dir.exists(file.path(.root, "dd")))

  # and leaves a directory that was already there
  dir.create(file.path(.root, "kept"))
  expect_error(
    .rxOomPrefixDir(file.path(.root, "kept", "gone", "..", "new", strrep("a", 300))),
    "cannot write the manifest"
  )
  expect_identical(list.files(file.path(.root, "kept")), character(0))

  # a successful check keeps what it created
  .rxOomPrefixDir(file.path(.root, "ok", "missing", "..", "out", "pk"))
  expect_true(dir.exists(file.path(.root, "ok", "out")))

  # a symlink with no target (dangling, chained, looped) is refused untouched
  skip_on_os("windows")
  .link <- file.path(.root, "link")
  dir.create(.link)
  file.symlink("target.rds", file.path(.link, "pk_manifest.rds"))
  file.symlink("hop.rds", file.path(.link, "chain_manifest.rds"))
  file.symlink("target2.rds", file.path(.link, "hop.rds"))
  file.symlink("loop_manifest.rds", file.path(.link, "loop_manifest.rds"))
  .links <- sort(list.files(.link))
  for (.p in c("pk", "chain", "loop")) {
    expect_error(.rxOomPrefixDir(file.path(.link, .p)), "symlink with no target")
  }
  expect_identical(sort(list.files(.link)), .links)
  expect_identical(Sys.readlink(file.path(.link, "hop.rds")), "target2.rds")
  # one whose target exists is written through
  writeLines("x", file.path(.link, "target3.rds"))
  file.symlink("target3.rds", file.path(.link, "ok_manifest.rds"))
  .rxOomPrefixDir(file.path(.link, "ok"))
  expect_identical(readLines(file.path(.link, "target3.rds")), "x")
})

test_that("the manifest check opens an existing manifest as it is written, unchanged (#2000)", {
  .root <- tempfile("oomtrunc")
  dir.create(.root)
  on.exit(unlink(.root, recursive = TRUE), add = TRUE)

  # an existing manifest (binary, and empty) keeps its bytes
  .pk <- file.path(.root, "pk")
  saveRDS(list(a = 1:3, b = "x"), paste0(.pk, "_manifest.rds"))
  .bytes <- readBin(paste0(.pk, "_manifest.rds"), "raw", n = 1e5)
  .rxOomPrefixDir(.pk)
  expect_identical(readBin(paste0(.pk, "_manifest.rds"), "raw", n = 1e5), .bytes)
  .empty <- file.path(.root, "empty")
  file.create(paste0(.empty, "_manifest.rds"))
  .rxOomPrefixDir(.empty)
  expect_identical(file.size(paste0(.empty, "_manifest.rds")), 0)
  # the backup taken during the check is removed again
  expect_identical(
    sort(list.files(.root)),
    c("empty_manifest.rds", "pk_manifest.rds")
  )

  skip_on_os("windows")
  # writable but unreadable: checked by appending, still unchanged
  .wo <- file.path(.root, "wo")
  writeLines("x", paste0(.wo, "_manifest.rds"))
  Sys.chmod(paste0(.wo, "_manifest.rds"), "0200")
  .rxOomPrefixDir(.wo)
  Sys.chmod(paste0(.wo, "_manifest.rds"), "0600")
  expect_identical(readLines(paste0(.wo, "_manifest.rds")), "x")

  # append-only (chattr +a) opens for append but not truncated; needs root
  .ao <- file.path(.root, "ao")
  writeLines("x", paste0(.ao, "_manifest.rds"))
  .chattr <- Sys.which("chattr")
  skip_if(!nzchar(.chattr), "no chattr")
  .set <- suppressWarnings(system2(
    .chattr,
    c("+a", shQuote(paste0(.ao, "_manifest.rds"))),
    stdout = FALSE,
    stderr = FALSE
  ))
  skip_if(.set != 0L, "cannot set the append-only attribute")
  on.exit(
    system2(.chattr, c("-a", shQuote(paste0(.ao, "_manifest.rds")))),
    add = TRUE,
    after = FALSE
  )
  expect_error(.rxOomPrefixDir(.ao), "cannot write the manifest")
  expect_identical(readLines(paste0(.ao, "_manifest.rds")), "x")
})

test_that("$.rxSolveOom extracts a column across all chunks", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)

    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, seed = 99, chunkSize = 3)

    .A_chnk <- chnk$A
    expect_length(.A_chnk, nrow(as.data.frame(chnk)))
  })
})

test_that("as_arrow_table.rxSolveOom returns an Arrow Table", {
  rxTest({
    skip_if_not_installed("arrow")
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, chunkSize = 3)

    tbl <- arrow::as_arrow_table(chnk)
    expect_true(inherits(tbl, "Table"))
    expect_equal(as.integer(tbl$num_rows), nrow(chnk))
    expect_true("A" %in% names(tbl))
  })
})

test_that("as.arrow.rxSolveOom returns a lazy Arrow Dataset", {
  rxTest({
    skip_if_not_installed("arrow")
    skip_if_not_installed("dplyr")
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, chunkSize = 3)

    ds <- as.arrow(chnk)
    expect_true(inherits(ds, "Dataset"))

    collected <- dplyr::collect(ds)
    full_df <- as.data.frame(chnk)
    collected <- collected[order(collected$id, collected$time), ]
    full_df <- full_df[order(full_df$id, full_df$time), ]
    expect_equal(collected$A, full_df$A, tolerance = 1e-6)
  })
})

test_that("as.data.frame.rxSolveOom is consistent with and without arrow", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, chunkSize = 3)

    df <- as.data.frame(chnk)
    expect_s3_class(df, "data.frame")
    expect_equal(nrow(df), 10L * 25L)
    expect_true("A" %in% names(df))
  })
})

test_that("as_tibble.rxSolveOom returns a tibble", {
  rxTest({
    skip_if_not_installed("tibble")
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, chunkSize = 3)

    tib <- tibble::as_tibble(chnk)
    expect_true(inherits(tib, "tbl_df"))
    expect_equal(nrow(tib), 10L * 25L)
  })
})

test_that("as.data.table.rxSolveOom returns a data.table", {
  rxTest({
    skip_if_not_installed("data.table")
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, chunkSize = 3)

    dt <- data.table::as.data.table(chnk)
    expect_true(data.table::is.data.table(dt))
    expect_equal(nrow(dt), 10L * 25L)
  })
})

test_that("print.rxSolveOom shows [Arrow-backed] when arrow is installed", {
  rxTest({
    skip_if_not_installed("arrow")
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, chunkSize = 3)

    out <- capture.output(print(chnk))
    expect_true(any(grepl("Arrow-backed", out)))
  })
})

test_that("rxEventTableFile works with rds format", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et <- et(seq(0, 12, by = 1)) |> et(amt = 100)
    .etDf <- as.data.frame(et)

    .tf <- tempfile(fileext = ".rds")
    saveRDS(.etDf, .tf)

    .etf <- rxEventTableFile(.tf, format = "rds")
    expect_s3_class(.etf, "rxEtFile")
  })
})

test_that("rxEtFile is recognized as events when passed positionally", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et <- et(seq(0, 12, by = 1)) |> et(amt = 100) |> et(id = 1:4)

    .tf <- tempfile(fileext = ".rds")
    saveRDS(as.data.frame(et), .tf)
    .etf <- rxEventTableFile(.tf, format = "rds")

    # positional (params slot) must swap to events like rxEt/data.frame do
    .res <- rxSolve(mod, .etf, params = c(k = 0.1), file = tempfile("rxPos"), chunkSize = 2)
    expect_s3_class(.res, "rxSolveOom")
    .df <- as.data.frame(.res)
    expect_equal(sort(unique(.df$id)), 1:4)

    # ui function models re-parse from a head preview of the file
    fun <- function() {
      ini({
        k <- 0.1
      })
      model({
        d/dt(A) <- -k * A
      })
    }
    .res2 <- rxSolve(fun, .etf, file = tempfile("rxPosUi"), chunkSize = 2)
    expect_s3_class(.res2, "rxSolveOom")
  })
})

test_that("rxSolve(parallel=) mirai path matches the serial chunked solve", {
  rxTest({
    skip_if_not_installed("mirai")
    skip_if_not_installed("arrow")
    mod <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v  <- exp(tv)
      d/dt(depot)  <- -ka * depot
      d/dt(center) <- ka * depot - cl / v * center
      cp           <- center / v
    })
    et_pop <- et(amt = 100) |> et(seq(0, 24, by = 4)) |> et(id = 1:6)
    pars <- c(tka = log(0.5), tcl = log(4), tv = log(70))
    omega <- lotri::lotri(eta.ka ~ 0.09, eta.cl ~ 0.04)

    rxSetSeed(42)
    ser <- rxSolve(mod, pars, et_pop, omega = omega, file = tempfile("rxSer"), chunkSize = 2)
    rxSetSeed(42)
    par <- rxSolve(mod, pars, et_pop, omega = omega, file = tempfile("rxPar"), chunkSize = 2, parallel = 2)

    expect_s3_class(par, "rxSolveOom")
    ser_df <- as.data.frame(ser)
    par_df <- as.data.frame(par)
    ser_df <- ser_df[order(ser_df$id, ser_df$time), ]
    par_df <- par_df[order(par_df$id, par_df$time), ]
    expect_equal(nrow(par_df), nrow(ser_df))
    expect_equal(sort(unique(par_df$id)), 1:6)
    # parallel chunking must not change the eta draws -> identical solve
    expect_equal(par_df$cp, ser_df$cp, tolerance = 1e-8)
  })
})

test_that("the mirai path solves a model that calls an R user function", {
  rxTest({
    skip_if_not_installed("mirai")
    # The compiled model names the environment of its R user functions by
    # address, which means nothing in a daemon; the functions the serial solve
    # calls are registered in each daemon once, not sent with every chunk.
    froom1887 <- function(x) 3 * x
    mod <- rxode2({
      d/dt(x) <- -k * x
      y <- froom1887(x)
    })
    e <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    .solve <- function(...) {
      .s <- as.data.frame(suppressWarnings(rxSolve(mod, c(k = 0.1), e, chunkSize = 2, ...)))
      .s[order(.s$id, .s$time), ]
    }
    ser <- .solve(file = tempfile("rxSer"))
    .st <- new.env()
    .st$udf <- list()
    .st$sent <- list()
    .udfReal <- .rxOomMiraiUdf
    .submitReal <- .rxOomMiraiSubmit
    local_mocked_bindings(
      .rxOomMiraiUdf = function(udf, nDaemons, cfun = NULL) {
        .st$udf[[length(.st$udf) + 1L]] <- udf
        .udfReal(udf, nDaemons, cfun)
      },
      .rxOomMiraiSubmit = function(.args) {
        .st$sent[[length(.st$sent) + 1L]] <- .args
        .submitReal(.args)
      }
    )
    par <- .solve(file = tempfile("rxPar"), parallel = 2)
    expect_equal(nrow(par), 24L)
    expect_equal(par$y, ser$y)
    expect_equal(par$y, 3 * par$x)
    # registered once for the pool, as the very function the serial solve calls
    expect_length(.st$udf, 1L)
    expect_length(.st$udf[[1]]$env, 1L)
    expect_identical(.st$udf[[1]]$env[[1]]$froom1887, froom1887)
    # and not sent with any chunk
    expect_length(.st$sent, 3L)
    for (.a in .st$sent) {
      expect_setequal(
        names(.a),
        c(
          ".modelObj",
          ".inits",
          ".fwdCtlArgs",
          ".simetaOmega",
          ".chunkFiles",
          ".backendOpt",
          ".useArrowWrite",
          ".h",
          ".chunkEv",
          ".chunkIds",
          ".chunkParams",
          ".chunkSigma"
        )
      )
    }
  })
})

test_that("an OOM solve stops before starting daemons when an R user function is missing", {
  rxTest({
    skip_if_not_installed("mirai")
    .e <- new.env()
    assign("fmiss1887", function(x) 3 * x, envir = .e)
    mod <- eval(
      quote(rxode2({
      d/dt(x) <- -k * x
      y <- fmiss1887(x)
    })),
      .e
    )
    rm("fmiss1887", envir = .e)
    e <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    .st <- new.env()
    .st$forwarded <- FALSE
    .st$started <- FALSE
    .fwdReal <- .rxOomUdfForward
    local_mocked_bindings(
      .rxOomUdfForward = function(modelObj, envir) {
        .st$forwarded <- TRUE
        .fwdReal(modelObj, envir)
      },
      .rxOomMiraiRun = function(...) {
        .st$started <- TRUE
        stop("daemons started")
      }
    )
    expect_error(
      suppressWarnings(rxSolve(mod, c(k = 0.1), e, chunkSize = 2, file = tempfile("rxMiss"), parallel = 2)),
      "fmiss1887"
    )
    # the solve took the mirai route and stopped in it, before the daemons
    expect_true(.st$forwarded)
    expect_false(.st$started)
  })
})

test_that("the user functions sent to the daemons are all the model calls, or it stops", {
  rxTest({
    fnoset1887 <- function(x) 2 * x
    mod <- rxode2({
      d/dt(x) <- -k * x
      y <- fnoset1887(x)
    })
    # .setupUdf() pins the function; a gap in what it pinned is an error, not
    # a shorter list
    .fwd <- .rxOomUdfForward(mod, environment())
    expect_identical(ls(.fwd$env[[1]]), "fnoset1887")
    local_mocked_bindings(.setupUdf = function(iv) FALSE)
    .old <- .udfEnv$funObj
    withr::defer(.udfEnv$funObj <- .old)
    .udfEnv$funObj <- .udfEnv$funObj[names(.udfEnv$funObj) != "fnoset1887"]
    expect_error(
      .rxOomUdfForward(mod, environment()),
      "not set up for the mirai daemons: fnoset1887",
      fixed = TRUE
    )
  })
})

test_that("an R user function defined globally takes the globals it names to the daemons", {
  rxTest({
    # the global environment serializes by reference, so a daemon would see
    # neither the function's global variable nor the global function it calls
    .ge <- globalenv()
    assign("rxScale1887", 3, envir = .ge)
    assign("rxHelp1887", eval(quote(function(x) rxScale1887 * x), .ge), envir = .ge)
    assign("fglob1887", eval(quote(function(x) rxHelp1887(x) + 1), .ge), envir = .ge)
    withr::defer(suppressWarnings(rm(list = c("rxScale1887", "rxHelp1887", "fglob1887"), envir = .ge)))
    .e <- .rxOomUdfEnv(list(fglob1887 = get("fglob1887", envir = .ge)))
    expect_identical(ls(.e), "fglob1887")
    .g <- parent.env(.e)
    expect_setequal(ls(.g), c("rxHelp1887", "rxScale1887"))
    expect_identical(environment(.e$fglob1887), .g)
    expect_identical(environment(.g$rxHelp1887), .g)
    # the caller's functions are untouched
    expect_identical(environment(get("fglob1887", envir = .ge)), .ge)
    # an argument shadows a global of its name, which is not sent
    assign("x", 1, envir = .ge)
    withr::defer(suppressWarnings(rm(list = "x", envir = .ge)))
    expect_false("x" %in% ls(parent.env(.rxOomUdfEnv(list(fglob1887 = get("fglob1887", envir = .ge))))))
    .d <- unserialize(serialize(.e, NULL))
    rm(list = c("rxScale1887", "rxHelp1887"), envir = .ge)
    expect_equal(.d$fglob1887(2), 7)
    # a closure keeps its own enclosure, which serializes with it
    .f <- local({
      k <- 5
      function(x) k * x
    })
    .e <- .rxOomUdfEnv(list(fclos1887 = .f))
    expect_identical(ls(.e), "fclos1887")
    expect_identical(ls(parent.env(.e)), character(0))
    expect_identical(environment(.e$fclos1887), environment(.f))
    # a global function sees the global of a name, not the model's function
    assign("rxHelp1887", 2, envir = .ge)
    assign("fglob1887", eval(quote(function(x) rxHelp1887 * x), .ge), envir = .ge)
    .e <- .rxOomUdfEnv(list(
      fglob1887 = get("fglob1887", envir = .ge),
      rxHelp1887 = function(x) 10 * x
    ))
    .d <- unserialize(serialize(.e, NULL))
    rm(list = "rxHelp1887", envir = .ge)
    expect_equal(.d$fglob1887(3), 6)
    expect_equal(.d$rxHelp1887(3), 30)
  })
})

test_that("the mirai path solves a model whose global R user function uses a global", {
  rxTest({
    skip_if_not_installed("mirai")
    .ge <- globalenv()
    assign("rxScale1887b", 3, envir = .ge)
    assign("fglobb1887", eval(quote(function(x) rxScale1887b * x), .ge), envir = .ge)
    withr::defer(rm(list = c("rxScale1887b", "fglobb1887"), envir = .ge))
    mod <- rxode2({
      d/dt(x) <- -k * x
      y <- fglobb1887(x)
    })
    e <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    .solve <- function(...) {
      .s <- as.data.frame(suppressWarnings(rxSolve(mod, c(k = 0.1), e, chunkSize = 2, ...)))
      .s[order(.s$id, .s$time), ]
    }
    ser <- .solve(file = tempfile("rxSer"))
    par <- .solve(file = tempfile("rxPar"), parallel = 2)
    expect_equal(nrow(par), 24L)
    expect_equal(par$y, ser$y)
    expect_equal(par$y, 3 * par$x)
  })
})

test_that("the mirai path solves a model with its own R user function", {
  rxTest({
    skip_if_not_installed("mirai")
    # registered under the model's key, not an environment's address
    .f <- function() {
      floc1887 <- function(x) sum(c(x, x, x))
      ini({
        k <- 0.1
      })
      model({
        d/dt(x) <- -k * x
        y <- floc1887(x)
      })
    }
    mod <- .f()
    expect_true(any(startsWith(names(rxModelVars(mod)$udf), "model:")))
    e <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    .solve <- function(...) {
      .s <- as.data.frame(suppressWarnings(rxSolve(mod, e, chunkSize = 2, ...)))
      .s[order(.s$id, .s$time), ]
    }
    ser <- .solve(file = tempfile("rxSer"))
    par <- .solve(file = tempfile("rxPar"), parallel = 2)
    expect_equal(par$y, ser$y)
    expect_equal(par$y, 3 * par$x)
  })
})

test_that("the mirai path calls the R user function the serial solve calls", {
  rxTest({
    skip_if_not_installed("mirai")
    e <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    .solve <- function(mod, ...) {
      .s <- as.data.frame(suppressWarnings(rxSolve(mod, c(k = 0.1), e, chunkSize = 2, ...)))
      .s[order(.s$id, .s$time), ]
    }
    # a user function named like a base one is found before the base one
    rev <- function(x) 3 * x
    mod <- rxode2({
      d/dt(x) <- -k * x
      y <- rev(x)
    })
    par <- .solve(mod, file = tempfile("rxPar"), parallel = 2)
    expect_equal(par$y, 3 * par$x)
    # a C user function registered since the model was compiled replaces the
    # R one, as it does serially
    fsup1887 <- function(x) 2 * x
    mod <- rxode2({
      d/dt(x) <- -k * x
      y <- fsup1887(x)
    })
    rxFun("fsup1887", "x", "double fsup1887(double x) { return 10 * x; }")
    withr::defer(suppressWarnings(rxRmFun("fsup1887")))
    ser <- suppressMessages(.solve(mod, file = tempfile("rxSer")))
    expect_equal(ser$y, 10 * ser$x)
    par <- suppressMessages(.solve(mod, file = tempfile("rxPar"), parallel = 2))
    expect_equal(par$y, ser$y)
  })
})

test_that("a daemon that compiles the model again knows its C user functions (#2511)", {
  rxTest({
    rxFun("fcfun2511", "x", "double fcfun2511(double x) { return 7 * x; }")
    withr::defer(suppressWarnings(rxRmFun("fcfun2511")))
    rxD("fcfun2511", list(function(x) "7"))
    .cfun <- .udfRegPortable()
    expect_true("fcfun2511" %in% names(.cfun))
    .reg <- .udfRegGet("fcfun2511")
    # a daemon starts without the parent's rxFun() registrations
    rxRmFun("fcfun2511")
    expect_error(rxode2("d/dt(x) <- -k * x\ny <- fcfun2511(x)"))
    .rxOomDaemonUdfSet(NULL, .cfun)
    # the same registration, derivatives included
    .now <- .udfRegGet("fcfun2511")
    expect_identical(.now$code, .reg$code)
    expect_identical(.now$eq, .reg$eq)
    expect_equal(.now$d, .reg$d, ignore_function_env = TRUE)
    mod <- rxode2("d/dt(x) <- -k * x\ny <- fcfun2511(x)")
    .s <- rxSolve(mod, c(k = 0.1), et(amt = 100) |> et(1:3))
    expect_equal(.s$y, 7 * .s$x)
    # and it reaches the daemons of a real pool
    skip_if_not_installed("mirai")
    mirai::daemons(1)
    withr::defer(mirai::daemons(0))
    .rxOomMiraiUdf(NULL, 1L, .cfun)
    .in <- mirai::everywhere(
      list(code = rxode2::.rxC("fcfun2511"), d = exists("fcfun2511", envir = rxode2::rxode2parseD()))
    )[]
    expect_identical(.in[[1]]$code, .reg$code)
    expect_true(.in[[1]]$d)
  })
})

test_that("each mirai task is sent only its own chunk (#1987)", {
  rxTest({
    skip_if_not_installed("mirai")
    # a closure made inside .rxSolveOom() would carry its frame (the whole
    # event table) to every daemon; the namespace serializes by name
    expect_identical(environment(.rxOomMiraiTask), asNamespace("rxode2"))
    withr::local_options(rxode2.oom.backend = getOption("rxode2.oom.backend"))
    mod <- rxode2({
      cl <- exp(lcl + eta.cl)
      v <- exp(lv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    e <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    .st <- new.env()
    .st$sent <- list()
    local_mocked_bindings(
      .rxOomMiraiSubmit = function(.args) {
        .st$sent[[length(.st$sent) + 1L]] <- .args
        do.call(.rxOomMiraiTask, .args, quote = TRUE)
      }
    )
    .res <- rxSolve(
      mod,
      c(lcl = 1, lv = 3.45),
      e,
      omega = lotri::lotri(eta.cl ~ 0.04),
      file = tempfile("rxOwnChunk"),
      chunkSize = 2,
      parallel = 2
    )
    expect_equal(sort(unique(as.data.frame(.res)$id)), 1:6)
    expect_length(.st$sent, 3L)
    for (.a in .st$sent) {
      expect_length(.a$.chunkIds, 2L)
      expect_setequal(unique(.a$.chunkEv$id), .a$.chunkIds)
      expect_equal(nrow(.a$.chunkParams), 2L)
    }
  })
})

test_that(".rxOomMiraiRun keeps at most two tasks per daemon in flight", {
  .st <- new.env()
  .st$submitted <- 0L
  .st$inFlight <- integer(0)
  local_mocked_bindings(daemons = function(...) invisible(NULL), .package = "mirai")
  local_mocked_bindings(
    .rxOomMiraiSubmit = function(.args) {
      .st$submitted <- .st$submitted + 1L
      .args
    },
    .rxOomMiraiValue = function(i, task) {
      .st$inFlight <- c(.st$inFlight, .st$submitted - i + 1L)
      list(file = task$i)
    }
  )
  .res <- .rxOomMiraiRun(7L, 2L, function(.i) list(i = .i))
  expect_equal(vapply(.res, `[[`, integer(1), "file"), 1:7)
  expect_equal(max(.st$inFlight), 4L)
  expect_identical(.rxOomMiraiRun(1L, 3L, function(.i) list(i = .i))[[1]]$file, 1L)
})

test_that("the daemon helpers filter controls and report the dropped ones", {
  .ctl <- .rxOomDaemonCtl(list(atol = 1e-6, notAControl = 1))
  expect_identical(names(.ctl$args), "atol")
  expect_identical(.ctl$dropped, "notAControl")
  .res <- list(
    list(dropped = character(0), rxVersion = "1.0"),
    list(dropped = c("a", "b"), rxVersion = "1.0")
  )
  expect_warning(.rxOomWarnDropped(.res), "ignored 'a', 'b'.*\\(1.0\\) does not have them")
  expect_silent(.rxOomWarnDropped(.res[1]))
  expect_identical(.rxOomFirstInits(list(list(inits = NULL), list(inits = c(a = 1)))), c(a = 1))
  expect_identical(.rxOomWriteChunk(NULL, FALSE, tempdir()), NA_character_)
})

test_that("an automatic chunk size is sized for the parallel daemons (#1970)", {
  rxTest({
    skip_if_not_installed("mirai")
    skip_if_not_installed("arrow")
    mod <- rxode2({
      d/dt(center) <- -cl / v * center
      cp <- center / v
    })
    et_pop <- et(amt = 100) |> et(seq(0, 24, by = 4)) |> et(id = 1:4)
    pars <- c(cl = 4, v = 70)
    .seen <- integer(0)
    local_mocked_bindings(.rxOomChunkSize = function(model, summary, control, nDaemons = 0L, ...) {
      .seen <<- c(.seen, as.integer(nDaemons))
      2L
    })
    ser <- rxSolve(mod, pars, et_pop, file = tempfile("rxSer"))
    # daemons may load an older installed rxode2, which warns about controls
    par <- suppressWarnings(rxSolve(mod, pars, et_pop, file = tempfile("rxPar"), parallel = 2))
    expect_equal(.seen, c(0L, 2L))
    expect_equal(nrow(as.data.frame(par)), nrow(as.data.frame(ser)))
  })
})

test_that("a control the daemons accept still reaches them", {
  rxTest({
    skip_if_not_installed("mirai")
    # A mirai daemon is a separate process that loads its OWN rxode2, which need
    # not be the parent's build, and rxSolve() errors on a control argument it
    # has no formal for.  Those are dropped and reported rather than losing the
    # chunk -- but the dangerous direction is dropping too much, which would
    # solve a chunk under different settings than were asked for without saying
    # so.  Same-version daemons cannot hit it by construction (the accepted set
    # is the daemon's own rxControl() names, and that is where the forwarded
    # list comes from), so what is left to pin is that a setting which changes
    # the answer really does arrive.  `addDosing` changes the row count, so a
    # dropped one is visible rather than a rounding difference.
    mod <- rxode2({
      cl <- exp(lcl)
      v  <- exp(lv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    e <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:4)
    .rows <- function(...) {
      nrow(as.data.frame(rxSolve(
        mod,
        c(lcl = 1, lv = 3.45),
        e,
        file = tempfile("rxFwd"),
        chunkSize = 2,
        parallel = 2,
        ...
      )))
    }
    expect_gt(.rows(addDosing = TRUE), .rows(addDosing = FALSE))
  })
})

test_that("rxode2.oom.backend option is forwarded to the mirai workers", {
  rxTest({
    skip_if_not_installed("mirai")
    withr::local_options(rxode2.oom.backend = "rds")
    mod <- rxode2({
      cl <- exp(lcl + eta.cl)
      v  <- exp(lv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    et_pop <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:4)

    par <- rxSolve(
      mod,
      c(lcl = 1, lv = 3.45),
      et_pop,
      omega = lotri::lotri(eta.cl ~ 0.04),
      file = tempfile("rxParRds"),
      chunkSize = 2,
      parallel = 2
    )

    expect_s3_class(par, "rxSolveOom")
    m <- attr(par, "manifest")
    # Daemons honored the "rds" backend instead of writing parquet.
    expect_true(all(grepl("\\.rds$", m$chunks)))
    expect_true(all(grepl("\\.rds$", m$paramChunks)))
    expect_equal(nrow(par), 4L * 4L)
    expect_equal(nrow(par$params), 4L)
  })
})

test_that("rxSolveOom persists params and inits like an rxSolve object", {
  rxTest({
    mod <- rxode2({
      ka <- exp(lka + eta.ka)
      cl <- exp(lcl + eta.cl)
      v  <- exp(lv)
      d/dt(depot)   <- -ka * depot
      d/dt(central) <-  ka * depot - cl / v * central
      cp <- central / v
    })
    pars <- c(lka = 0.45, lcl = 1, lv = 3.45)
    et_pop <- et(amt = 100) |> et(seq(0, 24, 4)) |> et(id = 1:6)
    omega <- lotri::lotri(eta.ka ~ 0.09, eta.cl ~ 0.04)

    chnk <- rxSolveChunked(mod, pars, et_pop, seed = 7, omega = omega, chunkSize = 2)

    # res$params: one row per subject, NOT NULL
    .pars <- chnk$params
    expect_s3_class(.pars, "data.frame")
    expect_equal(nrow(.pars), 6L)
    expect_true(all(c("id", "eta.ka", "eta.cl") %in% names(.pars)))

    # res$inits: named numeric vector matching the model states
    .inits <- chnk$inits
    expect_true(is.numeric(.inits))
    expect_setequal(names(.inits), c("depot", "central"))
  })
})

test_that("head.rxSolveOom reads only the first rows", {
  rxTest({
    mod <- rxode2({
      d/dt(A) <- -k * A
    })
    et_pop <- et(seq(0, 24, by = 1)) |> et(amt = 100) |> et(id = 1:10)
    chnk <- rxSolveChunked(mod, c(k = 0.1), et_pop, chunkSize = 3)

    h <- head(chnk, 4)
    expect_equal(nrow(h), 4L)
    expect_true(all(c("id", "time", "A") %in% names(h)))
    # ncol via dim() resolves from the schema (not NA)
    expect_equal(ncol(chnk), ncol(as.data.frame(chnk)))
  })
})

test_that("rxSolveOom print mirrors rxSolve output with a chunk footer", {
  rxTest({
    mod <- rxode2({
      cl <- exp(lcl + eta.cl)
      v  <- exp(lv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    et_pop <- et(amt = 100) |> et(seq(0, 24, 4)) |> et(id = 1:6)
    chnk <- rxSolveChunked(
      mod,
      c(lcl = 1, lv = 3.45),
      et_pop,
      seed = 3,
      omega = lotri::lotri(eta.cl ~ 0.04),
      chunkSize = 2
    )

    out <- capture.output(print(chnk))
    expect_true(any(grepl("Solved rxode2 object", out)))
    expect_true(any(grepl("Parameters", out)))
    expect_true(any(grepl("Initial Conditions", out)))
    expect_true(any(grepl("First part of data", out)))
    expect_true(any(grepl("rxSolveOom", out)))
  })
})

# The `rxode2.oom.backend` option pins the storage/query engine so each of the
# three interfaces (plain rds, arrow parquet, duckdb over parquet) can be
# exercised deterministically regardless of what is installed by default.
for (.oomBackend in c("rds", "arrow", "duckdb")) {
  local({
    .backend <- .oomBackend
    test_that(sprintf("rxSolveOom round-trips through the '%s' backend", .backend), {
      rxTest({
        if (.backend %in% c("arrow", "duckdb")) {
          skip_if_not_installed("arrow")
        }
        if (.backend == "duckdb") {
          skip_if_not_installed("duckdb")
          skip_if_not_installed("DBI")
        }
        withr::local_options(rxode2.oom.backend = .backend)

        mod <- rxode2({
          cl <- exp(lcl + eta.cl)
          v  <- exp(lv)
          d/dt(central) <- -cl / v * central
          cp <- central / v
        })
        et_pop <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:4)
        chnk <- rxSolveChunked(
          mod,
          c(lcl = 1, lv = 3.45),
          et_pop,
          seed = 5,
          omega = lotri::lotri(eta.cl ~ 0.04),
          chunkSize = 2
        )

        # chunks are written in the format the active backend dictates
        m <- attr(chnk, "manifest")
        .ext <- if (.backend == "rds") "\\.rds$" else "\\.parquet$"
        expect_true(all(grepl(.ext, m$chunks)))
        expect_true(all(grepl(.ext, m$paramChunks)))

        # data-frame-like behavior is identical across all three backends
        .df <- as.data.frame(chnk)
        expect_equal(nrow(chnk), nrow(.df))
        expect_equal(ncol(chnk), ncol(.df))
        expect_equal(nrow(head(chnk, 3)), 3L)
        expect_length(chnk$cp, nrow(chnk))
        expect_equal(chnk$cp, .df$cp, tolerance = 1e-8)

        # params / inits round-trip
        expect_equal(nrow(chnk$params), 4L)
        expect_setequal(names(chnk$inits), "central")

        # the print footer reflects the active backend
        out <- capture.output(print(chnk))
        if (.backend == "rds") {
          expect_false(any(grepl("Arrow|DuckDB", out)))
        } else if (.backend == "arrow") {
          expect_true(any(grepl("\\[Arrow-backed\\]", out)))
        } else {
          expect_true(any(grepl("\\[DuckDB/Arrow-backed\\]", out)))
        }
      })
    })
  })
}

# A possibly-out-of-memory rxSolveOom object must be queryable with dplyr
# verbs *lazily* -- the filtering/aggregation is pushed down to the
# on-disk parquet chunks and only the reduced result is materialized, so
# the full data set is never loaded into memory.
test_that("dplyr filter/select on rxSolveOom stays lazy (no full materialization)", {
  rxTest({
    skip_if_not_installed("arrow")
    skip_if_not_installed("dplyr")
    mod <- rxode2({
      cl <- exp(lcl)
      v  <- exp(lv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    et_pop <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    chnk <- rxSolveChunked(mod, c(lcl = 1, lv = 3.45), et_pop, chunkSize = 2)

    ds <- as.arrow(chnk)
    # The data stays on disk: a file-backed Dataset, not an in-memory Table.
    expect_true(inherits(ds, "Dataset"))
    expect_false(inherits(ds, "Table"))

    # Building the query does NOT execute it -- it is a deferred arrow query,
    # not a materialized data.frame.
    q <- ds |>
      dplyr::filter(id == 1L) |>
      dplyr::select(id, time, cp)
    expect_s3_class(q, "arrow_dplyr_query")
    expect_false(is.data.frame(q))

    # Only the matching rows are pulled into memory on collect().
    got <- dplyr::collect(q)
    expect_true(is.data.frame(got))
    expect_lt(nrow(got), nrow(chnk))
    expect_setequal(unique(got$id), 1L)
    expect_setequal(names(got), c("id", "time", "cp"))

    # ... and they match the reference subset.
    ref <- as.data.frame(chnk)
    ref <- ref[ref$id == 1L, c("id", "time", "cp")]
    got <- got[order(got$time), ]
    ref <- ref[order(ref$time), ]
    expect_equal(got$cp, ref$cp, tolerance = 1e-8)
  })
})

test_that("dplyr group_by/summarise on rxSolveOom is pushed to the arrow backend", {
  rxTest({
    skip_if_not_installed("arrow")
    skip_if_not_installed("dplyr")
    mod <- rxode2({
      cl <- exp(lcl + eta.cl)
      v  <- exp(lv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    et_pop <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    chnk <- rxSolveChunked(
      mod,
      c(lcl = 1, lv = 3.45),
      et_pop,
      seed = 11,
      omega = lotri::lotri(eta.cl ~ 0.04),
      chunkSize = 2
    )

    agg <- as.arrow(chnk) |>
      dplyr::group_by(id) |>
      dplyr::summarise(mcp = mean(cp), n = dplyr::n())
    # aggregation is deferred until collect()
    expect_s3_class(agg, "arrow_dplyr_query")

    out <- dplyr::collect(agg)
    out <- out[order(out$id), ]
    expect_equal(nrow(out), 6L) # one row per subject, not per record
    expect_true(all(out$n == 4L)) # 4 time points each

    ref <- as.data.frame(chnk)
    ref <- tapply(ref$cp, ref$id, mean)
    expect_equal(out$mcp, as.numeric(ref[as.character(out$id)]), tolerance = 1e-8)
  })
})

test_that("rxSolveOom supports lazy dplyr queries through a DuckDB connection", {
  rxTest({
    skip_if_not_installed("arrow")
    skip_if_not_installed("duckdb")
    skip_if_not_installed("dbplyr")
    skip_if_not_installed("dplyr")
    mod <- rxode2({
      cl <- exp(lcl)
      v  <- exp(lv)
      d/dt(central) <- -cl / v * central
      cp <- central / v
    })
    et_pop <- et(amt = 100) |> et(seq(0, 12, 4)) |> et(id = 1:6)
    chnk <- rxSolveChunked(mod, c(lcl = 1, lv = 3.45), et_pop, chunkSize = 2)

    # Register the on-disk parquet chunks as a lazy DuckDB-backed table.
    tbl <- arrow::to_duckdb(as.arrow(chnk))
    expect_s3_class(tbl, "tbl_lazy")
    expect_false(is.data.frame(tbl))

    q <- tbl |> dplyr::filter(time == 0)
    expect_s3_class(q, "tbl_lazy")

    got <- dplyr::collect(q)
    expect_lt(nrow(got), nrow(chnk))
    expect_true(all(got$time == 0))
    expect_equal(nrow(got), 6L) # one t=0 row per subject
  })
})

rxTest({
  test_that("a chunked solve simulates omega uncertainty like an unchunked one", {
    skip_on_cran()

    ## #1252: the pre-draw used to be nStud=1 and omega was stripped from
    ## what each chunk is forwarded, so `nStud > 1` returned a plausible
    ## looking result simulated entirely from the point estimate omega,
    ## with the between study variability gone and nothing to signal it.
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)

    .solve <- function(...) {
      ## the omega draw runs on R's RNG while the etas run on rxode2's, so
      ## both have to be pinned for a chunked and an unchunked solve to be
      ## comparable at all
      set.seed(42)
      rxSetSeed(1234)
      rxSolve(.m, .ev, params = .p, omega = .om, nStud = 3, dfSub = 10, ...)
    }
    .key <- function(d) d[order(d$sim.id, d$id, d$time), ]

    .full <- .solve()
    .chunk <- .solve(file = tempfile(fileext = ".parquet"), chunkSize = 2)

    ## the whole point: the chunked solve is the unchunked solve
    expect_equal(.key(as.data.frame(.chunk))$cp, .key(as.data.frame(.full))$cp, tolerance = 1e-8)

    ## and the drawn omegas are reported, not just used
    expect_equal(length(.chunk$omegaList), 3L)
    expect_equal(.chunk$omegaList, .full$omegaList)

    ## there really is between study variability to have gotten right
    expect_false(isTRUE(all.equal(.full$omegaList[[1]], .full$omegaList[[2]])))

    ## every study reached the output
    expect_equal(length(unique(as.data.frame(.chunk)$sim.id)), 3L)
  })

  test_that("chunk boundaries do not shift which study a subject belongs to", {
    skip_on_cran()

    ## the pre-draw is study major, so a chunk's rows are one stride per
    ## study rather than a contiguous block -- slicing it contiguously would
    ## hand the later chunks another study's etas, which shows up as the
    ## answer depending on the chunk size
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)

    .solve <- function(...) {
      set.seed(42)
      rxSetSeed(1234)
      rxSolve(.m, .ev, params = .p, omega = .om, nStud = 3, dfSub = 10, ...)
    }
    .key <- function(d) d[order(d$sim.id, d$id, d$time), ]

    .ref <- .key(as.data.frame(.solve()))
    for (.cs in c(1L, 2L, 3L, 6L)) {
      .got <- .key(as.data.frame(
        .solve(file = tempfile(fileext = ".parquet"), chunkSize = .cs)
      ))
      expect_equal(.got$cp, .ref$cp, tolerance = 1e-8)
    }
  })

  test_that("a chunked solve reports its parameters study major", {
    skip_on_cran()

    ## chunks are concatenated subject major, so `$params` has to be put
    ## back in the order an unchunked solve reports
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)

    set.seed(42)
    rxSetSeed(1234)
    .full <- rxSolve(.m, .ev, params = .p, omega = .om, nStud = 3, dfSub = 10)
    set.seed(42)
    rxSetSeed(1234)
    .chunk <- rxSolve(
      .m,
      .ev,
      params = .p,
      omega = .om,
      nStud = 3,
      dfSub = 10,
      file = tempfile(fileext = ".parquet"),
      chunkSize = 2
    )

    .cp <- .chunk$params
    expect_equal(nrow(.cp), nrow(.full$params))
    expect_equal(as.integer(.cp$sim.id), as.integer(.full$params$sim.id))
    expect_equal(as.integer(as.character(.cp$id)), as.integer(as.character(.full$params$id)))
    expect_equal(.cp$eta.ka, .full$params$eta.ka, tolerance = 1e-8)
  })
})

rxTest({
  test_that("a chunked solve simulates parameter uncertainty like an unchunked one", {
    skip_on_cran()

    ## #1263: `thetaMat` was not stripped from what each chunk is forwarded,
    ## so every chunk was asked to draw its own thetas on top of the
    ## parameter data frame the omega pre-draw hands it -- a combination
    ## `rxSolve()` refuses, so the solve died rather than answered
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .tm <- lotri::lotri(tka + tcl + tv ~
                          c(0.01, 0.001, 0.01, 0.001, 0.001, 0.01))

    .solve <- function(...) {
      set.seed(42)
      rxSetSeed(1234)
      rxSolve(.m, .ev, params = .p, omega = .om, thetaMat = .tm, nStud = 3, ...)
    }
    .key <- function(d) d[order(d$sim.id, d$id, d$time), ]

    .full <- .solve()
    .chunk <- .solve(file = tempfile(fileext = ".parquet"), chunkSize = 2)

    expect_equal(.key(as.data.frame(.chunk))$cp, .key(as.data.frame(.full))$cp, tolerance = 1e-8)

    ## the drawn thetas are reported, not just used
    expect_equal(.chunk$thetaMat, .full$thetaMat)

    ## there really was a theta draw to have gotten right
    expect_equal(dim(.full$thetaMat), c(3L, 3L))
    expect_false(isTRUE(all.equal(.full$thetaMat[1, ], .full$thetaMat[2, ])))

    ## one draw shared by every chunk: a per-chunk draw would put subjects
    ## in different chunks in different studies, which shows up as the
    ## answer depending on the chunk size
    for (.cs in c(1L, 2L, 3L, 6L)) {
      expect_equal(
        .key(as.data.frame(
          .solve(file = tempfile(fileext = ".parquet"), chunkSize = .cs)
        ))$cp,
        .key(as.data.frame(.full))$cp,
        tolerance = 1e-8
      )
    }
  })

  test_that("the thetaMat settings reach the shared draw", {
    skip_on_cran()

    ## `thetaLower`/`thetaIsChol` shape the draw, so leaving one out of the
    ## pre-draw would give a chunked solve that quietly differs from the
    ## unchunked one rather than failing
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .tm <- lotri::lotri(tka + tcl + tv ~
                          c(0.25, 0.01, 0.25, 0.01, 0.01, 0.25))
    .chol <- chol(.tm)
    dimnames(.chol) <- dimnames(.tm)
    .key <- function(d) d[order(d$sim.id, d$id, d$time), ]

    .chunked <- function(...) {
      set.seed(42)
      rxSetSeed(1234)
      rxSolve(.m, .ev, params = .p, omega = .om, nStud = 4, ..., file = tempfile(fileext = ".parquet"), chunkSize = 2)
    }

    ## unbounded the draw straddles zero, so all-positive below is the bound
    ## being honoured rather than a coincidence
    expect_true(any(.chunked(thetaMat = .tm)$thetaMat < 0))
    expect_true(all(.chunked(thetaMat = .tm, thetaLower = 0)$thetaMat > 0))

    ## a cholesky thetaMat is read as one -- read as a covariance it would
    ## draw a visibly different spread, and here it reproduces the
    ## unchunked solve exactly
    set.seed(42)
    rxSetSeed(1234)
    .full <- rxSolve(.m, .ev, params = .p, omega = .om, nStud = 4, thetaMat = .chol, thetaIsChol = TRUE)
    .chunk <- .chunked(thetaMat = .chol, thetaIsChol = TRUE)
    expect_equal(.key(as.data.frame(.chunk))$cp, .key(as.data.frame(.full))$cp, tolerance = 1e-8)
    expect_equal(.chunk$thetaMat, .full$thetaMat)
  })

  test_that("a chunked solve draws a thetaMat given without an omega", {
    skip_on_cran()

    ## without an omega nothing pre-drew at all, so the chunks were handed
    ## the original parameter vector and the thetaMat with it
    .m <- rxode2({
      ka <- exp(tka)
      cl <- exp(tcl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .tm <- lotri::lotri(tka + tcl + tv ~
                          c(0.01, 0.001, 0.01, 0.001, 0.001, 0.01))

    .solve <- function(...) {
      set.seed(42)
      rxSetSeed(1234)
      suppressWarnings(
        rxSolve(.m, .ev, params = .p, thetaMat = .tm, nStud = 3, ...)
      )
    }
    .key <- function(d) d[order(d$sim.id, d$id, d$time), ]

    .full <- .solve()
    .chunk <- .solve(file = tempfile(fileext = ".parquet"), chunkSize = 2)

    expect_equal(.key(as.data.frame(.chunk))$cp, .key(as.data.frame(.full))$cp, tolerance = 1e-8)
    expect_equal(.chunk$thetaMat, .full$thetaMat)
  })

  test_that("a chunked solve with a thetaMat that is ignored still solves", {
    skip_on_cran()

    ## `nStud = 1` ignores the thetaMat, but it still has to be stripped:
    ## forwarded, it errored out against the pre-drawn parameter data frame
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .tm <- lotri::lotri(tka + tcl + tv ~
                          c(0.01, 0.001, 0.01, 0.001, 0.001, 0.01))

    .solve <- function(...) {
      set.seed(42)
      rxSetSeed(1234)
      suppressWarnings(
        rxSolve(.m, .ev, params = .p, omega = .om, thetaMat = .tm, nStud = 1, ...)
      )
    }
    .key <- function(d) d[order(d$id, d$time), ]

    .full <- .solve()
    .chunk <- .solve(file = tempfile(fileext = ".parquet"), chunkSize = 3)

    expect_equal(.key(as.data.frame(.chunk))$cp, .key(as.data.frame(.full))$cp, tolerance = 1e-8)
    ## nothing drawn, nothing reported
    expect_null(.chunk$thetaMat)
  })

  test_that("a chunked solve without a thetaMat reports none", {
    skip_on_cran()

    ## the drawn thetas are read out of the shared `.rxModels` environment,
    ## so a solve that draws none must not pick up an earlier solve's
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .tm <- lotri::lotri(tka + tcl + tv ~
                          c(0.01, 0.001, 0.01, 0.001, 0.001, 0.01))

    set.seed(42)
    rxSetSeed(1234)
    .drew <- rxSolve(
      .m,
      .ev,
      params = .p,
      omega = .om,
      thetaMat = .tm,
      nStud = 3,
      file = tempfile(fileext = ".parquet"),
      chunkSize = 2
    )
    expect_false(is.null(.drew$thetaMat))

    set.seed(42)
    rxSetSeed(1234)
    .none <- rxSolve(
      .m,
      .ev,
      params = .p,
      omega = .om,
      nStud = 3,
      dfSub = 10,
      file = tempfile(fileext = ".parquet"),
      chunkSize = 2
    )
    expect_null(.none$thetaMat)
  })

  test_that("a chunked solve reproduces the unchunked solve with a sigma", {
    skip_on_cran()

    ## `rxSimThetaOmega()` draws study by study, and inside one study it draws
    ## that study's etas and THEN that study's residuals.  The pre-draw left
    ## the sigma out, so its stream was a study short from study 2 onward and
    ## every eta after that was a different (still valid) draw; the residuals
    ## were redrawn per chunk on top of that (nlmixr2/rxode2#1339).
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
      cp2 <- cp * (1 + prop.err) + add.err
    })
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .sg <- lotri::lotri(prop.err + add.err ~ c(0.1, 0, 0.5))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    ## nStud = 1 has no sim.id column
    .key <- function(d) {
      d <- as.data.frame(d)
      .k <- intersect(c("sim.id", "id", "time"), names(d))
      d <- d[do.call(order, unname(as.list(d[.k]))), ]
      rownames(d) <- NULL
      d
    }

    ## `.sigma` is shared mutable state: the chunked solve hands each chunk its
    ## slice through `.rxModels`, so a leak there would be read by whichever
    ## solve ran next -- including the one being compared against.  Solve
    ## unchunked FIRST, and check nothing is left behind.
    .cmp <- function(.ev, ...) {
      .solve <- function(...) {
        withr::with_seed(42, {
          rxSetSeed(1234)
          rxSolve(.m, .ev, params = .p, omega = .om, sigma = .sg, ...)
        })
      }
      .full <- .key(.solve(...))
      .chunk <- .key(.solve(file = tempfile(fileext = ".parquet"), chunkSize = 2, ...))
      expect_equal(.chunk, .full)
      expect_false(exists(".sigma", envir = rxModels_(), inherits = FALSE))
    }

    ## a homogeneous event table -- one representative record set expanded to
    ## every subject
    .cmp(et(et(amt = 100, id = 1:6), seq(0, 24, by = 8)), nStud = 3, dfSub = 10)
    ## one study, so nothing is drawn per study at all
    .cmp(et(et(amt = 100, id = 1:6), seq(0, 24, by = 8)))

    ## subjects with different numbers of observations, so the residual slice
    ## is not a constant stride
    .uneven <- do.call(
      rbind,
      lapply(1:6, function(.i) {
        .d <- as.data.frame(et(et(amt = 100), seq(0, 8 * .i, by = 8)))
        .d <- .d[, c("time", "evid", "amt")]
        .d$id <- .i
        .d
      })
    )
    .cmp(.uneven, nStud = 3, dfSub = 10)

    ## `addl` expands doses in the translated table, and `addDosing` changes
    ## which records read a residual at all
    .addl <- as.data.frame(et(et(amt = 100, ii = 12, addl = 3, id = 1:5), seq(0, 48, by = 6)))
    .cmp(.addl, nStud = 3, dfSub = 10)
    .cmp(.addl, nStud = 3, dfSub = 10, addDosing = TRUE)
    .cmp(.addl, nStud = 3, dfSub = 10, addDosing = NA)
    .cmp(.addl, nStud = 3, dfSub = 10, addDosing = NULL)
    .cmp(.addl, nStud = 3, dfSub = 10, addDosing = FALSE)
  })

  test_that("a chunked solve says so when it cannot share the residual draw", {
    skip_on_cran()

    ## an event table with no observations is one rxSolve() adds its own
    ## sampling times to, so the record count the residual draw needs is not
    ## something the event table itself answers -- the chunks draw their own,
    ## which is valid but is not the unchunked draw
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
      cp2 <- cp * (1 + prop.err)
    })
    .ev <- as.data.frame(et(amt = 100, id = 1:4))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .sg <- lotri::lotri(prop.err ~ 0.1)
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)

    expect_warning(
      rxSolve(
        .m,
        .ev,
        params = .p,
        omega = .om,
        sigma = .sg,
        nStud = 3,
        dfSub = 10,
        file = tempfile(fileext = ".parquet"),
        chunkSize = 2
      ),
      "no sampling times of its own"
    )
  })

  test_that("the chunked residual count expands a homogeneous event table", {
    skip_on_cran()

    ## the count that sizes the residual draw has to be one entry per SOLVED
    ## subject, not per translated record set -- a homogeneous event table
    ## keeps one representative per group of identical subjects, and a count
    ## taken from that would be zero for every subject but the first of each
    ## group, which slices an empty residual matrix for their chunks
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
      cp2 <- cp * (1 + prop.err)
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))

    expect_equal(.rxOomObsPerSubject(.m, as.data.frame(.ev), rxControl(), 1:6), rep(4L, 6))
    ## and the same when the event table itself is handed over
    expect_equal(.rxOomObsPerSubject(.m, .ev, rxControl(), 1:6), rep(4L, 6))
  })

  test_that("a parallel chunked solve reproduces the unchunked solve with a sigma", {
    skip_on_cran()
    skip_if_not_installed("mirai")

    ## the residual slice has to reach the daemons too -- they are separate R
    ## processes with their own `.rxModels`
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
      cp2 <- cp * (1 + prop.err)
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .sg <- lotri::lotri(prop.err ~ 0.1)
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .key <- function(d) {
      d <- as.data.frame(d)
      d <- d[order(d$sim.id, d$id, d$time), ]
      rownames(d) <- NULL
      d
    }
    .solve <- function(...) {
      withr::with_seed(42, {
        rxSetSeed(1234)
        rxSolve(.m, .ev, params = .p, omega = .om, sigma = .sg, nStud = 3, dfSub = 10, ...)
      })
    }
    expect_equal(.key(.solve(file = tempfile(fileext = ".parquet"), chunkSize = 2, parallel = 2)), .key(.solve()))
  })

  test_that("a chunked solve refuses sigma uncertainty it cannot share", {
    skip_on_cran()

    ## `sigma` is still forwarded to each chunk, so with `dfObs > 0` every
    ## chunk drew its own per study sigma and subjects in different chunks
    ## ended up with different residual covariance inside the same study --
    ## which `$sigmaList` did not report either, it came back NULL
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
      cp2 <- cp * (1 + prop.err)
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .sg <- lotri::lotri(prop.err ~ 0.1)
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)

    expect_error(
      rxSolve(
        .m,
        .ev,
        params = .p,
        omega = .om,
        sigma = .sg,
        nStud = 3,
        dfSub = 10,
        dfObs = 20,
        file = tempfile(fileext = ".parquet"),
        chunkSize = 2
      ),
      "sigma uncertainty"
    )

    ## a fixed sigma is not refused -- there is nothing per study to share
    expect_s3_class(
      rxSolve(
        .m,
        .ev,
        params = .p,
        omega = .om,
        sigma = .sg,
        nStud = 3,
        dfSub = 10,
        file = tempfile(fileext = ".parquet"),
        chunkSize = 2
      ),
      "rxSolveOom"
    )
  })

  test_that("a chunked solve refuses an nSub it cannot replicate", {
    skip_on_cran()

    ## chunks are cut by the ids the event table has, so `nSub` replication
    ## of a single subject table silently came back with one subject
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)

    expect_error(
      rxSolve(.m, .ev, params = .p, omega = .om, nSub = 6, file = tempfile(fileext = ".parquet"), chunkSize = 2),
      "'nSub'"
    )

    ## the same subjects spelled in the event table are fine
    .ev6 <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    expect_s3_class(
      rxSolve(.m, .ev6, params = .p, omega = .om, nSub = 6, file = tempfile(fileext = ".parquet"), chunkSize = 2),
      "rxSolveOom"
    )
  })

  test_that("a chunked solve says why it cannot draw from a parameter table", {
    skip_on_cran()

    ## the draw the chunks share is made from a named parameter vector, so a
    ## per-subject parameter data frame used to die in the coercion with
    ## "Not compatible with requested type"
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka ~ 0.09)
    .pdf <- data.frame(id = 1:6, tka = 0.45, tcl = 1, tv = 3.45)

    expect_error(
      rxSolve(.m, .ev, params = .pdf, omega = .om, file = tempfile(fileext = ".parquet"), chunkSize = 2),
      "named parameter vector"
    )

    ## unchunked it solves, so the message has to name the chunking
    expect_s3_class(rxSolve(.m, .ev, params = .pdf, omega = .om), "rxSolve")
  })

  test_that("a chunked solve refuses a joint (tnpri) thetaMat draw", {
    skip_on_cran()

    ## the omega entries a tnpri thetaMat carries are drawn jointly with the
    ## thetas, which the pre-draw cannot express -- so the chunks would come
    ## back drawn from the point estimate omega with the joint draw gone
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .tm <- lotri::lotri(tka + tcl + tv + om.eta.ka + om.eta.cl ~
                          c(0.01,
                            0.001, 0.01,
                            0.001, 0.001, 0.01,
                            0, 0, 0, 0.001,
                            0, 0, 0, 0, 0.001))

    expect_error(
      rxSolve(
        .m,
        .ev,
        params = .p,
        omega = .om,
        thetaMat = .tm,
        nStud = 3,
        omegaSeparation = "tnpri",
        file = tempfile(fileext = ".parquet"),
        chunkSize = 2
      ),
      "tnpri"
    )

    ## `rxSolveChunked()` builds its own control and never resolves the
    ## separation into 'priorOmegaEl', so the guard has to ask for it directly
    expect_error(
      rxSolveChunked(.m, .p, .ev, omega = .om, thetaMat = .tm, nStud = 3, omegaSeparation = "tnpri", chunkSize = 2),
      "tnpri"
    )

    ## and it is refused, not merely unsupported: the unchunked solve does
    ## draw a different omega per study
    set.seed(42)
    rxSetSeed(1234)
    .full <- rxSolve(.m, .ev, params = .p, omega = .om, thetaMat = .tm, nStud = 3, omegaSeparation = "tnpri")
    expect_false(isTRUE(all.equal(.full$omegaList[[1]], .full$omegaList[[2]])))
  })

  test_that("the parallel chunked path handles a thetaMat too", {
    skip_on_cran()
    skip_if_not_installed("mirai")
    skip_if_not_installed("arrow")

    ## the strip happens in the parent, so the daemons see a plain solve
    .m <- rxode2({
      ka <- exp(tka + eta.ka)
      cl <- exp(tcl + eta.cl)
      v <- exp(tv)
      cp <- linCmt()
    })
    .ev <- et(et(amt = 100, id = 1:6), seq(0, 24, by = 8))
    .om <- lotri::lotri(eta.ka + eta.cl ~ c(0.1, 0.01, 0.1))
    .p <- c(tka = 0.45, tcl = 1, tv = 3.45)
    .tm <- lotri::lotri(tka + tcl + tv ~
                          c(0.01, 0.001, 0.01, 0.001, 0.001, 0.01))

    .solve <- function(...) {
      set.seed(42)
      rxSetSeed(1234)
      rxSolve(.m, .ev, params = .p, omega = .om, thetaMat = .tm, nStud = 3, ...)
    }
    .key <- function(d) d[order(d$sim.id, d$id, d$time), ]

    .ser <- .solve(file = tempfile("rxSer"), chunkSize = 2)
    .par <- .solve(file = tempfile("rxPar"), chunkSize = 2, parallel = 2)

    expect_equal(.key(as.data.frame(.par))$cp, .key(as.data.frame(.ser))$cp, tolerance = 1e-8)
    expect_equal(.par$thetaMat, .ser$thetaMat)
  })
})

test_that("a chunked GPU solve installs per chunk, not for the whole dataset (#1988)", {
  rxTest({
    .m <- rxode2({
      d/dt(A) <- -k * A
    })
    .ev <- et(seq(0, 24, by = 4)) |> et(amt = 100) |> et(id = 1:6)
    .nsolve <- numeric(0)
    .cores <- numeric(0)
    .install <- .rxGpuSolveInstall
    local_mocked_bindings(.rxGpuSolveInstall = function(object, ctl, nsolve, ...) {
      .nsolve <<- c(.nsolve, nsolve)
      .cores <<- c(.cores, ctl$cores)
      .install(object, ctl, nsolve, ...)
    })
    .solve <- function(...) {
      suppressMessages(rxSolve(.m, c(k = 0.1), .ev, method = "gpuT54", gpuBackend = "cpu", cores = 1L, ...))
    }
    .chunk <- .solve(file = tempfile("rxGpuChunk"), chunkSize = 2)
    ## each chunk sized for its own 2 subjects, with the caller's cores
    expect_equal(.nsolve, c(2, 2, 2))
    expect_equal(.cores, c(1, 1, 1))
    .full <- .solve()
    .d <- as.data.frame(.chunk)
    expect_equal(.d$A, .full$A, tolerance = 1e-8)
  })
})

test_that("simeta() redraws in a chunked solve (#1866)", {
  rxTest({
    mod <- rxode2({
      wt <- 70 * exp(eta.wt)
      i <- 0
      while (wt < 60 | wt > 80) {
        simeta()
        wt <- 70 * exp(eta.wt)
        i <- i + 1
        if (i > 100) break
      }
      d / dt(A) <- -0.1 * A
    })
    ev <- et(amt = 100) |> et(0:2) |> et(id = 1:20)
    om <- lotri::lotri(eta.wt ~ 0.1)
    full <- rxSolve(mod, ev, omega = om, seed = 42)
    expect_true(all(full$wt >= 60 & full$wt <= 80))
    chnk <- rxSolve(mod, ev, omega = om, seed = 42, chunkSize = 5, file = tempfile("rxChunk"))
    expect_s3_class(chnk, "rxSolveOom")
    chnk <- as.data.frame(chnk)
    expect_equal(nrow(chnk), nrow(as.data.frame(full)))
    expect_true(all(chnk$wt >= 60 & chnk$wt <= 80))
    # per study omegas (nStud > 1 with dfSub)
    chnk <- rxSolve(mod, ev, omega = om, seed = 42, nStud = 2, dfSub = 20, chunkSize = 5, file = tempfile("rxChunk"))
    chnk <- as.data.frame(chnk)
    expect_true(all(chnk$wt >= 60 & chnk$wt <= 80))
    # nothing is left behind for the next solve
    expect_false(exists(".oomOmega", envir = rxModels_(), inherits = FALSE))
  })
})
