# Syntax-check an OpenCL C file with clang; returns its output, with a "status"
# attribute when clang rejects the file.  A double-precision file declares
# cl_khr_fp64, since a host target such as Apple's arm64 does not support it by
# default (then the source's own pragma is ignored and every double is an error).
.clangOpenCl <- function(clang, file, float) {
  suppressWarnings(system2(
    clang,
    c(
      "-x",
      "cl",
      "-cl-std=CL1.2",
      "-Xclang",
      "-finclude-default-header",
      if (float) "-cl-single-precision-constant" else c("-Xclang", "-cl-ext=+cl_khr_fp64"),
      "-fsyntax-only",
      file
    ),
    stdout = TRUE,
    stderr = TRUE
  ))
}
