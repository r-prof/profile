#' @description
#' The profiler package defines a stable data format for profiler data,
#' see [validate_profile()] for a definition.
#' It supports reading and writing [Rprof] `.out` and [pprof](https://github.com/google/pprof) `.proto` files.
#' Collapsed stacks, as read by flame graph tools, can be written with [write_stackcollapse()].
#'
#' @import rlang
#' @import methods
#' @importFrom lifecycle deprecated
#' @importFrom withr defer
"_PACKAGE"
