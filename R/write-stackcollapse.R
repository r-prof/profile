#' @description
#' `write_stackcollapse()` `r lifecycle::badge("experimental")` writes collapsed (folded) stacks,
#' the text format read by flame graph tools such as
#' [FlameGraph](https://github.com/brendangregg/FlameGraph),
#' [inferno](https://github.com/jonhoo/inferno) and [speedscope](https://www.speedscope.app/).
#' Its name follows the `stackcollapse` scripts of the FlameGraph tools.
#'
#' @details
#' The collapsed format written by `write_stackcollapse()` has one line per unique stack:
#' the function names from the outermost to the innermost call, separated by semicolons,
#' followed by a space and the number of samples seen with that stack.
#' Samples with identical stacks are added up, and the lines are sorted by stack in the C locale.
#' The functions are named by the `system_name` column, which holds the original names of R functions,
#' as in `write_rprof()`.
#' File names and line numbers are not written.
#' The format cannot escape its separators,
#' so a semicolon in a function name is written as a colon and a line break as a space.
#' Spaces in function names are kept, because the tools take the count after the last space of a line.
#' A location without a function is written as `<unknown>`.
#' A profile without samples gives an empty file.
#'
#' @export
#' @rdname read_rprof
write_stackcollapse <- function(x, path) {
  collapsed <- ds_to_stackcollapse(x)
  writeLines(collapsed, path)
  invisible(x)
}

ds_to_stackcollapse <- function(ds) {
  validate_profile(ds)

  function_id <- ds$locations$function_id[match(
    unlist(map(ds$samples$locations, "[[", "location_id")),
    ds$locations$location_id
  )]
  frames <- ds$functions$system_name[match(function_id, ds$functions$function_id)]
  frames[is.na(frames)] <- "<unknown>"
  frames <- gsub(";", ":", frames, fixed = TRUE)
  frames <- gsub("[\r\n]+", " ", frames)

  sample_id <- rep(seq_along(ds$samples$locations), map_int(ds$samples$locations, nrow))
  # Locations are stored innermost first, the format wants the outermost first
  stacks <- map_chr(
    split(frames, factor(sample_id, levels = seq_along(ds$samples$locations))),
    function(x) paste(rev(x), collapse = ";")
  )

  unique_stacks <- sort(unique(stacks), method = "radix")
  # Sums as doubles, to avoid integer overflow
  counts <- map_dbl(
    split(as.numeric(ds$samples$value), factor(stacks, levels = unique_stacks)),
    sum
  )

  # rep() keeps the result empty for an empty profile
  paste0(unique_stacks, rep(" ", length(unique_stacks)), sprintf("%.0f", counts))
}
