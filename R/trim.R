#' Remove the stack frames shared by all samples
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Most profiles start every stack trace with the same calls,
#' such as `source()` and `eval()`, which carry no information.
#' `trim_common_prefix()` removes the outermost frames that are identical in all samples.
#'
#' @details
#' Two frames are identical if they share the same `location_id`,
#' i.e., the same function and the same line.
#' The common prefix is the longest run of identical frames at the outer (caller) end of the stack traces.
#'
#' A stack trace never becomes empty:
#' the innermost frame of each sample is kept even if it is part of the common prefix.
#' In particular, profile data with a single sample is reduced to its innermost frame.
#' Profile data without samples, with a sample without frames, or without a common prefix is returned unchanged.
#'
#' The `locations` and `functions` tables are not changed,
#' so that the identifiers remain stable.
#' They may contain entries that are no longer used by any sample.
#' Components with names starting with a dot that cache the original input,
#' `.rprof` and `.msg`, are removed if frames are removed.
#' Consecutive samples that become identical are not merged.
#'
#' @param x Profile data, see [validate_profile()].
#' @param keep The number of innermost frames of the common prefix to keep,
#'   a non-negative whole number.
#'
#' @return
#' Valid profile data, with the common frames removed from `samples$locations`.
#'
#' @export
#' @examples
#' rprof_file <- system.file("samples/rprof/1.out", package = "profile")
#' ds <- read_rprof(rprof_file)
#' range(vapply(ds$samples$locations, nrow, integer(1)))
#'
#' trimmed <- trim_common_prefix(ds)
#' range(vapply(trimmed$samples$locations, nrow, integer(1)))
#'
#' # Keep the two innermost common frames for context
#' trimmed <- trim_common_prefix(ds, keep = 2)
#' range(vapply(trimmed$samples$locations, nrow, integer(1)))
trim_common_prefix <- function(x, keep = 0L) {
  if (!inherits(x, "profile_data")) {
    abort("`x` must be profile data, see `?validate_profile`.")
  }
  validate_profile(x)
  if (!is_scalar_integerish(keep, finite = TRUE) || keep < 0) {
    abort("`keep` must be a non-negative whole number.")
  }

  n_drop <- get_n_drop_common_prefix(x$samples$locations, keep)
  if (n_drop <= 0) {
    return(x)
  }

  # Inner-first order: the outermost frames are at the end
  x$samples$locations <- map(x$samples$locations, function(loc) {
    loc[seq_len(nrow(loc) - n_drop), ]
  })

  # Cached input no longer corresponds to the data
  x[c(".rprof", ".msg")] <- NULL

  x
}

get_n_drop_common_prefix <- function(locations, keep) {
  if (length(locations) == 0) {
    return(0L)
  }

  # Outer-first order
  stacks <- map(locations, function(loc) rev(loc$location_id))
  min_len <- min(lengths(stacks))
  if (min_len == 0) {
    return(0L)
  }

  first <- stacks[[1]]
  n_common <- 0L
  for (i in seq_len(min_len)) {
    if (!all(map_int(stacks, "[[", i) == first[[i]])) {
      break
    }
    n_common <- i
  }

  # Never produce an empty stack, cap `keep` to avoid integer overflow
  as.integer(min(n_common - min(keep, n_common), min_len - 1L))
}
