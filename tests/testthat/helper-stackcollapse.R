tiny_profile <- function(stacks, value = rep(1L, length(stacks)), functions = c("main", "foo", "bar")) {
  # `stacks` holds function ids, innermost first, as in the data format
  new_profile_data(list(
    meta = get_default_meta(),
    sample_types = tibble::tibble(type = "samples", unit = "count"),
    samples = tibble::tibble(
      value = as.integer(value),
      locations = map(stacks, function(x) tibble::tibble(location_id = as.integer(x)))
    ),
    locations = tibble::tibble(
      location_id = seq_along(functions),
      function_id = seq_along(functions),
      line = 0L
    ),
    functions = tibble::tibble(
      function_id = seq_along(functions),
      name = rprof_system_name_to_name(functions),
      system_name = functions,
      filename = "",
      start_line = 0L
    )
  ))
}

write_stackcollapse_lines <- function(ds) {
  path <- tempfile("profiler", fileext = ".collapsed")
  defer(unlink(path))
  write_stackcollapse(ds, path)
  readLines(path)
}
