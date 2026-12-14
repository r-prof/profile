# Profile data with the given stacks, outer-first, one sample per stack
ds_from_stacks <- function(...) {
  traces <- map_chr(list(...), function(stack) {
    paste0('"', rev(stack), '" ', collapse = "")
  })
  rprof <- list(
    header = "sample.interval=20000",
    files = character(),
    traces = traces
  )
  path <- tempfile("profile", fileext = ".out")
  on.exit(unlink(path))
  writeLines(unlist(rprof), path)
  read_rprof(path)
}

# Stacks as function names, outer-first
get_stacks <- function(ds) {
  locations <- merge(ds$locations, ds$functions, by = "function_id")
  unname(map(ds$samples$locations, function(loc) {
    rev(locations$system_name[match(loc$location_id, locations$location_id)])
  }))
}
