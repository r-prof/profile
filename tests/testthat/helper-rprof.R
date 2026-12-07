write_rprof_lines <- function(lines, .local_envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".out", .local_envir = .local_envir)
  writeLines(lines, path)
  path
}
