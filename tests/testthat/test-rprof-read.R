test_that("read incomplete files", {
  expect_warning(
    ds <- read_inst_rprof("rprof/incomplete.out"),
    "Incomplete sampling information, increase bufsize in `Rprof()` or `start_profiler()` call",
    fixed = TRUE
  )
  sample_lengths <- map_int(ds$samples$locations, nrow)
  # Expecting only two different lengths
  expect_equal(unname(diff(rle(sample_lengths)$values)), -1)
})

test_that("read files written with append = TRUE (#9)", {
  run <- c(
    "sample.interval=20000",
    '"f" "g" ',
    '"g" '
  )
  path <- write_rprof_lines(c(run, run))

  expect_silent(ds <- read_rprof(path))
  expect_equal(nrow(ds$samples), 4)
  expect_setequal(ds$functions$system_name, c("f", "g"))

  path_single <- write_rprof_lines(c(run, run[-1]))
  expect_identical(strip_dots(ds), strip_dots(read_rprof(path_single)))
})

test_that("read files written with append = TRUE and other profiling modes", {
  path <- write_rprof_lines(c(
    "sample.interval=20000",
    '"f" ',
    "GC profiling: sample.interval=20000",
    '"<GC>" "f" '
  ))

  expect_silent(ds <- read_rprof(path))
  expect_equal(nrow(ds$samples), 2)
  expect_setequal(ds$functions$system_name, c("f", "<GC>"))
})

test_that("no `#File` lines for an appended profile without line profiling", {
  path <- write_rprof_lines(c(
    "sample.interval=20000",
    '"f" ',
    "sample.interval=20000",
    '"g" '
  ))

  expect_identical(read_rprof_ll(path)$files, character())
})

test_that("read files written with append = TRUE and line profiling", {
  # The file numbering restarts in each run
  path <- write_rprof_lines(c(
    "line profiling: sample.interval=20000",
    "#File 1: a.R",
    "#File 2: b.R",
    '1#3 "f" 2#5 "g" ',
    "line profiling: sample.interval=20000",
    "#File 1: b.R",
    "#File 2: c.R",
    '2#7 "h" 1#5 "g" "i" '
  ))
  path_single <- write_rprof_lines(c(
    "line profiling: sample.interval=20000",
    "#File 1: a.R",
    "#File 2: b.R",
    "#File 3: c.R",
    '1#3 "f" 2#5 "g" ',
    '3#7 "h" 2#5 "g" "i" '
  ))

  expect_silent(ds <- read_rprof(path))
  expect_equal(nrow(ds$samples), 2)
  expect_equal(
    ds$functions[order(ds$functions$system_name), c("system_name", "filename")],
    tibble::tibble(
      system_name = c("f", "g", "h", "i"),
      filename = c("a.R", "b.R", "c.R", "")
    )
  )
  expect_identical(strip_dots(ds), strip_dots(read_rprof(path_single)))
})

test_that("different sample intervals in files written with append = TRUE", {
  path <- write_rprof_lines(c(
    "sample.interval=20000",
    '"f" ',
    "sample.interval=10000",
    '"f" '
  ))

  expect_error(read_rprof(path), "different sample intervals: 20000, 10000")
})

test_that("read files without `#File` lines", {
  path <- write_rprof_lines(c(
    "line profiling: sample.interval=20000",
    '1#3 "f" "g" ',
    '"g" '
  ))

  expect_identical(read_rprof_ll(path)$files, character())
  expect_silent(ds <- read_rprof(path))
  expect_identical(ds$functions$filename, c("", ""))
})

test_that("read empty files", {
  path <- write_rprof_lines(character())

  expect_identical(
    read_rprof_ll(path),
    list(header = NA_character_, files = character(), traces = character())
  )
  expect_silent(ds <- read_rprof(path))
  expect_equal(nrow(ds$samples), 0)
})

test_that("a first line that is not a header is not compared with the header", {
  lines <- c(
    '"f" ',
    "sample.interval=20000",
    '"g" '
  )
  path <- write_rprof_lines(lines)

  expect_identical(
    read_rprof_ll(path),
    list(header = lines[[1]], files = character(), traces = lines[-1])
  )
  expect_warning(ds <- read_rprof(path), "Incomplete sampling information")
  expect_equal(nrow(ds$samples), 1)
})

test_that("file ids without a `#File` line are kept in appended runs", {
  path <- write_rprof_lines(c(
    "line profiling: sample.interval=20000",
    "#File 1: a.R",
    '1#3 "f" ',
    "line profiling: sample.interval=20000",
    "#File 1: b.R",
    '1#5 "g" 7#2 "h" '
  ))

  expect_identical(
    read_rprof_ll(path)$traces,
    c('1#3 "f" ', '2#5 "g" 7#2 "h" ')
  )
  expect_silent(ds <- read_rprof(path))
  expect_equal(
    ds$functions[order(ds$functions$system_name), c("system_name", "filename")],
    tibble::tibble(
      system_name = c("f", "g", "h"),
      filename = c("a.R", "b.R", "")
    )
  )
})

test_that("`#File` lines of single-run files are kept as is", {
  lines <- c(
    "line profiling: sample.interval=20000",
    "#File 2: a.R",
    "#File 5: a.R",
    '2#3 "f" 5#4 "g" '
  )
  path <- write_rprof_lines(lines)

  expect_identical(
    read_rprof_ll(path),
    list(header = lines[[1]], files = lines[2:3], traces = lines[[4]])
  )
})

test_that("reading a profile does not warn", {
  expect_no_warning(read_rprof(system.file("samples/rprof/1.out", package = "profile")))
})
