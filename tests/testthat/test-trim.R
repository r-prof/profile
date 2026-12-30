test_that("removes the frames common to all samples", {
  ds <- ds_from_stacks(
    c("a", "b", "c", "d"),
    c("a", "b", "c", "e", "f"),
    c("a", "b", "g")
  )

  out <- trim_common_prefix(ds)
  expect_error(validate_profile(out), NA)
  expect_identical(
    get_stacks(out),
    list(c("c", "d"), c("c", "e", "f"), "g")
  )
  expect_identical(out$samples$value, ds$samples$value)
  expect_identical(out$locations, ds$locations)
  expect_identical(out$functions, ds$functions)
})

test_that("keeps the innermost frames of the common prefix", {
  ds <- ds_from_stacks(
    c("a", "b", "c", "d"),
    c("a", "b", "c", "e")
  )

  expect_identical(
    get_stacks(trim_common_prefix(ds, keep = 1)),
    list(c("c", "d"), c("c", "e"))
  )
  expect_identical(
    get_stacks(trim_common_prefix(ds, keep = 2L)),
    list(c("b", "c", "d"), c("b", "c", "e"))
  )
  expect_identical(trim_common_prefix(ds, keep = 3), ds)
  expect_identical(trim_common_prefix(ds, keep = 10), ds)
  expect_identical(trim_common_prefix(ds, keep = 1e10), ds)
})

test_that("never produces an empty stack", {
  ds <- ds_from_stacks(c("a", "b", "c"))
  expect_identical(get_stacks(trim_common_prefix(ds)), list("c"))
  expect_identical(get_stacks(trim_common_prefix(ds, keep = 1)), list("c"))
  expect_identical(get_stacks(trim_common_prefix(ds, keep = 2)), list(c("b", "c")))

  ds <- ds_from_stacks(c("a", "b"), c("a", "b", "c"), c("a", "b"))
  out <- trim_common_prefix(ds)
  expect_error(validate_profile(out), NA)
  expect_identical(get_stacks(out), list("b", c("b", "c"), "b"))
})

test_that("returns data without common prefix or samples unchanged", {
  ds <- ds_from_stacks(c("a", "b"), c("c", "b"))
  expect_identical(trim_common_prefix(ds), ds)

  empty <- ds
  empty$samples <- empty$samples[0, ]
  expect_error(validate_profile(empty), NA)
  expect_identical(trim_common_prefix(empty), empty)
})

test_that("removes the cached input", {
  ds <- ds_from_stacks(c("a", "b"), c("a", "c"))
  expect_named(ds, c("meta", "sample_types", "samples", "locations", "functions", ".rprof"))

  out <- trim_common_prefix(ds)
  expect_named(out, c("meta", "sample_types", "samples", "locations", "functions"))
  expect_s3_class(out, "profile_data")
})

test_that("trimmed stacks are written by write_rprof()", {
  ds <- read_inst_rprof("rprof/1.out")
  out <- trim_common_prefix(ds, keep = 2)
  expect_error(validate_profile(out), NA)

  n <- map_int(ds$samples$locations, nrow)
  n_out <- map_int(out$samples$locations, nrow)
  n_drop <- unique(n - n_out)
  expect_length(n_drop, 1)
  expect_gt(n_drop, 0)
  expect_identical(
    get_stacks(out),
    map(get_stacks(ds), function(stack) stack[-seq_len(n_drop)])
  )

  path <- withr::local_tempfile(fileext = ".out")
  write_rprof(out, path)
  expect_identical(get_stacks(read_rprof(path)), get_stacks(out))
})

test_that("trimmed stacks are written by write_pprof()", {
  skip_if_not_installed("RProtoBuf")

  # The bundled pprof sample has no common prefix
  path <- withr::local_tempfile(fileext = ".pb.gz")
  write_pprof(read_inst_rprof("rprof/1.out"), path)
  ds <- read_pprof(path)
  expect_true(".msg" %in% names(ds))

  out <- trim_common_prefix(ds)
  expect_false(".msg" %in% names(out))
  expect_true(all(map_int(out$samples$locations, nrow) < map_int(ds$samples$locations, nrow)))

  path <- withr::local_tempfile(fileext = ".pb.gz")
  write_pprof(out, path)
  expect_identical(strip_dots(read_pprof(path)), strip_dots(out))
})

test_that("keeps frames of the common prefix in data read from pprof", {
  skip_if_not_installed("RProtoBuf")

  path <- withr::local_tempfile(fileext = ".pb.gz")
  write_pprof(read_inst_rprof("rprof/1.out"), path)
  ds <- read_pprof(path)

  out <- trim_common_prefix(ds)
  out_keep <- trim_common_prefix(ds, keep = 2)
  expect_error(validate_profile(out_keep), NA)
  expect_false(".msg" %in% names(out_keep))
  expect_identical(
    map_int(out_keep$samples$locations, nrow),
    map_int(out$samples$locations, nrow) + 2L
  )
  expect_identical(
    map(out_keep$samples$locations, function(loc) {
      loc[seq_len(nrow(loc) - 2L), ]
    }),
    out$samples$locations
  )
})

test_that("validates input", {
  ds <- ds_from_stacks(c("a", "b"))
  expect_error(trim_common_prefix(unclass(ds)), "profile data")
  expect_error(trim_common_prefix(ds, keep = -1), "non-negative")
  expect_error(trim_common_prefix(ds, keep = 1.5), "non-negative")
  expect_error(trim_common_prefix(ds, keep = NA_integer_), "non-negative")
  expect_error(trim_common_prefix(ds, keep = 1:2), "non-negative")
  expect_error(trim_common_prefix(ds, keep = "1"), "non-negative")
})
