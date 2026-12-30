test_that("identical stacks are added up and written outermost first", {
  ds <- tiny_profile(
    list(3:1, 2:1, 3:1, 1L, 2:1),
    value = c(1L, 2L, 4L, 1L, 1L)
  )

  expect_identical(
    write_stackcollapse_lines(ds),
    c("main 1", "main;foo 3", "main;foo;bar 5")
  )
})

test_that("write_stackcollapse() returns its input invisibly", {
  ds <- tiny_profile(list(1L))
  path <- tempfile("profiler", fileext = ".collapsed")
  defer(unlink(path))

  expect_invisible(out <- write_stackcollapse(ds, path))
  expect_identical(out, ds)
})

test_that("original function names are used, semicolons are replaced, spaces are kept", {
  ds <- tiny_profile(
    list(3:1, 2:1),
    functions = c("[.data.frame", "a;b", "a b\nc")
  )

  expect_identical(
    write_stackcollapse_lines(ds),
    c("[.data.frame;a:b 1", "[.data.frame;a:b;a b c 1")
  )
})

test_that("locations without function are written as <unknown>", {
  ds <- tiny_profile(list(2:1))
  ds$locations$function_id[[2]] <- NA

  expect_identical(write_stackcollapse_lines(ds), "main;<unknown> 1")
})

test_that("empty profile gives an empty file", {
  ds <- tiny_profile(list())

  path <- tempfile("profiler", fileext = ".collapsed")
  defer(unlink(path))
  write_stackcollapse(ds, path)

  expect_identical(file.size(path), 0)
})

test_that("invalid profile data is rejected", {
  ds <- tiny_profile(list(1L))
  ds$samples <- NULL

  expect_error(write_stackcollapse(ds, tempfile()))
})

test_that("bundled sample", {
  ds <- read_inst_rprof("rprof/1.out")
  lines <- write_stackcollapse_lines(ds)

  counts <- as.integer(sub("^.* ", "", lines))
  stacks <- sub(" [0-9]+$", "", lines)

  expect_identical(sum(counts), sum(ds$samples$value))
  expect_false(anyDuplicated(stacks) > 0)
  expect_identical(stacks, sort(stacks, method = "radix"))
  expect_true(all(grepl("^source;withVisible;eval;eval;", stacks)))

  expect_snapshot(writeLines(lines))
})
