# The shared default engine and engine discovery.

test_that("sf_default() starts one engine lazily and reuses it", {
  skip_if_no_engine()
  withr::defer(sf_set_default(NULL))
  sf_set_default(NULL)

  a <- sf_default()
  b <- sf_default()
  expect_true(a$is_alive())
  expect_identical(a, b)
  expect_identical(san_to_uci("e4"), "e2e4")   # functions use it by default
})

test_that("sf_set_default() swaps the default and stops the old one", {
  path <- skip_if_no_engine()
  withr::defer(sf_set_default(NULL))

  old <- sf_default()
  new <- Stockfish$new(path = path)
  expect_identical(sf_set_default(new), old)
  expect_false(old$is_alive())
  expect_identical(sf_default(), new)
  expect_error(sf_set_default("nope"), class = "stockfishR_bad_argument")
})

test_that("an explicit path that doesn't exist is reported, not skipped", {
  withr::local_envvar(STOCKFISH_PATH = file.path(tempdir(), "no-such-engine"))
  expect_error(stockfish_path(), class = "stockfishR_no_engine")
  withr::local_options(stockfishR.path = file.path(tempdir(), "no-such-engine"))
  expect_error(stockfish_path(), "option stockfishR.path")
})

test_that("required = FALSE returns NA when an asked-for version is missing", {
  expect_identical(stockfish_path(version = "0.0.1", required = FALSE), NA_character_)
  expect_error(stockfish_path(version = "0.0.1"), class = "stockfishR_no_engine")
})
