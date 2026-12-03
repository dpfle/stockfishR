test_that("sf_example() lists the bundled games", {
  games <- sf_example()
  expect_type(games, "character")
  expect_true(all(grepl("\\.pgn$", games)))
  expect_true(all(c("nakamura-carlsen-2016.pgn", "double-bongcloud.pgn", "opera-game.pgn") %in% games))
})

test_that("sf_example() returns a path, with or without the extension", {
  path <- sf_example("opera-game")
  expect_true(file.exists(path))
  expect_identical(path, sf_example("opera-game.pgn"))
})

test_that("sf_example() errors on an unknown name", {
  expect_error(sf_example("no-such-game"), class = "stockfishR_bad_argument")
  expect_error(sf_example(1), class = "stockfishR_bad_argument")
})
