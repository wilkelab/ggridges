context("geom_density_ridges")



test_that("density geoms scale a single ridge to one baseline interval", {
  d <- data.frame(x = seq(-1000, 1000, length.out = 100), y = "a")
  p <- ggplot(d, aes(x, y))
  layers <- list(
    geom_density_ridges(scale = 1),
    geom_density_ridges_gradient(scale = 1),
    geom_density_ridges(aes(height = after_stat(density)), stat = "density", scale = 1)
  )

  for (layer in layers) {
    drawn <- suppressMessages(layer_data(p + layer))
    expect_equal(max(drawn$ymax - drawn$ymin), 1)
  }
})

# Visual tests ------------------------------------------------------------

test_that("geom_density_ridges draws correctly", {
  p <- ggplot(iris, aes(x = Sepal.Length, y = Species)) + geom_density_ridges()
  expect_doppelganger("geom_density_ridges basic", p)

  p <- ggplot(iris, aes(x = Sepal.Length, y = Species)) + geom_density_ridges(rel_min_height = 0.005)
  expect_doppelganger("geom_density_ridges no trailing lines", p)

  p <- ggplot(iris, aes(x = Sepal.Length, y = Species)) + geom_density_ridges(scale = 3)
  expect_doppelganger("geom_density_ridges scale=3", p)

  p <- ggplot(iris, aes(x = Sepal.Length, y = Species)) + geom_density_ridges2()
  expect_doppelganger("geom_density_ridges2 solid polygons", p)
})
