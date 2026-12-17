test_that('Delaunay caps filter whole triangles', {
  skip_if_not_installed('deldir')
  sites <- data.frame(x = c(0, 1, 0, 1, 4), y = c(0, 0, 1, 1.1, 1))
  p <- ggplot(sites, aes(x, y))

  tiles <- layer_data(p + geom_delaunay_tile())
  expect_length(unique(tiles$group), 3)
  expect_length(unique(layer_data(p + geom_delaunay_tile(max.length = 1.5))$group), 2)
  expect_equal(nrow(layer_data(p + geom_delaunay_tile(max.area = 0.51))), 3)
  normalized <- layer_data(p + geom_delaunay_tile(max.area = 0.12, normalize = TRUE))
  expect_equal(sort(normalized$x), c(0, 0, 1))
  expect_equal(sort(normalized$y), c(0, 0, 1), tolerance = 1e-6)
  expect_equal(nrow(layer_data(p + geom_delaunay_tile(max.length = 1.1, max.area = 0.6))), 0)

  segments <- layer_data(p + geom_delaunay_segment(max.length = 1.5))
  expect_equal(nrow(segments), 5)
  expect_equal(nrow(layer_data(p + geom_delaunay_segment(max.length = 1.1))), 0)
})

test_that('Voronoi segment caps clip edges around their generating sites', {
  skip_if_not_installed('deldir')
  sites <- data.frame(x = c(0, 1, 0, 1, 4), y = c(0, 0, 1, 1.1, 1))
  p <- ggplot(sites, aes(x, y))
  nearest_site <- function(x, y) {
    vapply(seq_along(x), function(i) {
      min(sqrt((x[i] - sites$x)^2 + (y[i] - sites$y)^2))
    }, numeric(1))
  }

  uncapped <- layer_data(p + geom_voronoi_segment())
  capped <- layer_data(p + geom_voronoi_segment(max.radius = 0.6))
  expect_true(any(nearest_site(uncapped$x, uncapped$y) > 0.6))
  expect_gt(nrow(capped), 0)
  expect_true(all(nearest_site(capped$x, capped$y) <= 0.6 + 1e-7))
  expect_true(all(nearest_site(capped$xend, capped$yend) <= 0.6 + 1e-7))
  expect_equal(nrow(layer_data(p + geom_voronoi_segment(max.radius = 0))), 0)
})

test_that('Voronoi segment clipping preserves direction', {
  segments <- data.frame(
    x = c(-2, 2), y = c(0, 0), xend = c(2, -2), yend = c(0, 0), group = c(1L, 1L)
  )
  sites <- data.frame(x = 0, y = 0)
  clipped <- ggforce:::clip_voronoi_segments(segments, sites, 1)
  expect_equal(clipped$x, c(-1, 1), tolerance = 1e-7)
  expect_equal(clipped$xend, c(1, -1), tolerance = 1e-7)
})

test_that('segment caps retain site aesthetics after removing duplicates', {
  skip_if_not_installed('deldir')
  sites <- data.frame(
    x = c(0, 1, 0, 1, 4), y = c(0, 0, 1, 1.1, 1),
    site = c('red', 'orange', 'yellow', 'blue', 'purple')
  )
  duplicates <- rbind(sites[1:2, ], transform(sites[2, ], site = 'black'), sites[3:5, ])
  plot_sites <- function(data) {
    ggplot(data, aes(x, y, colour = site, group = -1L)) + scale_colour_identity()
  }
  p <- plot_sites(sites)
  p_dup <- plot_sites(duplicates)
  columns <- c('x', 'y', 'xend', 'yend', 'colour')

  for (layer in list(geom_delaunay_segment(max.length = 1.5),
                     geom_voronoi_segment(max.radius = 0.6))) {
    expected <- layer_data(p + layer)
    expect_warning(actual <- layer_data(p_dup + layer), 'dropping duplicated points')
    expect_equal(actual[, columns], expected[, columns])
  }
})
