test_that("shape keys round the polygon key without changing its styling", {
  data <- data.frame(
    fill = 'steelblue', colour = 'black', alpha = 0.5,
    linetype = 2, linewidth = 0.8
  )
  size <- c(10, 8)
  radius <- unit(1, 'mm')
  params <- list(radius = radius, linejoin = 'round')
  polygon <- ggplot2::draw_key_polygon(data, params, size)
  rounded <- GeomShape$draw_key(data, params, size)

  expect_s3_class(rounded, 'roundrect')
  expect_identical(rounded$r, grid::unit.pmin(radius, unit(0.5, 'snpc')))
  for (field in c('gp', 'width', 'height')) {
    expect_identical(rounded[[field]], polygon[[field]])
  }
  for (dimension in c('width', 'height')) {
    expect_identical(attr(rounded, dimension), attr(polygon, dimension))
  }

  proportional <- GeomShape$draw_key(data, list(radius = 0.2), size)
  expect_identical(proportional$r, unit(0.2, 'snpc'))
  expect_s3_class(GeomShape$draw_key(data, list(radius = 0), size), 'rect')
})

test_that("large corner radii stay within the legend key", {
  local_pdf_device()
  data <- data.frame(fill = 'grey', colour = NA, linewidth = 0, linetype = 1, alpha = 1)
  key <- GeomShape$draw_key(data, list(radius = unit(1, 'cm')), c(8, 6))
  grid::pushViewport(grid::viewport(
    width = unit(8, 'mm'), height = unit(6, 'mm')
  ))
  withr::defer(grid::popViewport())

  expect_equal(grid::convertWidth(key$r, 'mm', valueOnly = TRUE), 3)
})

test_that("shape legends honor rounded corners and explicit key glyphs", {
  local_pdf_device()
  triangle <- data.frame(x = c(0, 1, 0), y = c(0, 0, 1), group = 'shape')
  plot <- ggplot(triangle, aes(x, y, fill = group))
  legend <- function(plot) {
    grobs <- ggplotGrob(plot)$grobs
    names <- vapply(grobs, function(grob) grob$name, character(1))
    grobs[[match('guide-box', names)]]
  }
  has_rounded_key <- function(grob) {
    inherits(grob, 'roundrect') ||
      any(vapply(c(grob$children, grob$grobs), has_rounded_key, logical(1)))
  }

  rounded <- legend(plot + geom_shape(radius = unit(1, 'mm')))
  expect_true(has_rounded_key(rounded))
  expect_no_error(grid::grid.draw(rounded))

  expect_false(has_rounded_key(legend(plot + geom_shape())))
  custom <- legend(plot + geom_shape(
    radius = unit(1, 'mm'), key_glyph = ggplot2::draw_key_polygon
  ))
  expect_false(has_rounded_key(custom))
})
