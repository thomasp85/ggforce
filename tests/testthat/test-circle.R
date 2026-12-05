test_that('geom_circle can draw circular legend keys', {
  circles <- data.frame(x = c(1, 2), y = 1, group = c('A', 'B'))
  plot <- ggplot(circles)
  mapping <- aes(x0 = x, y0 = y, r = 0.4, fill = group)

  key_names <- function(plot) {
    legend <- gtable::gtable_filter(ggplotGrob(plot), '^guide-box')
    grid::grid.ls(grid::grid.force(legend), print = FALSE)$name
  }

  expect_false(any(grepl('^GRID.circle', key_names(plot + geom_circle(mapping)))))
  circular_legend <- plot + geom_circle(mapping, key_glyph = draw_key_circle)
  expect_true(any(grepl('^GRID.circle', key_names(circular_legend))))
})

test_that('circular keys retain polygon key styling', {
  data <- list(colour = 'black', fill = 'grey', alpha = 0.3, linewidth = 0.8,
               linetype = 2)
  polygon <- draw_key_polygon(data, list(), c(6, 12))
  circle <- draw_key_circle(data, list(), c(6, 12))

  expect_s3_class(circle, 'circle')
  expect_identical(circle$gp, polygon$gp)
})
