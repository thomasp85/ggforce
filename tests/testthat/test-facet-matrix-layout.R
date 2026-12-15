matrix_strip_labels <- function(table, side) {
  indices <- grep(paste0('^strip-', side), table$layout$name)
  unname(vapply(table$grobs[indices], function(strip) {
    text <- grid::getGrob(strip$grobs[[1]], 'strip.text', grep = TRUE)
    text$children[[1]]$label
  }, character(1)))
}

test_that("triangular facet matrices omit empty outer rows and columns", {
  local_pdf_device()
  plot <- ggplot(iris, aes(.panel_x, .panel_y)) + geom_point()
  columns <- c('Sepal.Length', 'Sepal.Width', 'Petal.Length')

  for (upper in c(FALSE, TRUE)) {
    for (flip in c(FALSE, TRUE)) {
      matrix <- plot + facet_matrix(
        vars(Sepal.Length, Sepal.Width, Petal.Length),
        layer.diag = FALSE,
        layer.lower = if (upper) FALSE else NULL,
        layer.upper = if (upper) NULL else FALSE,
        flip.rows = flip
      )
      expected_rows <- columns[if (upper) 1:2 else 2:3]
      expected_cols <- columns[if (upper) 2:3 else 1:2]
      if (flip) expected_rows <- rev(expected_rows)

      built <- ggplot_build(matrix)
      layout <- built$layout$layout
      expect_equal(layout$ROW, rep(1:2, each = 2))
      expect_equal(layout$COL, rep(1:2, times = 2))
      expect_equal(layout$PANEL, factor(1:4))
      expect_equal(unique(layout$row_data), expected_rows)
      expect_equal(unique(layout$col_data), expected_cols)
      expect_equal(names(built$layout$panel_scales_x)[layout$SCALE_X],
                   layout$col_data)
      expect_equal(names(built$layout$panel_scales_y)[layout$SCALE_Y],
                   layout$row_data)
      panels_with_data <- unique(as.integer(built$data[[1]]$PANEL))
      expect_equal(layout$panel_pos[panels_with_data],
                   rep(if (upper) 'upper' else 'lower', 3))

      table <- ggplotGrob(matrix)
      expect_length(grep('^panel-', table$layout$name), 4)
      expect_equal(matrix_strip_labels(table, 't'), expected_cols)
      expect_equal(matrix_strip_labels(table, 'r'), expected_rows)
      visible <- table$layout$name[!vapply(table$grobs, inherits, logical(1), 'zeroGrob')]
      expect_length(grep('^axis-b-', visible), 2)
      expect_length(grep('^axis-l-', visible), 2)
    }
  }
})

test_that("trimmed matrices retain alternating axes and switched strips", {
  local_pdf_device()
  plot <- ggplot(iris, aes(.panel_x, .panel_y)) + geom_point() +
    facet_matrix(vars(Sepal.Length, Sepal.Width, Petal.Length),
                 layer.lower = TRUE, layer.diag = FALSE, layer.upper = FALSE,
                 alternate.axes = TRUE, switch = 'both')
  built <- ggplot_build(plot)
  layout <- built$layout$layout
  x_scales <- built$layout$panel_scales_x[unique(layout$SCALE_X)]
  y_scales <- built$layout$panel_scales_y[unique(layout$SCALE_Y)]
  expect_equal(vapply(x_scales, function(scale) scale$position, character(1)),
               c(Sepal.Length = 'bottom', Sepal.Width = 'top'))
  expect_equal(vapply(y_scales, function(scale) scale$position, character(1)),
               c(Sepal.Width = 'right', Petal.Length = 'left'))
  table <- ggplotGrob(plot)
  expect_equal(matrix_strip_labels(table, 'b'), names(x_scales))
  expect_equal(matrix_strip_labels(table, 'l'), names(y_scales))
})

test_that("ordinary facet matrices retain every row and column", {
  local_pdf_device()
  plot <- ggplot(iris, aes(.panel_x, .panel_y)) + geom_point()
  selected <- vars(Sepal.Length, Sepal.Width, Petal.Length)
  expect_length(grep('^panel-', ggplotGrob(plot + facet_matrix(selected))$layout$name), 9)
  no_diagonal <- plot + facet_matrix(selected, layer.diag = FALSE)
  expect_length(grep('^panel-', ggplotGrob(no_diagonal)$layout$name), 9)
})
