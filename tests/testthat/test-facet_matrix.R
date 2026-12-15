test_that("facet_matrix places the axes on the requested sides", {
  p <- ggplot(iris, aes(.panel_x, .panel_y)) +
    geom_point() +
    facet_matrix(vars(Sepal.Length, Species), switch = "y")

  drawn_parts <- function(plot) {
    g <- ggplotGrob(plot)
    g$layout$name[!vapply(g$grobs, inherits, logical(1), "zeroGrob")]
  }

  right_top <- p +
    scale_x_continuous(position = "top") +
    scale_y_continuous(position = "right")
  parts <- drawn_parts(right_top)
  expect_true(any(grepl("^axis-r", parts)))
  expect_true(any(grepl("^axis-t", parts)))
  expect_true(any(grepl("^strip-l", parts)))
  expect_false(any(grepl("^axis-l|^axis-b", parts)))

  default <- drawn_parts(p)
  expect_true(any(grepl("^axis-l", default)))
  expect_true(any(grepl("^axis-b", default)))
})

test_that("facet_matrix keeps alternating sides when requested", {
  p <- ggplot(iris, aes(.panel_x, .panel_y)) +
    geom_point() +
    facet_matrix(vars(Sepal.Length, Species), alternate.axes = TRUE) +
    scale_x_continuous(position = "top") +
    scale_y_continuous(position = "right")
  g <- ggplotGrob(p)
  axes <- g$layout$name[!vapply(g$grobs, inherits, logical(1), "zeroGrob")]
  expect_true(all(vapply(c("b", "t", "l", "r"), function(side) {
    any(startsWith(axes, paste0("axis-", side)))
  }, logical(1))))
})

test_that("facet_matrix leaves a cached custom scale position intact", {
  cached <- ggplot2::scale_x_continuous()
  scale_x_continuous <- function(...) cached

  p <- ggplot(iris, aes(.panel_x, .panel_y)) +
    geom_point() +
    facet_matrix(rows = vars(Sepal.Length), cols = vars(Petal.Length)) +
    ggplot2::scale_x_continuous(position = "top")
  built <- ggplot_build(p)

  expect_identical(built$layout$panel_scales_x[[1]]$position, "top")
  expect_identical(cached$position, "bottom")
})
