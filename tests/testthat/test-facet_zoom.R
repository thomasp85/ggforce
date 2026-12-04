test_that('a date zoom can use different breaks and labels from the context', {
  withr::local_pdf(NULL)
  day <- seq(as.Date('2024-01-01'), as.Date('2024-12-31'), by = 'day')
  plot <- ggplot(data.frame(day = day, value = seq_along(day)), aes(day, value)) +
    geom_point() +
    scale_x_date(date_breaks = '1 month', date_labels = '%Y-%m')
  zoom_range <- as.Date(c('2024-06-01', '2024-06-20'))
  zoom_breaks <- as.Date(c('2024-06-05', '2024-06-12', '2024-06-19'))

  baseline <- ggplot_build(plot + facet_zoom(xlim = zoom_range))
  zoom_plot <- plot +
    facet_zoom(
      xlim = zoom_range,
      zoom.x.breaks = zoom_breaks,
      zoom.x.labels = function(day) format(day, '%m-%d')
    )
  zoom <- ggplot_build(zoom_plot)

  expect_identical(zoom$layout$panel_params[[1]]$x$get_labels(),
                   baseline$layout$panel_params[[1]]$x$get_labels())
  expect_identical(zoom$layout$panel_params[[2]]$x$get_labels(),
                   c('06-05', '06-12', '06-19'))
  expect_no_error(ggplotGrob(zoom_plot))
})

test_that('split and combined zoom panels share overrides only on zoomed axes', {
  plot <- ggplot(data.frame(value = 1:10), aes(value, value)) +
    geom_point() +
    scale_x_continuous(labels = function(x) paste('context', x)) +
    facet_zoom(
      xlim = c(2, 6), ylim = c(4, 8), split = TRUE,
      zoom.x.labels = NULL,
      zoom.y.breaks = ~ c(5, 7), zoom.y.labels = ~ paste('zoom', .x)
    )
  built <- ggplot_build(plot)
  panels <- built$layout$panel_params

  expect_identical(panels[[1]]$x$get_labels(), panels[[3]]$x$get_labels())
  expect_null(panels[[2]]$x$get_labels())
  expect_null(panels[[4]]$x$get_labels())
  expect_identical(panels[[1]]$y$get_labels(), panels[[2]]$y$get_labels())
  expect_identical(panels[[3]]$y$get_labels(), c('zoom 5', 'zoom 7'))
  expect_identical(panels[[4]]$y$get_labels(), c('zoom 5', 'zoom 7'))
})

test_that('stacked panels reserve space for the zoomed y-axis labels', {
  withr::local_pdf(NULL)
  plot <- ggplot(data.frame(value = 1:10), aes(value, value)) +
    geom_point() +
    facet_zoom(
      xlim = c(2, 6), ylim = c(4, 8), horizontal = FALSE,
      zoom.y.labels = function(y) paste('A longer label on the zoomed axis', y)
    )
  table <- ggplotGrob(plot)
  axis <- which(table$layout$name == 'axis-l-4')
  label_width <- grid::grobWidth(table$grobs[[axis]])
  column_width <- table$widths[table$layout$l[axis]]

  expect_gte(grid::convertWidth(column_width - label_width, 'mm', valueOnly = TRUE),
             -1e-6)
})

test_that('inherited breaks still use the scale break count', {
  plot <- ggplot(data.frame(value = 1:10), aes(value, value)) + geom_point()
  reference <- ggplot_build(
    plot + scale_x_continuous(
      limits = c(3, 7), n.breaks = 3L, breaks = scales::breaks_extended()
    )
  )
  zoom_plot <- plot +
    scale_x_continuous(n.breaks = 3L, breaks = scales::breaks_extended()) +
    facet_zoom(xlim = c(3, 7), zoom.x.labels = function(x) paste('zoom', x))

  expect_no_warning(built <- ggplot_build(zoom_plot))
  expect_equal(built$layout$panel_params[[2]]$x$get_breaks(),
               reference$layout$panel_params[[1]]$x$get_breaks())
})
