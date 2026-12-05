test_that("titles stay centered over incomplete pages", {
  local_pdf_device()
  data <- data.frame(x = rep(1:2, 5), group = rep(letters[1:5], each = 2))
  plot <- ggplot(data, aes(x, x)) +
    geom_point() +
    labs(title = "Title", subtitle = "Subtitle") +
    theme(
      plot.title = element_text(hjust = 0.5),
      plot.subtitle = element_text(hjust = 0.5)
    )

  title_centers <- function(page) {
    table <- ggplotGrob(
      plot + facet_wrap_paginate(~group, nrow = 1, ncol = 3, page = page)
    )
    grid::pushViewport(grid::viewport(layout = grid::grid.layout(
      nrow(table), ncol(table), widths = table$widths, heights = table$heights,
      respect = table$respect
    )))
    on.exit(grid::popViewport())

    vapply(c("title", "subtitle"), function(name) {
      position <- table$layout[table$layout$name == name, ]
      grid::pushViewport(grid::viewport(
        layout.pos.row = position$t:position$b,
        layout.pos.col = position$l:position$r
      ))
      on.exit(grid::popViewport())
      grid::deviceLoc(unit(0.5, "npc"), unit(0.5, "npc"), valueOnly = TRUE)$x
    }, numeric(1))
  }

  expect_equal(title_centers(2), title_centers(1))
})
