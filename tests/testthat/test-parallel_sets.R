test_that("parallel-set layers use the same alignment", {
  sets <- gather_set_data(as.data.frame(Titanic), 1:4)
  for (horizontal in c(FALSE, TRUE)) {
    if (horizontal) {
      mapping <- aes(y = x, id = id, split = y, value = Freq)
      orientation <- "y"
      axis <- "y"
      stack <- "x"
    } else {
      mapping <- aes(x, id = id, split = y, value = Freq)
      orientation <- "x"
      axis <- "x"
      stack <- "y"
    }

    for (align in c("bottom", "middle", "top")) {
      plot <- ggplot(sets, mapping) +
        geom_parallel_sets(aes(fill = Sex), axis.width = 0.1,
                           align = align, orientation = orientation) +
        geom_parallel_sets_axes(axis.width = 0.1, align = align,
                                orientation = orientation) +
        geom_parallel_sets_labels(align = align, orientation = orientation)
      layers <- ggplot_build(plot)$data
      ribbons <- layers[[1]]
      bars <- layers[[2]]
      labels <- layers[[3]]

      axis_min <- paste0(axis, "min")
      axis_max <- paste0(axis, "max")
      stack_min <- paste0(stack, "min")
      stack_max <- paste0(stack, "max")
      axis_positions <- (bars[[axis_min]] + bars[[axis_max]]) / 2
      lower <- tapply(bars[[stack_min]], axis_positions, min)
      upper <- tapply(bars[[stack_max]], axis_positions, max)
      bounds <- switch(align, bottom = lower, middle = (lower + upper) / 2, top = upper)
      expect_equal(as.vector(bounds), rep(bounds[[1]], 4))

      # The labels should stay centered over the same segments as the bars.
      segments <- !duplicated(bars$group)
      expect_equal(labels[[stack]],
                   (bars[[stack_min]][segments] + bars[[stack_max]][segments]) / 2)

      # Use the outgoing edge of the first three axes and the incoming edge of
      # the final axis to verify that every ribbon stack meets its axis.
      edges <- c(1.05, 2.05, 3.05, 3.95)
      ribbon_ranges <- vapply(edges, function(edge) {
        end <- abs(ribbons[[axis]] - edge) < 1e-8
        range(ribbons[[stack]][end])
      }, numeric(2))
      expect_equal(ribbon_ranges, rbind(unname(lower), unname(upper)))
    }
  }
})

test_that("middle alignment uses the visible segments around missing splits", {
  data <- data.frame(
    x = c(1, 1, 2, 2, 3),
    split = factor(c("A", ".ggforce_missing", "B", "C", ".ggforce_missing")),
    value = c(2, 5, 3, 1, 20)
  )
  initial <- sankey_axis_data(data, sep = 0.05)
  axes <- sankey_axis_data(data, sep = 0.05, align = "middle")
  visible <- axes[axes$split != ".ggforce_missing", ]
  lower <- tapply(visible$ymin, visible$x, min)
  upper <- tapply(visible$ymax, visible$x, max)
  anchors <- as.vector(lower + upper)
  expect_equal(anchors, rep(anchors[[1]], 2))
  expect_identical(axes[axes$x == 3, ], initial[initial$x == 3, ])

  hidden <- data[data$split == ".ggforce_missing", ]
  expect_identical(
    sankey_axis_data(hidden, sep = 0.05, align = "middle"),
    sankey_axis_data(hidden, sep = 0.05)
  )
})
