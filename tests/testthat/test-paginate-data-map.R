test_that("pagination maps every facet to its page", {
  data <- expand.grid(group = factor(letters[1:3]), region = c("east", "west"))
  p <- ggplot(data, aes(group, region)) + geom_point()

  wrap <- p + facet_wrap_paginate(~group, nrow = 1, ncol = 2, page = 2)
  expect_equal(paginate_data_map(wrap), data.frame(
    page = c(1, 1, 2), group = factor(letters[1:3])
  ))
  expect_equal(n_pages(wrap), 2)

  grid <- p + facet_grid_paginate(group ~ region, nrow = 2, ncol = 1)
  expected <- data.frame(page = c(1, 2, 1, 2, 3, 4), data[c(1, 4, 2, 5, 3, 6), ])
  rownames(expected) <- NULL
  expect_equal(paginate_data_map(grid), expected)
  expect_equal(n_pages(grid), 4)

  by_col <- p + facet_grid_paginate(group ~ region, nrow = 2, ncol = 1, byrow = FALSE)
  expected$page <- c(1, 3, 1, 3, 2, 4)
  expect_equal(paginate_data_map(by_col), expected)

  expect_null(paginate_data_map(p + facet_wrap(~group)))
  expect_null(paginate_data_map(p + facet_wrap_paginate(~group, ncol = 2)))
  expect_error(paginate_data_map(1), "must be a .*ggplot")
})

test_that("page numbers do not replace facet values named page", {
  withr::local_pdf(NULL)
  data <- data.frame(page = c("a", "b"), x = 1:2)
  p <- ggplot(data, aes(x, x)) + geom_point()
  expected <- data.frame(page.1 = 1:2, page = c("a", "b"))

  wrap <- p + facet_wrap_paginate(~page, nrow = 1, ncol = 1, page = 2)
  grid <- p + facet_grid_paginate(page ~ ., nrow = 1, ncol = 1, page = 2)

  expect_equal(paginate_data_map(wrap), expected)
  expect_equal(paginate_data_map(grid), expected)
  expect_equal(n_pages(wrap), 2)
  layout <- ggplot_build(wrap)$layout$layout
  expect_identical(layout$page, c("a", "b"))
  expect_equal(layout$page.1, 1:2)
  expect_s3_class(ggplotGrob(wrap), "gtable")
  expect_s3_class(ggplotGrob(grid), "gtable")
  expect_null(n_pages(p + facet_wrap(~page)))
})
