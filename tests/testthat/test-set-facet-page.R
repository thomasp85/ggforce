facet_strip_labels <- function(plot) {
  grob <- ggplotGrob(plot)
  strips <- grob$grobs[startsWith(grob$layout$name, "strip-")]
  labels <- function(x) {
    if (inherits(x, "text")) {
      return(x$label)
    }
    unlist(lapply(c(x$grobs, x$children), labels), use.names = FALSE)
  }
  unlist(lapply(strips, labels), use.names = FALSE)
}

test_that("facet page selection leaves the original wrap plot unchanged", {
  withr::local_pdf(NULL)
  p <- ggplot(mtcars, aes(disp, hp)) + geom_point() +
    facet_wrap_paginate(~cyl, nrow = 1, ncol = 1)
  pages <- lapply(3:1, function(i) set_facet_page(p, i))

  expect_identical(p$facet$params$page, 1)
  expect_identical(vapply(pages, function(x) x$facet$params$page, numeric(1)), c(3, 2, 1))
  expect_identical(vapply(pages, function(x) facet_strip_labels(x)[[1]], character(1)),
                   c("8", "6", "4"))
  expect_identical(facet_strip_labels(p), "4")
})

test_that("facet page selection preserves grid settings and displayed panels", {
  withr::local_pdf(NULL)
  data <- expand.grid(group = letters[1:3], region = c("east", "west"))
  p <- ggplot(data, aes(group, region)) + geom_point()
  original <- p + facet_grid_paginate(group ~ region, nrow = 1, ncol = 1,
                                      byrow = FALSE, scales = "free")
  selected <- set_facet_page(original, 3L)
  explicit <- p + facet_grid_paginate(group ~ region, nrow = 1, ncol = 1,
                                      byrow = FALSE, scales = "free", page = 3L)
  expect_identical(original$facet$params$page, 1)
  expect_identical(selected$facet$params, explicit$facet$params)
  expect_identical(facet_strip_labels(selected), facet_strip_labels(explicit))
  expect_false(identical(facet_strip_labels(selected), facet_strip_labels(original)))
})

test_that("facet page selection requires pagination and a positive whole page", {
  p <- ggplot(mtcars) + geom_point(aes(disp, hp))
  expect_error(set_facet_page(NULL, 1), "ggplot")
  expect_error(set_facet_page(p + facet_wrap(~cyl), 1), "facet_wrap_paginate")
  expect_error(set_facet_page(p + facet_wrap_paginate(~cyl, ncol = 1), 1),
               "facet_wrap_paginate")

  paginated <- p + facet_wrap_paginate(~cyl, nrow = 1, ncol = 1)
  for (page in list(NA, Inf, c(1, 2), "2", 1.5, 0, -1)) {
    expect_error(set_facet_page(paginated, page), "positive whole number")
  }
})
