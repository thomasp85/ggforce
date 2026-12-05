#' Select a page of a paginated facet plot
#'
#' Change the displayed page of a plot that uses [facet_wrap_paginate()] or
#' [facet_grid_paginate()]. The original plot and its facet settings are
#' preserved, so the same plot can be used to produce multiple pages.
#'
#' @param plot A ggplot object with paginated facets.
#' @param page The positive whole page number to draw. Use [n_pages()] to find
#'   how many pages the plot contains.
#' @return A ggplot object with the requested page selected.
#' @export
#'
#' @examples
#' p <- ggplot(mtcars, aes(disp, hp)) +
#'   geom_point() +
#'   facet_wrap_paginate(~cyl, nrow = 1, ncol = 2)
#'
#' second_page <- set_facet_page(p, 2)
#' pages <- lapply(seq_len(n_pages(p)), function(i) set_facet_page(p, i))
set_facet_page <- function(plot, page) {
  if (!inherits(plot, 'ggplot')) {
    cli::cli_abort("{.arg plot} must be a {.cls ggplot} object.")
  }
  facet <- plot$facet
  if (!inherits(facet, c('FacetWrapPaginate', 'FacetGridPaginate'))) {
    cli::cli_abort("{.arg plot} must use facet_wrap_paginate() or facet_grid_paginate().")
  }
  if (!rlang::is_integerish(page, n = 1L, finite = TRUE) || page < 1) {
    cli::cli_abort("{.arg page} must be a positive whole number.")
  }

  params <- facet$params
  params$page <- page
  plot$facet <- ggproto(NULL, facet, params = params)
  plot
}
