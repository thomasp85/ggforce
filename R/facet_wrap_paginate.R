#' Split facet_wrap over multiple plots
#'
#' This extension to [ggplot2::facet_wrap()] will allow you to split
#' a facetted plot over multiple pages. You define a number of rows and columns
#' per page as well as the page number to plot, and the function will
#' automatically only plot the correct panels. Usually this will be put in a
#' loop to render all pages one by one.
#'
#' @inheritParams ggplot2::facet_wrap
#' @param nrow,ncol Number of rows and columns
#' @param page The page to draw
#'
#' @note If either `ncol` or `nrow` is `NULL` this function will
#' fall back to the standard `facet_wrap` functionality.
#'
#' @family ggforce facets
#' @seealso [n_pages()] to compute the total number of pages in a paginated
#' faceted plot, and [paginate_data_map()] to look up individual pages.
#'
#' @export
#' @importFrom utils packageVersion
#'
#' @examples
#' ggplot(diamonds) +
#'     geom_point(aes(carat, price), alpha = 0.1) +
#'     facet_wrap_paginate(~ cut:clarity, ncol = 3, nrow = 3, page = 4)
#'
facet_wrap_paginate <- function(facets, nrow = NULL, ncol = NULL,
                                scales = 'fixed', shrink = TRUE,
                                labeller = 'label_value', as.table = TRUE,
                                switch = deprecated(), drop = TRUE, dir = 'h',
                                strip.position = 'top', page = 1) {
  # Work around non-lifecycle deprecation
  if (!lifecycle::is_present(switch) && packageVersion('ggplot2') <= '3.3.6') {
    switch <- NULL
  }
  real_dir <- 'h'
  if (identical(dir, 'v')) {
    tmp <- ncol
    ncol <- nrow
    nrow <- tmp
    real_dir <- 'v'
    dir <- 'h'
  }
  facet <- facet_wrap(facets,
    nrow = nrow, ncol = ncol, scales = scales,
    shrink = shrink, labeller = labeller, as.table = as.table,
    switch = switch, drop = drop, dir = dir,
    strip.position = strip.position
  )
  if (is.null(nrow) || is.null(ncol)) {
    facet
  } else {
    ggproto(NULL, FacetWrapPaginate,
      shrink = shrink,
      params = c(facet$params, list(page = page, real_dir = real_dir))
    )
  }
}

#' @rdname ggforce-extensions
#' @format NULL
#' @usage NULL
#' @importFrom gtable gtable_add_rows gtable_add_cols
#' @export
FacetWrapPaginate <- ggproto('FacetWrapPaginate', FacetWrap,
  setup_params = function(data, params) {
    modify_list(
      params,
      list(
        max_rows = params$nrow,
        max_cols = params$ncol,
        nrow = NULL
      )
    )
  },
  compute_layout = function(data, params) {
    layout <- FacetWrap$compute_layout(data, params)
    set_facet_pages(layout, ceiling(layout$ROW / params$max_rows))
  },
  draw_panels = function(panels, layout, x_scales, y_scales, ranges, coord, data,
                         theme, params) {
    include <- which(layout[[facet_page_column(layout)]] == params$page)
    panels <- panels[include]
    ranges <- ranges[include]
    layout <- layout[include, , drop = FALSE]
    layout$ROW <- layout$ROW - min(layout$ROW) + 1
    x_scale_ind <- unique0(layout$SCALE_X)
    x_scales <- x_scales[x_scale_ind]
    layout$SCALE_X <- match(layout$SCALE_X, x_scale_ind)
    y_scale_ind <- unique0(layout$SCALE_Y)
    y_scales <- y_scales[y_scale_ind]
    layout$SCALE_Y <- match(layout$SCALE_Y, y_scale_ind)
    if (identical(params$real_dir, "v")) {
      layout[c("ROW", "COL")] <- layout[c("COL", "ROW")]
      params[c('max_cols', 'max_rows')] <- params[c('max_rows', 'max_cols')]
    }
    table <- FacetWrap$draw_panels(panels, layout, x_scales, y_scales, ranges,
                                   coord, data, theme, params)
    if (max(layout$ROW) != params$max_rows) {
      spacing <- theme$panel.spacing.y %||% theme$panel.spacing
      missing_rows <- params$max_rows - max(layout$ROW)
      strip_rows <- unique0(table$layout$t[grepl('strip', table$layout$name) & table$layout$l %in% panel_cols(table)$l])
      if (length(strip_rows) != 0)
          strip_rows <- strip_rows[as.numeric(table$heights[strip_rows]) != 0]
      axis_b_rows <- unique0(table$layout$t[grepl('axis-b', table$layout$name)])
      axis_b_rows <- axis_b_rows[as.numeric(table$heights[axis_b_rows]) != 0]
      axis_t_rows <- unique0(table$layout$t[grepl('axis-t', table$layout$name)])
      axis_t_rows <- axis_t_rows[as.numeric(table$heights[axis_t_rows]) != 0]
      table <- gtable_add_rows(table, unit(missing_rows, 'null'))
      table <- gtable_add_rows(table, spacing * missing_rows)
      if (length(strip_rows) != 0) {
        table <- gtable_add_rows(table, min(table$heights[strip_rows]) * missing_rows)
      }
      if (params$free$x) {
        if (length(axis_b_rows) != 0) {
          table <- gtable_add_rows(table, min(table$heights[axis_b_rows]) * missing_rows)
        }
        if (length(axis_t_rows) != 0) {
          table <- gtable_add_rows(table, min(table$heights[axis_t_rows]) * missing_rows)
        }
      }
    }
    if (max(layout$COL) != params$max_cols) {
      spacing <- theme$panel.spacing.x %||% theme$panel.spacing
      missing_cols <- params$max_cols - max(layout$COL)
      strip_cols <- unique0(table$layout$t[grepl('strip', table$layout$name) & table$layout$t %in% panel_rows(table)$t])
      if (length(strip_cols) != 0)
          strip_cols <- strip_cols[as.numeric(table$widths[strip_cols]) != 0]
      axis_l_cols <- unique0(table$layout$l[grepl('axis-l', table$layout$name)])
      axis_l_cols <- axis_l_cols[as.numeric(table$widths[axis_l_cols]) != 0]
      axis_r_cols <- unique0(table$layout$l[grepl('axis-r', table$layout$name)])
      axis_r_cols <- axis_r_cols[as.numeric(table$widths[axis_r_cols]) != 0]
      table <- gtable_add_cols(table, unit(missing_cols, 'null'))
      table <- gtable_add_cols(table, spacing * missing_cols)
      if (length(strip_cols) != 0) {
        table <- gtable_add_cols(table, min(table$widths[strip_cols]) * missing_cols)
      }
      if (params$free$y) {
        if (length(axis_l_cols) != 0) {
          table <- gtable_add_cols(table, min(table$widths[axis_l_cols]) * missing_cols)
        }
        if (length(axis_r_cols) != 0) {
          table <- gtable_add_cols(table, min(table$widths[axis_r_cols]) * missing_cols)
        }
      }
    }
    table
  }
)

#' Determine the number of pages in a paginated facet plot
#'
#' This is a simple helper that returns the number of pages it takes to plot all
#' panels when using [facet_wrap_paginate()] and
#' [facet_grid_paginate()]. It partially builds the plot so depending
#' on the complexity of your plot it might take some time to calculate...
#'
#' @param plot A ggplot object using either facet_wrap_paginate or
#' facet_grid_paginate
#'
#' @return The total number of pages, or NULL if the plot is not paginated.
#' @seealso [paginate_data_map()] to look up the page for each facet.
#'
#' @export
#'
#' @examples
#' p <- ggplot(diamonds) +
#'   geom_point(aes(carat, price), alpha = 0.1) +
#'   facet_wrap_paginate(~ cut:clarity, ncol = 3, nrow = 3, page = 1)
#' n_pages(p)
n_pages <- function(plot) {
  map <- paginate_data_map(plot)
  if (!is.null(map)) {
    max(map[[1L]])
  }
}

#' Look up the page for each facet in a paginated plot
#'
#' The returned mapping covers all panels, regardless of the page selected
#' when the facet was created. The function builds the plot to compute the
#' layout.
#'
#' @inheritParams n_pages
#' @return A data frame with one row per panel. The first column is the page
#'   number, followed by the faceting variables. If a variable is named
#'   `page`, the page-number column has a unique suffix such as `page.1`.
#'   Returns `NULL` if the plot is not paginated.
#' @seealso [n_pages()] to count the pages.
#' @export
#'
#' @examples
#' p <- ggplot(mtcars, aes(disp, hp)) +
#'   geom_point() +
#'   facet_wrap_paginate(~cyl, nrow = 1, ncol = 2)
#' paginate_data_map(p)
paginate_data_map <- function(plot) {
  if (!inherits(plot, 'ggplot')) {
    cli::cli_abort("{.arg plot} must be a {.cls ggplot} object.")
  }
  if (!inherits(plot$facet, c('FacetWrapPaginate', 'FacetGridPaginate'))) {
    return(NULL)
  }
  layout <- ggplot_build(plot)$layout$layout
  map <- layout[c(facet_page_column(layout), plot$facet$vars())]
  rownames(map) <- NULL
  map
}

set_facet_pages <- function(layout, page) {
  column <- utils::tail(make.unique(c(names(layout), 'page')), 1L)
  layout[[column]] <- page
  attr(layout, 'ggforce_page_column') <- column
  layout
}

facet_page_column <- function(layout) {
  attr(layout, 'ggforce_page_column', exact = TRUE)
}
