# Combining several plots into one figure (one panel per group of instances).
#
#   plotCombined(create_performance_profile, data, "quality",
#                groups = list("Set H" = "hg", "Set I" = "irregular", "Set R" = "regular"))
#   plotCombined(create_relative_running_time, data[-1], "time", relative_to = data[[1]],
#                groups = list(hg = "hg", irregular = "irregular", regular = "regular"))
#
# create_fn:  any create_* function (see lib/plot_wrappers.R); it is called with tags = <group>,
#             legend = F and the hide_*_title flags; further arguments (...) are passed through
# groups:     named list: label -> tag(s); default: one group per tag
# ncol:       number of columns (default: all groups in one row)
# titles:     show the group labels as panel titles
# legend:     add a common legend below the panels (legend_data: algorithms shown in the legend,
#             default: all algorithms of `data`)
# markers:    use marker shapes (only for create_fn that support them, e.g. performance profiles)
# line_style: see setup(line_style = ...) (only for create_fn that support it)
# inner_y_titles / inner_x_titles: show the axis titles also for panels that are not in the first
#             column / that have another panel below them
# Panels are aligned with patchwork, so no manual width correction is necessary.

create_combined <- function(create_fn, data, groups = NULL, ncol = NULL, titles = F, legend = T,
                            legend_data = NULL, legend_cols = NULL, inner_y_titles = F,
                            inner_x_titles = F, markers = cfg$markers, line_style = cfg$line_style,
                            latex_export = cfg$tex_export, ...) {
  supports_markers <- "markers" %in% names(formals(create_fn))
  markers <- markers && supports_markers
  supports_line_style <- "line_style" %in% names(formals(create_fn))
  marker_arg <- c(if (supports_markers) list(markers = markers),
                  if (supports_line_style) list(line_style = line_style))
  if (!supports_line_style) {
    line_style <- "solid"
  }
  if (is.null(groups)) {
    tags <- unique(unlist(lapply(data, function(d) unique(d$tag))))
    groups <- setNames(as.list(tags), tags)
  }
  if (is.null(ncol)) {
    ncol <- length(groups)
  }
  plots <- list()
  for (i in seq_along(groups)) {
    col <- (i - 1) %% ncol + 1
    plot <- do.call(create_fn, c(list(data, tags = groups[[i]], legend = F,
                                      hide_y_title = !inner_y_titles && col > 1,
                                      hide_x_title = !inner_x_titles && i + ncol <= length(groups),
                                      latex_export = latex_export), marker_arg, list(...)))
    if (titles) {
      plot <- plot + ggtitle(names(groups)[[i]])
    }
    plots[[i]] <- plot
  }
  panels <- wrap_plots(plots, ncol = ncol)
  if (!legend) {
    return(panels)
  }
  if (is.null(legend_data)) {
    legend_data <- data
  }
  # The legend is stacked below the panels when drawing (see combined_grob). Using a patchwork row
  # for the legend instead would lose the fixed aspect ratio, so the height could not be computed.
  legend <- create_legend(legend_data, legend_cols, latex_export = latex_export, markers = markers,
                          line_style = line_style)
  return(structure(list(panels = panels, legend = legend), class = "combined_plot"))
}

# gtable with the panels and the legend below them (measured on the current device). The panels
# and the legend height are kept as attributes for fitted_height (lib/output.R).
combined_grob <- function(x) {
  panels <- patchworkGrob(x$panels)
  legend <- plot_grob(x$legend)
  legend_height <- sum(convertHeight(legend$heights, "in", valueOnly = TRUE))
  g <- gtable::gtable(widths = unit(1, "null"), heights = unit.c(unit(1, "null"), unit(legend_height, "in")))
  g <- gtable::gtable_add_grob(g, panels, t = 1, l = 1, name = "panels")
  g <- gtable::gtable_add_grob(g, legend, t = 2, l = 1, name = "legend")
  attr(g, "panels") <- panels
  attr(g, "legend_height") <- legend_height
  return(g)
}

print.combined_plot <- function(x, ...) {
  grid.newpage()
  grid.draw(combined_grob(x))
  invisible(x)
}

plotCombined <- function(create_fn, data, name, width = "full", height = NULL, ...) {
  save_plot(create_combined(create_fn, data, ...), name, width = width, height = height)
}
