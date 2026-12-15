# Writing plots to files (tikz or svg) with consistent sizes.
#
#   save_plot(plot, "name")                       # half text width, height computed automatically
#   save_plot(plot, "name", width = "full")       # full text width
#   save_plot(plot, "name", width = 3.2, height = 2.4)   # explicit size in inches
#
# Widths: "full" (cfg$text_width), "half" (cfg$column_width or half the text width), "third",
# or a number (inches). If no height is given, it is computed from the plot: all plots created
# with create_theme have a fixed aspect ratio, so the height that fits the plot exactly (without
# white space) can be determined by resolving the layout on the output device.
# Sizes are given for the tikz output; svg output is scaled by cfg$svg_scale.

resolve_width <- function(width) {
  if (is.numeric(width)) {
    return(width)
  }
  half <- if (is.null(cfg$column_width)) cfg$text_width / 2 else cfg$column_width
  return(switch(width,
                full = cfg$text_width,
                half = half,
                third = cfg$text_width / 3,
                stop("unknown width: ", width)))
}

output_file <- function(name, tex_export = cfg$tex_export) {
  folder <- if (tex_export) cfg$tikz_folder else cfg$plot_folder
  file <- file.path(sub("/+$", "", folder), paste0(name, if (tex_export) ".tex" else ".svg"))
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  return(file)
}

open_device <- function(file, width, height, tex_export = cfg$tex_export) {
  if (tex_export) {
    tikz(file, width = width, height = height, pointsize = cfg$pointsize)
  } else {
    svg(file, width = width * cfg$svg_scale, height = height * cfg$svg_scale)
  }
}

# Grob of a ggplot, patchwork, combined_plot (see lib/combined.R), legend_plot (see create_legend)
# or gtable. Text sizes are measured on the current device.
plot_grob <- function(plot) {
  if (inherits(plot, "legend_plot")) {
    return(extract_legend(plot$plot))
  } else if (inherits(plot, "combined_plot")) {
    return(combined_grob(plot))
  } else if (inherits(plot, "patchwork")) {
    return(patchworkGrob(plot))
  } else if (inherits(plot, "gtable")) {
    return(plot)
  }
  return(ggplotGrob(plot))
}

# Height (in device inches) that fits the grob exactly, measured on the current device (which
# has the target width and the height max_height). Returns NULL if the grob has no fixed aspect
# ratio. fixed_parts: then use the height of the fixed parts instead (e.g. for a legend).
fitted_height <- function(g, max_height, fixed_parts = FALSE) {
  panels <- attr(g, "panels")
  if (!is.null(panels)) {
    # combined plot: the panels keep their aspect ratio, the legend has a fixed height
    height <- fitted_height(panels, max_height)
    return(if (is.null(height)) NULL else height + attr(g, "legend_height"))
  }
  layout <- grid.layout(length(g$heights), length(g$widths), widths = g$widths, heights = g$heights,
                        respect = g$respect)
  grid.newpage()
  pushViewport(viewport(layout = layout))
  pushViewport(viewport(layout.pos.row = 1))
  top <- deviceLoc(unit(0, "npc"), unit(1, "npc"))$y
  popViewport()
  pushViewport(viewport(layout.pos.row = length(g$heights)))
  bottom <- deviceLoc(unit(0, "npc"), unit(0, "npc"))$y
  popViewport(2)
  height <- convertHeight(top - bottom, "in", valueOnly = TRUE)
  if (height > 0.99 * max_height) {
    fixed <- sum(convertHeight(g$heights, "in", valueOnly = TRUE))
    return(if (fixed_parts && fixed > 0) fixed else NULL)
  }
  return(height)
}

print.legend_plot <- function(x, ...) {
  grid.newpage()
  grid.draw(plot_grob(x))
  invisible(x)
}

# Writes the plot to <plot_folder>/<name>.svg or <tikz_folder>/<name>.tex (depending on
# cfg$tex_export). Returns the file name invisibly.
save_plot <- function(plot, name, width = "half", height = NULL, tex_export = cfg$tex_export) {
  width <- resolve_width(width)
  grob <- NULL
  if (is.null(height)) {
    # the grob is built once on a device of the output type and measured there; it is reused for
    # drawing (same device type and width)
    scale <- if (tex_export) 1 else cfg$svg_scale
    max_height <- 100
    tmp <- tempfile(fileext = if (tex_export) ".tex" else ".svg")
    open_device(tmp, width, max_height, tex_export)
    grob <- plot_grob(plot)
    height <- fitted_height(grob, max_height * scale, fixed_parts = inherits(plot, c("gtable", "legend_plot")))
    dev.off()
    unlink(tmp)
    height <- if (is.null(height)) width * cfg$default_aspect else height / scale
  }
  file <- output_file(name, tex_export)
  open_device(file, width, height, tex_export)
  on.exit(dev.off())
  if (is.null(grob)) {
    grob <- plot_grob(plot)
  }
  grid.newpage()
  grid.draw(grob)
  log_info("Created ", file, " (", round(width, 2), " x ", round(height, 2), " in)")
  invisible(file)
}
