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

as_plot_grob <- function(plot) {
  if (inherits(plot, "patchwork")) {
    return(patchworkGrob(plot))
  } else if (inherits(plot, "gtable")) {
    return(plot)
  }
  return(ggplotGrob(plot))
}

# Height (in inches, tikz scale) that fits the plot exactly at the given width.
# Returns NULL if the plot has no fixed aspect ratio.
natural_height <- function(plot, width, tex_export = cfg$tex_export) {
  if (inherits(plot, "combined_plot")) {
    panels <- natural_height(plot$panels, width, tex_export)
    return(if (is.null(panels)) NULL else panels + natural_height(plot$legend, width, tex_export))
  }
  tmp <- tempfile(fileext = if (tex_export) ".tex" else ".svg")
  scale <- if (tex_export) 1 else cfg$svg_scale
  max_height <- 100
  open_device(tmp, width, max_height, tex_export)
  on.exit({ dev.off(); unlink(tmp) })
  g <- as_plot_grob(plot)
  heights <- g$heights
  layout <- grid.layout(length(heights), length(g$widths), widths = g$widths, heights = heights,
                        respect = g$respect)
  grid.newpage()
  pushViewport(viewport(layout = layout))
  pushViewport(viewport(layout.pos.row = 1))
  top <- deviceLoc(unit(0, "npc"), unit(1, "npc"))$y
  popViewport()
  pushViewport(viewport(layout.pos.row = length(heights)))
  bottom <- deviceLoc(unit(0, "npc"), unit(0, "npc"))$y
  popViewport()
  height <- convertHeight(top - bottom, "in", valueOnly = TRUE) / scale
  if (height > 0.99 * max_height / scale) {
    # flexible height: use the fixed parts only (e.g. a legend), or NULL if there are none
    fixed <- sum(convertHeight(heights, "in", valueOnly = TRUE)) / scale
    return(if (inherits(plot, "gtable") && fixed > 0) fixed else NULL)
  }
  return(height)
}

# Writes the plot to <plot_folder>/<name>.svg or <tikz_folder>/<name>.tex (depending on
# cfg$tex_export). Returns the file name invisibly.
save_plot <- function(plot, name, width = "half", height = NULL, tex_export = cfg$tex_export) {
  width <- resolve_width(width)
  if (is.null(height)) {
    height <- natural_height(plot, width, tex_export)
    if (is.null(height)) {
      height <- width * cfg$default_aspect
    }
  }
  file <- output_file(name, tex_export)
  open_device(file, width, height, tex_export)
  on.exit(dev.off())
  if (inherits(plot, "gtable")) {
    grid.newpage()
    grid.draw(plot)
  } else {
    print(plot)
  }
  log_info("Created ", file, " (", round(width, 2), " x ", round(height, 2), " in)")
  invisible(file)
}
