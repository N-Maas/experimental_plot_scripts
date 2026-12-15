
axis_text_size <- function(latex_export = F,
                           small_size = F) {
  if ( small_size ) {
    return(6)
  } else if ( latex_export ) {
    return(8)
  } else {
    return(10)
  }
}

legend_text_size <- function(latex_export = F,
                             small_size = F) {
  if ( small_size ) {
    return(6)
  } else if ( latex_export ) {
    return(8)
  } else {
    return(10)
  }
}

axis_title_size <- function(latex_export = F,
                            small_size = F) {
  if ( small_size ) {
    return(6)
  } else if ( latex_export ) {
    return(8)
  } else {
    return(10)
  }
}

plot_text_size <- function(latex_export = F) {
  if ( latex_export ) {
    return(2)
  } else {
    return(4)
  }
}

plot_title_size <- function(latex_export = F) {
  if ( latex_export ) {
    return(10)
  } else {
    return(12)
  }
}

plot_point_size <- function(latex_export = F) {
  if ( latex_export ) {
    return(0.5)
  } else {
    return(1)
  }
}

plot_line_size <- function(latex_export = F) {
  if ( latex_export ) {
    return(0.5)
  } else {
    return(0.75)
  }
}


create_theme <- function(latex_export = F,
                         small_ticks = F,
                         small_size = F,
                         aspect_ratio = 2/(1+sqrt(5)),
                         legend_position = "bottom",
                         x_axis_text_angle = 0,
                         x_axis_text_hjust = 0.5,
                         panel_grid_size = 0.25) {
  return(theme(aspect.ratio = aspect_ratio,
               legend.position = legend_position,
               legend.background = element_blank(),
               legend.title=element_blank(),
               legend.margin = margin(-5, 0, 0, 0),
               legend.key=element_blank(),
               legend.text = element_text(size = legend_text_size(latex_export, small_size)),
               legend.box = NULL,
               legend.title.align = 0.5,
               strip.background = element_blank(),
               strip.text = element_blank(),
               panel.grid.major = element_line(linetype="11",size = panel_grid_size, color = "grey"),
               panel.grid.minor =element_blank(),
               plot.title = element_text(size = plot_title_size(latex_export), hjust = 0.5),
               axis.line = element_line(size = 0.2, color = "black"),
               axis.title.y = element_text(size = axis_title_size(latex_export, small_size), vjust = 1.5, color = "black"),
               axis.title.x =  element_text(size = axis_title_size(latex_export, small_size), vjust = 1.5, color = "black"),
               axis.text.x = element_text(angle = x_axis_text_angle, hjust = x_axis_text_hjust, size = axis_text_size(latex_export, small_size | small_ticks), color = "black"),
               axis.text.y = element_text(size = axis_text_size(latex_export, small_size | small_ticks), color = "black")))
}

to_latex_math_mode <- function(x, latex_export = F) {
  if ( latex_export ) {
    return(paste("$",x,"$",sep=""))
  } else {
    return(x)
  }
}

pow_text <- function(base, exp, latex_export = F) {
  if ( latex_export ) {
    x <- paste(base,"^{",exp,"}",sep="")
  } else {
    x <- paste(base,"^",exp,sep="")
  }
  return(to_latex_math_mode(x, latex_export))
}

add_infeasible_break <- function(breaks, infeasible_value, show_infeasible_tick = F, latex_export = F) {
  if ( show_infeasible_tick ) {
    breaks <- c(breaks, infeasible_value)
  }
  return(breaks)
}

add_infeasible_label <- function(labels, infeasible_value, show_infeasible_tick = F, latex_export = F) {
  if ( show_infeasible_tick ) {
    if ( latex_export ) {
      labels <- c(labels, "\\ding{55}")
    } else {
      labels <- c(labels, "infeasible")
    }
  }
  return(labels)
}

add_timeout_break <- function(breaks, timeout_value, show_timeout_tick = F, latex_export = F) {
  if ( show_timeout_tick ) {
    breaks <- c(breaks, timeout_value)
  }
  return(breaks)
}

add_timeout_label <- function(labels, timeout_value, show_timeout_tick = F, latex_export = F) {
  if ( show_timeout_tick ) {
    if ( latex_export ) {
      labels <- c(labels, "\\clock")
    } else {
      labels <- c(labels, "timeout")
    }
  }
  return(labels)
}

# Extracts the legend of a ggplot as grob (gtable)
extract_legend <- function(plot) {
  g <- ggplotGrob(plot)
  idx <- which(grepl("^guide-box", g$layout$name) & !sapply(g$grobs, inherits, "zeroGrob"))
  if (length(idx) == 0) {
    stop("extract_legend(): the plot has no legend")
  }
  return(g$grobs[[idx[[1]]]])
}

# Wraps a grob (e.g. a legend) into a ggplot
grob_as_ggplot <- function(grob) {
  return(ggplot() + annotation_custom(grob) + theme_void())
}

############## Markers ##############
# Plots with lines (performance profiles, relative running times) can additionally show a marker
# shape per algorithm (global algo_shape_mapping, analogous to algo_color_mapping). As the lines
# consist of many points, only a few markers are placed on each line, at regular x positions that
# are shifted for each algorithm so that markers of different algorithms do not overlap.

default_shapes <- function() {
  return(c(16, 17, 15, 18, 4, 8, 3, 1, 2, 0, 5, 6, 7, 9, 10, 12))
}

plot_marker_size <- function(latex_export = F) {
  if ( latex_export ) {
    return(1.5)
  } else {
    return(3.5)
  }
}

# df: columns algorithm, x, y (one line per algorithm, ordered by x after sorting)
# returns the marker positions (columns algorithm, x, y)
sparse_markers <- function(df, n = 5, x_range = range(df$x)) {
  algos <- if (is.factor(df$algorithm)) levels(droplevels(df$algorithm)) else unique(df$algorithm)
  step <- (x_range[[2]] - x_range[[1]]) / n
  result <- data.frame(algorithm = character(0), x = numeric(0), y = numeric(0))
  for (i in seq_along(algos)) {
    line <- df[df$algorithm == algos[[i]] & !is.na(df$x) & !is.na(df$y),]
    if (nrow(line) < 2) {
      next
    }
    line <- line[order(line$x),]
    xs <- x_range[[1]] + step * (seq(0, n - 1) + (i - 0.5) / length(algos))
    ys <- approx(line$x, line$y, xout = xs, ties = mean, rule = 1)$y
    result <- rbind(result, data.frame(algorithm = algos[[i]], x = xs, y = ys)[!is.na(ys),])
  }
  if (is.factor(df$algorithm)) {
    result$algorithm <- factor(result$algorithm, levels = levels(df$algorithm))
  }
  return(result)
}

# Adds the markers layer and the shape scale
add_markers <- function(plot, markers_df, latex_export = F, size = plot_marker_size(latex_export)) {
  return(plot +
    geom_point(data = markers_df, aes(x = x, y = y, color = algorithm, shape = algorithm), size = size,
               inherit.aes = F) +
    scale_shape_manual(values = algo_shape_mapping, drop = F, limits = force))
}
