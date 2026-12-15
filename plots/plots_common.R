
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

############## Markers and line types ##############
# Plots with lines (performance profiles, relative running times) can additionally distinguish the
# algorithms by marker shapes and line types (global algo_shape_mapping / algo_linetype_mapping,
# analogous to algo_color_mapping). As the lines consist of many points, only a few markers are
# placed on each line, at regular x positions that are shifted for each algorithm so that markers of
# different algorithms do not overlap. The line of an algorithm is interrupted around its own
# markers (see gapped_lines), and non-filled shapes are drawn with a bolder outline.

# filled shapes first, then shapes with white fill (21-25: lines do not cross them), then line shapes
default_shapes <- function() {
  return(c(16, 17, 15, 18, 21, 22, 24, 23, 4, 8, 3, 25, 7, 9, 10, 12))
}

default_linetypes <- function() {
  return(c("solid", "22", "11", "42", "6212", "2111", "44", "1343"))
}

plot_marker_size <- function(latex_export = F) {
  if ( latex_export ) {
    return(1.5)
  } else {
    return(3)
  }
}

# outline width of non-filled shapes (filled shapes use the ggplot default of 0.5)
plot_marker_stroke <- function(latex_export = F) {
  if ( latex_export ) {
    return(1)
  } else {
    return(1.3)
  }
}

# shapes that are drawn as outline (including 21-25, which have a white fill)
is_hollow_shape <- function(shape) {
  return(shape <= 14 | shape >= 21)
}

marker_strokes <- function(algorithms, latex_export = F) {
  shapes <- unname(algo_shape_mapping[as.character(algorithms)])
  return(ifelse(!is.na(shapes) & is_hollow_shape(shapes), plot_marker_stroke(latex_export), 0.5))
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

# Line style of the algorithms (see setup(line_style = ...)):
#   "auto":          a different line type per algorithm with markers, otherwise solid lines
#   "per_algorithm": a different line type per algorithm (see read_data(linetype = ...))
#   "solid", "dashed", "22", ...: the same line type for all algorithms
# Returns list(per_algorithm, linetype (constant line type or NULL), plain (solid lines))
resolve_line_style <- function(line_style = "auto", markers = F) {
  if (line_style == "auto") {
    line_style <- if (markers) "per_algorithm" else "solid"
  }
  if (line_style == "per_algorithm") {
    return(list(per_algorithm = T, linetype = NULL, plain = F))
  }
  return(list(per_algorithm = F, linetype = line_style, plain = line_style %in% c("solid", "1")))
}

# legend keys need to be longer to show non-solid line types
line_key_scale <- function(style) {
  return(if (style$plain) 1 else 1.6)
}

# Line layer of the given style (params: further layer parameters)
line_layer <- function(geom, style, params = list(), group = NULL) {
  mapping <- list(x = quote(x), y = quote(y), color = quote(algorithm))
  if (style$per_algorithm) {
    mapping$linetype <- quote(algorithm)
  }
  if (!is.null(group)) {
    mapping$group <- as.name(group)
  }
  if (!style$per_algorithm) {
    params$linetype <- style$linetype
  }
  return(do.call(geom, c(list(mapping = do.call(aes, mapping), inherit.aes = F), params)))
}

# Layers for the lines of the algorithms (line_df: columns algorithm, x, y), including the line
# type and shape scales. With markers (markers_df, see sparse_markers), the markers of an algorithm
# are drawn directly after its line, so that a marker is never visible on top of a line that hides
# its own line. gap / frame: see gapped_lines (gap <= 0: no gap).
algorithm_line_layers <- function(line_df, markers_df = NULL, style = resolve_line_style("auto", !is.null(markers_df)),
                                  linewidth = 1, gap = 0, frame = NULL, latex_export = F,
                                  marker_size = plot_marker_size(latex_export)) {
  if (is.null(markers_df)) {
    layers <- list(line_layer(geom_line, style, list(data = line_df, linewidth = linewidth)))
  } else {
    if (!is.factor(line_df$algorithm)) {
      line_df$algorithm <- factor(line_df$algorithm, levels = unique(line_df$algorithm))
    }
    if (gap > 0) {
      df <- gapped_lines(line_df, markers_df, gap, frame)
    } else {
      df <- line_df[order(line_df$algorithm, line_df$x),]
      df$piece <- as.integer(df$algorithm)
    }
    # (each layer only draws the legend key of its own algorithm, since the key is only drawn for
    # values that are present in the data of the layer)
    layers <- list()
    for (algo in levels(line_df$algorithm)) {
      algo_lines <- df[df$algorithm == algo,]
      algo_markers <- markers_df[markers_df$algorithm == algo,]
      if (nrow(algo_lines) > 0) {
        layers[[length(layers) + 1]] <- line_layer(geom_path, style, list(data = algo_lines, linewidth = linewidth),
                                                   group = "piece")
      }
      if (nrow(algo_markers) > 0) {
        layers[[length(layers) + 1]] <- geom_point(data = algo_markers, aes(x = x, y = y, color = algorithm, shape = algorithm),
                                                   size = marker_size, stroke = marker_strokes(algo, latex_export),
                                                   fill = "white", inherit.aes = F)
      }
    }
    layers[[length(layers) + 1]] <- scale_shape_manual(values = algo_shape_mapping, drop = F, limits = force)
  }
  if (style$per_algorithm) {
    layers[[length(layers) + 1]] <- linetype_scale()
  }
  return(layers)
}

# Line type scale (if line types are used)
linetype_scale <- function() {
  return(scale_linetype_manual(values = algo_linetype_mapping, drop = F, limits = force))
}

# Legend guide for the algorithms; colour, shape and line type use the same guide so that they are
# merged into a single legend. With markers, the legend shows the bolder outlines of non-filled
# shapes (`algorithms`: the algorithms in the order of the legend).
algorithm_guides <- function(legend_guide_args, markers = F, algorithms = NULL, latex_export = F) {
  if ( markers && !is.null(algorithms) ) {
    legend_guide_args$override.aes <- c(legend_guide_args$override.aes,
                                        list(stroke = marker_strokes(algorithms, latex_export)))
  }
  # override.aes is only given to one guide (it is merged when the guides are merged)
  colour_guide <- do.call(guide_legend, legend_guide_args)
  legend_guide_args$override.aes <- NULL
  legend_guide <- do.call(guide_legend, legend_guide_args)
  return(guides(colour = colour_guide, shape = legend_guide, linetype = legend_guide))
}

# Removes the parts of a polyline (u, v) within distance r of the points (mu, mv).
# Returns a list of pieces (each a list with u and v).
split_polyline <- function(u, v, mu, mv, r) {
  pieces <- list()
  cu <- c()
  cv <- c()
  finish <- function() {
    if (length(cu) >= 2) {
      pieces[[length(pieces) + 1]] <<- list(u = cu, v = cv)
    }
    cu <<- c()
    cv <<- c()
  }
  if (length(u) < 2) {
    return(pieces)
  }
  for (k in 1:(length(u) - 1)) {
    pu <- u[[k]]
    pv <- v[[k]]
    du <- u[[k + 1]] - pu
    dv <- v[[k + 1]] - pv
    kept <- list(c(0, 1))
    near <- which(min(pu, pu + du) - r <= mu & mu <= max(pu, pu + du) + r &
                  min(pv, pv + dv) - r <= mv & mv <= max(pv, pv + dv) + r)
    for (j in near) {
      # intersection of the segment p + t * d (t in [0, 1]) with the circle around marker j
      a <- du^2 + dv^2
      b <- 2 * (du * (pu - mu[[j]]) + dv * (pv - mv[[j]]))
      c0 <- (pu - mu[[j]])^2 + (pv - mv[[j]])^2 - r^2
      if (a == 0) {
        removed <- if (c0 < 0) c(0, 1) else NULL
      } else {
        disc <- b^2 - 4 * a * c0
        removed <- if (disc > 0) c((-b - sqrt(disc)) / (2 * a), (-b + sqrt(disc)) / (2 * a)) else NULL
      }
      if (is.null(removed) || removed[[1]] >= 1 || removed[[2]] <= 0) {
        next
      }
      new_kept <- list()
      for (iv in kept) {
        if (iv[[1]] < min(iv[[2]], removed[[1]])) new_kept[[length(new_kept) + 1]] <- c(iv[[1]], min(iv[[2]], removed[[1]]))
        if (max(iv[[1]], removed[[2]]) < iv[[2]]) new_kept[[length(new_kept) + 1]] <- c(max(iv[[1]], removed[[2]]), iv[[2]])
      }
      kept <- new_kept
    }
    if (length(kept) == 0) {
      finish()
      next
    }
    for (iv in kept) {
      if (iv[[1]] > 0) {
        finish()
      }
      if (length(cu) == 0) {
        cu <- c(cu, pu + iv[[1]] * du)
        cv <- c(cv, pv + iv[[1]] * dv)
      }
      cu <- c(cu, pu + iv[[2]] * du)
      cv <- c(cv, pv + iv[[2]] * dv)
      if (iv[[2]] < 1) {
        finish()
      }
    }
  }
  finish()
  return(pieces)
}

# Interrupts the line of each algorithm around its own markers (lines of other algorithms are not
# affected). The distances are computed in panel coordinates (panel width = 1), described by
# `frame`: list(x_range, y_range (in transformed coordinates, i.e. the visible range of the panel),
# aspect (height / width of the panel), y_trans / y_inv (transformation of the y axis, e.g. log2)).
# line_df / markers_df: columns algorithm, x, y. Returns columns algorithm, x, y, piece.
gapped_lines <- function(line_df, markers_df, radius, frame) {
  y_trans <- if (is.null(frame$y_trans)) identity else frame$y_trans
  y_inv <- if (is.null(frame$y_inv)) identity else frame$y_inv
  x_width <- frame$x_range[[2]] - frame$x_range[[1]]
  y_height <- frame$y_range[[2]] - frame$y_range[[1]]
  to_u <- function(x) (x - frame$x_range[[1]]) / x_width
  to_v <- function(y) (y_trans(y) - frame$y_range[[1]]) / y_height * frame$aspect
  from_u <- function(u) u * x_width + frame$x_range[[1]]
  from_v <- function(v) y_inv(v / frame$aspect * y_height + frame$y_range[[1]])

  algos <- if (is.factor(line_df$algorithm)) levels(line_df$algorithm) else unique(line_df$algorithm)
  result <- list()
  for (algo in algos) {
    line <- line_df[line_df$algorithm == algo,]
    line <- line[order(line$x),]  # same order as geom_line (order is stable)
    u <- to_u(line$x)
    v <- to_v(line$y)
    valid <- is.finite(u) & is.finite(v)
    m <- markers_df[markers_df$algorithm == algo,]
    pieces <- split_polyline(u[valid], v[valid], to_u(m$x), to_v(m$y), radius)
    for (piece in pieces) {
      result[[length(result) + 1]] <- data.frame(algorithm = algo, x = from_u(piece$u), y = from_v(piece$v),
                                                 piece = length(result) + 1)
    }
  }
  if (length(result) == 0) {
    return(data.frame(algorithm = factor(character(0), levels = algos), x = numeric(0), y = numeric(0), piece = integer(0)))
  }
  result <- do.call(rbind, result)
  result$algorithm <- factor(result$algorithm, levels = algos)
  return(result)
}

