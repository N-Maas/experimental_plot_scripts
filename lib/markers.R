# Markers and line types.
#
# Plots with lines (performance profiles, relative running times) can additionally distinguish the
# algorithms by marker shapes and line types (global algo_shape_mapping / algo_linetype_mapping,
# analogous to algo_color_mapping; see setup(markers = T, line_style = ...)). As the lines consist
# of many points, only a few markers are placed on each line, at regular x positions that are
# shifted for each algorithm so that markers of different algorithms do not overlap. The line of
# an algorithm is interrupted around its own markers (see gapped_lines), and non-filled shapes are
# drawn with a bolder outline.

plot_marker_size <- function(latex_export = F) {
  return(if (latex_export) 1.5 else 3)
}

# outline width of non-filled shapes (filled shapes use the ggplot default of 0.5)
plot_marker_stroke <- function(latex_export = F) {
  return(if (latex_export) 1 else 1.3)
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
  result <- lapply(seq_along(algos), function(i) {
    line <- df[df$algorithm == algos[[i]] & !is.na(df$x) & !is.na(df$y),]
    if (nrow(line) < 2) {
      return(NULL)
    }
    line <- line[order(line$x),]
    xs <- x_range[[1]] + step * (seq(0, n - 1) + (i - 0.5) / length(algos))
    ys <- approx(line$x, line$y, xout = xs, ties = mean, rule = 1)$y
    return(data.frame(algorithm = algos[[i]], x = xs, y = ys)[!is.na(ys),])
  })
  result <- do.call(rbind, c(list(data.frame(algorithm = character(0), x = numeric(0), y = numeric(0))), result))
  if (is.factor(df$algorithm)) {
    result$algorithm <- factor(result$algorithm, levels = levels(df$algorithm))
  }
  return(result)
}

############## Line style ##############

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
line_key_scale <- function(style, factor = 1.6) {
  return(if (style$plain) 1 else factor)
}

# Line layer of the given style (params: further layer parameters)
line_layer <- function(geom, style, params = list(), group = NULL) {
  mapping <- list(x = quote(x), y = quote(y), color = quote(algorithm))
  if (style$per_algorithm) {
    mapping$linetype <- quote(algorithm)
  } else {
    params$linetype <- style$linetype
  }
  if (!is.null(group)) {
    mapping$group <- as.name(group)
  }
  return(do.call(geom, c(list(mapping = do.call(aes, mapping), inherit.aes = F), params)))
}

# Layers for the lines of the algorithms (line_df: columns algorithm, x, y), including the line
# type and shape scales; style: see resolve_line_style. With markers (markers_df, see
# sparse_markers), the markers of an algorithm are drawn directly after its line, so that a marker
# is never visible on top of a line that hides its own line. gap / frame: see gapped_lines
# (gap <= 0: no gap).
algorithm_line_layers <- function(line_df, markers_df, style, linewidth, gap = 0, frame = NULL, latex_export = F) {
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
        layers <- c(layers, line_layer(geom_path, style, list(data = algo_lines, linewidth = linewidth), group = "piece"))
      }
      if (nrow(algo_markers) > 0) {
        layers <- c(layers, geom_point(data = algo_markers, aes(x = x, y = y, color = algorithm, shape = algorithm),
                                       size = plot_marker_size(latex_export), stroke = marker_strokes(algo, latex_export),
                                       fill = "white", inherit.aes = F))
      }
    }
    layers <- c(layers, scale_shape_manual(values = algo_shape_mapping, drop = F, limits = force))
  }
  if (style$per_algorithm) {
    layers <- c(layers, scale_linetype_manual(values = algo_linetype_mapping, drop = F, limits = force))
  }
  return(layers)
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

############## Gaps around the markers ##############

# Removes the parts of a polyline (u, v) within distance r of the points (mu, mv).
# Returns a list of pieces (each a list with u and v).
split_polyline <- function(u, v, mu, mv, r) {
  # kept parts of the segments: rows (segment k, t0, t1), the part from t0 to t1 of segment k
  kept <- list()
  for (k in seq_len(length(u) - 1)) {
    du <- u[[k + 1]] - u[[k]]
    dv <- v[[k + 1]] - v[[k]]
    a <- du^2 + dv^2
    if (a == 0) {
      next  # zero-length segments do not contribute to the line
    }
    # intersections of p + t * d with the circles around the markers: a t^2 + b t + c = 0
    b <- 2 * (du * (u[[k]] - mu) + dv * (v[[k]] - mv))
    c <- (u[[k]] - mu)^2 + (v[[k]] - mv)^2 - r^2
    disc <- b^2 - 4 * a * c
    hit <- disc > 0
    lo <- (-b[hit] - sqrt(disc[hit])) / (2 * a)
    hi <- (-b[hit] + sqrt(disc[hit])) / (2 * a)
    start <- 0
    for (j in order(lo)) {
      if (lo[[j]] >= 1) {
        break
      }
      if (lo[[j]] > start) {
        kept[[length(kept) + 1]] <- c(k, start, lo[[j]])
      }
      start <- max(start, hi[[j]])
    }
    if (start < 1) {
      kept[[length(kept) + 1]] <- c(k, start, 1)
    }
  }
  if (length(kept) == 0) {
    return(list())
  }
  kept <- do.call(rbind, kept)
  k <- kept[, 1]
  t0 <- kept[, 2]
  t1 <- kept[, 3]
  # a new piece starts wherever the previous part does not end where this one starts
  piece <- cumsum(c(TRUE, !(t1[-length(t1)] == 1 & t0[-1] == 0)))
  point <- function(x, t) x[k] + t * (x[k + 1] - x[k])
  pieces <- lapply(split(seq_along(k), piece), function(rows) {
    list(u = c(point(u, t0)[rows[[1]]], point(u, t1)[rows]), v = c(point(v, t0)[rows[[1]]], point(v, t1)[rows]))
  })
  return(unname(pieces))
}

# Interrupts the line of each algorithm around its own markers (lines of other algorithms are not
# affected). The distances are computed in panel coordinates (panel width = 1), described by
# `frame`: list(x_range, y_range (in transformed coordinates, i.e. the visible range of the panel),
# y_trans (optional transformation of the y axis, e.g. scales::as.transform("log2")),
# aspect (optional, height / width of the panel)).
# line_df / markers_df: columns algorithm (factor), x, y. Returns columns algorithm, x, y, piece.
gapped_lines <- function(line_df, markers_df, radius, frame) {
  y_trans <- if (is.null(frame$y_trans)) scales::transform_identity() else frame$y_trans
  aspect <- if (is.null(frame$aspect)) default_aspect_ratio() else frame$aspect
  x_width <- frame$x_range[[2]] - frame$x_range[[1]]
  y_height <- frame$y_range[[2]] - frame$y_range[[1]]
  to_u <- function(x) (x - frame$x_range[[1]]) / x_width
  to_v <- function(y) (y_trans$transform(y) - frame$y_range[[1]]) / y_height * aspect
  from_u <- function(u) u * x_width + frame$x_range[[1]]
  from_v <- function(v) y_trans$inverse(v / aspect * y_height + frame$y_range[[1]])

  algos <- levels(line_df$algorithm)
  result <- list(data.frame(algorithm = character(0), x = numeric(0), y = numeric(0), piece = integer(0)))
  for (algo in algos) {
    line <- line_df[line_df$algorithm == algo,]
    line <- line[order(line$x),]  # same order as geom_line (order is stable)
    u <- to_u(line$x)
    v <- to_v(line$y)
    valid <- is.finite(u) & is.finite(v)
    m <- markers_df[markers_df$algorithm == algo,]
    for (piece in split_polyline(u[valid], v[valid], to_u(m$x), to_v(m$y), radius)) {
      result[[length(result) + 1]] <- data.frame(algorithm = algo, x = from_u(piece$u), y = from_v(piece$v),
                                                 piece = length(result))
    }
  }
  result <- do.call(rbind, result)
  result$algorithm <- factor(result$algorithm, levels = algos)
  return(result)
}
