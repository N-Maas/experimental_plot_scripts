# Wrappers around the plot functions in plots/.
#
# For each plot type there is
#   create_<type>(data, ...)   returns the plot object (filters the data with filterData first)
#   plot<Type>(data, name, ...)  creates the plot and writes it to a file (see save_plot)
# The create_ functions can be combined with plot_combined (see lib/combined.R).
#
# Common arguments:
#   data:          list of aggregated data frames (see get_data)
#   tags, gclass:  restrict the data to these tags / graphclass (see filterData)
#   hide_x_title, hide_y_title: hide the axis titles
#   legend:        show the legend inside the plot
#   width, height: output size (see save_plot)

# Filters for a single plot: algorithms without any data for the selected tags are dropped.
filter_for_plot <- function(data, tags = c(), gclass = "", ...) {
  pre <- filterData(data, tags = tags, gclass = gclass, intersect = FALSE, verbose = FALSE)
  empty <- sapply(pre, nrow) == 0
  if (any(empty) && !all(empty)) {
    log_info("Note: no data for ", paste(sapply(data[empty], algo_name), collapse = ", "),
             if (length(tags) > 0) paste0(" (tags: ", paste(unlist(tags), collapse = ", "), ")") else "")
    data <- data[!empty]
  }
  return(filterData(data, tags = tags, gclass = gclass, ...))
}

algorithm_order <- function(data) {
  return(unlist(lapply(data, algo_name)))
}

############## Legend ##############

# Legend for the given algorithms, in the style of the performance profiles. The result is a
# legend_plot; the legend is only extracted when it is drawn (text sizes depend on the device).
# `data` is either a list of data frames or a vector of algorithm names.
# standalone: use a non-negative margin (the default theme moves the legend towards the plot,
#             which would cut it off in a separate file)
# markers:    also show the marker shapes and line types (see setup(markers = T))
create_legend <- function(data, legend_cols = NULL, latex_export = cfg$tex_export, small_size = F,
                          standalone = F, markers = cfg$markers, line_style = cfg$line_style) {
  style <- resolve_line_style(line_style, markers)
  names <- if (is.character(data)) data else algorithm_order(data)
  if (is.null(legend_cols)) {
    legend_cols <- length(names)
  }
  df <- data.frame(algorithm = factor(rep(names, each = 2), levels = names), x = rep(0:1, length(names)), y = 0)
  markers_df <- if (markers) df[df$x == 0,] else NULL
  p <- ggplot(df, aes(x = x, y = y, color = algorithm)) +
    algorithm_line_layers(df, markers_df, style, 2 * plot_line_size(latex_export), latex_export = latex_export) +
    theme_bw(base_size = 10) +
    scale_color_manual(values = algo_color_mapping, drop = F, limits = force) +
    create_theme(latex_export, F, small_size, legend_position = "bottom", panel_grid_size = 0.5) +
    theme(legend.text = element_text(size = legend_text_size(latex_export, small_size), margin = margin(l = 4, r = 8)))
  guide_args <- list(title = NULL, ncol = legend_cols, byrow = F, keyheight = .7, keywidth = line_key_scale(style),
                     title.hjust = 0)
  p <- p + algorithm_guides(guide_args, markers, names, latex_export)
  if (standalone) {
    p <- p + theme(legend.margin = margin(1, 0, 1, 0))
  }
  return(structure(list(plot = p), class = "legend_plot"))
}

plotLegend <- function(data, name, legend_cols = NULL, width = "full", height = NULL, markers = cfg$markers,
                       line_style = cfg$line_style) {
  save_plot(create_legend(data, legend_cols, standalone = T, markers = markers, line_style = line_style),
            paste0(name, "_legend"),
            width = width, height = height)
}

############## Performance Profile ##############

create_performance_profile <- function(data, objective = "avg_km1", tags = c(), gclass = "",
                                       hide_x_title = F, hide_y_title = F, legend = !cfg$tex_export,
                                       legend_cols = 2, widths = c(3, 2, 1, 0.75),
                                       show_infeasible_tick = T, show_timeout_tick = F,
                                       markers = cfg$markers, marker_count = cfg$marker_count,
                                       marker_gap = cfg$marker_gap, line_style = cfg$line_style,
                                       latex_export = cfg$tex_export, ...) {
  filtered <- filter_for_plot(data, tags, gclass)
  return(performance_plot(filtered,
                          objective = objective,
                          hide_y_axis_title = hide_y_title,
                          hide_x_axis_title = hide_x_title,
                          show_infeasible_tick = show_infeasible_tick,
                          show_timeout_tick = show_timeout_tick,
                          widths = widths,
                          latex_export = latex_export,
                          show_legend = legend,
                          legend_col = legend_cols,
                          sparse_ticks = latex_export,
                          markers = markers,
                          marker_count = marker_count,
                          marker_gap = marker_gap,
                          line_style = line_style,
                          ...))
}

# Performance profile, one file per graphclass in `type`.
#   legend = T:          writes only the legend (<name>_legend), full width (half width if half = T)
#   include_legend = T:  includes the legend in the plot (always the case for svg output)
plotFor <- function(data, name, tags = c(), type = c(""), separate_folders = F, legend = F,
                    include_legend = F, objective = "avg_km1", half = F, hide_x = F,
                    width = "half", height = NULL, markers = cfg$markers, line_style = cfg$line_style, ...) {
  if (legend) {
    plotLegend(data, name, width = if (half) "half" else "full", markers = markers, line_style = line_style)
    return(invisible())
  }
  for (gclass in type) {
    plot <- create_performance_profile(data, objective = objective, tags = tags, gclass = gclass,
                                       hide_x_title = hide_x, legend = !cfg$tex_export | include_legend,
                                       markers = markers, line_style = line_style, ...)
    file_name <- name
    if (separate_folders && gclass != "") {
      file_name <- file.path(gclass, name)
    } else if (gclass != "") {
      file_name <- paste(name, gclass, sep = "_")
    }
    save_plot(plot, file_name, width = width, height = height)
  }
}

############## Running Time Box Plot ##############

create_running_time <- function(data, tags = c(), gclass = "", time_col = "avg_time",
                                timeout_time = cfg$timelimit, hide_x_title = F, hide_y_title = F,
                                legend = F, show_infeasible_tick = T, show_timeout_tick = F,
                                show_x_labels = T, latex_export = cfg$tex_export, ...) {
  filtered <- filter_for_plot(data, tags, gclass)
  for (i in seq_along(filtered)) {
    f <- filtered[[i]]
    f$avg_time <- time_with_timeouts(f, time_col, timeout_time)
    f$infeasible <- f$failed | f$timeout | f$infeasible
    filtered[[i]] <- f
  }
  plot <- running_time_box_plot(filtered,
                                show_infeasible_tick = show_infeasible_tick,
                                show_timeout_tick = show_timeout_tick,
                                order = algorithm_order(filtered),
                                latex_export = latex_export,
                                small_size = F,
                                show_x_labels = show_x_labels,
                                ...)
  plot <- plot + labs(x = NULL)  # the empty x-axis title would still take up space
  return(hide_titles(plot, hide_x_title, hide_y_title))
}

plotRunningTime <- function(data, name, tags = c(), time_col = "avg_time", width = 3.2, height = NULL, ...) {
  save_plot(create_running_time(data, tags = tags, time_col = time_col, ...), name, width = width, height = height)
}

############## Relative Running Time ##############

# Running time of each algorithm in `data` relative to `relative_to` (a data frame).
create_relative_running_time <- function(data, relative_to, tags = c(), gclass = "", time_col = "avg_time",
                                         hide_x_title = F, hide_y_title = F, legend = !cfg$tex_export,
                                         sparsify_y_ticks = F, round_down_y_tick = F, y_desc = NULL,
                                         markers = cfg$markers, marker_count = cfg$marker_count,
                                         marker_gap = cfg$marker_gap, line_style = cfg$line_style,
                                         latex_export = cfg$tex_export, ...) {
  filtered <- filter_for_plot(c(list(relative_to), data), tags, gclass)
  for (i in seq_along(filtered)) {
    filtered[[i]]$avg_time <- filtered[[i]][[time_col]]
  }
  plot <- relative_running_time_plot(filtered[-1],
                                    relative_to = filtered[[1]],
                                    use_log10 = F,
                                    use_linear_scale = F,
                                    sparsify_y_ticks = sparsify_y_ticks,
                                    show_timeout_tick = F,
                                    show_infeasible_tick = F,
                                    remove_last_x_tick = T,
                                    round_down_y_tick = round_down_y_tick,
                                    hide_x_axis_title = hide_x_title,
                                    hide_y_axis_title = hide_y_title,
                                    y_desc = y_desc,
                                    latex_export = latex_export,
                                    show_legend = legend,
                                    small_size = F,
                                    markers = markers,
                                    marker_count = marker_count,
                                    marker_gap = marker_gap,
                                    line_style = line_style,
                                    ...)
  if (latex_export && !hide_y_title) {
    # relative_running_time_plot uses a negative margin, which lets the title overlap the tick
    # labels when the plot is aligned with others
    plot <- plot + theme(axis.title.y = element_text(margin = margin(r = 2)))
  }
  return(plot)
}

plotRelativeRunningTime <- function(data, relative_to, name, width = 3.2, height = NULL, ...) {
  save_plot(create_relative_running_time(data, relative_to, ...), name, width = width, height = height)
}

############## Speedup ##############

create_speedup <- function(data, relative_to, objective, tags = c(), gclass = "", order = c(1, 4, 16, 64),
                           target = "avg", hide_x_title = F, hide_y_title = F, legend = T,
                           latex_export = cfg$tex_export, ...) {
  filtered <- filter_for_plot(c(list(relative_to), data), tags, gclass)
  plot <- detailed_speed_up_vs_single_threaded_plot(filtered[-1],
                                                    relative_to = filtered[[1]],
                                                    target = target,
                                                    objective = objective,
                                                    order = order,
                                                    latex_export = latex_export,
                                                    hide_axis_title = F,
                                                    show_legend = legend,
                                                    small_size = F,
                                                    ...)
  return(hide_titles(plot, hide_x_title, hide_y_title))
}

speedupPlot <- function(data, relative_to, name, objective, width = 3.2, height = NULL, ...) {
  save_plot(create_speedup(data, relative_to, objective, ...), name, width = width, height = height)
}

############## Running Time Shares ##############

# Share of the running time of the given phases per instance, for a single algorithm.
#   objectives: time columns (e.g. "avg_coarsening_time"), obj_names: their display names
#   colors:     colors of the phases (palette indices or color strings), default: palette order
create_running_time_shares <- function(data, objectives, obj_names, tags = c(), total_time = "avg_time",
                                       order_obj = total_time, colors = NULL, legend_pos = "bottom",
                                       legend_cols = 4, small_ticks = F, x_breaks = T,
                                       latex_export = cfg$tex_export, ...) {
  df <- if (is.data.frame(data)) data else data[[1]]
  if (length(tags) > 0) {
    df <- df[df$tag %in% unlist(tags),]
  }
  if (is.null(colors)) {
    colors <- seq_along(obj_names)
  }
  mapping <- c(Other = "grey60")
  for (i in seq_along(obj_names)) {
    mapping[obj_names[[i]]] <- resolve_color(colors[[i]])
  }
  plot <- running_time_share_plot_per_instance(df,
                                              objectives = objectives,
                                              obj_names = obj_names,
                                              total_time = total_time,
                                              order_obj = order_obj,
                                              legend_pos = legend_pos,
                                              legend_col = legend_cols,
                                              small_ticks = small_ticks,
                                              small_size = F,
                                              to_latex = latex_export,
                                              x_breaks = x_breaks,
                                              ...)
  # the phases use their own colors instead of the algorithm colors
  return(suppressMessages(plot + scale_color_manual(values = mapping, drop = F, limits = force) +
                            scale_fill_manual(values = mapping, drop = F, limits = force)))
}

plotRunningTimeShares <- function(data, name, objectives, obj_names, width = "full", height = NULL, ...) {
  save_plot(create_running_time_shares(data, objectives, obj_names, ...), name, width = width, height = height)
}

############## Helpers ##############

hide_titles <- function(plot, hide_x_title = F, hide_y_title = F) {
  if (hide_x_title) {
    plot <- plot + theme(axis.title.x = element_blank())
  }
  if (hide_y_title) {
    plot <- plot + theme(axis.title.y = element_blank())
  }
  return(plot)
}
