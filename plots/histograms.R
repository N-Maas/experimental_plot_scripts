library(ggplot2)
library(reshape2)
library(patchwork)

histogram_plots <- function(data,
                            tag_list,
                            name_list,
                            tag_mapping,
                            name_mapping,
                            latex_export = FALSE,
                            small_size = FALSE,
                            sparse_ticks = FALSE) {
  stopifnot(is.data.frame(data))
  stopifnot(all(tag_list %in% unique(data$tag)))
  stopifnot(all(name_list %in% names(data)))
  stopifnot(all(tag_list %in% names(tag_mapping)))
  stopifnot(all(name_list %in% names(name_mapping)))

  df <- data[data$tag %in% tag_list, , drop = FALSE]
  df$tag <- factor(df$tag, levels = tag_list)

  long_df <- melt(
    df,
    id.vars = setdiff(names(df), name_list),
    measure.vars = name_list,
    variable.name = "metric",
    value.name   = "value"
  )

  # order metrics top-to-bottom
  long_df$metric <- factor(long_df$metric, levels = name_list)

  metric_labeller <- function(labels) {
    sapply(labels, function(m) name_mapping[[m]])
  }
  tag_labeller <- function(labels) {
    sapply(labels, function(t) tag_mapping[[t]])
  }

  # Build one plot per metric (row), each faceted only over tag
  plots_per_metric <- lapply(levels(long_df$metric), function(m) {
    df_m <- subset(long_df, metric == m)

    # mean per tag for this metric
    mean_df <- df_m %>%
      group_by(metric, tag) %>%
      summarise(mean_value = mean(value, na.rm = TRUE), .groups = "drop")

    # build per-tag histograms with percentages
    bin_df <- df_m %>%
      group_by(metric, tag) %>%
      group_modify(~ {
        h <- hist(.x$value,
                  breaks = round(min(max(df_m$value), 30) * (max(.x$value)/max(df_m$value))),         # same as bins in geom_histogram
                  plot   = FALSE)
        tibble(
          x        = h$mids,
          y        = h$counts / sum(h$counts),  # fraction of total in this tag-metric group
          width    = diff(h$breaks)
        )
      }) %>%
      ungroup()

    if( small_size | sparse_ticks ) {
      y_breaks = c(0.0,0.2,0.4,0.6,0.8,1.0)
    } else {
      y_breaks = c(0.0,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1.0)
    }

    ggplot(bin_df, aes(x = x, y = y)) +
      geom_col(
        width = bin_df$width,
        color = "black",
        fill  = palette[[2]],
        linewidth = 0.1,
      ) +
      # geom_histogram(
      #   aes(y = after_stat(count / sum(count))),
      #   color = "black",
      #   fill  = palette[[2]],
      #   bins  = 30,
      #   linewidth = 0.1,
      # ) +
      # line that marks the mean value
      geom_vline(
        data = mean_df,
        aes(xintercept = mean_value),
        color = palette[[1]],
        linetype = "dashed",
        linewidth = 0.8,
        inherit.aes = FALSE
      ) +
      facet_grid(
        rows = vars(metric),
        cols = vars(tag),
        labeller = labeller(
          metric = metric_labeller,
          tag    = tag_labeller
        )
      ) +
      labs(x = NULL, y = NULL) +
      create_theme(latex_export, small_size, legend_position = "none", aspect_ratio = 0.72) +
      theme(
        strip.placement = "outside",
        strip.text.x = if (m == name_list[[1]]) element_text(size = axis_title_size(latex_export)) else element_blank(),
        strip.text.y = element_text(size = axis_title_size(latex_export)),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.background = element_rect(fill = "white", colour = NA)
      )
  })

  # Stack the metric plots vertically
  # Adjust rel_heights if you want different heights per row
  p <- plot_grid(plotlist = plots_per_metric,
                 ncol = 1,
                 align = "v",
                 rel_heights = c(1, rep(0.916, length(name_list) - 1)))
  return(p)
}
