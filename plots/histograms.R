library(ggplot2)
library(reshape2)
library(patchwork)

histogram_plots <- function(data,
                            tag_list,
                            name_list,
                            tag_mapping,
                            name_mapping,
                            latex_export = FALSE,
                            small_size = FALSE) {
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

    ggplot(df_m, aes(x = value)) +
      geom_histogram(
        color = "black",
        fill  = palette[[2]],
        bins  = 30
      ) +
      facet_grid(
        rows = vars(metric),
        cols = vars(tag),
        # scales = "free_x",    # free x-scale within this metric across tags
        labeller = labeller(
          metric = metric_labeller,
          tag    = tag_labeller
        )
      ) +
      labs(x = NULL, y = NULL) +
      create_theme(latex_export, small_size, legend_position = "none") +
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
                 rel_heights = c(1, rep(0.9, length(name_list) - 1)))
  return(p)
}
