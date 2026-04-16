library(reshape2)

histogram_plots <- function(data,
                            tag_list,
                            name_list,
                            tag_mapping,
                            name_mapping,
                            latex_export = FALSE,
                            small_size = FALSE) {

  # Sanity checks
  stopifnot(is.data.frame(data))
  stopifnot(all(tag_list %in% unique(data$tag)))
  stopifnot(all(name_list %in% names(data)))
  stopifnot(all(tag_list %in% names(tag_mapping)))
  stopifnot(all(name_list %in% names(name_mapping)))

  # Filter data to relevant tags only
  df <- data[data$tag %in% tag_list, , drop = FALSE]

  # Ensure factors with desired ordering
  df$tag <- factor(df$tag, levels = tag_list)

  # We'll create a "metric" factor matching name_list top-to-bottom
  # by reshaping to long format
  long_df <- melt(df,
                  id.vars = setdiff(names(df), name_list),
                  measure.vars = name_list,
                  variable.name = "metric",
                  value.name = "value")
  long_df$metric <- factor(long_df$metric, levels = rev(name_list))  # top-to-bottom
  str(long_df)

  metric_labeller <- function(labels) {
    sapply(labels, function(t) name_mapping[[t]])
  }

  tag_labeller <- function(labels) {
    sapply(labels, function(t) tag_mapping[[t]])
  }

  # Build base plot
  p <- ggplot(long_df, aes(x = value)) +
    geom_histogram(color = "black", fill = palette[[2]], bins = 30) +
    facet_grid(
      rows = vars(metric),
      cols = vars(tag),
      scales = "free_x",
      labeller = labeller(
        metric = metric_labeller,
        tag    = tag_labeller
      )
    ) +
    labs(
      x = NULL,  # per-row axis label not printed; metric is on the strip
      y = NULL
    ) +
    create_theme(latex_export, small_size, legend_position = "none") +
    theme(
      strip.placement = "outside",
      strip.text.x = element_text(size = axis_title_size(latex_export)),
      strip.text.y = element_text(size = axis_title_size(latex_export)),
      axis.title.x = element_blank(),
      axis.title.y = element_blank(),
      panel.background = element_rect(fill = "white", colour = NA)
    )

  return(p)
}
