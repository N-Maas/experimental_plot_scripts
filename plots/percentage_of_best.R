
percentage_of_best_plot <- function(dataframes,
                                    objective,
                                    graphclass_order = NULL,
                                    text_angle = 15,
                                    latex_export = F,
                                    small_size = F) {
  result <- computeRatios(dataframes, objective)
  print(result)

  if ( !is.null(graphclass_order) ) {
    result$graphclass <- factor(result$graphclass, levels = graphclass_order)
  }

  # Create y-axis ticks
  if( small_size ) {
    y_scale = scale_y_continuous(breaks=c(0.01,0.2,0.4,0.6,0.8,1.0))
  } else {
    y_scale = scale_y_continuous(breaks=c(0.01,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1.0))
  }
  
  # Create Percentage of Best Plot
  percentage = ggplot(result, aes(x=graphclass, y=fraction)) +
    geom_bar(aes(x=graphclass, y=fraction, fill=algorithm), stat = "identity") +
    # stat_boxplot(aes(color = algorithm), geom ='errorbar', width = 0.6) +
    # geom_boxplot(aes(color=algorithm), outlier.shape = NA, alpha = 0.5) +
    # geom_text(aes(x = algorithm, y = 0, label=round(gmean_time, 2), group = algorithm), result_gmean, 
    #           size = plot_text_size(latex_export),  position = position_dodge(width=0.75)) +
    y_scale +
    theme_bw(base_size = 10) +
    scale_color_manual(values=algo_color_mapping, drop = F) +
    scale_fill_manual(values=algo_color_mapping, drop = F) +
    labs(x="", y=paste("Fraction of best instances", sep=" ")) +
    create_theme(latex_export, small_size, legend_position = "none", x_axis_text_angle = text_angle, x_axis_text_hjust = 1)

  return(percentage)
}

computeRatios <- function(dataframes, objective) {
  for(i in 1:length(dataframes)) {
    # Account for zero values
    dataframes[[i]] = dataframes[[i]] %>% mutate(!!(rlang::sym(objective)) := ifelse(!!(rlang::sym(objective)) %==% 0, 1, !!(rlang::sym(objective))))
    # Correct sort order
    dataframes[[i]] = dataframes[[i]][with(dataframes[[i]], order(graph,k)), ]
  }

  # Sanity checks
  for(i in 2:length(dataframes)) {
    stopifnot( !is.null(dataframes[[i]]$graphclass) )
    stopifnot(dataframes[[1]]$graph == dataframes[[i]]$graph, 
              dataframes[[1]]$graphclass == dataframes[[i]]$graphclass, 
              dataframes[[1]]$k == dataframes[[i]]$k)
  }

  # Find minima
  global_mins_min = dataframes[[1]][[objective]]
  for(i in 2:length(dataframes)) {
    global_mins_min = pmin(global_mins_min, dataframes[[i]][[objective]])
  }

  # tie breaking: distribute evenly among algorithms if multiple algorithms found the best solution
  global_num_min = c(0)
  for(i in 1:length(dataframes)) {
    algorithm = dataframes[[i]]$algorithm[[1]]
    dataframes[[i]]$is_best = dataframes[[i]][[objective]] == global_mins_min
    global_num_min = ifelse(dataframes[[i]]$is_best, global_num_min + 1, global_num_min)
  }

  # Compute result
  graphclasses <- unique(dataframes[[1]]$graphclass)
  result <- data.frame(algorithm = character(),
                       fraction = double(),
                       graphclass = character())

  for(i in 1:length(dataframes)) {
    for(gclass in graphclasses) {
      is_class = (dataframes[[i]]$graphclass == gclass)
      tmp_df <- data.frame(algorithm = dataframes[[i]]$algorithm[[1]],
                           fraction = sum(ifelse(is_class & dataframes[[i]]$is_best, 1.0 / global_num_min, 0)) / sum(ifelse(is_class, 1, 0)),
                           graphclass = gclass)
      result <- rbind(result, tmp_df)
    }
  }
  return(result)
}
