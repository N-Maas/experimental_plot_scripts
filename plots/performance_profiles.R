lam_trans = function() trans_new('lam',
                                 transform = function(x) -1 * x ^ -0.25,
                                 inverse = function(x) 1/(x^4)) 

performance_plot <- function(dataframes, 
                            objective = "avg_km1", 
                            effectivenes_test = F, 
                            hide_y_axis_title = F,
                            hide_x_axis_title = F,
                            show_infeasible_tick = T,
                            show_timeout_tick = T,
                            widths = c(4,2,1,1),
                            title = NULL,
                            legend_top_margin = 0,
                            legend_col = 2,
                            show_legend = TRUE,
                            small_legend = F,
                            small_ticks = F,
                            latex_export = F,
                            small_size = F,
                            sparse_ticks = F,
                            markers = F,
                            marker_count = 8,
                            marker_gap = 0.016,
                            linetypes = markers) {
  
  # Compute Performance Profile Plots
  worst_ratio <- computeWorstRatioForAllFiltered(dataframes, objective = objective, effectivenes_test = effectivenes_test)
  performance_profile = computePerformanceProfile(dataframes, objective,  
                                                  worst_ratio = worst_ratio,
                                                  effectivenes_test = effectivenes_test)
  plot_km1_quality <-  performanceProfilePlot(performance_profile,
                                              worst_ratio = worst_ratio,
                                              hide_y_axis_title = hide_y_axis_title,
                                              hide_x_axis_title = hide_x_axis_title,
                                              show_infeasible_tick = show_infeasible_tick,
                                              show_timeout_tick = show_timeout_tick,
                                              widths = widths,
                                              title = title,
                                              legend_col = legend_col,
                                              show_legend = show_legend,
                                              small_legend = small_legend,
                                              small_ticks = small_ticks,
                                              latex_export = latex_export,
                                              small_size = small_size,
                                              sparse_ticks = sparse_ticks,
                                              markers = markers,
                                              marker_count = marker_count,
                                              marker_gap = marker_gap,
                                              linetypes = linetypes) 
  return(plot_km1_quality)
}

performance_plot_legend <- function(dataframes, 
                                   legend_col = NULL,
                                   latex_export = F,
                                   small_size = F,
                                   markers = F,
                                   linetypes = markers) {
  
  # Compute Performance Profile Plots
  worst_ratio <- computeWorstRatioForAllFiltered(dataframes, objective = "avg_km1", effectivenes_test = F)
  performance_profile = computePerformanceProfile(dataframes, "avg_km1",  
                                                  effectivenes_test = F,
                                                  worst_ratio = worst_ratio)
  plot_km1_quality <-  performanceProfilePlot(performance_profile,
                                              worst_ratio = worst_ratio,
                                              hide_y_axis_title = FALSE,
                                              hide_x_axis_title = FALSE,
                                              show_infeasible_tick = FALSE,
                                              show_timeout_tick = FALSE,
                                              widths = c(3,2,1,1),
                                              legend_col = legend_col,
                                              show_legend = T,
                                              latex_export = latex_export,
                                              small_size = small_size,
                                              markers = markers,
                                              linetypes = linetypes) 
  
  leg <- extract_legend(plot_km1_quality)
  return(grob_as_ggplot(leg))
}

performanceProfilePlot = function(profile_plots,
                                  hide_y_axis = F,
                                  hide_y_axis_title = F,
                                  hide_x_axis_title = F,
                                  show_infeasible_tick = T,
                                  show_timeout_tick = T,
                                  worst_ratio = 999999999,
                                  widths = c(4,2,1,1),
                                  legend_col = NULL,
                                  title = NULL,
                                  show_legend = T,
                                  small_legend = F,
                                  small_ticks = F,
                                  latex_export = F,
                                  small_size = F,
                                  sparse_ticks = F,
                                  markers = F,
                                  marker_count = 8,
                                  marker_gap = 0.016,
                                  linetypes = markers) {
  if ( ( show_infeasible_tick | show_timeout_tick ) & length(widths) < 4  ) {
    widths <- c(widths,1)
  }
  
  profile_plots$plotted_tau <- as.numeric(lapply(profile_plots$tau, FUN = plotted_tau, worst_ratio, widths))
  
  if ( is.null(legend_col) ) {
    legend_col <- 4
    if ( latex_export ) {
      legend_col <- 2
    } 
  }
  
  if( small_size | sparse_ticks ) {
    y_breaks = c(0.0,0.2,0.4,0.6,0.8,1.0)
  } else {
    y_breaks = c(0.0,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1.0)
  }
  x_breaks = c(1.0,1.05,1.1,1.5,2)
  x_labels = c(1.0,1.05,1.1,1.5,2)
  
  base_10 <- max(floor(log10(worst_ratio)),2)
  if (base_10 >= 4) {
    x_breaks <- c(x_breaks, 10^2, 10^base_10)
    x_labels <- c(x_labels, pow_text(10,2,latex_export), "")
  } else if (base_10 == 3) {
    x_breaks <- c(x_breaks, 10, 10^2, 10^base_10)
    x_labels <- c(x_labels, "", pow_text(10,2,latex_export), "")
  } else {
    x_breaks <- c(x_breaks, 10, 10^base_10)
    x_labels <- c(x_labels, "10", "")
  }
  x_limit <-  sum(widths) + 0.25
  if ( show_infeasible_tick | show_timeout_tick  ) {
    infeasible_value <- max(worst_ratio,100) + 1
    timeout_value <- max(worst_ratio,100) + 2
    reduce_limit <- F
    if ( !show_infeasible_tick ) {
      timeout_value <- infeasible_value
      profile_plots <- profile_plots %>% mutate(plotted_tau = 
                                                  ifelse(tau > max(worst_ratio,100), plotted_tau(infeasible_value, worst_ratio, widths), plotted_tau))
      reduce_limit <- T
    } else if ( !show_timeout_tick ) {
      timeout_value <- infeasible_value
      profile_plots <- profile_plots %>% mutate(plotted_tau = 
                                                  ifelse(tau > max(worst_ratio,100), plotted_tau(infeasible_value, worst_ratio, widths), plotted_tau))
      reduce_limit <- T
    }
    if ( reduce_limit | !show_timeout_tick ) {
      x_limit <-  plotted_tau(infeasible_value + 1, worst_ratio, widths)
    }
    
    x_min <- ifelse(show_infeasible_tick, infeasible_value - 1, infeasible_value)
    x_max <- ifelse(show_timeout_tick, timeout_value + 1, infeasible_value + 1)
    x_breaks <- add_infeasible_break(x_breaks, infeasible_value, show_infeasible_tick, latex_export)
    x_labels <- add_infeasible_label(x_labels, infeasible_value, show_infeasible_tick, latex_export)
    x_breaks <- add_timeout_break(x_breaks, timeout_value, show_timeout_tick, latex_export)
    x_labels <- add_timeout_label(x_labels, timeout_value, show_timeout_tick, latex_export)
  } 
  
  p = ggplot(profile_plots, aes(x=plotted_tau, y=rho, color=algorithm)) +
    scale_y_continuous(breaks = y_breaks) +
    scale_x_continuous(breaks = as.numeric(lapply(x_breaks, FUN = plotted_tau, worst_ratio, widths)), labels = x_labels,
                       expand = c(0, 0), limits=c(-0.02,x_limit))
  
  x_ticks <- c(1.01,1.02,1.03,1.04,1.06,1.07,1.08,1.09,1.25,1.75)
  x_ticks <- as.numeric(lapply(x_ticks, FUN = plotted_tau, worst_ratio, widths))
  p = p +     
    annotate("segment", x=x_ticks, y=-0.065, xend=x_ticks, yend=-0.05, size=.5, col="black") +
    geom_vline(aes(xintercept=plotted_tau(1.01, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.02, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.03, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.04, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.06, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.07, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.08, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.09, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.25, worst_ratio, widths)), colour="grey", linetype="11", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(1.75, worst_ratio, widths)), colour="grey", linetype="11", size=.5)
  
  
  markers_df <- NULL
  if ( markers ) {
    line_df <- data.frame(algorithm = profile_plots$algorithm, x = profile_plots$plotted_tau, y = profile_plots$rho)
    markers_df <- sparse_markers(line_df, n = marker_count, x_range = c(0, sum(widths[1:3])))
    # visible area of the panel (x: scale limits without expansion, y: coord limits with default expansion)
    line_frame <- list(x_range = c(-0.02, x_limit), y_range = c(-0.05, 1.05), aspect = 2/(1+sqrt(5)))
  }

  p = p + geom_blank(data = profile_plots, aes(color=algorithm)) +
    (if (markers) algorithm_lines(line_df, markers_df, linetypes, 2*plot_line_size(latex_export), marker_gap, line_frame)
     else if (linetypes) geom_line(aes(color=algorithm, linetype=algorithm), size=2*plot_line_size(latex_export))
     else geom_line(aes(color=algorithm),size=2*plot_line_size(latex_export))) +
    theme_bw(base_size = 10) +
    expand_limits(y=c(0.0,1.0)) +
    coord_cartesian(ylim = c(0, 1), clip="off") +
    labs(x=ifelse(latex_export, "Quality Relative to Best $[\\tau]$", "Quality Relative to Best"), y="Fraction of Instances") +
    ggtitle(title) +
    scale_color_manual(values=algo_color_mapping, drop = F, limits = force) +
    create_theme(latex_export, small_ticks, small_size,  legend_position = "bottom", panel_grid_size = 0.5)
  
  p = p + geom_vline(aes(xintercept=plotted_tau(1.1, worst_ratio, widths)), colour="black", size=.5) +
    geom_vline(aes(xintercept=plotted_tau(2, worst_ratio, widths)), colour="black", size=.5) 
  if ( show_infeasible_tick | show_timeout_tick ) {
    p = p + geom_vline(aes(xintercept=plotted_tau(10^base_10, worst_ratio, widths)), colour="black", size=.5) 
  }

  if ( linetypes ) {
    p = p + linetype_scale()
  }
  if ( markers ) {
    p = add_markers(p, markers_df, latex_export)
  }
  
  if(hide_y_axis_title) {
    p =  p  +  theme(axis.title.y = element_blank(),
                     axis.text.y = element_blank())
  }
  if(hide_x_axis_title) {
    p =  p  +  theme(axis.title.x = element_blank())
  }
  
  if (!show_legend) {
    p = p + theme(legend.position = "none")
  } else {
    p = p + theme(legend.text = element_text(size = legend_text_size(latex_export, small_size | small_legend), margin = margin(l=4, r=8)))
  }
  
  # line types need longer legend keys to be recognizable
  key_scale <- if (linetypes) 1.6 else 1
  if (small_size) {
    guide_args <- list(title=NULL, ncol = legend_col, byrow = F,keyheight = .5, keywidth = .55 * key_scale, title.hjust=0)
  } else {
    guide_args <- list(title=NULL, ncol = legend_col, byrow = F,keyheight = .7, keywidth = 1 * key_scale, title.hjust=0)
  }
  p = p + algorithm_guides(guide_args, markers, levels(droplevels(as.factor(profile_plots$algorithm))), latex_export)
  
  return(p)
}

computeWorstRatioForAllFiltered = function(dataframes, objective,
                                           effectivenes_test = F){
  
  for(i in 1:length(dataframes)) {
    # account for zero values
    dataframes[[i]] = dataframes[[i]] %>% mutate(!!(rlang::sym(objective)) := ifelse(!!(rlang::sym(objective)) %==% 0, 1, !!(rlang::sym(objective))))
    # correct sort order
    if ( effectivenes_test ) {
      dataframes[[i]] = dataframes[[i]][with(dataframes[[i]], order(graph,k,instance)), ]
    } else {
      dataframes[[i]] = dataframes[[i]][with(dataframes[[i]], order(graph,k)), ]
    }
    dataframes[[i]]$ratio = -1
  }
  
  #sanity checks
  for(i in 2:length(dataframes)) {
    if ( effectivenes_test ) {
      stopifnot(dataframes[[1]]$graph == dataframes[[i]]$graph, 
                dataframes[[1]]$k == dataframes[[i]]$k, 
                dataframes[[1]]$instance == dataframes[[i]]$instance)
    } else {
      stopifnot(dataframes[[1]]$graph == dataframes[[i]]$graph, 
                dataframes[[1]]$k == dataframes[[i]]$k)
    }
  }
  
  worst_ratio = 0
  # find minima
  global_mins_min = dataframes[[1]][[objective]]
  for(i in 2:length(dataframes)) {
    global_mins_min = pmin(global_mins_min, dataframes[[i]][[objective]])
  }
  
  # compute ratios
  for(i in 1:length(dataframes)) {
    dataframes[[i]]$ratio = dataframes[[i]][[objective]] / global_mins_min
  }
  for(i in 1:length(dataframes)) {
    worst_ratio = max(c(worst_ratio,dataframes[[i]][dataframes[[i]]$ratio < Inf,]$ratio),na.rm = T)
  }
  
  return(worst_ratio)
}

computePerformanceProfile = function(dataframes, 
                                     objective,
                                     effectivenes_test = F,
                                     worst_ratio){
  for(i in 1:length(dataframes)) {
    # Account for zero values
    dataframes[[i]] = dataframes[[i]] %>% mutate(!!(rlang::sym(objective)) := ifelse(!!(rlang::sym(objective)) %==% 0, 1, !!(rlang::sym(objective))))
    # Correct sort order
    if ( effectivenes_test ) {
      dataframes[[i]] = dataframes[[i]][with(dataframes[[i]], order(graph,k,instance)), ]
    } else {
      dataframes[[i]] = dataframes[[i]][with(dataframes[[i]], order(graph,k)), ]
    }
  }
  
  #Sanity checks
  for(i in 2:length(dataframes)) {
    if ( effectivenes_test ) {
      stopifnot(dataframes[[1]]$graph == dataframes[[i]]$graph, 
                dataframes[[1]]$k == dataframes[[i]]$k, 
                dataframes[[1]]$instance == dataframes[[i]]$instance)
    } else {
      stopifnot(dataframes[[1]]$graph == dataframes[[i]]$graph, 
                dataframes[[1]]$k == dataframes[[i]]$k)
    }
  }
  
  # Find minima
  global_mins_min = dataframes[[1]][[objective]]
  for(i in 2:length(dataframes)) {
    global_mins_min = pmin(global_mins_min, dataframes[[i]][[objective]])
  }
  
  # Compute ratios
  for(i in 1:length(dataframes)) {
    dataframes[[i]]$ratio =  dataframes[[i]][[objective]] / global_mins_min
  }
  
  
  # Set a large infeasible ratio for infeasible solutions
  infeasible_value = max(worst_ratio,100) + 1
  timeout_value = max(worst_ratio,100) + 2
  for(i in 1:length(dataframes)) {
    dataframes[[i]] = dataframes[[i]] %>% mutate(ratio = ifelse(timeout == TRUE & !is.na(timeout), timeout_value, ratio)) %>%
                                          mutate(ratio = ifelse(infeasible == TRUE & !is.na(infeasible), infeasible_value, ratio)) %>%
                                          mutate(ratio = ifelse(failed == TRUE & !is.na(failed), infeasible_value, ratio))
  }
  
  # The result
  result = data.frame(algorithm= character(0), n =integer(0), rho = numeric(0), tau= numeric(0))
  
  # First plot frame 1.0 - 1.1 in 0.01 steps
  first_window_seq = seq(from=1, to=1.1, by=0.001)
  for(i in 1:length(dataframes)) {
    for (tau in first_window_seq){
      temp_result = (dataframes[[i]] %>% tally(as.numeric(ratio) %<=% as.numeric(tau)))
      temp_result$rho = as.numeric(temp_result$n) / nrow(dataframes[[i]])
      temp_result$tau = tau
      temp_result$algorithm = as.factor(unique(dataframes[[i]]$algorithm))
      result = rbind(result,temp_result)
    }
  }
  
  # Second plot frame 1.1 - 2.0 in 0.1 steps
  second_window_seq = seq(from=1.1, to=2.0, by=0.01)
  for(i in 1:length(dataframes)) {
    for (tau in second_window_seq){
      temp_result = (dataframes[[i]] %>% tally(as.numeric(ratio) %<=% as.numeric(tau)))
      temp_result$rho = as.numeric(temp_result$n) / nrow(dataframes[[i]])
      temp_result$tau = tau
      temp_result$algorithm = as.factor(unique(dataframes[[i]]$algorithm))
      result = rbind(result,temp_result)
    }
  }
  
  # Third plot frame part 1
  third_window_seq = seq(from=2.0, to=max(100,min(worst_ratio,500)), by=1)
  for(i in 1:length(dataframes)) {
    for (tau in third_window_seq){
      temp_result = (dataframes[[i]] %>% tally(as.numeric(ratio) %<=% as.numeric(tau)))
      temp_result$rho = as.numeric(temp_result$n) / nrow(dataframes[[i]])
      temp_result$tau = tau
      temp_result$algorithm = as.factor(unique(dataframes[[i]]$algorithm))
      result = rbind(result,temp_result)
    }
  }
  
  # Fourth plot frame part 2
  if ( worst_ratio > 500  ) {
    fourth_window_seq = seq(from=min(worst_ratio,500), to=worst_ratio, by=100)
    df = foreach (i = 1:length(dataframes),.combine=rbind) %dopar% {
      tmp = data.frame(algorithm= character(0), n =integer(0), rho = numeric(0), tau= numeric(0))
      for (tau in fourth_window_seq){
        temp_result = (dataframes[[i]] %>% tally(as.numeric(ratio) %<=% as.numeric(tau)))
        temp_result$rho = as.numeric(temp_result$n) / nrow(dataframes[[i]])
        temp_result$tau = tau
        temp_result$algorithm = as.factor(unique(dataframes[[i]]$algorithm))
        tmp = rbind(tmp,temp_result)
      }
      return(tmp)
    }  
  }
  
  # Fifth plot frame part 2
  fifth_window_seq = seq(from=max(100,worst_ratio), to=timeout_value+1, by=0.01)
  df = foreach (i = 1:length(dataframes),.combine=rbind) %dopar% {
    tmp = data.frame(algorithm= character(0), n =integer(0), rho = numeric(0), tau= numeric(0))
    for (tau in fifth_window_seq){
      temp_result = (dataframes[[i]] %>% tally(as.numeric(ratio) %<=% as.numeric(tau)))
      temp_result$rho = as.numeric(temp_result$n) / nrow(dataframes[[i]])
      temp_result$tau = tau
      temp_result$algorithm = as.factor(unique(dataframes[[i]]$algorithm))
      tmp = rbind(tmp,temp_result)
    }
    return(tmp)
  }  
  
  result = rbind(df, result)
  
  # have the ones only once
  ones = result[result$rho %==% 1.0 & result$tau > 1.001,]
  ones = ones[with(ones, order(tau)), ]
  ones = ones[!duplicated(ones[c("algorithm","rho")]),]
  
  result = result[result$rho %!=% 1.0 | result$tau %<=% 1.001,]
  result = rbind(result, ones)
  return(result)
} 

plotted_tau <- function(tau, worst_ratio, widths) {
  worst_ratio <- max(100, worst_ratio)
  if ( tau <= 1.1 ) {
    return( widths[1] * ( (tau - 1) / 0.1) )
  } else if ( tau > 1.1 & tau <= 2 ) {
    return(widths[1] + widths[2] * ( ( tau - 1.1 ) / 0.9 ) )
  } else if ( tau > 2 & tau <= worst_ratio ) {
    return(sum(widths[1:2]) + widths[3] * ( log10( 1 + tau - 2 ) / log10(1 + worst_ratio - 2) ) )
  } else if (length(widths) == 4) {
    return(sum(widths[1:3]) + widths[4] * ( ( tau - worst_ratio ) / 2 ) )
  } else {
    return(sum(widths[1:3]) + ( ( tau - worst_ratio ) / 2 ) )
  }
}


timeout_plot <- function(dataframes,
                         objective = "avg_km1",
                         time_limit = 28800,
                         show_legend = T,
                         to_latex = F,
                         small_ticks = F,
                         small_size = F) {
  
  data = data.frame(algorithm= character(0), graph = character(0), k = integer(0), avg_time = double(0), obj = double(0))
  for ( df in dataframes ) {
    data <- rbind(data, df[,c("algorithm","graph","k","avg_time",objective)])
  }
  data <- data[order(data$avg_time),]
  
  best_obj <- hash()
  best_algo <- hash()
  best_cnt <- hash()
  algo_cnt <- hash()
  result = data.frame(algorithm= character(0), time = double(0), best = integer(0), cnt = integer(0))
  for ( algo in levels(factor(data$algorithm)) ) {
    algo_cnt[algo] <- 0
    best_cnt[algo] <- 0
  }
  for ( row in 1:nrow(data) ) {
    algo <- data[row,"algorithm"]
    graph <- data[row,"graph"]
    k <- data[row,"k"]
    time <- data[row,"avg_time"]
    obj <- data[row, objective]
    
    key <- paste(graph,k)
    algo_c <- get(algo, algo_cnt) + 1
    algo_cnt[algo] <- algo_c
    new_best <- F
    if ( has.key(key, best_obj) ) {
      other_obj <- get(key, best_obj)
      other_algo <- get(key, best_algo)
      if ( obj < other_obj  ) {
        new_best <- T
        best_c <- get(other_algo, best_cnt)
        c <- get(other_algo, algo_cnt)
        result <- rbind(result, data.frame(algorithm = other_algo, time = time, best = best_c - 1, cnt = c))
        best_cnt[other_algo] <- best_c - 1
      }
    } else {
      new_best <- T
    }
    
    best_c <- get(algo, best_cnt)
    if ( new_best ) {
      best_obj[key] <- obj
      best_algo[key] <- algo
      best_c <- best_c + 1
      best_cnt[algo] <- best_c
    }
    result <- rbind(result, data.frame(algorithm = algo, time = time, best = best_c, cnt = algo_c))
  }
  for ( algo in levels(factor(data$algorithm)) ) {
    result <- rbind(result, data.frame(algorithm = algo, time = time_limit, best = get(algo, best_cnt), cnt = nrow(dataframes[[1]])))
  }
  result$rel_best <- result$best / nrow(dataframes[[1]])
  result$rel_cnt <- result$cnt / nrow(dataframes[[1]])
  
  p = ggplot(result, aes(x=time, y=rel_best, color=algorithm)) +
    scale_x_continuous(trans = pseudo_log_trans(base = 10), breaks = c(0, 10^seq(0,log10(time_limit)), time_limit)) +
    scale_y_continuous(breaks = c(0,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1.0), 
                       labels = c("0.00","0.10","0.20","0.30","0.40","0.50","0.60","0.70","0.80","0.90","1.00")) +
    geom_line(aes(y=rel_cnt), alpha = 0.5, linetype = "dashed") + 
    geom_line(size=2*plot_line_size(to_latex)) + 
    theme_bw(base_size = 10) +
    expand_limits(x = c(0,0), y=c(0.0,1.0)) +
    # coord_cartesian(ylim = c(0, 1), clip="off") +
    labs(x="Time Limit in Seconds", y="Fraction of Best Solutions") +
    scale_color_manual(values=algo_color_mapping, drop = F, limits = force) + 
    create_theme(to_latex, small_ticks, small_size, legend_position = "bottom", panel_grid_size = 0.5)
  
  if (!show_legend) {
    p = p + theme(legend.position = "none")
  }
  
  return(p) 
}
