# Summary statistics and LaTeX table rows.

myFormat <- function(num, precision = 3) {
  return(formatC(round(num, precision), digits = precision, format = "f"))
}

formatNum <- function(num, precision = 2) {
  return(myFormat(num, precision))
}

# avg_time with timeouts counted as the time limit and failed runs ignored
time_with_timeouts <- function(df, time_col = "avg_time", timeout_time = cfg$timelimit) {
  times <- ifelse(df$timeout, timeout_time, df[[time_col]])
  return(ifelse(df$failed, NA, times))
}

get_gmean_time <- function(df, time_col = "avg_time") {
  return(gm_mean(time_with_timeouts(df, time_col), na.rm = T))
}

# Geometric mean quality of alg1 relative to alg2 on the common instances
compare_mean_quality <- function(alg1, alg2, objective = "avg_km1") {
  filtered <- filterData(list(alg1, alg2), verbose = F)
  return(gm_mean(filtered[[1]][[objective]]) / gm_mean(filtered[[2]][[objective]]))
}

# Prints one table row per algorithm: quality relative to the first algorithm, running time
# relative to the first algorithm and percentage of solved (feasible) instances.
# Only instances where no algorithm failed are considered.
printTable <- function(data, tags = c(), objective = "avg_km1") {
  filtered <- filterData(data, tags)
  all_graphs <- instance_keys(filtered[[1]])
  ok <- Reduce(`&`, lapply(filtered, function(d) !d$failed))
  if (any(!ok)) {
    cat("instances with fails: ", paste(gsub("\r", "/", all_graphs[!ok]), collapse = ", "), "\n", sep = "")
  }
  filtered <- lapply(filtered, function(d) d[ok,])

  baseline <- filtered[[1]]
  base_time <- gm_mean(time_with_timeouts(baseline), na.rm = T)
  for (i in seq_along(filtered)) {
    tmp_df <- filtered[[i]]
    mean_time <- gm_mean(time_with_timeouts(tmp_df), na.rm = T)
    solved_instances <- 100 * sum(!tmp_df$infeasible, na.rm = T) / nrow(tmp_df)
    common_solved <- (!tmp_df$infeasible) & (!baseline$infeasible)
    common_solved <- common_solved %in% TRUE
    relative_quality <- gm_mean(tmp_df[common_solved, objective] / baseline[common_solved, objective], na.rm = T)
    cat(algo_name(tmp_df), " & ", myFormat(relative_quality), " & ", myFormat(mean_time / base_time), " & ",
        myFormat(solved_instances, 2), "\\,\\% \\\\", "\n", sep = "")
  }
}

# Prints one table row per algorithm with the mean running time and the percentage of solved
# instances, for each entry of `tags` (an entry can be a vector of several tags).
printTableRT <- function(data, tags = list(), filter = T) {
  filtered <- if (filter) filterData(data, unlist(tags)) else data
  # the running time is only compared on instances where no algorithm failed
  ok_keys <- Reduce(base::intersect, lapply(filtered, function(d) instance_keys(d[!d$failed,])))
  for (i in seq_along(filtered)) {
    cat(algo_name(filtered[[i]]), sep = "")
    for (t in tags) {
      f <- filtered[[i]]
      f <- f[f$tag %in% t,]
      mean_time <- get_gmean_time(f[instance_keys(f) %in% ok_keys,])
      total <- sum(!f$failed & !f$timeout, na.rm = T)
      solved_instances <- 100 * sum(!f$infeasible & !f$failed & !f$timeout, na.rm = T) / total
      cat(" & ", myFormat(mean_time, precision = 2), "\\,s & ", myFormat(solved_instances, 2), "\\,\\%", sep = "")
    }
    cat("\\\\\n", sep = "")
  }
}

# Prints the geometric mean running time per algorithm for each entry of `tags` and in total.
printTimeTable <- function(data, tags = list(), time_col = "avg_time") {
  for (d in data) {
    values <- sapply(tags, function(t) formatNum(get_gmean_time(d[d$tag %in% t,], time_col)))
    cat(algo_name(d), values, formatNum(get_gmean_time(d, time_col)), sep = " & ")
    cat("\\\\\n")
  }
}
