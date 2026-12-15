# Aggregation of the individual runs (seeds) of an instance.
#
# An aggregation is described by `make_aggreg(...)`. For each statistic (min, avg, max, sd, median)
# a list of columns is given; the result column is named "<stat>_<name>". Columns can be renamed
# by giving them a name, e.g. avg = c(time = "totalPartitionTime") results in "avg_time".
# Columns that do not exist in the input are skipped, so a single aggregation can be used for
# all kinds of result files. Accessing such a column later (e.g. in a plot) raises an error.
#
# `times` lists running time columns; they result in "<stat>_<name>_time" for every statistic
# in `time_stats` (e.g. "coarsening" -> "avg_coarsening_time").
#
# `derived` is a named list of expressions that are evaluated per group (dplyr::summarise
# semantics). They are skipped if a referenced column does not exist, e.g.
#   derived = rlang::exprs(avg_rebalancing_time = mean(rebalance + rebalance_lp, na.rm = TRUE))
#
# `base` extends an existing aggregation: the new entries are added, entries with the same
# result name are overwritten.
#
# For full flexibility, a plain function data.frame -> data.frame can be used instead (as before,
# applied via ddply to each group).

agg_min <- function(x) suppressWarnings(min(x, na.rm = TRUE))
agg_max <- function(x) suppressWarnings(max(x, na.rm = TRUE))
agg_avg <- function(x) mean(x, na.rm = TRUE)
agg_sd <- function(x) sd(x, na.rm = TRUE)
agg_median <- function(x) median(x, na.rm = TRUE)
agg_stat_functions <- list(min = quote(agg_min), avg = quote(agg_avg), max = quote(agg_max),
                           sd = quote(agg_sd), median = quote(agg_median))

# c("a", b = "c") -> list(a = "a", b = "c")
named_columns <- function(cols) {
  if (length(cols) == 0) {
    return(list())
  }
  result_names <- names(cols)
  if (is.null(result_names)) {
    result_names <- cols
  }
  result_names[result_names == ""] <- cols[result_names == ""]
  return(setNames(as.list(cols), result_names))
}

make_aggreg <- function(min = NULL, avg = NULL, max = NULL, sd = NULL, median = NULL,
                        times = NULL, time_stats = c("avg"), derived = list(), base = NULL) {
  entries <- if (is.null(base)) list() else base$entries
  add_stat <- function(entries, stat, cols, suffix = "") {
    for (col in names(cols <- named_columns(cols))) {
      entries[[paste0(stat, "_", col, suffix)]] <- list(stat = stat, column = cols[[col]])
    }
    return(entries)
  }
  stats <- list(min = min, avg = avg, max = max, sd = sd, median = median)
  for (stat in names(stats)) {
    entries <- add_stat(entries, stat, stats[[stat]])
  }
  for (stat in time_stats) {
    entries <- add_stat(entries, stat, times, suffix = "_time")
  }
  for (name in names(derived)) {
    entries[[name]] <- list(expr = derived[[name]])
  }
  return(structure(list(entries = entries), class = "aggreg_spec"))
}

# Builds the summarise expressions for the columns available in `data`
aggreg_expressions <- function(spec, columns) {
  exprs <- list()
  skipped <- c()
  for (name in names(spec$entries)) {
    entry <- spec$entries[[name]]
    if (!is.null(entry$expr)) {
      expr <- entry$expr
      if (all(all.vars(expr) %in% columns)) {
        exprs[[name]] <- expr
      } else {
        skipped <- c(skipped, name)
      }
    } else if (entry$column %in% columns) {
      exprs[[name]] <- call(as.character(agg_stat_functions[[entry$stat]]),
                            call("as.numeric", as.name(entry$column)))
    } else {
      skipped <- c(skipped, name)
    }
  }
  return(list(exprs = exprs, skipped = skipped))
}

aggregate_runs <- function(data, aggreg, group_cols) {
  group_cols <- intersect(group_cols, colnames(data))
  if (is.function(aggreg)) {
    return(ddply(data, group_cols, aggreg))
  }
  stopifnot(inherits(aggreg, "aggreg_spec"))
  built <- aggreg_expressions(aggreg, colnames(data))
  exprs <- c(built$exprs, list(timeout = quote(all(as.logical(timeout))),
                               failed = quote(all(as.logical(failed)))))
  result <- data %>%
    group_by(across(all_of(group_cols))) %>%
    summarise(!!!exprs, .groups = "drop")
  return(as.data.frame(result))
}

# Default aggregation: covers the usual output columns of Mt-KaHyPar and other partitioners
# (missing columns are skipped).
default_aggreg <- make_aggreg(
  min = c("km1", "cut", "soed", "imbalance", total_time = "totalPartitionTime"),
  avg = c("km1", "cut", "soed", "imbalance", "initial_km1", "initial_cut", "level_1_cut", "level_2_cut",
          total_time = "totalPartitionTime", time = "totalPartitionTime"),
  times = c("preprocessing", "community_detection", "coarsening", "initial_partitioning", "refinement",
            lp = "label_propagation", "fm", "global_fm", "batch_uncontractions",
            flow = "flow_refinement_scheduler", "construct_flow_network", flow_cutter = "hyper_flow_cutter",
            "apply_moves", "region_growing", "rebalance")
)

# Compatibility with the old names
csv_aggreg <- default_aggreg
timing_aggreg <- default_aggreg

# Prepares the raw data, aggregates the runs and computes the validity columns.
#   timeout:    all runs of the instance timed out
#   failed:     all runs of the instance failed
#   infeasible: no balanced solution was found
#   invalid:    any of the above
aggreg_data <- function(data, timelimit = cfg$timelimit, epsilon = NULL, seeds = cfg$max_seed,
                        aggreg = default_aggreg, group_cols = cfg$group_cols) {
  if (!is.null(epsilon) || !("epsilon" %in% colnames(data))) {
    data$epsilon <- if (is.null(epsilon)) cfg$default_epsilon else epsilon
  }
  if (!("num_threads" %in% colnames(data))) {
    data$num_threads <- 1
  }
  if (!("tag" %in% colnames(data))) {
    data$tag <- "untagged"
  }
  if ("seed" %in% colnames(data)) {
    data <- data[data$seed <= seeds,]
  }
  data$failed <- if ("failed" %in% colnames(data)) as_flag(data$failed) else FALSE
  csv_timeout <- if ("timeout" %in% colnames(data)) as_flag(data$timeout) else FALSE
  data$totalPartitionTime <- as.numeric(data$totalPartitionTime)
  data$timeout <- !data$failed & (csv_timeout | (!is.na(data$totalPartitionTime) & data$totalPartitionTime >= timelimit))

  objectives <- intersect(cfg$objectives, colnames(data))
  # Invalidate all objectives of imbalanced solutions
  imbalanced <- data$imbalance > data$epsilon + .Machine$double.eps
  for (obj in objectives) {
    data[[obj]] <- ifelse(imbalanced | data$timeout | data$failed, NA, data[[obj]])
  }
  data$imbalance <- ifelse(data$timeout, 1.0, data$imbalance)
  data$totalPartitionTime <- ifelse(data$timeout | data$failed, NA, data$totalPartitionTime)

  data <- aggregate_runs(data, aggreg, group_cols)

  # Instances without a valid solution get an infinite objective
  stat_cols <- grep(paste0("^(min|avg|max|sd|median)_(", paste(cfg$objectives, collapse = "|"), ")$"),
                    colnames(data), value = TRUE)
  for (col in stat_cols) {
    data[[col]] <- ifelse(is.na(data[[col]]), Inf, data[[col]])
  }
  if ("min_imbalance" %in% colnames(data)) {
    data$infeasible <- data$min_imbalance > data$epsilon + .Machine$double.eps & !data$failed &
      (data$min_imbalance != 1.0 | data$avg_time < timelimit)
    data$infeasible <- data$infeasible %in% TRUE
    data$invalid <- data$failed | data$infeasible | data$timeout
  } else {
    data$invalid <- data$failed | data$timeout
  }
  return(data)
}

# "yes"/"no", "true"/"false", 1/0 or logical -> logical
as_flag <- function(x) {
  if (is.logical(x)) {
    return(x %in% TRUE)
  }
  return(tolower(as.character(x)) %in% c("yes", "true", "1", "t"))
}
