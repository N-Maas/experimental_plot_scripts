# Reading result files and managing the algorithm registry.
#
# Typical usage:
#   read_data("default.csv", "Mt-KaHyPar")                       # registers "Mt-KaHyPar"
#   read_data("q.csv", c("Mt-KaHyPar-Q", "Quality"), color = 3)  # same data under two names
#   read_data(c(hg = "a-hg.csv", irregular = "a-irr.csv"), "A")  # files tagged by their names
#   data <- get_data(c("Mt-KaHyPar", "Mt-KaHyPar-Q"))

resolve_path <- function(file) {
  if (startsWith(file, "/") || startsWith(file, "~")) {
    return(file)
  }
  return(file.path(cfg$result_folder, file))
}

# Applies the k / epsilon filters. `k` is either a range c(min, max) or NULL;
# `k_values` an explicit list of k values.
filter_instances <- function(data, k = cfg$k, k_values = cfg$k_values, epsilon = cfg$epsilon) {
  if (!is.null(k)) {
    stopifnot(length(k) == 2)
    data <- data[k[[1]] <= data$k & data$k <= k[[2]],]
  }
  if (!is.null(k_values)) {
    data <- data[data$k %in% k_values,]
  }
  if (!is.null(epsilon) && "epsilon" %in% colnames(data)) {
    data <- data[round(data$epsilon, 10) %in% round(epsilon, 10),]
  }
  return(data)
}

strip_graph_suffixes <- function(graph) {
  for (suffix in cfg$graph_suffixes) {
    graph <- sub(suffix, "", graph)
  }
  return(graph)
}

# Reads one or more result files without aggregating them.
#   files:  file name(s), relative to cfg$result_folder; if the vector is named, the names are
#           used as tags of the respective files
#   tag:    sets the tag of all rows (overrides the tag column of the file)
#   time:   column that is used as running time (copied to totalPartitionTime)
#   filter: optional function data.frame -> logical vector to select rows, e.g.
#           function(d) d$num_threads == 64
#   k, k_values, epsilon: see filter_instances (default: global config)
read_raw <- function(files, tag = NULL, time = "totalPartitionTime", filter = NULL,
                     k = cfg$k, k_values = cfg$k_values, epsilon = cfg$epsilon) {
  parts <- list()
  for (i in seq_along(files)) {
    # fread is much faster than read.csv for large files (same column names and types)
    input <- as.data.frame(fread(resolve_path(files[[i]]), check.names = TRUE, integer64 = "double"))
    if (!is.null(names(files)) && names(files)[[i]] != "") {
      input$tag <- names(files)[[i]]
    }
    parts[[i]] <- input
  }
  input <- if (length(parts) == 1) parts[[1]] else as.data.frame(bind_rows(parts))
  if (!is.null(tag)) {
    input$tag <- tag
  } else if (!("tag" %in% colnames(input))) {
    input$tag <- "untagged"
  }
  input <- filter_instances(input, k = k, k_values = k_values, epsilon = epsilon)
  if (!is.null(filter)) {
    input <- input[filter(input),]
  }
  input$graph <- strip_graph_suffixes(input$graph)
  if (!(time %in% colnames(input))) {
    stop("read_raw(): time column '", time, "' does not exist in ", paste(files, collapse = ", "))
  }
  input$totalPartitionTime <- input[[time]]
  return(input)
}

# Reads, aggregates and registers the data of an algorithm.
#   alg_names: one or more names under which the data is registered (all share the same color)
#   color:     index into the palette, a color string, or NULL to pick the next unused color
#   shape:     marker shape (index into cfg$shapes, see setup(markers = T)), or NULL to pick the next
#              unused shape
#   linetype:  line type (index into cfg$linetypes, used together with markers), or NULL to pick the
#              next unused line type
#   epsilon:   if given, only runs with this epsilon are used (and it is also used for files
#              without epsilon column)
#   aggreg:    aggregation, see make_aggreg
#   other arguments: see read_raw
# Returns the aggregated data (of the first name) invisibly.
read_data <- function(files, alg_names, color = NULL, shape = NULL, linetype = NULL, epsilon = NULL,
                      time = "totalPartitionTime",
                      aggreg = default_aggreg, tag = NULL, filter = NULL,
                      k = cfg$k, k_values = cfg$k_values, timelimit = cfg$timelimit) {
  result <- load_data(files, alg_names, epsilon = epsilon, time = time, aggreg = aggreg, tag = tag,
                      filter = filter, k = k, k_values = k_values, timelimit = timelimit)
  return(register_data(result, alg_names, color, shape, linetype))
}

# Reading and aggregation part of read_data (without registering the data)
load_data <- function(files, alg_names, epsilon = NULL, time = "totalPartitionTime", aggreg = default_aggreg,
                      tag = NULL, filter = NULL, k = cfg$k, k_values = cfg$k_values, timelimit = cfg$timelimit) {
  eps_filter <- if (is.null(epsilon)) cfg$epsilon else epsilon
  input <- read_raw(files, tag = tag, time = time, filter = filter, k = k, k_values = k_values, epsilon = eps_filter)
  if (nrow(input) == 0) {
    warning("read_data(): no rows left for ", paste(alg_names, collapse = "/"), " after filtering")
  }
  if (!is.null(epsilon) && "epsilon" %in% colnames(input)) {
    epsilon <- NULL  # the column already contains (only) the requested epsilon
  }
  result <- aggreg_data(input, timelimit = timelimit, epsilon = epsilon, aggreg = aggreg)
  return(add_graphclass(result))
}

# Registering part of read_data
register_data <- function(result, alg_names, color = NULL, shape = NULL, linetype = NULL) {
  # all names share the same style
  color_value <- resolve_color(color)
  shape_value <- resolve_style(shape, cfg$shapes, algo_shape_mapping)
  linetype_value <- resolve_style(linetype, cfg$linetypes, algo_linetype_mapping)
  for (name in alg_names) {
    register_algorithm(name, result, color_value, shape_value, linetype_value)
  }
  result$algorithm <- alg_names[[1]]
  invisible(result)
}

# Like several read_data calls, but the files are read and aggregated in parallel (see
# registerDoParallel in functions.R). Each argument is a list with the arguments of one read_data
# call; the algorithms are registered in the given order, so colors etc. are assigned as with
# sequential read_data calls.
#   read_data_parallel(list("default.csv", "Mt-KaHyPar"),
#                      list("q.csv", c("Mt-KaHyPar-Q", "Quality"), color = 3),
#                      list(c(hg = "a-hg.csv", irregular = "a-irr.csv"), "A", epsilon = 0.03))
read_data_parallel <- function(...) {
  calls <- lapply(list(...), function(args) {
    # name the positional arguments as in read_data
    as.list(match.call(read_data, as.call(c(quote(read_data), args))))[-1]
  })
  style_args <- c("alg_names", "color", "shape", "linetype")
  results <- foreach(args = calls) %dopar% {
    do.call(load_data, c(args[setdiff(names(args), style_args)], list(alg_names = args$alg_names)))
  }
  for (i in seq_along(calls)) {
    do.call(register_data, c(list(results[[i]]), calls[[i]][intersect(names(calls[[i]]), style_args)]))
  }
  invisible(NULL)
}

# Raw (non-aggregated) data with the same preprocessing as read_data
read_data_no_aggreg <- read_raw

# Style (color, shape or line type) from `pool`: a number is an index into the pool, other values
# are used as is (e.g. a color string); NULL picks the first value that `mapping` does not use yet.
resolve_style <- function(value, pool, mapping) {
  if (is.null(value)) {
    free <- setdiff(pool, unname(mapping))
    return(if (length(free) > 0) free[[1]] else pool[[(length(mapping) %% length(pool)) + 1]])
  }
  return(if (is.numeric(value)) pool[[value]] else value)
}

resolve_color <- function(color) {
  return(resolve_style(color, cfg$palette, algo_color_mapping))
}

style_pools <- function() {
  return(list(algo_color_mapping = cfg$palette, algo_shape_mapping = cfg$shapes,
              algo_linetype_mapping = cfg$linetypes))
}

# Registers data under the given name; data$algorithm is set to the name.
# color / shape / linetype: the actual values (e.g. "#ff0000", 16, "22"), or NULL to keep the value
# of an algorithm that is registered again (otherwise the next unused one)
register_algorithm <- function(name, data, color = NULL, shape = NULL, linetype = NULL) {
  data$algorithm <- rep(name, nrow(data))
  values <- list(algo_color_mapping = color, algo_shape_mapping = shape, algo_linetype_mapping = linetype)
  pools <- style_pools()
  for (var in names(values)) {
    mapping <- get(var, envir = .GlobalEnv)
    value <- values[[var]]
    if (is.null(value) && name %in% names(mapping)) {
      next
    }
    mapping[name] <- if (is.null(value)) resolve_style(NULL, pools[[var]], mapping) else value
    assign(var, mapping, envir = .GlobalEnv)
  }
  mapping <- algo_data_mapping
  if (name %in% names(mapping)) {
    log_info("Note: overwriting data of algorithm '", name, "'")
  }
  mapping[[name]] <- data
  assign("algo_data_mapping", mapping, envir = .GlobalEnv)
  invisible(data)
}

# Registers already registered data under another name (optionally with another color/shape/line
# type, given as in read_data; default: the values of `existing`)
add_alias <- function(existing, name, color = NULL, shape = NULL, linetype = NULL) {
  pools <- style_pools()
  value <- function(v, var) {
    mapping <- get(var, envir = .GlobalEnv)
    return(if (is.null(v)) mapping[[existing]] else resolve_style(v, pools[[var]], mapping))
  }
  register_algorithm(name, get_data(existing)[[1]], value(color, "algo_color_mapping"),
                     value(shape, "algo_shape_mapping"), value(linetype, "algo_linetype_mapping"))
}

get_data <- function(algo_names) {
  missing <- algo_names[!(algo_names %in% names(algo_data_mapping))]
  if (length(missing) > 0) {
    stop("get_data(): unknown algorithm(s): ", paste(missing, collapse = ", "),
         "\n  available: ", paste(names(algo_data_mapping), collapse = ", "))
  }
  return(unname(lapply(algo_names, function(name) algo_data_mapping[[name]])))
}

# Adds the graphclass column. `rules` is a named list: class name -> either a regular expression
# or a vector of graph names (if it has more than one element). The first matching rule wins;
# all other graphs get the class `default`.
#   setup(graphclass_rules = list(rhg = "rhg", rmat = "a45_b25_c15", hard = hard_instances))
add_graphclass <- function(data, rules = cfg$graphclass_rules, default = "other") {
  if (is.null(rules) || nrow(data) == 0) {
    return(data)
  }
  result <- rep(NA_character_, nrow(data))
  for (name in names(rules)) {
    rule <- unlist(rules[[name]])
    matches <- if (length(rule) == 1) grepl(rule, data$graph) else data$graph %in% rule
    result[is.na(result) & matches] <- name
  }
  result[is.na(result)] <- default
  data$graphclass <- result
  return(data)
}

############## Instance handling ##############

algo_name <- function(df) {
  return(if ("algorithm" %in% colnames(df) && nrow(df) > 0) df$algorithm[[1]] else "<unknown>")
}

instance_keys <- function(df, cols = cfg$instance_cols) {
  cols <- intersect(cols, colnames(df))
  return(do.call(paste, c(lapply(cols, function(c) as.character(df[[c]])), sep = "\r")))
}

# list of instances (for compatibility)
toInstances <- function(df) {
  return(unique(instance_keys(df)))
}

# Restricts the data frames to the requested tags/graphclass/k/epsilon and to the instances
# that are contained in all of them. The rows of all data frames are sorted identically, as the
# plot functions compare the data frames row by row.
#   tags:      tags to keep (empty = all)
#   gclass:    graphclass to keep ("" = all)
#   intersect: if FALSE, only filters (and sorts) without intersecting the instances
filterData <- function(data, tags = c(), gclass = "", k = NULL, k_values = NULL, epsilon = NULL,
                       intersect = TRUE, verbose = cfg$verbose) {
  filtered <- lapply(data, function(f) {
    if (length(tags) > 0) {
      f <- f[f$tag %in% unlist(tags),]
    }
    if (gclass != "") {
      f <- f[f$graphclass == gclass,]
    }
    f <- filter_instances(f, k = k, k_values = k_values, epsilon = epsilon)
    keys <- instance_keys(f)
    if (anyDuplicated(keys)) {
      dup <- gsub("\r", "/", keys[duplicated(keys)][[1]])
      stop("filterData(): multiple rows for instance ", dup, " of ", algo_name(f),
           " (different num_threads or tags?); filter the data first")
    }
    f
  })
  if (intersect && length(filtered) > 1) {
    common <- Reduce(base::intersect, lapply(filtered, instance_keys))
    for (i in seq_along(filtered)) {
      keep <- instance_keys(filtered[[i]]) %in% common
      if (verbose && !all(keep)) {
        log_info("filterData(): removed ", sum(!keep), " of ", length(keep), " instances of ",
                 algo_name(filtered[[i]]), " (not available for all algorithms)")
      }
      filtered[[i]] <- filtered[[i]][keep,]
    }
  }
  for (i in seq_along(filtered)) {
    f <- filtered[[i]]
    filtered[[i]] <- f[do.call(order, unname(as.list(f[intersect(cfg$instance_cols, colnames(f))]))),]
  }
  return(filtered)
}
