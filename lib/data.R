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
    input <- read.csv(resolve_path(files[[i]]), header = TRUE)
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
  eps_filter <- if (is.null(epsilon)) cfg$epsilon else epsilon
  input <- read_raw(files, tag = tag, time = time, filter = filter, k = k, k_values = k_values, epsilon = eps_filter)
  if (nrow(input) == 0) {
    warning("read_data(): no rows left for ", paste(alg_names, collapse = "/"), " after filtering")
  }
  if (!is.null(epsilon) && "epsilon" %in% colnames(input)) {
    epsilon <- NULL  # the column already contains (only) the requested epsilon
  }
  result <- aggreg_data(input, timelimit = timelimit, epsilon = epsilon, aggreg = aggreg)
  result <- add_graphclass(result)

  color_value <- resolve_color(color)
  shape_value <- resolve_shape(shape)
  linetype_value <- resolve_linetype(linetype)
  for (name in alg_names) {
    register_algorithm(name, result, color_value, shape_value, linetype_value)
  }
  result$algorithm <- alg_names[[1]]
  invisible(result)
}

# Raw (non-aggregated) data with the same preprocessing as read_data
read_data_no_aggreg <- function(files, ...) {
  return(read_raw(files, ...))
}

resolve_color <- function(color) {
  if (is.null(color)) {
    used <- unname(algo_color_mapping)
    free <- cfg$palette[!(cfg$palette %in% used)]
    return(if (length(free) > 0) free[[1]] else cfg$palette[[(length(used) %% length(cfg$palette)) + 1]])
  }
  if (is.numeric(color)) {
    return(cfg$palette[[color]])
  }
  return(color)
}

# shape: index into cfg$shapes or NULL for the next unused shape
resolve_shape <- function(shape) {
  if (is.null(shape)) {
    used <- unname(algo_shape_mapping)
    free <- cfg$shapes[!(cfg$shapes %in% used)]
    return(if (length(free) > 0) free[[1]] else cfg$shapes[[(length(used) %% length(cfg$shapes)) + 1]])
  }
  return(cfg$shapes[[shape]])
}

# shape: the shape value (pch), not an index
set_shape <- function(name, shape) {
  mapping <- unlist(algo_shape_mapping)
  mapping[name] <- shape
  assign("algo_shape_mapping", mapping, envir = .GlobalEnv)
}

# linetype: index into cfg$linetypes or NULL for the next unused line type
resolve_linetype <- function(linetype) {
  if (is.null(linetype)) {
    used <- unname(algo_linetype_mapping)
    free <- cfg$linetypes[!(cfg$linetypes %in% used)]
    return(if (length(free) > 0) free[[1]] else cfg$linetypes[[(length(used) %% length(cfg$linetypes)) + 1]])
  }
  return(cfg$linetypes[[linetype]])
}

set_linetype <- function(name, linetype) {
  mapping <- unlist(algo_linetype_mapping)
  mapping[name] <- linetype
  assign("algo_linetype_mapping", mapping, envir = .GlobalEnv)
}

set_color <- function(name, color) {
  mapping <- unlist(algo_color_mapping)
  mapping[name] <- resolve_color(color)
  assign("algo_color_mapping", mapping, envir = .GlobalEnv)
}

# Registers data (and color/shape) under the given name; data$algorithm is set to the name.
# color: see resolve_color; shape / linetype: shape value (pch) / line type or NULL (keeps the value
# of an algorithm that is registered again, otherwise the next unused one)
register_algorithm <- function(name, data, color = NULL, shape = NULL, linetype = NULL) {
  data$algorithm <- rep(name, nrow(data))
  set_color(name, color)
  if (!is.null(shape)) {
    set_shape(name, shape)
  } else if (!(name %in% names(algo_shape_mapping))) {
    set_shape(name, resolve_shape(NULL))
  }
  if (!is.null(linetype)) {
    set_linetype(name, linetype)
  } else if (!(name %in% names(algo_linetype_mapping))) {
    set_linetype(name, resolve_linetype(NULL))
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
# type; shape and line type are given as index into cfg$shapes / cfg$linetypes)
add_alias <- function(existing, name, color = NULL, shape = NULL, linetype = NULL) {
  data <- get_data(existing)[[1]]
  if (is.null(color)) {
    color <- algo_color_mapping[[existing]]
  }
  shape_value <- if (is.null(shape)) algo_shape_mapping[[existing]] else resolve_shape(shape)
  linetype_value <- if (is.null(linetype)) algo_linetype_mapping[[existing]] else resolve_linetype(linetype)
  register_algorithm(name, data, color, shape_value, linetype_value)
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

# Splits each data frame by tag (or another column). Returns a named list: group -> list of data
# frames. `groups` is a named list: label -> tag(s); default: one group per occurring value.
split_data <- function(data, groups = NULL, by = "tag") {
  if (is.null(groups)) {
    values <- unique(unlist(lapply(data, function(d) unique(d[[by]]))))
    groups <- setNames(as.list(values), values)
  }
  result <- list()
  for (label in names(groups)) {
    subset <- lapply(data, function(d) d[d[[by]] %in% unlist(groups[[label]]),])
    subset <- subset[sapply(subset, nrow) > 0]
    result[[label]] <- subset
  }
  return(result)
}
