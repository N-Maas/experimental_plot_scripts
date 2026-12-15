# Global configuration shared by all helper functions.
#
# All settings live in the environment `cfg`. Use `setup(...)` at the top of a
# script to change them (only the given arguments are changed, so it can be
# called again later, e.g. `setup(tex_export = T)` before exporting a plot).

cfg <- new.env()

default_palette <- function() {
  palette <- brewer.pal(n = 9, name = "Set1")
  palette[[6]] <- "#AE8D0A"
  palette[[9]] <- "#1A00AD"
  return(c(palette, "#00CED5", "#F5CA01", "#00F593", "#00ACAD", "#F50098", "#AC9987", "#AD2700"))
}

reset_config <- function() {
  # folders (relative file names passed to read_data are resolved against result_folder)
  cfg$result_folder <- ""
  cfg$plot_folder <- "."
  cfg$tikz_folder <- "."

  # output
  cfg$tex_export <- FALSE          # TRUE: write tikz .tex files, FALSE: write .svg files
  cfg$pointsize <- 9               # tikz font size
  cfg$text_width <- 5.8            # full text width (inches), used for width = "full"
  cfg$column_width <- NULL         # width = "half"; defaults to text_width / 2
  cfg$svg_scale <- 2               # svg sizes are the tikz sizes multiplied by this
  cfg$default_aspect <- 0.75       # height / width for plots without fixed aspect ratio
  cfg$markers <- FALSE             # additionally distinguish algorithms by marker shapes (where supported)
  cfg$marker_count <- 8            # number of markers per line
  cfg$marker_gap <- 0.016          # gap in the line around a marker (radius, relative to the panel width; 0: none)
  cfg$line_style <- "auto"         # "auto" (different line types with markers, otherwise solid), "per_algorithm",
                                   # or one line type for all algorithms ("solid", "dashed", "22", ...)

  # data
  cfg$timelimit <- 3600
  cfg$max_seed <- Inf              # only use runs with seed <= max_seed
  cfg$k <- NULL                    # NULL, a range c(min, max) or (with k_values) explicit values
  cfg$k_values <- NULL             # explicit list of k values to keep, e.g. c(2, 8, 64)
  cfg$epsilon <- NULL              # NULL or the epsilon values to keep
  cfg$default_epsilon <- 0.03      # used if a file has no epsilon column
  cfg$objectives <- c("km1", "cut", "soed")  # invalidated for imbalanced/failed/timeout runs
  cfg$graph_suffixes <- c("\\.graph.*", "\\.metis.*", "\\.hgr.*")
  cfg$instance_cols <- c("graph", "k", "epsilon")
  cfg$group_cols <- c("graph", "k", "epsilon", "num_threads", "tag")
  cfg$graphclass_rules <- NULL     # see add_graphclass()
  cfg$verbose <- TRUE

  # algorithm registry
  cfg$palette <- default_palette()
  # filled shapes first, then shapes with white fill (21-25: lines do not cross them), then line shapes
  cfg$shapes <- c(16, 17, 15, 18, 21, 22, 24, 23, 4, 8, 3, 25, 7, 9, 10, 12)
  cfg$linetypes <- c("solid", "22", "11", "42", "6212", "2111", "44", "1343")
  assign("palette", cfg$palette, envir = .GlobalEnv)
  assign("algo_color_mapping", character(0), envir = .GlobalEnv)
  assign("algo_shape_mapping", numeric(0), envir = .GlobalEnv)
  assign("algo_linetype_mapping", character(0), envir = .GlobalEnv)
  assign("algo_data_mapping", list(), envir = .GlobalEnv)
}

setup <- function(...) {
  args <- list(...)
  unknown <- setdiff(names(args), ls(cfg))
  if (length(unknown) > 0) {
    stop("setup(): unknown option(s): ", paste(unknown, collapse = ", "))
  }
  for (name in names(args)) {
    # assign via [[ ]] so that NULL values are stored instead of removing the entry
    assign(name, args[[name]], envir = cfg)
  }
  if ("palette" %in% names(args)) {
    assign("palette", cfg$palette, envir = .GlobalEnv)
  }
  invisible(cfg)
}

log_info <- function(...) {
  if (cfg$verbose) {
    cat(..., "\n", sep = "")
  }
}

reset_config()
