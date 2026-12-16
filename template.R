#!/usr/bin/env Rscript
# coding: utf8
#
# Template for a new plot script: copy it, adjust the folders and the data, and remove the
# parts that are not needed. Run it from the repository root (Rscript my_script.R).

source("functions.R")

options(error=traceback)


##############  CONFIG ##############

setup(
  result_folder = "/path/to/experimental_results/",
  plot_folder = "/path/to/plots/",
  tikz_folder = "/path/to/paper/figures/",
  tex_export = F,          # T: tikz (.tex) for the paper, F: svg
  text_width = 6.8,        # text width of the paper (inches): width = "full" / "half"
  pointsize = 9,           # font size of the paper
  # markers = T,           # additionally distinguish algorithms by marker shapes and line types
  #                        # (performance profiles, relative running times, legends)
  # line_style = "dashed", # same line type for all algorithms ("auto": different line types with markers)
  # epsilon = 0.03,        # only use these epsilon values (default: all, files without epsilon column: 0.03)
  # timelimit = 3600,
  # graphclass_rules = list(rhg = "rhg", rmat = "rmat"),   # adds column graphclass (regex or graph names)
  k = c(2, 128)            # range of k values (or: k_values = c(2, 8, 64))
)


############## SETUP DATA FRAMES ##############

# read_data(file(s), name(s), color = palette index (default: next free color), ...)
read_data("default.csv", "Mt-KaHyPar-D", color = 1)                # optional: shape = index into cfg$shapes
read_data("quality.csv", c("Mt-KaHyPar-Q", "Quality"), color = 2)  # registered under two names
# read_data("hg.csv", "Without tag column", tag = "hg")             # set the tag manually
# read_data(c(hg = "x-hg.csv", irregular = "x-irregular.csv"), "X") # one file per tag
# read_data("threads.csv", "64 threads", filter = function(d) d$num_threads == 64)
# read_data("times.csv", "Times", time = "refinement")              # use another running time column
# read_data("eps.csv", "Eps 0.1", epsilon = 0.1)
# many files: read in parallel, each list contains the arguments of one read_data call
# read_data_parallel(list("a.csv", "A", color = 3),
#                    list("b.csv", c("B", "B2"), epsilon = 0.1))

# Custom aggregation: additional columns (missing columns are skipped), e.g.
# my_aggreg <- make_aggreg(base = default_aggreg, avg = c("rebalancer_calls"),
#                          derived = rlang::exprs(avg_other_time = mean(totalPartitionTime - coarsening, na.rm = TRUE)))
# read_data("default.csv", "With Calls", aggreg = my_aggreg)


############## PLOTS ##############

data <- get_data(c("Mt-KaHyPar-D", "Mt-KaHyPar-Q"))
basename <- "example"

# Single plots (width: "half" (default), "full", "third" or inches; height: computed automatically)
plotFor(data, paste(basename, "quality", sep="_"))                       # performance profile
# plotFor(data, paste(basename, "quality", sep="_"), legend=T)           # separate legend file
# plotFor(data, paste(basename, "quality_hg", sep="_"), tags="hg")       # only some instances
plotRunningTime(data, paste(basename, "time", sep="_"))                  # running time box plot
# plotRelativeRunningTime(data[-1], data[[1]], paste(basename, "relative_time", sep="_"))

# Combined plots: one panel per group of tags with a common legend
# groups <- list("Set H" = "hg", "Set I" = "irregular", "Set R" = "regular")
# plotCombined(create_performance_profile, data, paste(basename, "quality_combined", sep="_"), groups = groups, titles = T)
# plotCombined(create_relative_running_time, data[-1], paste(basename, "relative_time_combined", sep="_"),
#              relative_to = data[[1]], legend_data = data, groups = groups)

# Any plot object can be saved with the same size handling
# save_plot(my_ggplot, "name", width = "full")


############## TABLES ##############

printTable(data)                                         # relative quality / time / solved
# printTableRT(data, tags = list("hg", c("irregular", "regular")))
# printTimeTable(data, tags = list("hg", "irregular", "regular"))
