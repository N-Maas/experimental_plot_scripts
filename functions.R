#!/usr/bin/env Rscript
# coding: utf8
#
# Entry point for all plot scripts: loads the libraries, the plot functions (plots/) and the
# helper functions (lib/). See template.R for an example script.

suppressPackageStartupMessages({
  library(purrr)
  library(ggplot2)
  library(scales)
  library(RSQLite)
  library(DBI)
  library(sqldf)
  library(data.table)
  library(plyr)
  library(dplyr)
  library(dtplyr)
  library(grid)
  library(magrittr)
  library(RColorBrewer)
  library(stringr)
  library(fpCompare)
  library(doParallel)
  library(doMPI)
  library(doSNOW)
  library(reshape)
  library(pracma)
  library(varhandle)
  library(stringi)
  library(gridExtra)
  library(cowplot)
  library(ggrepel)
  library(zoo)
  library(psych)
  library(hash)
  library(patchwork)
  library(tikzDevice)
})

registerDoParallel(cores = 8)

options(tikzLatexPackages = c(getOption("tikzLatexPackages"),
                              "\\usepackage{latexsym,amsmath,amssymb,mathtools,textcomp}",
                              "\\usepackage{pifont}"))
options(tikzDocumentDeclaration = "\\documentclass[twoside,leqno,twocolumn]{article}")

# all paths are relative to this file, so scripts can be run from anywhere
local({
  script_dir <- if (!is.null(sys.frame(1)$ofile)) dirname(sys.frame(1)$ofile) else "."
  # persistent cache of the LaTeX font metrics (the key includes the preamble), saves several
  # seconds of LaTeX calls per script run
  options(tikzMetricsDictionary = file.path(normalizePath(script_dir), ".tikzMetrics"))
  for (file in c("plots/plots_common.R", "plots/running_time_box_plot.R", "plots/relative_running_time_plot.R",
                 "plots/speed_up_plot.R", "plots/performance_profiles.R", "plots/tradeoff_plot.R",
                 "plots/pareto_plot.R", "plots/effectiveness_tests.R", "plots/running_time_shares.R",
                 "plots/percentage_of_best.R", "plots/histograms.R",
                 "lib/markers.R", "lib/config.R", "lib/aggregation.R", "lib/data.R", "lib/output.R",
                 "lib/plot_wrappers.R", "lib/combined.R", "lib/tables.R")) {
    source(file.path(script_dir, file), local = globalenv())
  }
})

# Computes the geometric mean of a vector
gm_mean = function(x, na.rm=TRUE, zero.propagate = FALSE){
  if(any(x < 0, na.rm = TRUE)){
    return(NaN)
  }
  if(zero.propagate){
    if(any(x == 0, na.rm = TRUE)){
      return(0)
    }
    return(exp(mean(log(x[x != Inf]), na.rm = na.rm)))
  } else {
    return(exp(sum(log(x[x > 0 & x != Inf]), na.rm=na.rm) / sum(!is.na(x)) ))
  }
}

harmonic_mean = function(x) {
  return(length(x) / sum( 1.0 / x[x > 0] ))
}
