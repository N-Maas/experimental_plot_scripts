#!/usr/bin/env Rscript
# coding: utf8

source("functions.R")

options(tikzDocumentDeclaration = "\\documentclass[twoside,leqno,twocolumn]{scrartcl}")
options(error=traceback)

hard_instances <- c(
  "bloweya.mtx.2weights", "ca-GrQc.2weights", "case39.mtx.2weights", "cnr-2000.mtx.2weights", "cond-mat.2weights",
  "email-Enron.2weights", "email-EuAll.2weights", "HTC_336_9129.mtx.2weights", "IMDB.mtx.2weights", "in-2004.2weights",
  "ISPD98_ibm06.weighted.2weights", "ISPD98_ibm06.weighted.3weights", "ISPD98_ibm09.weighted.3weights", "ISPD98_ibm13.weighted.3weights",
  "ISPD98_ibm14.weighted.2weights", "ISPD98_ibm14.weighted.3weights", "ISPD98_ibm15.weighted.2weights", "ISPD98_ibm15.weighted.3weights",
  "ISPD98_ibm16.weighted.2weights", "ISPD98_ibm16.weighted.3weights", "ISPD98_ibm18.weighted.3weights",
  "loc-brightkite_edges.2weights", "mult_dcop_01.mtx.2weights", "Pd_rhs.mtx.2weights", "rajat26.mtx.2weights", "recomp_english1GB_3.2weights",
  "shermanACb.mtx.2weights", "soc-Epinions1.2weights", "web-BerkStan.2weights", "web-Stanford.2weights", "wiki-Talk.2weights")

# refinement time without rebalancing, and rebalancing time
mc_aggreg <- make_aggreg(base = default_aggreg, derived = rlang::exprs(
  avg_refinement_time = mean(as.numeric(refinement - (rebalance + rebalance_lp + rebalance_fm)), na.rm = TRUE),
  avg_rebalancing_time = mean(as.numeric(rebalance + rebalance_lp + rebalance_fm), na.rm = TRUE)))


##############  BASELINE CONFIG ##############

setup(
  plot_folder = "/home/nikolai/Documents/Hypergraphs/Experimente/multiconstraint/plots/",
  tikz_folder = "/home/nikolai/Documents/MultiConstraint/multiconstraint_paper/figures/",
  tex_export = F,
  text_width = 5.8,
  pointsize = 9,
  k = c(2, 128),
  graphclass_rules = list(hard = hard_instances)
)
param_tuning <- F
old_data <- F
e <- 0.03


############## SETUP DATA FRAMES ##############

# Read Data Frames
if (!old_data) {
  if (e == 0.03) {
    setup(result_folder = "/home/nikolai/Documents/Hypergraphs/Experimente/multiconstraint/experimental_results/")

    read_data("paper.csv", "paper", color=1)
    read_data("baseline_md_eps.csv", "md-eps", color=2)
    # read_data("md_eps_noth.csv", "md-eps-no-two-hop", color=4)
    # read_data("single_eps.csv", "single-eps", color=3)
    # read_data("single_eps_noth.csv", "single-eps-no-two-hop", color=4)

    # ufm config
    read_data("r1.csv", "r1", color=3)
    read_data("ufm_r1_no_reorder.csv", "ufm-r1-no-reorder", color=4)
    read_data("ufm_r1_basic_reorder.csv", "ufm-r1-basic", color=7)
    # read_data("ufm_r1_progress_reorder.csv", "ufm-r1-progress", color=8)
    read_data("ufm_r1_reducedw_reorder.csv", "ufm-r1-reducedw", color=9)

    # read_data("ufm_r1_p0_4.csv", "ufm-r1-penalty-0-4", color=5)
    # read_data("ufm_r1_p05_4.csv", "ufm-r1-penalty-05-4", color=6)
    read_data("ufm_r1_p2_10.csv", c("ufm-r1-penalty-2-10", "ufm"), color=7, aggreg=mc_aggreg)
    # read_data("ufm_r1_p5_20.csv", "ufm-r1-penalty-5-20", color=8)
    # read_data("ufm_r1_u1.4_1.1.csv", "ufm-r1-u1.4-1.1", color=10)
    # read_data("ufm_r1_u2_1.2.csv", "ufm-r1-u2-1.2", color=11)

    # speed up attempts
    read_data("ufm_le.csv", "ufm-LE", color=5, aggreg=mc_aggreg)
    read_data("ufm_le_10r.csv", "ufm-LE-10r", color=6, aggreg=mc_aggreg)
    read_data("ufm_le_with_fallback.csv", "ufm-LE-fallback", color=8, aggreg=mc_aggreg)
    read_data("ufm_le_with_fallback_1fm_round.csv", "ufm-LE-fallback-1round", color=9, aggreg=mc_aggreg)
    read_data("ufm_wf_rbfix.csv", "ufm-WF-rbfix", color=10, aggreg=mc_aggreg)
    read_data("ufm_wf_include2.csv", "ufm-WF-include2", color=10, aggreg=mc_aggreg)
    read_data("ufm_wf_include3.csv", "ufm-WF-include3", color=11, aggreg=mc_aggreg)
    read_data("ufm_wf_include5.csv", "ufm-WF-include5", color=12, aggreg=mc_aggreg)
    read_data("ufm_wf_include7.csv", "ufm-WF-include7", color=13, aggreg=mc_aggreg)
    read_data("ufm_wf_include10.csv", "ufm-WF-include10", color=14, aggreg=mc_aggreg)


    # multi-dimensional / fixed
    read_data("md_rel_0.01.csv", "mdr-1", color=5)
    read_data("md_rel_0.01_full.csv", "mdr-1-full", color=6)
    # read_data("md_rel_0.01_ipr.csv", "mdr-1-ipr", color=7)
    # read_data("md_rel_0.01_blockwise.csv", "mdr-1-blockwise", color=8)
    # read_data("md_rel_0.01_blockwise_ipr.csv", "mdr-1-blockwise-ipr", color=9)
    # read_data("md_rel_0.003_ipr.csv", "mdr-03-ipr", color=10)
    # read_data("md_rel_0.003_blockwise_ipr.csv", "mdr-03-blockwise-ipr", color=11)

  } else if (e == 0.01) {
    setup(result_folder = "/home/nikolai/Documents/Hypergraphs/Experimente/multiconstraint/experimental_results_01/")

    read_data("baseline_md_eps.csv", "md-eps", color=2)
    read_data("md_eps_noth.csv", "md-eps-no-two-hop", color=4)

    # multi-dimensional / fixed
    read_data("md_rel_0.01.csv", "mdr-1", color=5)
    read_data("md_rel_0.01_full.csv", "mdr-1-full", color=6)
    read_data("md_rel_0.01_ipr.csv", "mdr-1-ipr", color=7)
    read_data("md_rel_0.01_blockwise.csv", "mdr-1-blockwise", color=8)
    read_data("md_rel_0.01_blockwise_ipr.csv", "mdr-1-blockwise-ipr", color=9)
    read_data("md_rel_0.003_ipr.csv", "mdr-03-ipr", color=10)
    read_data("md_rel_0.003_blockwise_ipr.csv", "mdr-03-blockwise-ipr", color=11)
  }
} else if (param_tuning) {
  setup(result_folder = "/home/nikolai/Documents/Hypergraphs/Experimente/multiconstraint/old/experimental_results_ablation/")

  # params / ablation
  read_data("naive.csv", "Naive", color=2)
  # read_data("l1.csv", "L1 imbalance", color=3)
  read_data("multiple_rounds.csv", "L1 imbalance", color=3)
  read_data("rollback.csv", "+\\,rollback", color=4)
  read_data("reduced_block_025.csv", "$L_1$ imbalance", color=3)
  read_data("fallback_1round_nolocking.csv", c("+\\,fallback", "$+$uLP/$-$uFM (final config)", "final config"), color=1)

  read_data("fully_constrained_nl.csv", "$-$uLP/$-$uFM", color=2)
  read_data("unconstrained_fm_nl.csv", "$-$uLP/$+$uFM", color=3)
  read_data("fully_unconstrained_nl.csv", "$+$uLP/$+$uFM", color=4)

  # data for fallback
  for (p in 1:2) {
    for (a in 1:2) {
      for (b in 1:3) {
        read_data(
          paste("p", p, "_a", a, "_b", b, ".csv", sep=""),
          paste("\\rho_", p, "/\\alpha_", a, "/\\beta_", b, sep=""),
          color=(6 * (p-1) + 3 * (a-1) + 4 - b))
      }
    }
  }
} else {
  setup(result_folder = "/home/nikolai/Documents/Hypergraphs/Experimente/multiconstraint/old/experimental_results_final/")

  # competitors
  if (e == 0.03) {
    read_data("final_config_nl.csv", c("Mt-KaHyPar-MC", "Mt-KaHyPar-MC ($d=3$)", "96 threads"), color=1, aggreg=mc_aggreg)
    read_data("final_config_nl_16t.csv", c("Mt-KaHyPar-MC 16", "16 threads"), color=2, aggreg=mc_aggreg)
    read_data("final_config_nl_1t.csv", c("Mt-KaHyPar-MC 1", "1 thread"), color=3, aggreg=mc_aggreg)
    # read_data("baseline.csv", c("Mt-KaHyPar-D", "Baseline"), color=2, aggreg=mc_aggreg)
    read_data("metis.csv", c("Metis", "Metis-K"), color=3)
    # read_data("metis_rb.csv", "Metis-RB", color=7)
    read_data("patoh_d.csv", c("PaToH", "PaToH ($d=3$)", "PaToH-D"), color=4)
    # read_data("patoh_q.csv", "PaToH-Q", color=8)
    read_data("pulp.csv", "PuLP", color=5)
    read_data("parmetis.csv", "ParMetis", color=6)

    # read_data("final_config_nl_d6.csv", "Mt-KaHyPar-MC ($d=6$)", color=2, aggreg=mc_aggreg)
    # read_data("patoh_d_d6.csv", "PaToH ($d=6$)", color=8)
  }

  if (e == 0.01) {
    read_data("final_config_nl_e1.csv", c("Mt-KaHyPar-MC", "Mt-KaHyPar-MC ($d=3$)"), color=1, epsilon=0.01)
    read_data("metis_e1.csv", "Metis", color=3, epsilon=0.01)
    # read_data("metis_rb_e1.csv", "Metis-RB", color=8, epsilon=0.01)
    read_data("patoh_d_e1.csv", c("PaToH", "PaToH ($d=3$)"), color=4, epsilon=0.01)
    # read_data("patoh_q_e1.csv", "PaToH-Q", color=7, epsilon=0.01)
    read_data("pulp_e1.csv", "PuLP", color=5, epsilon=0.01)
    read_data("parmetis_e1.csv", "ParMetis", color=6, epsilon=0.01)

    read_data("final_config_nl_d6_e1.csv", "Mt-KaHyPar-MC ($d=6$)", color=2, aggreg=mc_aggreg, epsilon=0.01)
    read_data("patoh_d_d6_e1.csv", "PaToH ($d=6$)", color=8, epsilon=0.01)
  }

  if (e == 0.1) {
    read_data("final_config_nl_e10.csv", "Mt-KaHyPar-MC", color=1, epsilon=0.1)
    read_data("metis_e10.csv", "Metis", color=3, epsilon=0.1)
    # read_data("metis_rb_e10.csv", "Metis-RB", color=8, epsilon=0.1)
    read_data("patoh_d_e10.csv", "PaToH", color=4, epsilon=0.1)
    read_data("pulp_e10.csv", "PuLP", color=5, epsilon=0.1)
    # read_data("patoh_q_e10.csv", "PaToH-Q", color=7, epsilon=0.1)
    read_data("parmetis_e10.csv", "ParMetis", color=6, epsilon=0.1)
  }
}

##############################
##############################

if (!old_data) {
  # data <- get_data(c(
  #   "paper",
  #   "md-eps",
  #   "r1",
  #   "ufm-r1-reducedw",
  #   "ufm-r1-penalty-2-10"
  #   ))
  data <- get_data(c(
    "ufm-LE-fallback-1round",
    "ufm-WF-rbfix"
    ))
  basename <- "rebalancer_fix"
  plotFor(data, paste(basename, "quality", sep="_"))
  plotRunningTime(data, paste(basename, "time", sep="_"))
  printTable(data)
}

if (param_tuning) {
  # ablation data
  data <- get_data(c("Naive", "$L_1$ imbalance", "+\\,fallback"))
  basename <- "presentation_ablation"
  plotFor(data, paste(basename, "quality", sep="_"))
  plotFor(data, paste(basename, "quality", sep="_"), legend=T)
  printTable(data)

  # # refinement data
  # data <- get_data(c("$-$uLP/$-$uFM", "$+$uLP/$-$uFM (final config)", "$-$uLP/$+$uFM", "$+$uLP/$+$uFM"))
  # basename <- "refinement"
  # plotFor(data, paste(basename, "quality", sep="_"))
  # plotFor(data, paste(basename, "quality", sep="_"), legend=T)
  # printTable(data)
}


if (old_data && e == 0.03 && !param_tuning) {
  # data <- get_data(c("Mt-KaHyPar-MC", "Metis", "ParMetis", "PaToH", "PuLP"))
  # basename <- "presentation"
  # plotFor(data, paste(basename, "quality", sep="_"), legend=T)
  # plotFor(data, tags="ufm_irregular", paste(basename, "quality_ufm_irregular", sep="_"), hide_x=T)
  # plotFor(data, tags="ufm_regular", paste(basename, "quality_ufm_regular", sep="_"), hide_x=T)
  # # both sets in one figure, with a common legend:
  # plotCombined(create_performance_profile, data, paste(basename, "quality_ufm", sep="_"),
  #              groups=list("Set I"="ufm_irregular", "Set R"="ufm_regular"), titles=T)

  data <- get_data(c("Mt-KaHyPar-MC", "Mt-KaHyPar-MC 1", "PaToH"))
  printTableRT(data, tags=list(c("ufm_irregular", "ufm_regular"), c("hg", "ispd3", "dac3")), filter=F)
  data <- get_data(c("Metis", "ParMetis", "PuLP"))
  printTableRT(data, tags=list(c("ufm_irregular", "ufm_regular"), c("hg", "ispd3", "dac3")), filter=F)

  # data <- get_data(c("96 threads", "16 threads", "1 thread"))
  # basename <- "num_threads"
  # plotFor(data, tags=c("ufm_irregular", "ufm_regular"), paste(basename, "quality", sep="_"))
  # plotFor(data, tags="ufm_regular", paste(basename, "quality", sep="_"), legend=T, half=T)
  # printTable(data, tags=c("ufm_irregular", "ufm_regular"))

  # data <- get_data(c("Mt-KaHyPar-MC", "Mt-KaHyPar-MC ($d=6$)", "PaToH", "PaToH ($d=6$)"))
  # basename <- "6_dimensions"
  # plotFor(data, paste(basename, "quality", sep="_"), legend=T)
  # printTable(data)
}

if (old_data && e == 0.01) {
  data <- get_data(c("Mt-KaHyPar-MC", "Metis", "ParMetis", "PaToH", "PuLP"))
  basename <- "final_e1"
  plotFor(data, tags="ufm_irregular", paste(basename, "quality_ufm_irregular", sep="_"), hide_x=T)
  plotFor(data, tags="ufm_regular", paste(basename, "quality_ufm_regular", sep="_"), hide_x=T)
  printTableRT(data, tags=c("ufm_irregular", "ufm_regular"))

  data <- get_data(c("Mt-KaHyPar-MC ($d=3$)", "Mt-KaHyPar-MC ($d=6$)", "PaToH ($d=3$)", "PaToH ($d=6$)"))
  basename <- "6_dimensions_e1"
  plotFor(data, paste(basename, "quality", sep="_"))
}

if (old_data && e == 0.1) {
  data <- get_data(c("Mt-KaHyPar-MC", "Metis", "ParMetis", "PaToH", "PuLP"))
  basename <- "final_e10"
  plotFor(data, tags="ufm_irregular", paste(basename, "quality_ufm_irregular", sep="_"))
  plotFor(data, tags="ufm_regular", paste(basename, "quality_ufm_regular", sep="_"))
  printTableRT(data, tags=c("ufm_irregular", "ufm_regular"))
}


############## Histograms ##############

if (old_data && e == 0.03 && F) {
  data <- read_data_no_aggreg("final_config_nl.csv")
  data <- data %>% mutate(tag = ifelse(tag %in% c("ispd3", "dac3"), "vlsi", tag))

  save_plot(histogram_plots(
    data,
    tag_list=c("hg", "vlsi", "ufm_irregular", "ufm_regular"),
    name_list=c("rebalancer_calls", "rebalancing_greedy_rounds", "fallback_calls"),
    tag_mapping=list(hg="Set H", vlsi="Set V", ufm_irregular="Set I", ufm_regular="Set R"),
    name_mapping=list(rebalancer_calls="Reb. Calls", rebalancing_greedy_rounds="Greedy Rounds", fallback_calls="Fallback"),
    latex_export=cfg$tex_export
  ), "histograms", width=5.6, height=3.6)
}


############## Running Time Shares Plot ##############

if (F) {
  objectives <- c(
    "avg_preprocessing_time", "avg_coarsening_time", "avg_initial_partitioning_time", "avg_refinement_time", "avg_rebalancing_time")
  obj_names <- c(
    "Preprocessing", "Coarsening", "Initial Partitioning", "Refinement", "Rebalancing")  # "Refinement (w/o Reb.)"

  shares <- function(name, algo, tags, x_breaks = T) {
    plotRunningTimeShares(get_data(algo), paste0("running_time_share_", name), objectives, obj_names,
                          tags = tags, step = 0.5, legend_pos = "right", legend_cols = 1,
                          x_breaks = x_breaks, width = 5.6, height = 2.4)
  }

  if (old_data && e == 0.03) {
    # shares("t96", "Mt-KaHyPar-MC", "dac3")
    # shares("t1", "Mt-KaHyPar-MC 1", "dac3")
    # shares("regular", "Mt-KaHyPar-MC", "ufm_regular", F)
    # shares("irregular", "Mt-KaHyPar-MC", "ufm_irregular", F)
  }

  if (!old_data && e == 0.03) {
    # shares("scalabilitySHD_t96", "ufm-WF-include5", "dac3")
    # shares("scalabilityB_t96", "ufm-LE", "dac3")
  }
}


############## Relative Running Time Plot ##############

if (F) {
  data <- get_data(c("ufm-LE", "ufm-WF-rbfix"))
  plotRelativeRunningTime(data, get_data("ufm-LE-fallback-1round")[[1]], "relative_running_time")
}
