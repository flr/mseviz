# mseviz.R - DESC
# ~/Projects/FLR/mse/pkgs/mseviz/R/mseviz.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

#' mseviz: Visualisation of Management Strategy Evaluation Results
#'
#' Tools for visualising management strategy evaluation (MSE) results.
#'
#' @import methods
#' @import FLCore
#' @import ggplotFL
#' @import data.table
#' @import mse
#' @import xtable
#' @import patchwork
#' @importFrom scales percent
#' @importFrom stats as.formula mad setNames uniroot
#' @importFrom ggplot2 aes annotate element_blank element_text expand_limits
#'   facet_grid facet_wrap geom_blank geom_boxplot geom_col geom_hline
#'   geom_line geom_linerange geom_path geom_point geom_ribbon geom_text
#'   geom_tile geom_vline guide_legend guides label_parsed labeller labs
#'   scale_color_identity scale_colour_manual scale_discrete_manual
#'   scale_fill_manual scale_shape scale_x_continuous scale_x_discrete
#'   scale_y_continuous scale_y_discrete theme theme_minimal xlab ylab
#' @importFrom grDevices hcl.colors
#' @importFrom rlang syms
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  ".", "..cols", "..limit", "..reference", "..target",
  "10%", "50%", "90%",
  "category_f", "category_lb", "cell", "col_f", "data",
  "direction", "fig", "group_tt", "hi", "lo", "mad_val",
  "med", "mid", "middle", "rank_grp", "rank_val",
  "row_label", "row_label_f", "signed_med", "statistic",
  "style_tt", "text_col", "tt", "tuned", "unit", "value", "worm",
  "x50%", "y50%", "ymax", "ymin"
))
