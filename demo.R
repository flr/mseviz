# demo.R - DESC
# ~/Projects/FLR/mse/pkgs/mseviz/demo.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


library(mseviz)

data(pleruns)

perf_long <- performance(pleruns, period=list(long=2041:2055))


# -- plotBPs {{{


plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC"))

plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC"),
  show.mean=c("SBMSY"))

# Plot all statistics
plotBPs(perf)
# Plot selected statistics
plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC"))
# Use FLR's own colourblind-friendly palette
plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC")) +
  scale_fill_flr()
# Add targets and limits by statistics, as named vectors
plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC"),
  target = c(SBMSY = 1, FMSY = 1, PSBlim = 0.05), limit = c(FMSY = 1))
# Add references in gray
plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC"),
  reference = c(PSBlim = 0.05))
# size controls the diameter of the point behind thin boxplots
plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC"),
  size = 3)
# Signal MPs by type (color) and target level (hue)
plotBPs(perf_long, statistic=c("SBMSY", "FMSY", "C", "IACC")) +
  scale_fill_manual(values = c(
    "#f70e4a", "#fa537d", "#fc98b1",
    "#1189af", "#30beeb", "#83d8f3"))


