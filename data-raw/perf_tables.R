# perf_tables.R - DESC
# ~/Projects/FLR/mse/pkgs/mseviz/data-raw/perf_tables.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


library(mse)

data(pleruns)
data(pleom)

# GET overall table
perf <- performance(pleruns)

# short
perf_short <- performance(pleruns, period=list(short=2026:2030))

save(perf_short, file="../data/perf_short.rda", compress="xz")

# long
perf_long <- performance(pleruns, period=list(long=2046:2055))

save(perf_long, file="../data/perf_long.rda", compress="xz")

# timeseries with om
perf_om <- rbindlist(lapply(unique(perf$mp), function(i)
  performance(om, mp=i)))

perf_om <- performance(om, mp="")

perf_om[, label := mp]

perf_full <- rbindlist(list(perf_om,
  perf[statistic %in% unique(perf_om$statistic),]))

save(perf_full, file="../data/perf_full.rda", compress="xz")
