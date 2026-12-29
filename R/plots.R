# plots.R - DESC
# mseviz/R/plots.R

# Copyright European Union, 2015-2016
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# plotBPs {{{

#' Boxplot by MP for a set of performance statistics
#'
#' Draws one boxplot per management procedure (MP), with a panel for each
#' performance statistic. By default the box spans the 0.25 to 0.75 quantiles,
#' the whiskers the 0.10 to 0.90 quantiles, and the line and point mark the
#' median. No outliers are drawn.
#'
#' Panels are wrapped by statistic if `data` holds a single `biol`, and laid
#' out as a statistic by `biol` grid otherwise.
#'
#' @param data A `data.table` of performance statistics in long format, for a
#'   single year, with columns `statistic`, `name`, `data` (the values), `year`,
#'   `biol` and `mp`. An optional `label` column sets how MPs are named and,
#'   if a factor, how they are ordered. Otherwise `mp` is used, in order of
#'   appearance. Values of `name` are parsed as plotmath expressions to label
#'   the panels. **Note:** `label` is added or converted to a factor by
#'   reference, so the object passed in is modified.
#' @param statistics Character vector of statistics to plot, matched against
#'   `data$statistic`. Also sets the order of the panels. Defaults to all
#'   statistics in `data`.
#' @param size Size of the point drawn at the centre of each box, which keeps
#'   very thin boxes visible.
#' @param target,limit,reference Named numeric vectors, with names matching
#'   values of `statistic`, giving horizontal lines to add to those panels.
#'   Targets are drawn in green, limits in red and references in gray. Omit the
#'   argument to draw no line; do not pass `NULL`.
#' @param yminmax Numeric vector of length two with the quantiles for the lower
#'   and upper ends of the whiskers.
#' @param lowupp Numeric vector of length two with the quantiles for the lower
#'   and upper edges of the box.
#' @param show.mean Character vector of statistics for which the mean replaces
#'   the median, both as the line and the point. Point is then coloured black.
#'
#' @return A `ggplot` object, which can be modified with further `ggplot2`
#'   layers and scales.
#'
#' @export
#'
#' @examples
#' data(pleruns)
#' # Get long-term performance
#' perf <- performance(pleruns, period=list(long=2041:2055))
#' # Plot all statistics
#' plotBPs(perf)
#' # Plot selected statistics
#' plotBPs(perf, statistics = c("SBMSY", "FMSY", "PSBlim"))
#' # Use FLR's own colourblind-friendly palette
#' plotBPs(perf, statistics = c("SBMSY", "FMSY", "PSBlim")) +
#'   scale_fill_flr()
#' # Add targets and limits by statistic, as named vectors
#' plotBPs(perf, statistics = c("SBMSY", "FMSY", "PSBlim"),
#'   target = c(SBMSY = 1, FMSY = 1, PSBlim = 0.05), limit = c(FMSY = 1))
#' # Add references in gray
#' plotBPs(perf, statistics = c("SBMSY", "FMSY", "PSBlim"),
#'   reference = c(PSBlim = 0.05))
#' # size controls the diameter of the point drawn on each box
#' plotBPs(perf, statistics = c("SBMSY", "FMSY", "PSBlim"), size = 3)
#' # Signal six MPs by type (hue) and target level (lightness)
#' plotBPs(perf, statistics = c("SBMSY", "FMSY", "PSBlim")) +
#'   scale_fill_manual(values = c(
#'     "#f70e4a", "#fa537d", "#fc98b1",
#'     "#1189af", "#30beeb", "#83d8f3"))
#' @export

plotBPs <- function(data, statistics = unique(data$statistic), size = 3,
  target = NULL, limit = NULL, reference = NULL,
  yminmax = c(0.10, 0.90), lowupp = c(0.25, 0.75), show.mean = NULL) {

  # KEEP original data untouched
  data <- copy(data)

  # check single year 
  if(length(data[, unique(year)]) > 1)
    stop("plotBPs currently only works for a single 'year', please subset or aggregate")

  # CHECK quantiles
  if (any(c(length(yminmax), length(lowupp)) != 2)) {
    stop("'yminmax' and 'lowupp' must be both of length 2")
  }
  
  # SET label if missing
  if (is.null(data[["label"]])) {
    data[, label := mp]
  }

  # ORDER label as in input
  if (!is.factor(data$label))
    data[, label := factor(label, levels = unique(label))]
  
  # SUBSET statistics
  data <- data[statistic %in% statistics, ]

  # ORDER name as of statistics
  data <- data[, name := factor(name, levels = unique(name)[match(statistics,
    unique(statistic))], ordered = TRUE)]

  dat <- data[, .(
    ymin = quantile(data, yminmax[1], na.rm = TRUE),
    lower = quantile(data, lowupp[1], na.rm = TRUE),
    middle = median(data, na.rm = TRUE),
    mean = mean(data, na.rm = TRUE),
    upper = quantile(data, lowupp[2], na.rm = TRUE),
    ymax = quantile(data, yminmax[2], na.rm = TRUE)),
  by = .(label, statistic, name, year, biol)]

  # MERGE name + year if needed
  # id <- dat[, length(unique(year)) == 2, by = name]
  # dat[name %in% as.character(id[id$V1, name]),
  #  name := as.character(paste0(name, " (", year, ")"))]

  # CENTRAL tendency: mean for show.mean (tuned)
  dat[, tuned := statistic %in% show.mean]
  dat[tuned == TRUE, middle := mean]

  # PLOT data ~ label, colour by label
  p <- ggplot(dat, aes(x = label, ymin = ymin, lower = lower, middle = middle,
    upper = upper, ymax = ymax, fill = label, group=label)) +
    # BOX line at chosen central tendency, circle as legend key
    geom_boxplot(stat = "identity", key_glyph = "point") +
    # CIRCLE filled with MP colour (median)
    geom_point(aes(x = label, y = middle, fill = label), shape = 21,
      colour = "black", size = size, stroke = 1, inherit.aes = FALSE) +
    # BLACK circle on top for tuned statistics (mean)
    geom_point(data = dat[tuned == TRUE], aes(x = label, y = middle),
      shape = 21, colour = "black", fill = "black", size = size, stroke = 1,
      inherit.aes = FALSE) +
    guides(fill = guide_legend(override.aes = list(shape = 21,
      colour = "black", size = size))) +
    # DELETE axis labels, LEGEND in 6th panel
    xlab("") + ylab("") +
    # TODO legend pos by no. of panels
    theme(axis.text.x = element_blank(), legend.position = c("right"),
      # DELETE legend title
      legend.title = element_blank())

    # PANELS per statistics
  if(length(unique(dat$biol)) == 1)
    p <- p + facet_wrap(~name, scales = "free", labeller = "label_parsed")
  else
    p <- p + facet_grid(name~biol, scales = "free", labeller = "label_parsed")

  # TODO: ADD white and dotted line at median (mean) for show.mean facets

  # TARGET
  if (!is.null(target)) {
    nms <- names(target)
    dat <- unique(data[statistic %in% nms, .(statistic, name, biol)])
    dat[, target := unlist(..target)[match(statistic, nms)]]
    p <- p + geom_hline(data = dat, aes(yintercept = target),
      colour = "green", linetype = "longdash", linewidth=1)
  }

  # LIMIT
  if (!missing(limit)) {
    nms <- names(limit)
    dat <- unique(data[statistic %in% nms, .(statistic, name, biol)])
    dat[, limit := unlist(..limit)[match(statistic, nms)]]
    p <- p + geom_hline(data = dat, aes(yintercept = limit),
      colour = "red", linetype = "longdash", linewidth = 1)
  }

  # REFERENCE
  if (!missing(reference)) {
    nms <- names(reference)
    dat <- unique(data[statistic %in% nms, .(statistic, name, biol)])
    dat[, reference := unlist(..reference)[match(statistic, nms)]]
    p <- p + geom_hline(data = dat, aes(yintercept = reference),
      colour = "gray", linetype = "longdash", linewidth = 1)
  }

  return(p)
} # }}}

# plotTOs {{{

#' Trade-offs plot by MP for a set of performance statistics
#'
#' Plots one performance statistic, on the x axis, against one or more others,
#' with a panel for each y statistic (Figure 4). For each management procedure
#' (MP), the point marks the central quantile and the crossed lines span the
#' outer quantiles of both statistics.
#'
#' @param data A `data.table` of performance statistics in long format, with
#'   columns `statistic`, `name`, `data` (the values), `year` and `mp`, for a
#'   single year or period. An optional `label` column sets how MPs are named.
#'   Otherwise `mp` is used. Every MP must have every plotted statistic.
#'   **Note:** `label` is added or converted to a factor by reference, so the
#'   object passed in is modified.
#' @param x Name of the single statistic for the x axis. Defaults to the first
#'   one in `data`.
#' @param y Character vector of statistics for the y axis, one per panel.
#'   Defaults to all statistics other than `x`. Panel order follows `name`, not
#'   the order of `y`.
#' @param probs Numeric vector of three increasing quantiles: lower end of the
#'   lines, point, and upper end of the lines.
#' @param size Default value for `linewidth`. It does not change the size of
#'   the points.
#' @param linewidth Width of the quantile lines.
#' @param alpha Transparency of the quantile lines.
#'
#' @return A `ggplot` object, which can be modified with further `ggplot2`
#'   layers and scales.
#'
#' @export
#'
#' @examples
#' data(pleruns)
#' # Get long-term performance
#' perf <- performance(pleruns, period=list(long=2041:2055))
#' # Plot catch against all other statistics
#' plotTOs(perf, x = "C")
#' # Plot selected statistics
#' plotTOs(perf, x = "C", y = c("SBMSY", "FMSY", "PSBlim"))
#' # Use FLR's own colourblind-friendly palette
#' plotTOs(perf, x = "C", y = c("SBMSY", "FMSY", "PSBlim")) +
#'   scale_fill_flr()
#' # Add a reference line on the x axis
#' plotTOs(perf, x = "SBMSY", y = c("FMSY", "PSBlim")) +
#'   geom_vline(xintercept = 1, linetype = "longdash", colour = "gray")
#' # Show a narrower range of quantiles
#' plotTOs(perf, x = "C", y = c("SBMSY", "FMSY"),
#'   probs = c(0.25, 0.50, 0.75))
#' # Thicker quantile lines
#' plotTOs(perf, x = "C", y = c("SBMSY", "FMSY"), linewidth = 1)
#' # Signal six MPs by type (hue) and target level (lightness)
#' plotTOs(perf, x = "C", y = c("SBMSY", "FMSY", "PSBlim")) +
#'   scale_fill_manual(values = c(
#'     "#f70e4a", "#fa537d", "#fc98b1",
#'     "#1189af", "#30beeb", "#83d8f3"))
#' @export

plotTOs <- function(data, x = unique(data$statistic)[1],
  y = setdiff(unique(data$statistic), x), probs = c(0.10, 0.50, 0.90),
  size = 4, linewidth=0.5, alpha = 0.75) {

  # COPY data to avoid modifying original
  data <- copy(data)

  # CHECK single year 
  if(length(data[, unique(year)]) > 1)
    stop("plotBPs currently only works for a single 'year', please subset or aggregate")

  # CHECK
  stopifnot(
    # x is of length 1
    "'x' must be a single statistic found in data$statistic" =
      length(x) == 1 && x %in% data$statistic,
    # y is present in data$statistic
    "'y' must be present in data$statistic" =
      y %in% data$statistic,
    # probs is of length 3, increasing 0-1
    "'probs' must be three increasing values between 0 and 1" =
      is.numeric(probs) && length(probs) == 3 && !anyNA(probs) &&
      all(probs >= 0 & probs <= 1) && !is.unsorted(probs, strictly = TRUE))

  # SET label if missing
  if (is.null(data[["label"]])) {
    data[, label := mp]
  }

  # ORDER label as in input
  if (!is.factor(data$label))
    data[, label := factor(label, levels = unique(label))]
  
  # CALCULATE quantiles
  data <- data[, as.list(quantile(data, probs = probs, na.rm = TRUE)),
    keyby = list(statistic, name, year, label)
  ]

  # LABELS probs
  xsyms <- syms(paste0("x", probs))
  ysyms <- syms(paste0("y", probs))

  # SUBSET statistics
  daty <- data[statistic %in% y, ]
  setnames(daty, seq(5, 4 + length(probs)), paste0("y", probs))
  datx <- data[statistic %in% x, ]
  setnames(datx, seq(5, 4 + length(probs)), paste0("x", probs))

  # MERGE x into y
  dat <- merge(daty, datx[, !c("statistic", "name")], by = c("label", "year"))

  p <- ggplot(dat, aes(x = !!xsyms[[2]], y = !!ysyms[[2]])) +
    xlab(parse(text = as.character(unique(datx$name)))) +
    ylab("") +
    # PLOT lines
    geom_linerange(aes(ymin = !!ysyms[[1]], ymax = !!ysyms[[3]]),
      linewidth = linewidth,
      alpha = alpha
    ) +
    geom_linerange(aes(xmin = !!xsyms[[1]], xmax = !!xsyms[[3]]),
      linewidth = linewidth,
      alpha = alpha
    ) +
    # PLOT median dots
    geom_point(aes(fill = label), shape = 21, size = size) +
    facet_wrap(~name, scales = "free_y", labeller = "label_parsed") +
    scale_shape(solid = FALSE) +
    theme(legend.title = element_blank())

  return(p)
}
# }}}

    # kobeMPs {{{

    #' Kobe plot by MP
    #'
    #' Plots relative spawning biomass against relative fishing mortality for each
    #' management procedure (MP), over the four coloured Kobe quadrants. The point
    #' marks the median and the crossed lines span the outer quantiles. With
    #' several years, a thin line joins the annual medians, a faded point marks the
    #' first year, and the point and quantile lines show the last year.
    #'
    #' @param data A `data.table` of performance statistics in long format, with
    #'   columns `statistic`, `name`, `data` (the values), `year` and `mp`. With
    #'   several years, `year` must be numeric or convertible to numeric. An
    #'   optional `label` column sets how MPs are named. Otherwise `mp` is used.
    #' @param x,y Names of the statistics for the x and y axes. The axis titles are
    #'   always SB/SBMSY and F/FMSY, whatever is chosen here.
    #' @param SBlim,Flim Biomass and fishing mortality limits, drawn in gray. Set
    #'   either to `NULL` to draw neither.
    #' @param Ftarget,SBtarget Targets, drawn as dashed lines. Both must be given
    #'   for them to be drawn.
    #' @param probs Numeric vector of three increasing quantiles: lower end of the
    #'   lines, point, and upper end of the lines. The second must be 0.50.
    #' @param size Width of the quantile lines. It does not change the size of the
    #'   points.
    #' @param alpha Transparency of the quantile lines.
    #'
    #' @return A `ggplot` object, which can be modified with further `ggplot2`
    #'   layers, scales and facets.
    #'
    #' @examples
    #' data(pleruns)
    #' # Get long-term performance
    #' perf <- performance(pleruns, period=list(long=2041:2055))
    #' # Default Kobe plot
    #' kobeMPs(perf)
    #' # Add targets
    #' kobeMPs(perf, Ftarget = 0.80, SBtarget = 0.80)
    #' # Remove the limits
    #' kobeMPs(perf, SBlim = NULL, Flim = NULL)
    #' # Show a narrower range of quantiles
    #' kobeMPs(perf, probs = c(0.25, 0.50, 0.75))
    #' # Use FLR's own colourblind-friendly palette for the MPs
    #' kobeMPs(perf) +
    #'   scale_fill_flr()
    #' # One panel per MP
    #' kobeMPs(perf) +
    #'   facet_wrap(~label)
    #' @export

    kobeMPs <- function(data, x = "SBMSY", y = "FMSY",
      SBlim = 0.40, Flim = 1.4, Ftarget = NULL, SBtarget = NULL,
      probs = c(0.10, 0.50, 0.90), size = 0.75, alpha = 1) {

      # COPY data to avoid modifying original
      data <- copy(data)

      # CHECK
      stopifnot(
        # x and y in statistics
        "'x' and 'y' must each be one statistic in data$statistic" =
          length(x) == 1 && length(y) == 1 && all(c(x, y) %in% data$statistic),
        # probs is of length 3, increasing 0-1 with 0.5 in the middle
        "'probs' must be three increasing values with 0.5 in the middle" =
          is.numeric(probs) && length(probs) == 3 && !anyNA(probs) &&
          all(probs >= 0 & probs <= 1) && !is.unsorted(probs, strictly = TRUE) &&
          probs[2] == 0.5,
        # every MP has x and y in every year
        "every MP must have both 'x' and 'y' for the same years" = {
          yrs <- unique(data[statistic %in% c(x, y), .(mp, statistic, year)])
          nrow(yrs) == uniqueN(data$mp) * uniqueN(c(x, y)) * uniqueN(yrs$year)
        }
      )

      # SET numeric years if more than one, to sort them in time
      multi <- uniqueN(data$year) > 1
      if (multi) {
        yr <- suppressWarnings(as.numeric(as.character(data$year)))
        if (anyNA(yr))
          stop("with multiple years, 'year' must be numeric")
        data[, year := yr]
      }

      # SET label if missing
      if (is.null(data[["label"]])) {
        data[, label := mp]
      }

      # CALCULATE quantiles
      data <- data[, as.list(quantile(data, probs = probs, na.rm = TRUE)),
        keyby = list(statistic, name, year, label)]

      # GET probs names
      xnprobs <- paste0("x", paste0(probs * 100, "%"))
      ynprobs <- paste0("y", paste0(probs * 100, "%"))

      # SET as symbols
      xsyms <- syms(xnprobs)
      ysyms <- syms(ynprobs)

      # SUBSET statistics
      daty <- data[statistic %in% y, ]
      setnames(daty, seq(5, 4 + length(probs)), ynprobs)
      datx <- data[statistic %in% x, ]
      setnames(datx, seq(5, 4 + length(probs)), xnprobs)

      # MERGE x and y by MP and year, in time order
      dat <- merge(daty, datx[, !c("statistic", "name")],
        by = c("label", "year"))
      setorder(dat, label, year)

      # FIRST and LAST year by MP
      first <- dat[, .SD[1L], by = label]
      last <- dat[, .SD[.N], by = label]

      # READJUST limits to include all that is drawn
      xlim <- max(2, ceiling(c(dat[[xnprobs[2]]], last[[xnprobs[3]]],
        SBlim, SBtarget) * 2) / 2, na.rm = TRUE)
      ylim <- max(2, ceiling(c(dat[[ynprobs[2]]], last[[ynprobs[3]]],
        Flim, Ftarget) * 2) / 2, na.rm = TRUE)

      # PLOT
      p <- ggplot(dat, aes(x = `x50%`, y = `y50%`)) +
        # DRAW Kobe background
        annotate("rect", xmin = 1, xmax = Inf, ymin = 0, ymax = 1,
          colour = "green", fill = "green") +
        annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
          colour = "yellow", fill = "yellow") +
        annotate("rect", xmin = 1, xmax = Inf, ymin = 1, ymax = Inf,
          colour = "orange", fill = "orange") +
        annotate("rect", xmin = 0, xmax = 1, ymin = 1, ymax = Inf,
          colour = "red", fill = "red") +
        # DRAW central GRID
        geom_hline(yintercept = 1) +
        geom_vline(xintercept = 1) +
        # SET lims
        scale_x_continuous(expand = c(0, 0), limits = c(0, xlim)) +
        scale_y_continuous(expand = c(0, 0), limits = c(0, ylim)) +
        # DROP background grid
        theme(
          panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          panel.background = element_blank(), axis.line = element_blank()
        ) +
        # TRAJECTORY of medians, only with multiple years
        if (multi) geom_path(aes(group = label), linewidth = 0.25)

      p <- p +
        # FIRST year, faded dot
        geom_point(data = first, aes(fill = label), shape = 15, size = 2,
          alpha = 0.5, show.legend = FALSE) +
        # LAST year, lines
        geom_linerange(data = last, aes(ymin = !!ysyms[[1]],
          ymax = !!ysyms[[3]]), linewidth = size, alpha = alpha) +
        geom_linerange(data = last, aes(xmin = !!xsyms[[1]],
          xmax = !!xsyms[[3]]), linewidth = size, alpha = alpha) +
        # LAST year, median dot
        geom_point(data = last, aes(fill = label), shape = 21, size = 4) +
        theme(legend.title = element_blank()) +
        # LABELS
        labs(x = expression(SB / SB[MSY]), y = expression(F / F[MSY]))

      # Limit
      if (!is.null(SBlim) && !is.null(Flim)) {
        p <- p +
          annotate(
            geom = "segment", x = SBlim, xend = Inf, y = Flim, yend = Flim,
            colour = "gray"
          ) +
          annotate(
            geom = "segment", x = SBlim, xend = SBlim, y = 0, yend = Flim,
            colour = "gray"
          ) +
          annotate("text",
            x = SBlim, y = 0.10, hjust = -0.10,
            label = "SB[lim]", parse = TRUE
          ) +
          annotate("text",
            x = xlim * 0.90, y = Flim, vjust = -0.10,
            label = "F[lim]", parse = TRUE
          )
      }

      # Target
      if (!is.null(SBtarget) && !is.null(Ftarget)) {
        p <- p + annotate(geom = "segment", x = SBtarget, xend = Inf,
            y = Ftarget, yend = Ftarget, linewidth = 0.25, linetype = 2) +
          annotate(geom = "segment", x = SBtarget, xend = SBtarget, y = 0,
            yend = Ftarget, linewidth = 0.25, linetype = 2) +
          annotate("text", x = SBtarget, y = 0.10, hjust = -0.10,
            label = "SB[targ]", parse = TRUE) +
          annotate("text", x = xlim * 0.90, y = Ftarget, vjust = -0.10,
            label = "F[targ]", parse = TRUE)
      }

      return(p)
    } # }}}

    # kobeTimeSeries {{{

    #' Time series of Kobe quadrant probabilities by MP
    #'
    #' Draws one panel per management procedure (MP), with stacked bars showing for
    #' each year the probability of being in each Kobe quadrant: green, yellow,
    #' orange and red.
    #'
    #' @param data A `data.table` of annual performance statistics, with columns
    #'   `statistic`, `data`, `year` and `label`. Only rows with `statistic` equal
    #'   to `"green"`, `"yellow"`, `"orange"` or `"red"` are used. `year` must be a
    #'   year, not a period name. `label` defines the panels. There should be one
    #'   row per `label`, `year` and `statistic`. **Note:** bars are rescaled to
    #'   sum to one, so missing quadrants or repeated rows are not visible in the
    #'   plot.
    #'
    #' @return A `ggplot` object, which can be modified with further `ggplot2`
    #'   layers and themes.
    #'
    #' @examples
    #' data(pleruns)
    #' data(statistics)
    #' # Compute annual Kobe quadrant probabilities
    #' perf <- performance(pleruns,
    #'   statistics = statistics[c("green", "yellow", "orange", "red")])
    #' # Use MP name as label, if missing
    #' if (is.null(perf[["label"]])) perf[, label := mp]
    #' # Plot all MPs
    #' kobeTimeSeries(perf)
    #' # Plot a single MP
    #' kobeTimeSeries(perf[label == label[1]])
    #' # One column of panels
    #' kobeTimeSeries(perf) +
    #'   facet_wrap(~label, ncol = 1)
    #' # Move the legend
    #' kobeTimeSeries(perf) +
    #'   theme(legend.position = "right")
    #' @export

    kobeTimeSeries <- function(data) {

      # COPY data to avoid modifying original
      data <- copy(data)

      # SUBSET Kobe stats
      data <- data[, statistic := factor(statistic, levels = c("green", "yellow",
        "orange", "red"))][!is.na(statistic)]

      # CHECK four quadrants per label and year, summing to 1
      chk <- data[, .(n = .N, total = sum(data)), by = .(label, year)]
      stopifnot(
        "need four quadrants per label and year, summing to 1" =
          all(chk$n == 4) && isTRUE(all.equal(chk$total, rep(1, nrow(chk))))
      )

      # ADD label if missing
      if (is.null(data[["label"]]))
        data[, label := mp]

      # No. of labels
      nlab <- data[, length(unique(label))]

      # PLO
      ggplot(data, aes(x = ISOdate(year, 1, 1), y = data, fill = statistic)) +
        geom_col(position="fill") +
        # geom_tile(position="fill") +
        # geom_vline(aes(xintercept=ISOdate(year, 1, 1)), colour="grey", alpha=0.5) +
        scale_discrete_manual(
          name = "Kobe Quadrant", aesthetics = c("fill"),
          values = c(
            green = "darkgreen", red = "red", yellow = "yellow2",
            orange = "orange"),
          # TODO: ADD logical AND symbol \u2227
          labels = c(
            green = expression("P("*B>B[MSY]~"\U2227"~F<F[MSY]*")"),
            yellow = expression("P("*B<B[MSY]~"\U2227"~F<F[MSY]*")"),
            orange = expression("P("*B>B[MSY]~"\U2227"~F>F[MSY]*")"),
            red = expression("P("*B<B[MSY]~"\U2227"~F>F[MSY]*")"))) +
        facet_wrap(~label) +
        xlab("") +
        ylab("") +
        # theme(legend.position = c(.85, .15)) +
        theme(legend.position = "bottom", 
        legend.justification = ifelse(nlab == 1, "left", "center")) +
        scale_y_continuous(labels = percent)

    } # }}}

    # plotTimeSeries {{{

    #' Time series of performance statistics by MP
    #'
    #' Plots the distribution across iterations of one or more statistics over
    #' time, with a panel for each statistic. For each management procedure (MP), a
    #' median line is drawn with bands for the 0.10 to 0.90 and 0.25 to 0.75
    #' quantiles. The operating model (OM) history can be added as a grey median
    #' line with a 0.10 to 0.90 band. A dashed vertical line marks the first year
    #' with an MP.
    #'
    #' @param x A `data.table` of annual performance statistics for the MP runs, in
    #'   long format, with columns `statistic`, `name`, `data` (the values), `year`,
    #'   `iter` and `mp`. `name` is parsed as a plotmath expression to label the
    #'   panels. An optional `label` column names the MPs; otherwise `mp` is used.
    #' @param y Optional `data.table` of annual performance statistics for the OM,
    #'   with columns `statistic`, `data`, `year` and, if `byom = TRUE`, `om`. Only
    #'   years up to the first MP year are drawn, and only for statistics also in
    #'   `x`. If given, rows of `x` with an empty `mp` are dropped. Statistics must
    #'   be defined as in `x`, with the same reference points.
    #' @param statistics Character vector of statistics to plot. Also sets the
    #'   order of the panels.
    #' @param worms Individual iterations of `x` to draw as lines. `TRUE` samples
    #'   five at random, a single number samples that many, and a character vector,
    #'   or a numeric vector of two or more values, selects those iterations. With a
    #'   single MP, each iteration gets its own colour; otherwise lines take the
    #'   colour of their MP. Defaults to `NULL`, for none.
    #' @param label Whether to name MPs with labels on the plot (`TRUE`) or with a
    #'   legend (`FALSE`). The default, `NULL`, uses labels for a single statistic
    #'   and a legend otherwise. Not to be confused with the `label` column of
    #'   `x`, which sets the text shown.
    #' @param byom Whether to add a column of panels for each OM. Otherwise
    #'   quantiles pool all OMs. OM names must match between `x` and `y`.
    #'
    #' @return A `ggplot` object, which can be modified with further `ggplot2`
    #'   layers and themes.
    #'
    #' @examples
    #' data(pleom)
    #' data(pleruns)
    #' data(statistics)
    #' stats <- statistics[c("SB", "R", "C", "F")]
    #' # Compute annual statistics for MP runs and OM
    #' perf <- performance(pleruns, statistics = stats)
    #' hist <- performance(om, statistics = stats)
    #' # Plot the MP runs
    #' plotTimeSeries(perf)
    #' # Add the OM history
    #' plotTimeSeries(perf, hist)
    #' # One column of panels per OM
    #' plotTimeSeries(perf, hist, byom = TRUE)
    #' # A single statistic, with MPs labelled on the plot
    #' plotTimeSeries(perf, hist, statistics = "SB")
    #' # Add chosen iterations
    #' plotTimeSeries(perf, hist, worms = c("1", "2"))
    #' # Use FLR's own colourblind-friendly palette
    #' plotTimeSeries(perf, hist) +
    #'   scale_fill_flr() +
    #'   scale_colour_flr()
    #' @importFrom ggrepel geom_label_repel
    #' @export

    plotTimeSeries <- function(x, y = NULL, statistics = c("SB", "R", "C", "F"),
      worms = NULL, label = NULL, byom = FALSE) {

      # CHECK
      stopifnot(
        "'y' must be NULL or a table of OM performance" =
          is.null(y) || is.data.frame(y),
        "'label' must be NULL, TRUE or FALSE" =
          is.null(label) || isTRUE(label) || isFALSE(label),
        "'byom' must be TRUE or FALSE" =
          isTRUE(byom) || isFALSE(byom),
        "'byom' requires an 'om' column in 'x' and 'y'" =
          !byom || ("om" %in% names(x) && (is.null(y) || "om" %in% names(y)))
      )

      # COPY to avoid modifying original
      dat <- copy(x)

      # SET label if missing
      if (!"label" %in% colnames(dat)) {
        dat[, label := mp]
      }

      # GET dims
      yrs <- sort(dat[mp != "", unique(year)])
      yr <- yrs[ceiling(length(yrs) / 2)]

      # EXTRACT statistics
      dat <- dat[statistic %in% statistics, ]

      # DROP history in x if OM history is given
      if (!is.null(y))
        dat <- dat[mp != "", ]

      # SET name as factor with levels as in 'statistics' argument
      levs <- dat[, .SD[1], by = statistic][, .(statistic, name)]
      dat[, name := factor(name,
        levels = setNames(levs$name, nm = levs$statistic)[statistics])]

      # CONSTRUCT plot
      p <- ggplot(dat, aes(x = ISOdate(year, 1, 1), y = data, group = label)) +
        geom_flquantiles(aes(fill = label, colour = label),
          probs = c(0.10, 0.50, 0.90),
          alpha = 0.4
        ) +
        geom_flquantiles(aes(fill = label, colour = label),
          probs = c(0.25, 0.50, 0.75),
          alpha = 0.6
        ) +
        xlab("") +
        ylab("")

      # PANELS by statistic, and by OM if asked
      if (byom) {
        p <- p + facet_grid(name ~ om, scales = "free_y",
          labeller = labeller(name = label_parsed))
      } else {
        p <- p + facet_grid(name ~ ., scales = "free_y",
          labeller = labeller(name = label_parsed))
      }

      # ADD OM history up to the first MP year
      if (!is.null(y)) {
        map <- unique(dat[, .(statistic, name)])
        cols <- setdiff(names(y), "name")
        omh <- merge(y[year <= yrs[1], ..cols], map, by = "statistic")

        byv <- c("name", "year", if (byom) "om")
        qs <- omh[, .(lo = quantile(data, 0.10, na.rm = TRUE),
          mid = median(data, na.rm = TRUE),
          hi = quantile(data, 0.90, na.rm = TRUE)), by = byv]

        p <- p +
          geom_ribbon(data = qs, aes(x = ISOdate(year, 1, 1), ymin = lo,
            ymax = hi), fill = "grey60", alpha = 0.5, inherit.aes = FALSE) +
          geom_line(data = qs, aes(x = ISOdate(year, 1, 1), y = mid),
            inherit.aes = FALSE)
      }

      # SAMPLE 5 iters if worms=TRUE
      if (isTRUE(worms)) {
        worms <- sample(dat[, unique(iter)], 5)
      # or SAMPLE worms if single value
      } else if (is.numeric(worms) && length(worms) == 1) {
        worms <- sample(dat[, unique(iter)], worms)
      }

      # ADD worms
      if (is.numeric(worms) || is.character(worms)) {

        wdat <- dat[iter %in% worms]

        # ONE line per om (if present), label and iter
        cols_id <- intersect(c("om", "label", "iter"), names(wdat))
        wdat[, worm := do.call(paste, .SD), .SDcols = cols_id]

        if (uniqueN(dat[mp != "", label]) == 1) {
          # ONE MP: a colour per iter, outside the colour scale
          its <- unique(wdat$iter)
          pal <- hcl.colors(length(its), "Dark 3")
          for (i in seq_along(its)) {
            p <- p + geom_line(data = wdat[iter == its[i]],
              aes(group = worm), colour = pal[i], alpha = 0.7)
          }
        } else {
      # SEVERAL MPs: colour by MP
      p <- p + geom_line(data = wdat, aes(group = worm, colour = label),
        alpha = 0.5, show.legend = FALSE)
    }
  }

  # ADD line at start of MP years if om
  if(!is.null(y))
    p <- p + geom_vline(xintercept = ISOdate(yrs[1], 1, 1),
      linetype = 4, alpha = 0.3)

  # DEFAULT: labels if a single statistic, legend otherwise
  if (is.null(label))
    label <- length(statistics) == 1

  if (label) {
    # KEEP name (and om), so each label goes to its own panel
    byl <- c("label", "statistic", "name", "year", if (byom) "om")
    labdat <- dat[mp != "" & year == yr,
      .(data = median(data, na.rm = TRUE)), by = byl]
    labdat[, year := ISOdate(year, 1, 1)]

    p <- p + geom_label_repel(data = labdat,
      aes(x = year, y = data, label = label, colour = label),
      alpha = 0.7, min.segment.length = 0, show.legend = FALSE) +
      theme(legend.position = "none")
  } else {
    p <- p +
      guides(colour = guide_legend(title = "", position = "bottom",
        nrow = 1)) +
      theme(legend.title = element_blank())
  }

  return(p)
}
# }}}

# plotTSPanel {{{

plotTSPanel <- function(dat, metric = c("SB")) {

  # EXTRACT metric
  dat <- dat[statistic == metric, ]

  # SEPARATE periods
  da0 <- dat[mp == "", ]
  da1 <- dat[mp != ""]

  # SORT da1 by type, mp

  p0 <- ggplot(da0, aes(x = ISOdate(year, 1, 1), y = data, group = mp)) +
    geom_flquantiles(fill = "grey", probs = c(0.1, 0.50, 0.90), alpha = 0.2) +
    geom_flquantiles(fill = "grey", probs = c(0.25, 0.50, 0.75), alpha = 0.5) +
    xlab("") +
    ylab(metric)

  p1 <- ggplot(da1, aes(x = ISOdate(year, 1, 1), y = data, group = mp)) +
    geom_flquantiles(aes(fill = type), probs = c(0.1, 0.50, 0.90), alpha = 0.2) +
    geom_flquantiles(aes(fill = type), probs = c(0.25, 0.50, 0.75), alpha = 0.5) +
    facet_wrap(~label, ncol = 2) +
    xlab("") +
    ylab(metric)

  return(p0 / p1)

}

# }}}

# plot_perfTable {{{

plot_perfTable <- function(dt, row_var = "statistic", col_var = "label",
  value_var = "data", label_var = "name", highest_best = TRUE, values_best = 2,
  shade_color = "#2ca02c", fill_na = "grey97", show_mad = TRUE,
  category_var = NULL) {

  dt <- as.data.table(dt)

  has_category <- !is.null(category_var) && category_var %in% names(dt)

  # SUMMARISE mean(mad)
  if (has_category) {
    smry <- dt[,
      .(med         = median(get(value_var), na.rm = TRUE),
        mad_val     = mad(get(value_var),    na.rm = TRUE),
        row_label   = unique(get(label_var))[1L],
        category_lb = unique(get(category_var))[1L]),
      by = c(row_var, col_var)
    ]
  } else {
    smry <- dt[,
      .(med       = median(get(value_var), na.rm = TRUE),
        mad_val   = mad(get(value_var),    na.rm = TRUE),
        row_label = unique(get(label_var))[1L]),
      by = c(row_var, col_var)
    ]
  }

  # SET direction per row

  row_vals <- unique(smry[[row_var]])

  # highest_best can be:
  #  - a single logical: applies to every row_var value
  #  - a named logical vector, named by row_var values: per-row_var direction
  #  - an unnamed character vector of label_var ("name") values: those names
  #    are treated as "highest is best", every other name as "lowest is best"
  if (is.character(highest_best)) {
    dir_vec <- setNames(rep(FALSE, length(row_vals)), row_vals)
    dir_vec[names(dir_vec) %in% highest_best] <- TRUE
    dir_key <- row_var
  } else if (length(highest_best) == 1L || is.null(names(highest_best))) {
    dir_vec <- setNames(rep(as.logical(highest_best[1L]), length(row_vals)),
                        row_vals)
    dir_key <- row_var
  } else {
    dir_vec                      <- setNames(rep(TRUE, length(row_vals)), row_vals)
    dir_vec[names(highest_best)] <- as.logical(highest_best)
    dir_key <- row_var
  }

  dir_dt <- data.table(tmp_key = names(dir_vec), direction = unname(dir_vec))
  setnames(dir_dt, "tmp_key", dir_key)
  smry   <- merge(smry, dir_dt, by = dir_key, all.x = TRUE)

  # COMPUTE direction-aware rank within each row, 1 = best
  smry[, signed_med := ifelse(direction, -med, med)]
  smry[, rank_val   := frank(signed_med, ties.method = "min"), by = row_var]
  smry[, rank_grp := fifelse(rank_val <= values_best, as.character(rank_val), "none")]
  smry[, rank_grp := factor(rank_grp, levels = c(as.character(seq_len(values_best)), 
    "none"))]

    # SET fornmat decimals
  fmt <- function(x) {
    out <- character(length(x))
    a   <- abs(x)
    out[a < 10]              <- sprintf("%.2f", x[a < 10])
    out[a >= 10  & a < 100]  <- sprintf("%.1f", x[a >= 10 & a < 100])
    out[a >= 100]            <- sprintf("%.0f", x[a >= 100])
    out[is.na(x)]            <- NA_character_
    out
  }

  # BUILD cell text, with or without MAD
  if (show_mad) {
    smry[, cell := paste0(fmt(med), "\n(", fmt(mad_val), ")")]
  } else {
    smry[, cell := fmt(med)]
  }

  # ORDER rows and columns
  if (has_category) {
    row_order <- unique(smry[, .(row_label, category_lb)])$row_label
  } else {
    row_order <- unique(smry$row_label)
  }
  col_order <- unique(as.character(smry[[col_var]]))

  smry[, row_label_f := factor(row_label, levels = rev(row_order))]
  smry[, col_f        := factor(get(col_var), levels = col_order)]
  if (has_category) {
    smry[, category_f := factor(category_lb, levels = unique(category_lb))]
  }

  # COLOUR ramp for ranks 1-values_best, with luminance-based text colour
  # rank "1" (best) gets the darkest shade; shade_color = NA disables shading
  if (isFALSE(shade_color)) {
    fill_values <- c(setNames(rep(fill_na, values_best),
      as.character(seq_len(values_best))), "none" = fill_na)
  } else {
    ramp <- grDevices::colorRampPalette(c(shade_color, "white"))(values_best)
    fill_values <- c(setNames(ramp, as.character(seq_len(values_best))),
                   "none" = fill_na)
  }

# relative luminance (WCAG-style)
luminance <- function(hex) {
  rgb_mat <- grDevices::col2rgb(hex) / 255
  lin <- apply(rgb_mat, 2, function(ch) {
    ifelse(ch <= 0.03928, ch / 12.92, ((ch + 0.055) / 1.055)^2.4)
  })
  as.numeric(0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ])
}

# helper: blend two colours in RGB space (t in [0,1])
blend_hex <- function(col1, col2 = "white", t = 0.5) {
  a <- grDevices::col2rgb(col1)
  b <- grDevices::col2rgb(col2)
  m <- round((1 - t) * a + t * b)
  grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
}

if (isFALSE(shade_color)) {
  fill_values <- c(
    setNames(rep(fill_na, values_best), as.character(seq_len(values_best))),
    "none" = fill_na
  )
} else {
  # choose luminance spacing by number of ranks:
  # fewer ranks -> larger spacing; more ranks -> finer spacing
  L0 <- luminance(shade_color)
  Lmax <- 0.92
  min_delta <- 0.12
  target_end <- min(Lmax, L0 + max(min_delta, 0.55 / max(1, values_best - 1)))

  target_L <- if (values_best == 1L) L0 else seq(L0, target_end, length.out = values_best)

  # find blend-to-white factor t to hit each target luminance
  get_t_for_L <- function(Lt, base_col) {
    f <- function(t) luminance(blend_hex(base_col, "white", t)) - Lt
    lo <- 0; hi <- 1
    flo <- f(lo); fhi <- f(hi)
    if (flo >= 0) return(0)
    if (fhi <= 0) return(1)
    uniroot(f, c(lo, hi), tol = 1e-4)$root
  }

  ts <- vapply(target_L, get_t_for_L, numeric(1), base_col = shade_color)
  ramp <- vapply(ts, function(t) blend_hex(shade_color, "white", t), character(1))

  fill_values <- c(
    setNames(ramp, as.character(seq_len(values_best))),
    "none" = fill_na
  )
}

text_col_lookup <- setNames(
  ifelse(luminance(fill_values) < 0.45, "white", "black"),
  names(fill_values)
)
smry[, text_col := text_col_lookup[as.character(rank_grp)]]




  # BUILD plot

  p <- ggplot(smry, aes(x = col_f, y = row_label_f, fill = rank_grp)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = cell, color = text_col), size = 3, lineheight = 0.9) +
    scale_fill_manual(values = fill_values, guide = "none") +
    scale_color_identity() +
    scale_x_discrete(position = "top") +
    scale_y_discrete(labels=function(x)parse(text = as.character(x))) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid      = element_blank(),
      axis.text.x     = element_text(angle = 0, hjust = 0.5),
      axis.text.x.top = element_text(angle = 0, hjust = 0.5),
      plot.caption    = element_text(hjust = 0, size = 8, color = "grey30")
    )

  if (has_category) {
    p <- p + facet_grid(category_f ~ ., scales = "free_y", space = "free_y",
                        switch = "y") +
      theme(
        strip.placement    = "outside",
        strip.text.y.left  = element_text(angle = 0, face = "bold", hjust = 0),
        panel.spacing.y    = unit(0.6, "lines")
      )
  }

  return(p)
}

# }}}

# plotOMruns {{{

#' Plot operating model runs and management procedure projections
#'
#' Combines a time series of operating model runs with faceted time series for
#' management procedures. Vertical lines mark the last year in `x` and the
#' first year in `y`.
#'
#' @param x A `data.table` containing the operating model time series, including
#'   columns `statistic` and `year`, and the columns required by
#'   `plotTimeSeries()`.
#' @param y A `data.table` containing management procedure time series,
#'   including columns `statistic`, `year`, `mp`, and `name`, and the columns
#'   required by `plotTimeSeries()`. The selected rows must have one unique
#'   `name` value.
#' @param statistic A single character string identifying the statistic to
#'   plot. Defaults to `"SB"`.
#'
#' @return A patchwork plot combining the operating model and management
#'   procedure time series.
#' @export

plotOMruns <- function(x, y, statistic = "SB") {

  if (!is.character(statistic) || length(statistic) != 1L ||
      is.na(statistic)) {
    stop("`statistic` must be a single non-missing character string.")
  }

  sel <- statistic
  x <- x[statistic == sel]
  y <- y[statistic == sel]

  if (nrow(x) == 0L || nrow(y) == 0L) {
    stop("`x` and `y` must both contain the selected statistic.")
  }

  label <- unique(y[["name"]])
  if (length(label) != 1L || is.na(label)) {
    stop("The selected rows in `y` must have one non-missing `name`.")
  }

  # Convert spaces to plotmath spacing
  x[, name := sub(" ", "~", name, fixed = TRUE)]
  y[, name := sub(" ", "~", name, fixed = TRUE)]

  axis_label <- parse(text = y[, unique(name)])

  top <- left_strips(plotTimeSeries(x, label = FALSE)) +
    expand_limits(y = c(0, NA)) +
    scale_fill_manual(values = "grey") +
    scale_colour_manual(values = "black") +
    theme(strip.text.y.left = element_text(size = 11)) +
    geom_vline(
      xintercept = ISOdate(max(x[["year"]]), 1, 1),
      linetype = 4, alpha = 0.3
    )

  bottom <- plotTimeSeries(y, label = FALSE) +
    facet_wrap(~mp, ncol = 2) +
    ylab(axis_label) +
    theme(axis.title.y = element_text(size = 11)) +
    expand_limits(y = c(0, NA)) +
    geom_vline(
      xintercept = ISOdate(min(y[["year"]]), 1, 1),
      linetype = 4, alpha = 0.3
    )

  nrows <- ceiling(length(unique(y[["mp"]])) / 2)

  (top / free(bottom, type = "label", side = "l")) +
    plot_layout(heights = c(1, nrows)) &
    theme(legend.position = "none")
}

# }}}
