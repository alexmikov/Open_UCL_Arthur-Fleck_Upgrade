# OPEN UCL #############################################################
# global.R
#
# This file is sourced once, automatically, before app.R (and before any
# file in the R/ folder) whenever the app starts - both when run locally
# with runApp()/Run App, and when deployed to shinyapps.io
#
# It holds everything that is shared across every tab:
#   1. The package library() calls
#   2. Small helper / statistical functions used by more than one tab
#   3. The sidebar license/attribution HTML block
#
# You should not need to touch this file unless the new tab needs a new
# package or a new shared helper function.
#
# See README.md for the full file layout of the project.

# LIBRARIES #############################################################
library(shinydashboard)
library(shiny)
library(dashboardthemes)
library(readxl)
library(readODS)
library(tidyverse)
library(DT)
library(PerformanceAnalytics)
library(broom)
library(EnvStats)
library(readr)
library(pander)
library(qqplotr)
library(gridExtra)
library(grid)
library(shinycssloaders)
library(knitr)
library(trend)
library(lubridate)
library(markdown)
library(tinytex)
library(ggrain)  # raincloud plots (requires ggplot2 >= 4.0.0)


# SHARED HELPER FUNCTIONS ################################################

# Geometric mean. Kept for legibility even though EnvStats can also do this.
gm_mean <- function(a) {
  prod(a)^(1 / length(a))
}

# Land's H-UCL. Used by the Basic Stats tab.
Land_HUCL <- function(value, conf) {
  if (length(value) < 2 || n_distinct(value) < 2 || any(value <= 0) || length(value) > 200) {
    return(NA)
  }
  elnormAlt(
    value,
    method = "mvue", ci = TRUE, ci.type = "upper", ci.method = "land",
    conf.level = conf, parkin.list = "normal.approx"
  )$interval$limits["UCL"]
}

# Zou UCL. Used by the Basic Stats tab.
Zou_UCL <- function(value, conf) {
  if (length(value) < 2 || n_distinct(value) < 2 || any(value <= 0)) {
    return(NA)
  }
  elnormAlt(
    value,
    method = "mvue", ci = TRUE, ci.type = "upper", ci.method = "zou",
    conf.level = conf, parkin.list = "normal.approx"
  )$interval$limits["UCL"]
}


# Raincloud Box & Whisker plot. Used by the Basic Stats tab.
# Built with {ggrain}: jittered data points "rain" (left), box plot (centre) and
# half-violin "cloud" (right). Whisker caps, mean diamond and extreme-value
# markers (x) are added so the plot still reads as a box & whisker.
#   y     : numeric vector to plot (raw or log transformed values)
#   label : analyte name for the x axis
#   gv    : optional guideline value; draws a red dashed line labelled "Guideline"
#           (label sits on the left side of the plot; labels of nearby lines are
#           spaced apart so they never overlap, see place_line_labels)
#   ucl   : optional NAMED numeric vector of UCL values to draw, e.g.
#           c("Students t UCL" = 30.1, "Zou UCL" = 31.4). Each is drawn as a
#           dark blue dashed line labelled on the left with its name and value.
#           NA values (e.g. Lands HUCL for n > 200) are skipped.
#   log_scale : TRUE plots y (raw, positive values) on a log10 Y axis. The box,
#           whiskers, violin and extreme-value markers are then worked out on the
#           log scale, and the mean diamond is the geometric mean.
raincloud_box <- function(y, label, title, ylab, gv = NA, ucl = NULL, log_scale = FALSE) {
  keep <- is.finite(y)
  if (log_scale) keep <- keep & y > 0 # zero/negative values cannot go on a log axis
  df <- data.frame(name = label, y = y[keep])

  box_nudge <- position_nudge(x = 0.12) # box position, right of the rain
  box_width <- 0.08

  # Values beyond 1.5 x IQR from the box (same rule as a standard box plot)
  # (on a log axis the rule is applied to the log values, matching the box drawn)
  y_box <- if (log_scale) log10(df$y) else df$y
  q <- quantile(y_box, c(0.25, 0.75), names = FALSE)
  iqr <- q[2] - q[1]
  extremes <- df[y_box < q[1] - 1.5 * iqr | y_box > q[2] + 1.5 * iqr, , drop = FALSE]

  p <- ggplot(df, aes(x = name, y = y)) +
    geom_rain(
      rain.side = "r",
      point.args = list(colour = "gray25", alpha = 0.6, size = 2),
      point.args.pos = list(position = position_jitter(width = 0.05, height = 0, seed = 321)),
      boxplot.args = list(outlier.shape = NA, fill = "gray", colour = "black"),
      boxplot.args.pos = list(width = box_width, position = box_nudge),
      violin.args = list(fill = "gray", colour = "gray25", alpha = 0.6),
      violin.args.pos = list(side = "r", width = 0.7, position = position_nudge(x = 0.2))
    ) +
    stat_boxplot(geom = "errorbar", width = box_width, position = box_nudge) +
    stat_summary(fun = mean, geom = "point", shape = 23, size = 4, fill = "white",
                 position = box_nudge) +
    geom_point(data = extremes, shape = 4, size = 4, position = box_nudge) +
    scale_x_discrete(expand = expansion(add = c(0.3, 0.7))) + # trim empty space left of the rain
    theme_linedraw() +
    labs(title = title, x = "Analyte", y = ylab)

  # Log10 Y axis: plain-number labels (e.g. 0.5, 1, 2, 5, 10) and log tick marks
  if (log_scale) {
    p <- p +
      scale_y_log10(
        breaks = scales::breaks_log(n = 6),
        labels = function(b) ifelse(is.na(b), NA, format(b, scientific = FALSE, drop0trailing = TRUE, trim = TRUE))
      ) +
      annotation_logticks(sides = "l")
  }

  # Collect the reference lines to draw: guideline (red) and any selected UCLs (dark blue)
  ref_lines <- data.frame(y = numeric(0), label = character(0), colour = character(0))

  if (!is.null(gv) && !is.na(gv) && (!log_scale || gv > 0)) {
    ref_lines <- rbind(ref_lines, data.frame(y = gv, label = "Guideline", colour = "red"))
  }

  if (!is.null(ucl) && length(ucl) > 0) {
    ucl <- ucl[!is.na(ucl) & is.finite(ucl)]
    if (log_scale) ucl <- ucl[ucl > 0] # a log axis cannot show zero/negative values
    if (length(ucl) > 0) {
      ref_lines <- rbind(ref_lines, data.frame(
        y = unname(ucl),
        label = paste0(names(ucl), " = ", signif(unname(ucl), 4)),
        colour = "darkblue"
      ))
    }
  }

  if (nrow(ref_lines) > 0) {
    ref_lines <- ref_lines[order(ref_lines$y), , drop = FALSE]
    # Work out where each label goes so that no two labels overlap
    # (see place_line_labels below). Labels keep the same order as their lines.
    to_t   <- if (log_scale) log10 else identity # value -> position on the drawn axis
    from_t <- if (log_scale) function(v) 10^v else identity
    lab_t  <- place_line_labels(to_t(ref_lines$y), to_t(df$y))
    ref_lines$label_y <- from_t(lab_t$pos)
    # No border round the label box (the argument was renamed in ggplot2 4.0)
    no_border <- if (utils::packageVersion("ggplot2") >= "4.0.0") list(linewidth = 0) else list(label.size = 0)

    # All the lines first, then all the labels, so no line is drawn over a label
    for (k in seq_len(nrow(ref_lines))) {
      p <- p +
        geom_hline(yintercept = ref_lines$y[k], linetype = "dashed",
                   colour = ref_lines$colour[k], linewidth = 0.8)
    }
    for (k in seq_len(nrow(ref_lines))) {
      p <- p +
        # x = -Inf with hjust < 0 places the label just inside the LEFT edge of the panel.
        # Labels have a see-through white box, so a label that has been moved
        # off its own line stays readable where it crosses another line.
        do.call(annotate, c(list("label", x = -Inf, y = ref_lines$label_y[k],
                                 label = ref_lines$label[k], hjust = -0.03, vjust = 0.5,
                                 colour = ref_lines$colour[k], size = 3.5,
                                 fill = scales::alpha("white", 0.8),
                                 label.padding = unit(0.1, "lines")),
                            no_border))
    }
    # Make room on the axis for the top and bottom labels
    p <- p + expand_limits(y = from_t(c(min(lab_t$pos) - lab_t$gap / 2,
                                        max(lab_t$pos) + lab_t$gap / 2)))
  }
  p
}

# Label positions for the Guideline / UCL lines on the Box & Whisker plots.
#   line_y : line values, sorted low to high, on the axis scale (log10 values
#            for a log axis)
#   data_y : the plotted data on the same scale (sets the axis range)
#   gap_frac : space each label needs, as a fraction of the axis range. 0.12
#            suits label size 3.5 on both the screen plot and the PDF report.
# Each label wants to sit just above its own line. Where labels would be
# closer than one label height they are pushed apart as a group, as little
# as possible, so they never overprint and stay in line order (lowest line =
# lowest label). The axis range grows when labels are pushed past the data,
# so the spacing is recalculated a few times until it settles.
# Returns list(pos = label centre positions, gap = label spacing used).
place_line_labels <- function(line_y, data_y, gap_frac = 0.12) {
  base_lo <- min(c(data_y, line_y), na.rm = TRUE)
  base_hi <- max(c(data_y, line_y), na.rm = TRUE)
  pos <- line_y
  gap <- 0
  for (iter in 1:6) {
    rng <- max(c(base_hi, pos + gap / 2)) - min(c(base_lo, pos - gap / 2))
    if (!is.finite(rng) || rng <= 0) rng <- max(abs(base_hi), 1)
    rng <- rng * 1.1 # ggplot adds 5% padding at each end
    gap <- gap_frac * rng
    target <- line_y + gap * 0.55 # just above the line

    # Spread the labels: merge any labels that would overlap into a block,
    # centre each block on its labels' wanted positions, and repeat until no
    # blocks overlap (keeps every label as near its line as possible).
    n <- length(target)
    blocks <- lapply(seq_len(n), function(i) list(first = i, last = i, start = target[i]))
    repeat {
      merged <- FALSE
      if (length(blocks) > 1) {
        for (b in 2:length(blocks)) {
          prev <- blocks[[b - 1]]
          prev_end <- prev$start + (prev$last - prev$first) * gap
          if (blocks[[b]]$start < prev_end + gap - 1e-12) {
            idx <- prev$first:blocks[[b]]$last
            blocks[[b - 1]] <- list(first = prev$first, last = blocks[[b]]$last,
                                    start = mean(target[idx] - (idx - prev$first) * gap))
            blocks[[b]] <- NULL
            merged <- TRUE
            break
          }
        }
      }
      if (!merged) break
    }
    for (bl in blocks) {
      idx <- bl$first:bl$last
      pos[idx] <- bl$start + (idx - bl$first) * gap
    }
  }
  list(pos = pos, gap = gap)
}


# Histogram with a blue density curve. Used by the Basic Stats tab.
# Uses the ggplot2 default of 30 bins. The density curve is scaled by
# n x bin width so it sits on the same "Count" axis as the bars.
#   y : numeric vector to plot (raw or log transformed values)
hist_density <- function(y, title, xlab) {
  df <- data.frame(y = y[is.finite(y)])
  n <- nrow(df)
  binwidth <- diff(range(df$y)) / 29 # same bin width as ggplot2's default bins = 30

  p <- ggplot(df, aes(x = y)) +
    theme_linedraw() +
    labs(title = title, x = xlab, y = "Count")

  # A density curve needs at least two different values
  if (n >= 2 && binwidth > 0) {
    p <- p +
      geom_histogram(binwidth = binwidth, col = "white") +
      geom_density(aes(y = after_stat(density * n * binwidth)),
                   colour = "blue", linewidth = 1)
  } else {
    p <- p + geom_histogram(bins = 1, col = "white")
  }
  p
}


# SIDEBAR LICENSE / ATTRIBUTION BLOCK ####################################
# Moved here so app.R (which assembles the sidebar) stays
# short and easy to scan, and so this text can be edited without having to
# hunt through the UI code.
#
# Other fonts at https://fontawesome.com/icons?d=gallery&q=beta

sidebar_license_html <- HTML('<p style="font-size:11px; margin-left:15px;">
     <br>
     <a rel="license" href="http://creativecommons.org/licenses/by-nc-sa/4.0/"><img alt="Creative Commons License" style="border-width:0" src="https://i.creativecommons.org/l/by-nc-sa/4.0/88x31.png" /></a><br />
     <br>
     You are free to use the output of OpenUCL<br>
     for your own purposes, private or<br>
     commercial, without constraint.<br>
     <br>
     The underlying code is publically available<br>
     and this work is considered by the Authors <br>
     to be Open Source [LINK].<br>
     The underlying code is, however, licensed<br>
     under a Creative Commons<br>
     Attribution-NonCommercial-<br>
     ShareAlike 4.0 International License.</a><br>
     <br>
     Under the license terms you are free to:<br>
     <br>
     <b>Share</b> — copy and redistribute the material<br>
     in any medium or format<br>
     <br>
     <b>Adapt</b> — remix, transform, and build upon<br>
     the material<br>
     <br>
     <b>Attribution</b> — You must give appropriate<br>
     credit, provide a link to the license,<br>
     and indicate if changes were made. You<br>
     may do so in any reasonable manner, but<br>
     not in any way that suggests the<br>
     licensor endorses you or your use.<br>
     <br>
     <b>NonCommercial</b> — You may not use the<br>
     material for commercial purposes.<br>
     <br>
     <b>ShareAlike</b> — If you remix, transform, or<br>
     build upon the material, you must distribute<br>
     your contributions under the same license<br>
     as the original.<br>
     <br>
     <b>Feedback? Want to Help?</b><br>
     Contributions, feedback, ideas for additions<br>
     are welcomed. Please feel free to email us<br>
     at <b><a href="mailto:openstatsonline@gmail.com" style="font-size:11px">openstatsonline@gmail.com</a></b>.<br>
     <br>
     <b>Fund Us</b><br>
     We donated our time for free to develop<br>
     Open UCL but the IT bits we use cost $$.<br>
     If you wish to contribute financially<br>
     we will soon have a donorbox page<br>
     or something similar. <br>
     <br>
     Any funds raised will be used to pay for<br>
     server costs and upgrades to Open UCL.<br>
     <br>
     In return, we will list all contributors<br>
     to Open UCL on the Open UCL app page.<br>
     <br>
     <b>Developers & Contributors</b><br>
     T. Chambers, A.Mikov, M. Salmon<br>
     A. Bull<br>
     <br>
     Version 8.11 Bitter Comedy<br>
     </p>')
