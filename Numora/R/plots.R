## ---------------------------------------------------------------------------
## plots.R -- figures. (UTF-8)
##
## Design rules, applied to every figure:
##
##  * With a small n the reader must SEE the observations. A box plot alone can
##    make six points look like a solid distribution, so the points are drawn on
##    top of the box by default.
##  * The n of every group is printed under it. It is the first thing a reviewer
##    looks for.
##  * The mean and its 95% confidence interval are drawn next to the points:
##    they are what the primary analysis estimates. Observations flagged as
##    extreme (modified z > 3.5) are ringed, never removed.
##  * Colours come from the Okabe-Ito palette, which stays distinguishable for
##    the most common forms of colour blindness and survives greyscale printing.
##  * Nothing is drawn that the tables do not also state in numbers.
## ---------------------------------------------------------------------------

# Colour-blind safe qualitative palette (Okabe & Ito).
OKABE_ITO <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7",
               "#E69F00", "#56B4E9", "#F0E442", "#000000")

#' Shared look of every figure in the application.
#'
#' Deliberately quiet: a thin horizontal grid to read values off, no vertical
#' grid, no panel border boxing the data in, and no frame around the legend key.
#' Everything that is not data is grey, so the colour of the data is the only
#' colour on the figure.
app_theme <- function(base_size = 12) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "grey90",
                                                 linewidth = 0.35),
      panel.border = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(colour = "grey55", linewidth = 0.4),
      axis.ticks = ggplot2::element_line(colour = "grey70", linewidth = 0.35),
      axis.title = ggplot2::element_text(colour = "grey25"),
      axis.text = ggplot2::element_text(colour = "grey30"),
      strip.background = ggplot2::element_rect(fill = "grey94", colour = NA),
      strip.text = ggplot2::element_text(face = "bold", colour = "grey20"),
      plot.title = ggplot2::element_text(face = "bold", size = base_size * 1.05),
      plot.subtitle = ggplot2::element_text(colour = "grey35"),
      plot.caption = ggplot2::element_text(colour = "grey45", hjust = 0),
      plot.margin = ggplot2::margin(6, 10, 4, 6),
      legend.position = "bottom",
      legend.key = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(colour = "grey25")
    )
}

#' The palette, stretched to as many groups as a figure needs.
group_colours <- function(n) {
  if (n <= length(OKABE_ITO)) OKABE_ITO[seq_len(n)] else rep_len(OKABE_ITO, n)
}

#' Characters of text (the names of the groups, the caption) that fit across
#' the panel of a figure width_cm wide: about 6 per centimetre, from some
#' 2 cm in, after the axis. The screen, the export and the report are 16 cm
#' by default; save_plot() passes the width of the file through the option
#' numora.axis_chars.
plot_chars <- function(width_cm = 16) max(20L, as.integer(floor(6 * (width_cm - 2))))

#' Labeller that wraps the names of n groups on a discrete axis, each to its
#' share of the axis, so that long names do not run into each other (Numora
#' 2.0.0: the treatments of a BioTracker export, such as «Control positivo:
#' NaCl 3 % (condición del cultivo)», were drawn on top of each other). Only
#' at the spaces, and never between a number and its unit («3 %», «15 mM»): a
#' single long word is left whole. The width is read when the figure is
#' drawn, so that a narrower file gets narrower lines.
wrap_axis_labels <- function(n) {
  function(x) {
    chars <- getOption("numora.axis_chars", plot_chars())
    width <- max(8L, floor(chars / max(1L, n)) - 2L)
    vapply(as.character(x), function(s) {
      s <- gsub("([0-9]) ", "\\1\u00a0", s)
      gsub("\u00a0", " ", paste(strwrap(s, width = width), collapse = "\n"),
           fixed = TRUE)
    }, character(1), USE.NAMES = FALSE)
  }
}

#' A caption wrapped to the width of the figure, instead of cut at its edge.
#' A caption whose lines already fit is left as it is. Otherwise a line that
#' ends a sentence ends its paragraph (the captions that break between two
#' sentences on purpose keep that break) and the other lines, wrapped for
#' another width, are joined again before wrapping.
wrap_caption <- function(x, chars = plot_chars()) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) return(x)
  lines <- strsplit(x, "\n", fixed = TRUE)[[1]]
  if (all(nchar(lines) <= chars)) return(x)
  paras <- character(0)
  cur <- ""
  for (l in lines) {
    cur <- trimws(paste(cur, l))
    if (grepl("[.:;!?]$", cur)) {
      paras <- c(paras, cur)
      cur <- ""
    }
  }
  if (nzchar(cur)) paras <- c(paras, cur)
  paste(unlist(lapply(paras, strwrap, width = chars)), collapse = "\n")
}

#' Smallest group for which a box plot is drawn: quartiles of three or four
#' values are not a summary, they are the values themselves.
PLOT_BOX_MIN_N <- 5L

#' Smallest group from which the individual points may be hidden. Below it
#' they are always drawn: a mean and an interval alone hide how few values
#' stand behind them (Weissgerber et al., 2015).
PLOT_POINTS_MIN_N <- 20L

#' Observations per group, with mean and 95% CI, over a faint box plot.
#'
#' Never bars alone: the units are drawn as points next to their mean and
#' interval, and the box is added only from PLOT_BOX_MIN_N units per group.
#'
#' @param res one element of analyse_family()$results.
#' @param xlab,ylab axis labels; the column names are used when absent.
#' @param show_points draw the individual observations; ignored (they are
#'   always drawn) while the smallest group has fewer than PLOT_POINTS_MIN_N.
#' @param show_letters draw the compact letter display.
#' @param conf level of the bars, 1 - alpha of the analysis (Numora 1.2.0,
#'   NC-4: up to 1.1.0 they were always 95 % and the figure did not say what
#'   they were).
#' @param estimand what the bars show (group_bars()): the mean of the
#'   analysis by default.
#' @param lang language of the caption, which says what points and bars are;
#'   NULL draws no caption.
#' @return a ggplot object, or NULL when there is nothing to draw.
plot_groups <- function(res, xlab = NULL, ylab = NULL, title = NULL,
                        show_points = TRUE, show_letters = FALSE,
                        base_size = 12, conf = 0.95,
                        estimand = res$global$Estimand[1] %||% "mean",
                        lang = DEFAULT_LANG) {

  d    <- res$data
  desc <- res$desc
  if (is.null(d) || !nrow(d) || is.null(desc) || !nrow(desc)) return(NULL)
  if (!length(estimand) || is.na(estimand) || !estimand %in% ESTIMANDS) estimand <- "mean"
  n_min <- min(desc$n)
  show_points <- show_points || n_min < PLOT_POINTS_MIN_N

  span <- diff(range(d$y, na.rm = TRUE))
  if (!is.finite(span) || span == 0) span <- 1

  lab <- data.frame(
    g      = factor(desc$Group, levels = levels(d$g)),
    y      = tapply(d$y, d$g, max)[desc$Group] + 0.08 * span,
    Letter = desc$Letter,
    n      = desc$n,
    stringsAsFactors = FALSE
  )

  pal <- group_colours(nlevels(d$g))

  # The box is filled with the colour of its own group, at low opacity, so that
  # the observations drawn on top of it stay the darkest thing on the figure.
  # The colour is redundant with the axis, which is why there is no legend: it
  # helps the eye follow a group across figures, it is not information.
  # The axis is declared discrete here because, without the box, the first
  # layer drawn has numeric positions (the jittered points).
  p <- ggplot2::ggplot(d, ggplot2::aes(x = g, y = y)) +
    ggplot2::scale_x_discrete(limits = levels(d$g),
                              labels = wrap_axis_labels(nlevels(d$g)))
  if (n_min >= PLOT_BOX_MIN_N) {
    p <- p + ggplot2::geom_boxplot(ggplot2::aes(fill = g), width = 0.5,
                                   outlier.shape = NA, alpha = 0.14,
                                   colour = "grey60", linewidth = 0.35)
  }

  # The jitter is drawn once, with a fixed seed, so the extreme observations
  # can be ringed at exactly the positions of their points.
  jit <- with_seed(1, stats::runif(nrow(d), -0.11, 0.11))
  pts <- data.frame(x = as.numeric(d$g) - 0.14 + jit, y = d$y, g = d$g)
  ext <- res$diagnostics$extreme
  if (show_points) {
    p <- p + ggplot2::geom_point(data = pts, ggplot2::aes(x = x, y = y,
                                                          colour = g),
                                 size = 1.8, alpha = 0.8)
    if (!is.null(ext) && length(ext) == nrow(d) && any(ext)) {
      p <- p + ggplot2::geom_point(data = pts[ext, , drop = FALSE],
                                   ggplot2::aes(x = x, y = y), shape = 21,
                                   size = 3.6, stroke = 0.7, colour = "grey15",
                                   fill = NA)
    }
  }

  # The estimand of each group and its interval at the level of the analysis,
  # offset to the right of the points: it is what the primary analysis
  # estimates, and a box plot does not show it (group_bars(), NC-4).
  gb <- group_bars(d$y, d$g, desc$Group, estimand, conf)
  mci <- data.frame(x = match(desc$Group, levels(d$g)) + 0.14,
                    m = gb$center, lo = gb$low, hi = gb$high)
  p <- p +
    ggplot2::geom_errorbar(data = mci, ggplot2::aes(x = x, ymin = lo, ymax = hi),
                           inherit.aes = FALSE, width = 0.08,
                           linewidth = 0.6, colour = "grey15", na.rm = TRUE) +
    ggplot2::geom_point(data = mci, ggplot2::aes(x = x, y = m),
                        inherit.aes = FALSE, shape = 21, size = 2.8,
                        stroke = 0.7, fill = "white", colour = "grey15")

  # There are no letters to draw when no all-pairs table stands behind them
  # (comparisons against the control, or pairwise "never").
  if (show_letters && any(!is.na(lab$Letter))) {
    p <- p + ggplot2::geom_label(
      data = lab, ggplot2::aes(x = g, y = y, label = Letter),
      vjust = 0, fontface = "bold", size = 3.9, colour = "grey15",
      fill = "white", alpha = 0.75, linewidth = 0,
      label.padding = ggplot2::unit(0.12, "lines"))
  }

  p +
    ggplot2::geom_text(data = lab,
                       ggplot2::aes(x = g, y = -Inf, label = paste0("n = ", n)),
                       vjust = -0.6, size = 3, colour = "grey45") +
    ggplot2::scale_fill_manual(values = pal, guide = "none") +
    ggplot2::scale_colour_manual(values = pal, guide = "none") +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0.10, 0.14))) +
    ggplot2::labs(x = xlab %||% res$group, y = ylab %||% res$label,
                  title = title,
                  caption = if (!is.null(lang)) {
                    wrap_caption(tr(paste0("plot_groups_caption_", estimand), lang,
                                    conf = round(100 * conf, 1)))
                  }) +
    app_theme(base_size) +
    ggplot2::theme(legend.position = "none")
}

#' The centre and the interval of each group that plot_groups() draws, for
#' the estimand of the analysis and at its level (Numora 1.2.0, NC-4):
#'   mean     the mean, with the t interval of the mean
#'   trimmed  the 20 % trimmed mean, with its Tukey-McLaughlin interval
#'            (winsorized variance, h - 1 degrees of freedom)
#'   rank     the median, with the distribution-free interval between two
#'            order statistics (binomial), at the first level not below conf;
#'            none when even the extreme values do not reach it (n <= 5 at
#'            95 %)
#' The intervals are of each group on its own, not adjusted for the pairs.
#'
#' @return data.frame(group, center, low, high), in the order of `groups`.
group_bars <- function(y, g, groups, estimand = "mean", conf = 0.95) {
  parts <- split(y, g)
  a <- 1 - conf
  one <- function(v) {
    v <- sort(v[!is.na(v)])
    n <- length(v)
    if (!n) return(c(NA_real_, NA_real_, NA_real_))
    switch(estimand,
      trimmed = {
        ts <- trim_stats(v)
        half <- if (isTRUE(ts$h > 1) && is.finite(ts$d)) {
          stats::qt(1 - a / 2, ts$h - 1) * sqrt(ts$d)
        } else NA_real_
        c(ts$tmean, ts$tmean - half, ts$tmean + half)
      },
      rank = {
        l <- max(c(0, which(2 * stats::pbinom(seq_len(n) - 1, n, 0.5) <= a)))
        if (l >= 1 && l <= n - l + 1) c(stats::median(v), v[l], v[n - l + 1])
        else c(stats::median(v), NA_real_, NA_real_)
      },
      {
        half <- if (n > 1) stats::qt(1 - a / 2, n - 1) * stats::sd(v) / sqrt(n) else NA_real_
        c(mean(v), mean(v) - half, mean(v) + half)
      })
  }
  out <- t(vapply(as.character(groups), function(gr) one(parts[[gr]] %||% numeric(0)),
                  numeric(3)))
  data.frame(group = as.character(groups), center = out[, 1], low = out[, 2],
             high = out[, 3], row.names = NULL, stringsAsFactors = FALSE)
}

#' Interaction plot: mean and 95% CI of every combination of two factors,
#' with the individual units drawn behind them.
#'
#' Non-parallel lines suggest an interaction. It is a visual aid: the formal
#' answer is the interaction row of the factorial table.
#'
#' @param reference level of factor1 drawn first (the control), or NULL.
#' @param colour_lab title of the legend (the first factor); its column name
#'   when absent.
plot_interaction <- function(data, response, factor1, factor2,
                             xlab = NULL, ylab = NULL, base_size = 12,
                             reference = NULL, colour_lab = NULL) {

  d <- data.frame(
    y = as_numeric_response(data[[response]]),
    A = as_ordered_factor(data[[factor1]]),
    B = as_ordered_factor(data[[factor2]])
  )
  d <- d[stats::complete.cases(d), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d$A <- droplevels(d$A)
  if (length(reference) == 1 && isTRUE(reference %in% levels(d$A))) {
    d$A <- factor(d$A, levels = c(reference, setdiff(levels(d$A), reference)))
  }

  parts <- split(d, list(d$A, d$B), drop = TRUE)
  agg <- do.call(rbind, lapply(parts, function(p) {
    n <- nrow(p)
    s <- stats::sd(p$y)
    data.frame(
      A = p$A[1], B = p$B[1], n = n, m = mean(p$y),
      ci = if (n > 1) stats::qt(0.975, n - 1) * s / sqrt(n) else NA_real_
    )
  }))
  rownames(agg) <- NULL

  # A small horizontal offset per level of the first factor: without it the
  # confidence intervals of two levels sit on top of each other at exactly the
  # points where the reader is trying to decide whether they overlap.
  dodge <- ggplot2::position_dodge(width = 0.18)

  # The units themselves, faint and behind the means, dodged like them and
  # jittered with a fixed seed so the figure is the same every time.
  pts <- ggplot2::position_jitterdodge(jitter.width = 0.06, jitter.height = 0,
                                       dodge.width = 0.18, seed = 1)

  ggplot2::ggplot(agg, ggplot2::aes(x = B, y = m, colour = A, group = A)) +
    ggplot2::geom_point(data = d, ggplot2::aes(x = B, y = y, colour = A,
                                               fill = A, group = A),
                        inherit.aes = FALSE, position = pts, size = 1.4,
                        alpha = 0.45, show.legend = FALSE) +
    ggplot2::geom_line(linewidth = 0.75, position = dodge) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = m - ci, ymax = m + ci), width = 0.10,
      linewidth = 0.45, na.rm = TRUE, position = dodge) +
    ggplot2::geom_point(size = 2.6, position = dodge) +
    ggplot2::scale_x_discrete(labels = wrap_axis_labels(nlevels(d$B))) +
    ggplot2::scale_colour_manual(values = group_colours(nlevels(agg$A))) +
    ggplot2::scale_fill_manual(values = group_colours(nlevels(agg$A)),
                               guide = "none") +
    ggplot2::labs(x = xlab %||% factor2, y = ylab %||% response,
                  colour = colour_lab %||% factor1) +
    app_theme(base_size)
}

#' Percentage change of each treatment against the control, with its interval.
#'
#' One row per treatment: the estimate and its interval (at the family's
#' Bonferroni level), a line at no change and, when the equivalence test was
#' run, the margin as two dashed lines.
#'
#' @param fam the result of analyse_family() with a control block.
#' @param response the response to draw.
#' @param title title of the figure (the label of the response and its unit,
#'   column_axis_label()); the column name when absent.
#' @return a ggplot object, or NULL when there is nothing to draw.
plot_control <- function(fam, response, lang = DEFAULT_LANG, base_size = 12,
                         title = NULL) {
  ct <- fam$control
  if (is.null(ct)) return(NULL)
  x <- ct[ct$Parameter == response & is.finite(ct$Pct), , drop = FALSE]
  if (!nrow(x)) return(NULL)
  x$Group <- factor(x$Group, levels = rev(unique(x$Group)))
  conf <- round(100 * x$Conf_level[1], 1)

  p <- ggplot2::ggplot(x, ggplot2::aes(x = Pct, y = Group)) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.5)
  if (any(is.finite(x$Tost_margin))) {
    marg <- x$Tost_margin[is.finite(x$Tost_margin)][1]
    p <- p + ggplot2::geom_vline(xintercept = c(-marg, marg),
                                 colour = OKABE_ITO[2], linewidth = 0.5,
                                 linetype = "dashed")
  }
  # An unbounded Fieller interval (status "unbounded", limits NA) has no bar:
  # its point gets an open marker and the caption says why (N8), instead of a
  # bar that ggplot drops with a warning.
  bounded <- is.finite(x$Pct_low) & is.finite(x$Pct_high)
  x$Bounded <- bounded
  if (any(bounded)) {
    p <- p + ggplot2::geom_errorbar(
      data = x[bounded, , drop = FALSE],
      ggplot2::aes(xmin = Pct_low, xmax = Pct_high),
      orientation = "y", width = 0.15, linewidth = 0.6, colour = "grey15")
  }
  if (any(bounded)) {
    p <- p + ggplot2::geom_point(data = x[bounded, , drop = FALSE], shape = 21,
                                 size = 2.8, stroke = 0.7, fill = "white",
                                 colour = "grey15")
  }
  if (any(!bounded)) {
    p <- p + ggplot2::geom_point(data = x[!bounded, , drop = FALSE], shape = 4,
                                 size = 2.8, stroke = 0.9, colour = "grey15")
  }
  p +
    ggplot2::labs(x = tr("plot_pct_axis", lang, control = x$Control[1]),
                  y = NULL, title = title %||% response,
                  caption = paste0(tr("ci_level", lang, conf = conf),
                                   if (any(!bounded))
                                     paste0(" · × ", tr("plot_pct_unbounded", lang)),
                                   if (any(is.finite(x$Tost_margin)))
                                     paste0(" · - - ", tr("plot_margin", lang)))) +
    app_theme(base_size)
}

#' Residuals and fitted values of the one-way model (the group means).
group_residuals <- function(res) {
  d <- res$data
  if (is.null(d) || nrow(d) < 3) return(NULL)
  fitted <- stats::ave(d$y, d$g)
  data.frame(fitted = fitted, residual = d$y - fitted)
}

#' Quantile-quantile plot of the residuals of a one-way model, standardised
#' within each group (std_group_residuals()), the residuals that Shapiro-Wilk
#' is computed on (N8): pooling the raw residuals of groups of different
#' spread bends the plot even when every group is normal.
plot_qq <- function(res, base_size = 12, lang = DEFAULT_LANG) {
  d0 <- res$data
  if (is.null(d0) || nrow(d0) < 3) return(NULL)
  r <- std_group_residuals(d0$y, d0$g)
  r <- r[is.finite(r)]
  if (length(r) < 3) return(NULL)

  qq <- stats::qqnorm(r, plot.it = FALSE)
  d <- data.frame(theoretical = qq$x, sample = qq$y)
  sl <- stats::quantile(r, c(0.25, 0.75), names = FALSE)
  tq <- stats::qnorm(c(0.25, 0.75))
  slope <- diff(sl) / diff(tq)
  intercept <- sl[1] - slope * tq[1]

  ggplot2::ggplot(d, ggplot2::aes(x = theoretical, y = sample)) +
    ggplot2::geom_abline(slope = slope, intercept = intercept,
                         colour = OKABE_ITO[2], linewidth = 0.6) +
    ggplot2::geom_point(size = 2, alpha = 0.85, colour = OKABE_ITO[1]) +
    ggplot2::labs(x = tr("plot_qq_x", lang), y = tr("plot_qq_y", lang),
                  title = tr("plot_qq_title", lang)) +
    app_theme(base_size)
}

#' Residuals against fitted values, to eyeball unequal spread.
plot_residuals <- function(res, base_size = 12, lang = DEFAULT_LANG) {
  d <- group_residuals(res)
  if (is.null(d)) return(NULL)

  # Two dashed rules at +/- 2 standard deviations of the residuals: the eye is
  # bad at judging "unequal spread" without a reference, and they cost nothing.
  s <- stats::sd(d$residual)

  ggplot2::ggplot(d, ggplot2::aes(x = fitted, y = residual)) +
    ggplot2::geom_hline(yintercept = c(-2, 2) * s, colour = "grey75",
                        linewidth = 0.4, linetype = "dashed",
                        na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = 0, colour = OKABE_ITO[2],
                        linewidth = 0.6) +
    ggplot2::geom_point(size = 2, alpha = 0.85, colour = OKABE_ITO[1]) +
    ggplot2::labs(x = tr("plot_resid_x", lang), y = tr("plot_resid_title", lang),
                  title = tr("plot_resid_title", lang)) +
    app_theme(base_size)
}

#' Save a figure to disk, locally, at a size given in centimetres.
#'
#' The long names of the groups and the caption are wrapped to the width of
#' the file, not to the 16 cm of the screen (wrap_axis_labels(),
#' wrap_caption()): a figure exported at 8 cm for a column of a journal keeps
#' them apart and inside it.
save_plot <- function(plot, path, width_cm = 16, height_cm = 10, dpi = 300) {
  chars <- plot_chars(width_cm)
  op <- options(numora.axis_chars = chars)
  on.exit(options(op), add = TRUE)
  if (inherits(plot, "ggplot") && !is.null(plot$labels$caption)) {
    plot <- plot + ggplot2::labs(caption = wrap_caption(plot$labels$caption,
                                                        chars))
  }
  ggplot2::ggsave(filename = path, plot = plot,
                  width = width_cm, height = height_cm, units = "cm",
                  dpi = dpi, bg = "white")
  invisible(path)
}
