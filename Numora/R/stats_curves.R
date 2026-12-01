## ---------------------------------------------------------------------------
## stats_curves.R -- groups of units followed over time. (UTF-8)
##
## Numora 1.0.1, phase D (second delivery) of Developer/Numora/PLAN_AMPLIACION.md.
## Several reactors or bottles per condition, each sampled at several times:
## every unit is one curve, and its samplings are not units. Two questions are
## asked of each pair of conditions: do their curves differ in level (the
## height of the curve at the mean time of the samplings) and in trend (the
## average slope)?
##
## The model was chosen by simulation (Developer/Numora/tests/simulation/
## fase_d/fase_d_mixto.R, fase_d_mixto_out.txt): a linear mixed model with a
## level and a slope of its own for every unit and a serial correlation in
## continuous time between samplings of one unit,
##     y ~ group + group:t,  random = ~ t | unit,  corCAR1(~ t | unit)
## (Laird & Ware, 1982; Pinheiro & Bates, 2000), and both questions tested
## with the degrees of freedom of the units (N units - N groups): what is
## replicated is the unit, not the sampling. The model with a level of its
## own only rejected a true null of the trend up to 22 % of the time, the
## degrees of freedom of nlme up to 12.5 %; with those of the units the error
## stayed at or below 5.5 % from three units per group. With two the trend
## test almost never rejects anything (0.1-2 %): that is the minimum.
##
## Beside the model, the value of each unit (its level and its least-squares
## slope, compared between groups with Welch: the summary measures of
## Matthews et al., 1990), which needs no model of the curves; when the model
## does not converge, it is the answer.
## ---------------------------------------------------------------------------

#' Fewest units per group: with two the trend test had no power at all.
CURVES_MIN_UNITS <- 3L

#' Checks of a design of curves: one factor (no second factor or block yet),
#' at least two conditions, a column that places the rows in time, and at
#' least CURVES_MIN_UNITS units per condition.
validate_curves <- function(df, group, id_col, factor2 = NULL, block = NULL,
                            time = NULL) {
  if (!is.null(factor2) && nzchar(factor2 %||% "")) {
    return(list(issue("error", "val_curves_factor2", f2 = factor2)))
  }
  if (!is.null(block) && nzchar(block %||% "")) {
    return(list(issue("error", "val_curves_block", block = block)))
  }
  g <- as.character(df[[group]])
  if (length(unique(stats::na.omit(g))) < 2) {
    return(list(issue("error", "val_curves_one_condition", group = group)))
  }
  if (is.null(time)) return(list(issue("error", "val_curves_no_time")))
  n <- curves_units_per_group(df, group, id_col)
  if (min(n) < CURVES_MIN_UNITS) {
    return(list(issue("error", "val_curves_min_units", min = CURVES_MIN_UNITS,
                      groups = paste(sprintf("%s (%d)", names(n), n)[n < CURVES_MIN_UNITS],
                                     collapse = ", "))))
  }
  list()
}

#' The units of every condition.
curves_units_per_group <- function(df, group, id_col) {
  g <- as.character(df[[group]])
  id <- trimws(as.character(df[[id_col]]))
  ok <- !is.na(g) & !is.na(id) & nzchar(id)
  tapply(id[ok], g[ok], function(x) length(unique(x)))
}

#' The time of every row, in days (or samplings), for the curves of several
#' units: reactor_time() without the check that the groups do not overlap.
#' With dates, every unit starts at its own first sampling (reactors started
#' on different days); with a number, the column is read as it is.
curves_time <- function(df, group, id_col, time_cols = character(0),
                        order_col = NULL) {
  tm <- reactor_time(df, group, time_cols, order_col, global_only = FALSE)
  if (is.null(tm)) return(NULL)
  if (identical(tm$kind, "date")) {
    u <- trimws(as.character(df[[id_col]]))
    start <- tapply(tm$t, u, min, na.rm = TRUE)
    tm$t <- tm$t - unname(start[u])
  }
  tm
}

## ---------------------------------------------------------------------------
## One response
## ---------------------------------------------------------------------------

#' The rows of one response ready for the model: one per unit and time
#' (technical duplicates averaged), with the centred time.
curves_long <- function(data, response, group, id_col, t, levels) {
  y <- as_numeric_response(data[[response]])
  g <- as.character(data[[group]])
  u <- trimws(as.character(data[[id_col]]))
  ok <- !is.na(y) & !is.na(g) & g %in% levels & !is.na(u) & nzchar(u) & !is.na(t)
  if (!any(ok)) return(NULL)
  d <- stats::aggregate(list(y = y[ok]),
                        list(u = u[ok], g = g[ok], t = t[ok]), mean)
  d$g <- factor(d$g, levels = levels)
  d$g <- droplevels(d$g)
  d$u <- factor(d$u)
  d[order(d$g, d$u, d$t), ]
}

#' The value of each unit: its level at the centre time and its slope, by
#' least squares on its own samplings (a unit with one sampling has a level,
#' its value, but no slope).
curves_unit_values <- function(d, t_center) {
  do.call(rbind, lapply(split(d, d$u, drop = TRUE), function(x) {
    n <- nrow(x)
    if (n >= 2 && stats::var(x$t) > 0) {
      cf <- stats::coef(stats::lm(y ~ I(t - t_center), data = x))
      lev <- unname(cf[1]); sl <- unname(cf[2])
    } else {
      lev <- mean(x$y); sl <- NA_real_
    }
    data.frame(Unit = as.character(x$u[1]), Group = as.character(x$g[1]),
               n_points = n, t_first = min(x$t), t_last = max(x$t),
               Level = lev, Slope = sl, stringsAsFactors = FALSE)
  }))
}

#' Do the curves bend? The quadratic coefficient of every unit with three
#' sampling times or more (least squares on its own samplings, time centred),
#' tested against zero with a t across units: p < CURVES_BEND_P says that the
#' units bend the same way.
#'
#' The simulation with the app (fase_d_mixto_app.R) showed why it matters:
#' with saturating curves (the cumulative production of a BMP) the straight
#' line leaves a long, correlated misfit that the CAR1 takes as noise, and
#' the model stopped detecting anything (type I error 0, power 0-3 % where
#' the value of each unit reached 47-60 %). Bent curves are answered with
#' the value of each unit, which kept its error at 0.02-0.04.
#' @return the p-value, NA with fewer than three units to tell.
curves_bend_p <- function(d) {
  q <- unlist(lapply(split(d, d$u, drop = TRUE), function(x) {
    if (length(unique(x$t)) < 3) return(NULL)
    unname(stats::coef(stats::lm(y ~ tc + I(tc^2), data = x))[3])
  }))
  q <- q[is.finite(q)]
  if (length(q) < 3 || stats::sd(q) == 0) return(NA_real_)
  stats::t.test(q)$p.value
}

#' Below this p the curves are taken as bent (curves_bend_p()).
CURVES_BEND_P <- 0.05

#' The mixed model of one response: a level and a slope of its own for every
#' unit and a continuous-time AR(1) between samplings of one unit; without
#' the correlation when it does not converge (said), and NULL when neither
#' does.
curves_fit <- function(d) {
  if (nlevels(d$g) < 2 || nlevels(d$u) <= nlevels(d$g)) return(NULL)
  ctl <- nlme::lmeControl(returnObject = TRUE, msMaxIter = 200, opt = "optim")
  try_fit <- function(cor) {
    f <- tryCatch(suppressWarnings(nlme::lme(
      y ~ 0 + g + g:tc, random = ~ tc | u, data = d, method = "REML",
      correlation = cor, control = ctl)), error = function(e) NULL)
    if (is.null(f)) return(NULL)
    v <- tryCatch(stats::vcov(f), error = function(e) NULL)
    if (is.null(v) || any(!is.finite(v)) || any(diag(v) <= 0)) return(NULL)
    f
  }
  f <- try_fit(nlme::corCAR1(form = ~ t | u))
  if (!is.null(f)) return(list(fit = f, method = "lme_car1"))
  f <- try_fit(NULL)
  if (!is.null(f)) return(list(fit = f, method = "lme"))
  NULL
}

#' What the fit says about the curves: the standard deviations of the levels
#' and slopes of the units, of the samplings, and the correlation between
#' samplings one time unit apart.
curves_fit_summary <- function(fm) {
  if (is.null(fm)) return(list(method = "units", sd_level = NA_real_,
                               sd_slope = NA_real_, sd_resid = NA_real_,
                               phi = NA_real_))
  vc <- suppressWarnings(as.numeric(nlme::VarCorr(fm$fit)[, "StdDev"]))
  phi <- if (identical(fm$method, "lme_car1")) {
    unname(stats::coef(fm$fit$modelStruct$corStruct, unconstrained = FALSE))
  } else NA_real_
  list(method = fm$method, sd_level = vc[1], sd_slope = vc[2],
       sd_resid = vc[length(vc)], phi = phi)
}

#' The group means of the fit along the time, for the plot.
curves_fitted_lines <- function(fm, d, t_center, response) {
  if (is.null(fm)) return(NULL)
  b <- nlme::fixef(fm$fit)
  do.call(rbind, lapply(levels(d$g), function(l) {
    tt <- range(d$t[d$g == l])
    tt <- seq(tt[1], tt[2], length.out = 25)
    a <- b[[paste0("g", l)]]; s <- b[[paste0("g", l, ":tc")]]
    data.frame(Parameter = response, Group = l, t = tt,
               y = a + s * (tt - t_center), stringsAsFactors = FALSE)
  }))
}

#' One contrast of the fit: b - a in level or in trend, with the degrees of
#' freedom of the units.
curves_contrast <- function(fm, a, b, question, df_units, conf) {
  out <- c(est = NA_real_, se = NA_real_, low = NA_real_, high = NA_real_, p = NA_real_)
  if (is.null(fm) || !is.finite(df_units) || df_units < 1) return(out)
  nm <- function(l) if (question == "level") paste0("g", l) else paste0("g", l, ":tc")
  b_ <- nlme::fixef(fm$fit); v <- stats::vcov(fm$fit)
  k <- stats::setNames(numeric(length(b_)), names(b_))
  if (!all(c(nm(a), nm(b)) %in% names(k))) return(out)
  k[nm(b)] <- 1; k[nm(a)] <- -1
  est <- sum(k * b_); se <- sqrt(drop(t(k) %*% v %*% k))
  if (!is.finite(se) || se <= 0) return(out)
  q <- stats::qt(1 - (1 - conf) / 2, df_units)
  c(est = est, se = se, low = est - q * se, high = est + q * se,
    p = 2 * stats::pt(-abs(est / se), df_units))
}

## ---------------------------------------------------------------------------
## Every response
## ---------------------------------------------------------------------------

#' Groups of units followed over time, response by response.
#'
#' @param data the analysed rows: several per unit, one per sampling (repeated
#'   rows of one unit and time are averaged).
#' @param time curves_time(): the time of every row of `data`.
#' @param comparisons "all" (every pair) or "control" (each condition against
#'   the reference).
#' @param fit the function that fits the model (curves_fit(); the tests
#'   replace it with one that never converges).
#' @return list(kind = "curves", desc, contrasts, units, points, lines, fits,
#'   ...). Each contrast is asked twice, Question "level" and "trend"; the
#'   p-values are corrected within each family of responses and question.
curves_analysis <- function(data, responses, group, id_col, time,
                            alpha = 0.05, roles = NULL,
                            adjust = c(confirmatory = "holm", exploratory = "BH"),
                            comparisons = "all", reference = NULL,
                            fit = curves_fit) {
  lv <- levels(droplevels(as_ordered_factor(data[[group]])))
  ref <- if (!is.null(reference) && reference %in% lv) reference
         else default_reference(lv)$level
  lv <- c(ref, setdiff(lv, ref))
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  pairs <- if (identical(comparisons, "control")) {
    data.frame(a = ref, b = setdiff(lv, ref), stringsAsFactors = FALSE)
  } else {
    cb <- utils::combn(seq_along(lv), 2)
    data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
  }
  desc <- list(); contrasts <- list(); units <- list(); points <- list()
  lines <- list(); fits <- list(); store <- list()
  for (r in responses) {
    d <- curves_long(data, r, group, id_col, time$t, lv)
    if (is.null(d)) next
    t_center <- mean(d$t)
    d$tc <- d$t - t_center
    uv <- curves_unit_values(d, t_center)
    uv$Parameter <- r
    fm <- fit(d)
    bend_p <- curves_bend_p(d)
    bent <- isTRUE(bend_p < CURVES_BEND_P)
    # bent curves: the straight line of the model misleads, the value of each
    # unit answers (the fit is kept for nothing else)
    if (bent) fm <- NULL
    n_units <- nlevels(d$u)
    df_units <- n_units - nlevels(d$g)
    fs <- curves_fit_summary(fm)
    fits[[r]] <- data.frame(Parameter = r, Method = fs$method,
                            n_units = n_units, n_points = nrow(d),
                            df = df_units, t_center = t_center,
                            SD_level = fs$sd_level, SD_slope = fs$sd_slope,
                            SD_resid = fs$sd_resid, Phi = fs$phi,
                            Bend_p = bend_p, Bent = bent,
                            stringsAsFactors = FALSE)
    store[[r]] <- list(fm = fm, df = df_units, uv = uv)
    desc[[r]] <- do.call(rbind, lapply(levels(d$g), function(l) {
      x <- uv[uv$Group == l, ]
      data.frame(Parameter = r, Group = l, n = nrow(x),
                 n_points = sum(x$n_points),
                 Level = mean(x$Level), Level_SD = if (nrow(x) > 1) stats::sd(x$Level) else NA_real_,
                 Slope = mean(x$Slope, na.rm = TRUE),
                 Slope_SD = if (sum(!is.na(x$Slope)) > 1) stats::sd(x$Slope, na.rm = TRUE) else NA_real_,
                 t_first = min(x$t_first), t_last = max(x$t_last),
                 stringsAsFactors = FALSE)
    }))
    units[[r]] <- uv[, c("Parameter", "Group", "Unit", "n_points", "t_first",
                         "t_last", "Level", "Slope")]
    points[[r]] <- data.frame(Parameter = r, Group = as.character(d$g),
                              Unit = as.character(d$u), t = d$t, y = d$y,
                              stringsAsFactors = FALSE)
    lines[[r]] <- curves_fitted_lines(fm, d, t_center, r)
    rows <- list()
    for (q in c("level", "trend")) {
      col <- if (q == "level") "Level" else "Slope"
      for (j in seq_len(nrow(pairs))) {
        a <- pairs$a[j]; b <- pairs$b[j]
        va <- uv[[col]][uv$Group == a]; vb <- uv[[col]][uv$Group == b]
        nv <- paired_naive(va, vb, 1 - alpha)
        k <- curves_contrast(fm, a, b, q, df_units, 1 - alpha)
        model <- !is.null(fm) && is.finite(k[["p"]])
        rows[[length(rows) + 1]] <- data.frame(
          Parameter = r, Question = q, Contrast = paste(b, "−", a),
          Group_a = a, Group_b = b,
          n_a = sum(uv$Group == a), n_b = sum(uv$Group == b),
          Method = if (model) fs$method else "units",
          Estimate = if (model) k[["est"]] else nv[1],
          SE = if (model) k[["se"]] else NA_real_,
          df = if (model) df_units else NA_real_,
          P_value = if (model) k[["p"]] else nv[4],
          Alt_est = nv[1], Alt_low = nv[2], Alt_high = nv[3], Alt_p = nv[4],
          Family = unname(role_of[r]), stringsAsFactors = FALSE)
      }
    }
    contrasts[[r]] <- do.call(rbind, rows)
  }
  ct <- do.call(rbind, contrasts)
  ct$P_adj <- NA_real_; ct$P_adjust_method <- NA_character_; ct$m <- NA_integer_
  ct$Conf_level <- NA_real_; ct$CI_type <- NA_character_
  ct$CI_low <- ct$CI_high <- NA_real_
  for (q in unique(ct$Question)) {
    iq <- which(ct$Question == q)
    adj <- adjust_by_family(ct$P_value[iq], ct$Family[iq], adjust)
    ct$P_adj[iq] <- adj$p_adj; ct$P_adjust_method[iq] <- adj$method
    ct$m[iq] <- adj$m
    for (fam in unique(ct$Family[iq])) {
      i <- iq[ct$Family[iq] == fam & !is.na(ct$P_value[iq])]
      if (!length(i)) next
      lvl <- family_ci_level(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                             sum(ct$P_adj[i] < alpha))
      for (k in i) {
        s <- store[[ct$Parameter[k]]]
        ci <- if (ct$Method[k] == "units") {
          uv <- s$uv; col <- if (q == "level") "Level" else "Slope"
          paired_naive(uv[[col]][uv$Group == ct$Group_a[k]],
                       uv[[col]][uv$Group == ct$Group_b[k]], lvl$conf)[2:3]
        } else {
          curves_contrast(s$fm, ct$Group_a[k], ct$Group_b[k], q, s$df,
                          lvl$conf)[c("low", "high")]
        }
        ct$CI_low[k] <- ci[[1]]; ct$CI_high[k] <- ci[[2]]
        ct$Conf_level[k] <- lvl$conf; ct$CI_type[k] <- lvl$type
      }
    }
  }
  rownames(ct) <- NULL
  bind <- function(x) { x <- do.call(rbind, x); if (!is.null(x)) rownames(x) <- NULL; x }
  list(kind = "curves", responses = responses, group = group, id_col = id_col,
       time_col = time$col, time_kind = time$kind,
       levels = lv, reference = ref, comparisons = comparisons, alpha = alpha,
       roles = role_of, desc = bind(desc), contrasts = ct, units = bind(units),
       points = bind(points), lines = bind(lines), fits = bind(fits))
}

#' What travels with the results of the curves: a model that did not converge
#' (the value of each unit answered), units with one sampling, a time that is
#' only an order, groups sampled over different spans, and the model and the
#' value of each unit disagreeing.
curves_issues <- function(cx) {
  if (is.null(cx)) return(list())
  out <- list()
  alpha <- cx$alpha %||% 0.05
  fits <- cx$fits
  for (k in seq_len(nrow(fits))) {
    f <- fits[k, ]
    if (isTRUE(f$Bent)) {
      out <- c(out, list(issue("warning", "val_curves_bent", var = f$Parameter,
                               p = format(signif(f$Bend_p, 2)))))
    } else if (f$Method == "units") {
      out <- c(out, list(issue("warning", "val_curves_no_fit", var = f$Parameter)))
    } else if (f$Method == "lme") {
      out <- c(out, list(issue("info", "val_curves_no_car1", var = f$Parameter)))
    }
  }
  if (identical(cx$time_kind, "order")) {
    out <- c(out, list(issue("info", "val_curves_order", col = cx$time_col)))
  }
  one <- cx$units[cx$units$n_points < 2, , drop = FALSE]
  if (nrow(one)) {
    out <- c(out, list(issue("info", "val_curves_one_point", n = nrow(one),
                             ids = paste(utils::head(unique(one$Unit), 3),
                                         collapse = ", "))))
  }
  # the level is read at the mean time: groups whose samplings do not reach
  # it are extrapolated
  for (r in unique(cx$desc$Parameter)) {
    ds <- cx$desc[cx$desc$Parameter == r, ]
    tc <- fits$t_center[fits$Parameter == r][1]
    far <- ds$Group[ds$t_first > tc | ds$t_last < tc]
    if (length(far)) {
      out <- c(out, list(issue("warning", "val_curves_spans", var = r,
                               groups = paste(far, collapse = ", "))))
    }
  }
  ct <- cx$contrasts
  for (k in seq_len(nrow(ct))) {
    x <- ct[k, ]
    if (x$Method != "units" && !is.na(x$P_value) && !is.na(x$Alt_p) &&
        (x$P_value < alpha) != (x$Alt_p < alpha)) {
      out <- c(out, list(issue("info", paste0("val_curves_alt_disagrees_", x$Question),
                               var = x$Parameter, contrast = x$Contrast,
                               p = format(signif(x$P_value, 2)),
                               p_alt = format(signif(x$Alt_p, 2)))))
    }
  }
  out
}

## ---------------------------------------------------------------------------
## Sources (references.R), cited by the report when curves were analysed
## (pinheiro2000 is registered in stats_reactor.R).
## ---------------------------------------------------------------------------
register_refs(
  laird1982 = list(apa = "Laird, N. M., & Ware, J. H. (1982). Random-effects models for longitudinal data. Biometrics, 38(4), 963–974.",
                   doi = "10.2307/2529876"),
  matthews1990 = list(apa = "Matthews, J. N. S., Altman, D. G., Campbell, M. J., & Royston, P. (1990). Analysis of serial measurements in medical research. BMJ, 300(6719), 230–235.",
                      doi = "10.1136/bmj.300.6719.230")
)
