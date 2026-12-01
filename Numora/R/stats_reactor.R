## ---------------------------------------------------------------------------
## stats_reactor.R -- the stages of ONE reactor. (UTF-8)
##
## Numora 2.7.0, phase A of Developer/Numora/PLAN_AMPLIACION.md. A continuous
## reactor sampled through its stages is one experimental unit: its samplings
## are not replicates, and consecutive samplings resemble each other (serial
## correlation). Comparing the stages as independent groups gives p-values that
## are far too small. With one reactor nothing can be generalised to other
## reactors, but that reactor can be described honestly: how much its mean
## changed from one stage to another, with an interval that accounts for the
## serial correlation. The stage is also confounded with time (acclimation,
## ageing of the inoculum, drift), and every result says so.
##
## This file holds the time axis and the stage order, the model of each
## response and the family of results read by the cards, the tables and the
## report. The method was chosen by simulation
## (Developer/Numora/tests/simulation/fase_a/).
## ---------------------------------------------------------------------------

#' Words of a time column name that give its unit, and the factor that turns
#' it into days.
TIME_UNIT_DAYS <- c(s = 1 / 86400, seg = 1 / 86400, sec = 1 / 86400,
                    min = 1 / 1440, h = 1 / 24, hr = 1 / 24, hora = 1 / 24,
                    horas = 1 / 24, hours = 1 / 24, hour = 1 / 24,
                    d = 1, dia = 1, dias = 1, day = 1, days = 1,
                    sem = 7, semana = 7, semanas = 7, week = 7, weeks = 7)

#' The time of every row of one reactor, in days from the first sampling.
#'
#' The column is, in this order: the sampling-order column chosen in step 2
#' when it is a number or a date; a number whose stages do not overlap (a
#' global clock: «tiempo_d», «Día»; a clock that restarts in every stage,
#' «tiempo_etapa_h», cannot place the stages); a date, with the clock time of
#' a «hora» column when there is one. A bare sampling order (1, 2, 3...) is
#' used as it is, and said: it assumes equally spaced samplings.
#'
#' @param df the rows of the reactor.
#' @param stage the stage column.
#' @param time_cols the time columns found by detect_unit_structure().
#' @param order_col the sampling-order column of step 2, or NULL.
#' @param global_only TRUE for one reactor (its stages must not overlap in
#'   time); FALSE for the curves of several units (stats_curves.R), whose
#'   groups run at the same time.
#' @return list(t = days from the first sampling, col = the column(s) used,
#'   kind = "days", "date" or "order"), or NULL when no column places the rows
#'   in time.
reactor_time <- function(df, stage, time_cols = character(0), order_col = NULL,
                         global_only = TRUE) {
  g <- as.character(df[[stage]])
  cand <- unique(c(if (!is.null(order_col) && nzchar(order_col)) order_col,
                   time_cols))
  cand <- intersect(cand, names(df))
  as_days <- function(nm) {
    x <- df[[nm]]
    if (inherits(x, "POSIXt")) return(as.numeric(x) / 86400)
    if (inherits(x, "Date")) return(as.numeric(x))
    if (inherits(x, "difftime")) return(as.numeric(x, units = "days"))
    v <- suppressWarnings(as.numeric(gsub(",", ".", as.character(x), fixed = TRUE)))
    if (mean(!is.na(v[!is.na(x)])) < 0.9) return(NULL)
    tok <- name_tokens(nm)
    f <- TIME_UNIT_DAYS[intersect(rev(tok), names(TIME_UNIT_DAYS))]
    v * (if (length(f)) f[[1]] else 1)
  }
  # A clock that restarts in every stage overlaps between stages.
  global <- function(v) {
    r <- tapply(v, g, function(z) range(z, na.rm = TRUE))
    r <- r[order(vapply(r, `[`, numeric(1), 1))]
    all(vapply(seq_along(r)[-1], function(i) r[[i]][1] >= r[[i - 1]][2], TRUE))
  }
  out <- function(v, col, kind) {
    list(t = v - min(v, na.rm = TRUE), col = col, kind = kind)
  }
  dates <- character(0)
  for (nm in cand) {
    kind <- time_kind(nm, df[[nm]])
    if (identical(kind, "date") || inherits(df[[nm]], c("Date", "POSIXt"))) {
      dates <- c(dates, nm)
      next
    }
    if (identical(kind, "time") && text_matches(df[[nm]], CLOCK_TEXT_PATTERN)) next
    v <- as_days(nm)
    if (is.null(v) || (global_only && !global(v))) next
    return(out(v, nm, if (identical(kind, "order")) "order" else "days"))
  }
  for (nm in dates) {
    d <- df[[nm]]
    day <- if (inherits(d, c("Date", "POSIXt"))) as.numeric(as.Date(d)) else
      as.numeric(as.Date(parse_date_text(as.character(d))))
    if (all(is.na(day))) next
    clock <- intersect(cand[vapply(cand, function(c) {
      text_matches(df[[c]], CLOCK_TEXT_PATTERN)
    }, TRUE)], names(df))
    frac <- if (inherits(d, "POSIXt")) {
      (as.numeric(d) %% 86400) / 86400
    } else if (length(clock)) {
      hm <- strsplit(trimws(as.character(df[[clock[1]]])), ":", fixed = TRUE)
      vapply(hm, function(p) {
        p <- suppressWarnings(as.numeric(p))
        if (length(p) < 2 || anyNA(p[1:2])) 0 else (p[1] + p[2] / 60) / 24
      }, numeric(1))
    } else 0
    v <- day + frac
    if (global_only && !global(v)) next
    return(out(v, paste(c(nm, if (!inherits(d, "POSIXt") && length(clock)) clock[1]),
                        collapse = " + "), "date"))
  }
  NULL
}

#' Dates written as text: 2026-03-02 (ISO, as BioTracker writes them),
#' 02/03/2026 or 02-03-26 (day first, as a Spanish sheet writes them). A
#' clock time after the date is ignored here (reactor_time() reads it).
#'
#' @return a Date vector, NA where the text is not a date.
parse_date_text <- function(x) {
  s <- sub("[ T].*$", "", trimws(as.character(x)))
  out <- as.Date(rep(NA_character_, length(s)))
  iso <- grepl("^[0-9]{4}[-/.]", s)
  for (f in c("%Y-%m-%d", "%Y/%m/%d", "%Y.%m.%d")) {
    todo <- iso & is.na(out)
    if (any(todo)) out[todo] <- as.Date(s[todo], format = f)
  }
  day_first <- grepl("^[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{2}([0-9]{2})?$", s)
  for (f in c("%d/%m/%Y", "%d-%m-%Y", "%d.%m.%Y", "%d/%m/%y", "%d-%m-%y", "%d.%m.%y")) {
    todo <- day_first & is.na(out)
    four <- grepl("[0-9]{4}$", s)
    todo <- todo & (four == grepl("Y", f, fixed = TRUE))
    if (any(todo)) out[todo] <- as.Date(s[todo], format = f)
  }
  out
}

#' The stages in the order the reactor went through them (by the time of their
#' first sampling), not in alphabetical order.
reactor_stage_order <- function(stage, t) {
  first <- tapply(t, as.character(stage), min, na.rm = TRUE)
  names(sort(first))
}

## ---------------------------------------------------------------------------
## The model of one response
## ---------------------------------------------------------------------------

#' Fewest samplings a stage needs for its comparison to carry a p-value. Below
#' it the stage is described (mean, SD, n) and its contrasts are left out,
#' with the reason and the correlation limit (reactor_rho_limit). Phase A set
#' 6, where its simulation started. 04-11-2026 (BioTracker boceto
#' BOCETOS_NUMORA_POCOS_MUESTREOS, 1b; Developer/Numora/tests/simulation/
#' fase_a/fase_a_pocos.R, 400 series per scenario): with fewer samplings the
#' upper limit of the autocorrelation rises and the method grows more
#' cautious. Two stages, the worst of 16 scenarios: type I error 0.030 with
#' 3, 0.045 with 4, 0.063 with 6; coverage at least 0.965 with 3. With 3 the
#' power is very low (1 SD: at most 0.02). Below 3 the variance of a stage
#' cannot be estimated. Validated with this rule (fase_a_pocos_app.R, 1000
#' series per scenario, 57 scenarios): two stages, type I error at most 0.036
#' with 3 and 0.041 with 4 samplings, 0.065 with 5 (samplings every 1-2 days,
#' correlation 0.8, as with 6); three stages, familywise error at most 0.077.
REACTOR_MIN_N <- 3L

#' How the uncertainty of the contrasts is computed (chosen by the simulation
#' of phase A, Developer/Numora/tests/simulation/fase_a/):
#'   "gls"          the fitted model, t with N - k degrees of freedom
#'   "gls_neff"     the fitted model, t with sum(n_eff) - k degrees of freedom
#'   "gls_up"       the model refitted with the autocorrelation fixed at the
#'                  upper limit of its profile interval (the highest
#'                  correlation the data allow), t with N - k: the one used
#'   "gls_up_neff"  as gls_up, with the degrees of freedom of the n_eff of
#'                  that correlation
REACTOR_METHOD <- "gls_up"

#' Level of the profile interval of the autocorrelation whose upper limit is
#' used. Phase A, round 3 (fase_a_perfil_out.txt, 1000 replicates per
#' scenario): with the estimated autocorrelation the type I error reached
#' 0.19; with the upper limit at 50 %, 0.09; at 75 %, at most 0.047 (and a
#' familywise error of at most 0.043 with three stages, coverage at least
#' 0.94) from 6 samplings per stage and a correlation of 0 to 0.8 between
#' consecutive samplings; at 90 %, at most 0.029, with half the power.
#' NB-10 (audit of 04-10-2026; Developer/Numora/tests/simulation/nb10/,
#' 1000 replicates per scenario) extended the check to a true correlation of
#' 0.85-0.95: at 75 %, 0.032-0.062 (compatible with 0.05 at that number of
#' replicates); switching to 90 % when the estimated correlation -- or the one
#' used -- reaches 0.85 or 0.90 changed nothing (the excess comes from the
#' samples in which the correlation is underestimated, which no such rule
#' sees), and 90 % always halved the power again. So 75 % stays everywhere.
REACTOR_PHI_LEVEL <- 0.75

#' Correlation between consecutive samplings above which the series is taken
#' to be almost a random walk: the stages cannot be told apart from a drift,
#' and no p-value is given.
REACTOR_RHO_MAX <- 0.95

#' Fit the model of one response: generalised least squares with the stage as
#' the only factor, a continuous-time first-order autocorrelation (corCAR1:
#' samplings closer in time resemble each other more, whatever the spacing)
#' and one variance per stage (the analogue of Welch). REML.
#'
#' @param y,stage,t the response, the stage (a factor in the order of the
#'   stages) and the time in days.
#' @param phi a fixed autocorrelation per day, or NULL to estimate it.
#' @param by_stage one variance per stage (FALSE: a common one, as when a
#'   stage has too few samplings to estimate its own).
#' @return the nlme::gls fit, or NULL when it does not converge.
#'
#' A stage whose samplings are all equal (SD 0) has no variance to fit: the
#' fit falls back to a common variance. reactor_analysis() and
#' reactor_rho_limit() never give it such a stage (SC-569): they take
#' it out of the fit and count its mean as exact, because the common
#' variance pooled its zero residuals and its rows into the degrees of
#' freedom (8.2 % of rejections at a nominal 5 %, review of 07-11-2026).
reactor_fit <- function(y, stage, t, phi = NULL, by_stage = TRUE) {
  d <- data.frame(y = y, stage = stage, t = t)
  # SC-569: a single stage (the others constant): its mean alone.
  one <- length(unique(d$stage)) < 2
  vary <- if (!one && isTRUE(by_stage) && all(tapply(d$y, d$stage, function(z) stats::sd(z) > 0), na.rm = TRUE)) {
    nlme::varIdent(form = ~ 1 | stage)
  }
  tryCatch({
    # CAR(1) needs 0 < phi < 1.
    cs <- if (is.null(phi)) nlme::corCAR1(form = ~ t) else
      nlme::corCAR1(value = min(max(phi, 1e-6), 1 - 1e-6), form = ~ t, fixed = TRUE)
    suppressWarnings(nlme::gls(
      if (one) y ~ 1 else y ~ stage, data = d, correlation = cs, weights = vary, method = "REML",
      control = nlme::glsControl(maxIter = 200, msMaxIter = 200)))
  }, error = function(e) NULL)
}

#' The stages whose samplings are all equal (SD 0, at least 2 samplings):
#' their mean counts as exact (SC-569).
reactor_constant <- function(y, stage) {
  sdv <- tapply(y, stage, function(z) if (length(z) > 1) stats::sd(z) else NA_real_)
  names(sdv)[sdv %in% 0]
}

#' Correlations between consecutive samplings at which the profile
#' likelihood is evaluated (the same grid as the validation,
#' tests/simulation/fase_a/fase_a_perfil.R).
REACTOR_RHO_GRID <- c(seq(0.02, 0.9, by = 0.04), 0.93, 0.96, 0.99)

#' Upper limit of the autocorrelation compatible with the data, by profile
#' likelihood: the largest correlation between consecutive samplings, on
#' REACTOR_RHO_GRID above the estimate, whose REML log-likelihood is within
#' qchisq(level, 1) / 2 of the best one. Always defined, also when the
#' estimate sits at 0 (where nlme::intervals() fails): then it is the
#' estimate itself if no grid point is inside.
#'
#' @param fit the fitted model (estimated autocorrelation).
#' @param gap the typical spacing between samplings (days).
#' @param rho_hat the estimated correlation between consecutive samplings.
#' @return the autocorrelation per day at that limit.
reactor_phi_upper <- function(y, stage, t, fit, gap, level = REACTOR_PHI_LEVEL,
                              rho_hat = 0) {
  ll_hat <- as.numeric(stats::logLik(fit))
  crit <- stats::qchisq(level, 1) / 2
  g <- REACTOR_RHO_GRID[REACTOR_RHO_GRID > rho_hat]
  ll <- vapply(g, function(rr) {
    m <- reactor_fit(y, stage, t, phi = rr^(1 / gap))
    if (is.null(m)) NA_real_ else as.numeric(stats::logLik(m))
  }, numeric(1))
  ok <- !is.na(ll) & (ll_hat - ll) <= crit
  up <- if (any(ok)) max(g[ok]) else max(rho_hat, 1e-4)
  up^(1 / gap)
}

#' The estimated autocorrelation per day of a fit, and the correlation it
#' implies between two consecutive samplings (at the median spacing within a
#' stage).
reactor_rho <- function(fit, stage, t) {
  phi <- unname(stats::coef(fit$modelStruct$corStruct, unconstrained = FALSE))
  o <- order(t)
  same <- diff(as.integer(stage[o])) == 0
  gap <- stats::median(diff(t[o])[same])
  list(phi = phi, gap = gap, rho = phi^gap)
}

#' For a contrast left without a p-value (04-11-2026, BioTracker boceto
#' BOCETOS_NUMORA_POCOS_MUESTREOS, 3b): the highest correlation between
#' consecutive samplings, scanning 0 and REACTOR_RHO_GRID upwards, up to which
#' the difference b - a would still be significant (p < alpha, not corrected
#' for the family), with the model of those two stages alone and that
#' correlation fixed (a common variance when a stage has fewer than 3
#' samplings). The user judges whether such a correlation is plausible.
#'
#' @return list(state, rho): "value" (rho, the last one at which it is),
#'   "none" (not even with independent samplings), "all" (still at the top of
#'   the grid) or "na" (a stage with fewer than 2 samplings, or no fit).
reactor_rho_limit <- function(y, stage, t, a, b, alpha = 0.05) {
  na <- list(state = "na", rho = NA_real_)
  i <- stage %in% c(a, b) & !is.na(y) & !is.na(t)
  yy <- y[i]; tt <- t[i]; f <- factor(stage[i], levels = c(a, b))
  n <- as.integer(table(f))
  if (length(n) != 2 || any(n < 2)) return(na)
  o <- order(tt)
  gap <- stats::median(diff(tt[o])[diff(as.integer(f[o])) == 0])
  if (!is.finite(gap) || gap <= 0) return(na)
  # SC-569: a constant stage counts as exact: the other one is fitted
  # alone (b - a is its mean against that value, with its n - 1 df); both
  # constant, nothing to say.
  cst <- reactor_constant(yy, f)
  if (length(cst) == 2) return(na)
  p_at <- function(rr) {
    phi <- if (rr > 0) rr^(1 / gap) else 1e-6
    if (length(cst)) {
      w <- f != cst
      m <- reactor_fit(yy[w], droplevels(f[w]), tt[w], phi = phi)
      if (is.null(m)) return(NA_real_)
      est <- (unname(stats::coef(m)[1]) - yy[!w][1]) * if (identical(cst, a)) 1 else -1
      se <- sqrt(stats::vcov(m)[1, 1]); df <- sum(w) - 1
    } else {
      m <- reactor_fit(yy, f, tt, phi = phi, by_stage = all(n >= 3))
      if (is.null(m)) return(NA_real_)
      est <- unname(stats::coef(m)[2]); se <- sqrt(stats::vcov(m)[2, 2]); df <- sum(n) - 2
    }
    if (!is.finite(se) || se <= 0) return(NA_real_)
    2 * stats::pt(-abs(est / se), df)
  }
  grid <- c(0, REACTOR_RHO_GRID)
  last <- NA_real_
  for (rr in grid) {
    p <- p_at(rr)
    if (is.na(p)) return(if (is.na(last)) na else list(state = "value", rho = last))
    if (p >= alpha) break
    last <- rr
  }
  if (is.na(last)) list(state = "none", rho = NA_real_)
  else if (last == max(grid)) list(state = "all", rho = last)
  else list(state = "value", rho = last)
}

#' Effective number of independent samplings of a stage of n samplings with a
#' correlation rho between consecutive ones: n (1 - rho) / (1 + rho), at
#' least 1. «8 samplings are worth about 2 independent ones».
reactor_neff <- function(n, rho) pmax(1, n * (1 - rho) / (1 + rho))

#' Estimate and standard error of every requested contrast of a fit.
#'
#' @param pairs data frame (a, b) of stage names: the contrast is b - a.
#' @param const named means of the stages left out of the fit because all
#'   their samplings are equal (SC-569): exact values, with no
#'   variance. Between two fitted stages the contrast is the same as before.
reactor_contrasts <- function(fit, levels, pairs, const = NULL) {
  b <- if (!is.null(fit)) stats::coef(fit); V <- if (!is.null(fit)) stats::vcov(fit)
  k <- length(levels)
  out <- lapply(seq_len(nrow(pairs)), function(j) {
    L <- numeric(k); cv <- 0
    # the mean of a stage: the intercept plus its coefficient, or its exact value
    side <- function(s, w) {
      if (s %in% names(const)) { cv <<- cv + w * const[[s]]; return(invisible()) }
      i <- match(s, levels)
      L[1] <<- L[1] + w
      if (i > 1) L[i] <<- L[i] + w
    }
    side(pairs$b[j], 1); side(pairs$a[j], -1)
    if (all(L == 0) && length(const)) return(c(est = cv, se = 0))
    c(est = sum(L * b) + cv, se = sqrt(drop(t(L) %*% V %*% L)))
  })
  as.data.frame(do.call(rbind, out))
}

#' The same contrasts as if every sampling were an independent replicate
#' (Welch): what a t-test on the samplings would report. Shown beside the
#' model so that the price of the serial correlation is visible.
reactor_naive <- function(y, stage, pairs, conf) {
  out <- lapply(seq_len(nrow(pairs)), function(j) {
    a <- y[stage == pairs$a[j]]; z <- y[stage == pairs$b[j]]
    va <- stats::var(a) / length(a); vz <- stats::var(z) / length(z)
    se <- sqrt(va + vz)
    df <- (va + vz)^2 / (va^2 / (length(a) - 1) + vz^2 / (length(z) - 1))
    est <- mean(z) - mean(a)
    q <- stats::qt(1 - (1 - conf) / 2, df)
    c(est = est, low = est - q * se, high = est + q * se,
      p = 2 * stats::pt(-abs(est / se), df))
  })
  as.data.frame(do.call(rbind, out))
}

#' Linear trend of a response inside one stage, in % of the stage mean per
#' day (the same yardstick as BioTracker's steady-state criterion).
reactor_trend <- function(y, t) {
  ok <- !is.na(y) & !is.na(t)
  if (sum(ok) < 3 || stats::sd(t[ok]) == 0 || mean(y[ok]) == 0) return(NA_real_)
  b <- stats::coef(stats::lm(y[ok] ~ t[ok]))[2]
  unname(100 * b / abs(mean(y[ok])))
}

## ---------------------------------------------------------------------------
## Every response of the reactor
## ---------------------------------------------------------------------------

#' The stages of one reactor, response by response.
#'
#' @param data the rows of the reactor (one per sampling).
#' @param responses the response columns.
#' @param stage the stage column (the factor of step 2).
#' @param time the result of reactor_time().
#' @param alpha significance level.
#' @param roles named role of each response ("primary", "secondary",
#'   "exploratory"): the p-values are corrected within each family.
#' @param adjust correction of the confirmatory and the exploratory families.
#' @param comparisons "all" (every pair of stages, the later minus the earlier)
#'   or "control" (every stage against the reference).
#' @param reference the reference stage for "control" (the first stage when
#'   NULL or absent).
#' @param phi_level level of the profile interval of the autocorrelation;
#'   NULL (the app) is REACTOR_PHI_LEVEL; another number is for the
#'   simulations.
#' @return list(kind = "reactor", stages, contrasts, model, ...): the tables
#'   read by the cards, the tables of the results and the report.
reactor_analysis <- function(data, responses, stage, time, alpha = 0.05,
                             roles = NULL,
                             adjust = c(confirmatory = "holm", exploratory = "BH"),
                             comparisons = "all", reference = NULL,
                             phi_level = NULL) {
  t_all <- time$t
  g_all <- as.character(data[[stage]])
  lv_all <- reactor_stage_order(g_all[!is.na(g_all)], t_all[!is.na(g_all)])
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  ref <- if (!is.null(reference) && reference %in% lv_all) reference else lv_all[1]

  stages <- list(); contrasts <- list(); model <- list()
  for (r in responses) {
    y <- as_numeric_response(data[[r]])
    ok <- !is.na(y) & !is.na(g_all) & !is.na(t_all)
    yy <- y[ok]; tt <- t_all[ok]; gg <- g_all[ok]
    lv <- lv_all[lv_all %in% gg]
    st <- do.call(rbind, lapply(lv, function(s) {
      i <- gg == s
      data.frame(Parameter = r, Stage = s, From = min(tt[i]), To = max(tt[i]),
                 n = sum(i), Mean = mean(yy[i]),
                 SD = if (sum(i) > 1) stats::sd(yy[i]) else NA_real_,
                 Trend = reactor_trend(yy[i], tt[i]),
                 stringsAsFactors = FALSE)
    }))
    eligible <- st$Stage[st$n >= REACTOR_MIN_N]
    # SC-569: an eligible stage whose samplings are all equal (SD 0)
    # used to drop the variance per stage for every stage. It leaves the fit
    # (the others keep their own variance, and the autocorrelation comes from
    # them) and its mean counts as exact in its contrasts: the limit of
    # Welch's t when one variance is 0, with the n - 1 df of the other stage.
    const_st <- intersect(eligible, st$Stage[st$SD %in% 0])
    fitted <- setdiff(eligible, const_st)
    const <- stats::setNames(as.list(st$Mean[match(const_st, st$Stage)]), const_st)
    status <- "ok"
    fit <- NULL; rho <- NULL
    if (length(eligible) < 2) {
      status <- "too_few"
    } else if (!length(fitted)) {
      status <- "constant"
    } else {
      keep <- gg %in% fitted
      f <- factor(gg[keep], levels = fitted)
      fit <- reactor_fit(yy[keep], f, tt[keep])
      if (is.null(fit)) {
        status <- "no_fit"
      } else {
        rho <- reactor_rho(fit, f, tt[keep])
        if (rho$rho > REACTOR_RHO_MAX) status <- "rho_high"
      }
      # The conservative variants: the model again, with the autocorrelation
      # fixed at the highest value its interval allows.
      if (identical(status, "ok") && grepl("_up", REACTOR_METHOD, fixed = TRUE)) {
        rho$level <- phi_level %||% REACTOR_PHI_LEVEL
        up <- reactor_phi_upper(yy[keep], f, tt[keep], fit, rho$gap,
                                level = rho$level, rho_hat = rho$rho)
        fit_up <- if (is.finite(up)) {
          reactor_fit(yy[keep], f, tt[keep], phi = min(max(up, rho$phi), 0.9999))
        }
        if (is.null(fit_up)) {
          status <- "no_fit"
        } else {
          fit <- fit_up
          rho$rho_used <- reactor_rho(fit_up, f, tt[keep])$rho
        }
      }
    }
    st$n_eff <- if (!is.null(rho)) reactor_neff(st$n, rho$rho) else NA_real_
    stages[[r]] <- st
    model[[r]] <- data.frame(
      Parameter = r, Status = status, Family = unname(role_of[r]),
      Rho = if (!is.null(rho)) rho$rho else NA_real_,
      Rho_used = if (!is.null(rho)) rho$rho_used %||% rho$rho else NA_real_,
      Phi_level = if (!is.null(rho)) rho$level %||% NA_real_ else NA_real_,
      Phi = if (!is.null(rho)) rho$phi else NA_real_,
      Gap = if (!is.null(rho)) rho$gap else NA_real_,
      n_total = sum(st$n), k = nrow(st), stringsAsFactors = FALSE)

    # The contrasts asked for, among the stages with enough samplings.
    pairs <- if (identical(comparisons, "control")) {
      others <- setdiff(lv, ref)
      data.frame(a = rep(ref, length(others)), b = others,
                 stringsAsFactors = FALSE)
    } else if (length(lv) >= 2) {
      cb <- utils::combn(seq_along(lv), 2)
      data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
    } else data.frame(a = character(0), b = character(0))
    if (!nrow(pairs)) next
    usable <- pairs$a %in% eligible & pairs$b %in% eligible
    # SC-569: two constant stages: an exact difference, no p-value.
    both_const <- pairs$a %in% const_st & pairs$b %in% const_st
    usable <- usable & !both_const
    naive <- reactor_naive(yy, gg, pairs, 1 - alpha)
    est <- se <- df <- rep(NA_real_, nrow(pairs))
    if (identical(status, "ok") && any(usable)) {
      cc <- reactor_contrasts(fit, fitted, pairs[usable, , drop = FALSE], const)
      est[usable] <- cc$est; se[usable] <- cc$se
      neff <- grepl("neff", REACTOR_METHOD, fixed = TRUE)
      n_df <- function(s) {
        n_s <- st$n[match(s, st$Stage)]
        if (neff) max(1, sum(reactor_neff(n_s, rho$rho_used %||% rho$rho)) - length(s)) else sum(n_s) - length(s)
      }
      # between fitted stages, N - k of the fit; against a constant one, the
      # n - 1 of the other stage (Welch's degrees of freedom when one
      # variance is 0)
      one_c <- (pairs$a %in% const_st | pairs$b %in% const_st)[usable]
      df[usable] <- n_df(fitted)
      if (any(one_c)) {
        other <- ifelse(pairs$a %in% const_st, pairs$b, pairs$a)[usable][one_c]
        df[usable][one_c] <- vapply(other, n_df, numeric(1))
      }
    }
    mean_a <- st$Mean[match(pairs$a, st$Stage)]
    # Without a p-value: up to which correlation it would be significant (3b).
    lim <- lapply(seq_len(nrow(pairs)), function(j)
      if (is.na(est[j])) reactor_rho_limit(yy, gg, tt, pairs$a[j], pairs$b[j], alpha)
      else list(state = NA_character_, rho = NA_real_))
    contrasts[[r]] <- data.frame(
      Parameter = r, Contrast = paste(pairs$b, "\u2212", pairs$a),
      Stage_a = pairs$a, Stage_b = pairs$b, Estimate = est, SE = se, df = df,
      Pct = 100 * est / abs(mean_a),
      P_value = ifelse(is.na(est), NA_real_, 2 * stats::pt(-abs(est / se), df)),
      Naive_est = naive$est, Naive_low = naive$low, Naive_high = naive$high,
      Naive_p = naive$p,
      Reason = ifelse(both_const, "constant", ifelse(!usable, "too_few", if (status == "ok") NA_character_ else status)),
      Rho_limit = vapply(lim, function(z) z$rho, 0), Rho_limit_state = vapply(lim, function(z) z$state, ""),
      Family = unname(role_of[r]), stringsAsFactors = FALSE)
  }
  ct <- if (length(contrasts)) do.call(rbind, contrasts) else NULL
  if (!is.null(ct) && nrow(ct)) {
    adj <- adjust_by_family(ct$P_value, ct$Family, adjust)
    ct$P_adj <- adj$p_adj; ct$P_adjust_method <- adj$method; ct$m <- adj$m
    ct$Conf_level <- NA_real_; ct$CI_type <- NA_character_
    ct$CI_low <- ct$CI_high <- NA_real_
    for (fam in unique(ct$Family)) {
      i <- which(ct$Family == fam & !is.na(ct$P_value))
      if (!length(i)) next
      lvl <- family_ci_level(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                             sum(ct$P_adj[i] < alpha))
      q <- stats::qt(1 - (1 - lvl$conf) / 2, ct$df[i])
      ct$Conf_level[i] <- lvl$conf; ct$CI_type[i] <- lvl$type
      ct$CI_low[i] <- ct$Estimate[i] - q * ct$SE[i]
      ct$CI_high[i] <- ct$Estimate[i] + q * ct$SE[i]
    }
  }
  if (!is.null(ct)) rownames(ct) <- NULL
  list(kind = "reactor", responses = responses, stage = stage,
       levels = lv_all, reference = if (identical(comparisons, "control")) ref,
       comparisons = comparisons, time = time[c("col", "kind")], t = time$t,
       alpha = alpha, roles = role_of,
       stages = do.call(rbind, stages), contrasts = ct,
       model = do.call(rbind, model), min_n = REACTOR_MIN_N)
}

#' Trend inside a stage above which the stage is flagged as drifting, in % of
#' its mean per day (BioTracker's default steady-state criterion).
REACTOR_TREND_MAX <- 2

#' What travels with the results of a reactor: the confounding of stage and
#' time (always), the time axis when it is a bare sampling order, and per
#' response the stages left without a p-value and those that drift.
reactor_issues <- function(rx) {
  if (is.null(rx)) return(list())
  out <- list(issue("warning", "val_reactor_confounded"))
  if (identical(rx$time$kind, "order")) {
    out <- c(out, list(issue("info", "val_reactor_order_time", col = rx$time$col)))
  }
  for (r in rx$responses) {
    m <- rx$model[rx$model$Parameter == r, , drop = FALSE]
    st <- rx$stages[rx$stages$Parameter == r, , drop = FALSE]
    few <- st$Stage[st$n < rx$min_n]
    if (length(few)) {
      out <- c(out, list(issue("warning", "val_reactor_few", var = r,
                               stages = paste(few, collapse = ", "),
                               n = rx$min_n)))
    }
    # SC-569: stages with every sampling equal, counted as exact
    cst <- st$Stage[st$n >= rx$min_n & st$SD %in% 0]
    if (length(cst)) {
      out <- c(out, list(issue("warning", "val_reactor_constant", var = r,
                               stages = paste(cst, collapse = ", "))))
    }
    if (identical(m$Status, "no_fit")) {
      out <- c(out, list(issue("warning", "val_reactor_no_fit", var = r)))
    }
    if (identical(m$Status, "rho_high")) {
      out <- c(out, list(issue("warning", "val_reactor_rho_high", var = r,
                               rho = format(round(m$Rho, 2), nsmall = 2))))
    }
    drift <- st$Stage[!is.na(st$Trend) & abs(st$Trend) > REACTOR_TREND_MAX]
    if (length(drift)) {
      out <- c(out, list(issue("warning", "val_reactor_drift", var = r,
                               stages = paste(drift, collapse = ", "),
                               max = REACTOR_TREND_MAX)))
    }
  }
  out
}

## ---------------------------------------------------------------------------
## Sources (references.R): cited by the report when a reactor was analysed.
## DOIs checked against Crossref on 01-10-2026.
## ---------------------------------------------------------------------------
register_refs(
  pinheiro2000 = list(apa = "Pinheiro, J. C., & Bates, D. M. (2000). Mixed-effects models in S and S-PLUS. Springer.",
                      doi = "10.1007/b98882", kind = "book"),
  zuur2009 = list(apa = "Zuur, A. F., Ieno, E. N., Walker, N., Saveliev, A. A., & Smith, G. M. (2009). Mixed effects models and extensions in ecology with R. Springer.",
                  doi = "10.1007/978-0-387-87458-6", kind = "book")
)
