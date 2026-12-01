## ---------------------------------------------------------------------------
## stats_nonlinear.R -- non-linear regression with stats::nls (tanda 2a, N18).
## (UTF-8)
##
## A straight line (stats_dose.R) answers «how much per g/L?» while the
## response follows a line. Three curves of the laboratory do not:
##
##   4PL      dose–response with two plateaus (an inhibitor, a toxicant):
##            y = c + (d - c) / (1 + (x / EC50)^b), d the response without
##            dose, c the plateau at high doses, b > 0 the Hill slope and
##            EC50 the dose of half effect (Ritz et al., 2015). The EC50 goes
##            with a profile-likelihood interval (Bates & Watts, 1988), which
##            follows the asymmetry of the curve; the delta method on log
##            EC50 when the profile fails.
##   Monod    growth rate against substrate: mu = mu_max S / (Ks + S)
##            (Monod, 1949).
##   Gompertz the cumulative production of CH4 or H2 of a batch (a BMP):
##            modified by Zwietering et al. (1990),
##            y = P exp(-exp(Rm e / P (lambda - t) + 1)), with P the
##            production potential, Rm the maximum rate and lambda the lag.
##
## Comparing conditions. In a dose–response every unit gives one point, so the
## curves of two conditions can be fitted together: the parameter of
## interest of condition b is written as that of a plus a difference, and the
## extra-sum-of-squares F test of that difference against zero is the test of
## nested models (Bates & Watts, 1988); its profile interval inverts the same
## F, so the interval and the p-value agree. In the Gompertz curves every
## unit (a bottle) is followed over time and its samplings are not
## replicates: each unit gets its own curve and the parameters of the units
## are compared between conditions with Welch (summary measures, Matthews et
## al., 1990), as stats_curves.R does with the level and the slope.
##
## Starting values come from the data (the plateaus from the extreme doses,
## the EC50 and the slope from a logit line, the rate from the steepest step
## of the curve) and, when nls() does not converge from them, from a small
## grid; a fit that never converges is said, never replaced by a guess.
## Calibration: Developer/Numora/tests/simulation/tanda2a/sim_nonlinear.R.
## ---------------------------------------------------------------------------

#' The forms of the dose–response a user can choose in step 2.
DOSE_MODELS <- c("line", "4pl", "monod")

#' The form chosen for a numeric dose ("line" by default).
dose_model_of <- function(v) {
  m <- v$dose_model %||% "line"
  if (length(m) == 1 && !is.na(m) && m %in% DOSE_MODELS) m else "line"
}

#' TRUE when a numeric dose is to be fitted with a curve.
is_nonlinear_dose_mode <- function(v) {
  isTRUE(v$dose) && !identical(dose_model_of(v), "line") && !is_categorical_mode(v)
}

#' TRUE when the curves over time are to be fitted with the modified Gompertz.
is_gompertz_mode <- function(options) identical(options$curve_model %||% "", "gompertz")

#' Fewest distinct doses: four parameters need five doses to leave the curve
#' some room; two parameters (Monod), four.
NL_MIN_DOSES <- c("4pl" = 5L, monod = 4L)

#' Fewest distinct sampling times of a unit for its Gompertz curve.
NL_MIN_POINTS <- 5L

## ---------------------------------------------------------------------------
## The curves
## ---------------------------------------------------------------------------

#' The four-parameter log-logistic curve, with b = exp(lb) > 0 and
#' log EC50 = le; at dose 0 it is d.
f_4pl <- function(x, c, d, lb, le) {
  z <- exp(exp(lb) * (log(pmax(x, .Machine$double.xmin)) - le))
  z[x <= 0] <- 0
  c + (d - c) / (1 + z)
}

#' Monod's curve, with Ks = exp(lk) > 0.
f_monod <- function(s, mu, lk) mu * s / (exp(lk) + s)

#' The modified Gompertz of Zwietering et al. (1990), with P = exp(lp) and
#' Rm = exp(lr), both > 0.
f_gompertz <- function(t, lp, lr, lam) {
  P <- exp(lp)
  P * exp(-exp(exp(lr) * exp(1) / P * (lam - t) + 1))
}

## ---------------------------------------------------------------------------
## Fitting
## ---------------------------------------------------------------------------

#' The residual sum of squares of a curve at given parameters (Inf when it
#' cannot be evaluated).
nl_rss <- function(fun, x, y, p) {
  v <- tryCatch(do.call(fun, c(list(x), p)), error = function(e) NA_real_)
  r <- sum((y - v)^2)
  if (is.finite(r)) r else Inf
}

#' nls() from several starts, the best ones first (by their RSS); the fit
#' with the smallest residual sum of squares among those that converge, NULL
#' when none does. A fit with a singular covariance is no fit.
nl_fit <- function(formula, data, starts, tries = 4L) {
  best <- NULL
  for (s in utils::head(starts, tries)) {
    f <- tryCatch(suppressWarnings(stats::nls(
      formula, data = data, start = s,
      control = stats::nls.control(maxiter = 200, minFactor = 1e-10, warnOnly = FALSE))),
      error = function(e) NULL)
    if (is.null(f)) next
    v <- tryCatch(stats::vcov(f), error = function(e) NULL)
    if (is.null(v) || any(!is.finite(v)) || any(diag(v) <= 0)) next
    if (is.null(best) || stats::deviance(f) < stats::deviance(best) - 1e-12) best <- f
  }
  best
}

#' Starts ordered by their RSS, the data-driven start first among equals.
nl_order_starts <- function(fun, x, y, starts) {
  starts <- starts[!vapply(starts, function(s) any(!is.finite(unlist(s))), logical(1))]
  if (!length(starts)) return(list())
  rss <- vapply(starts, function(s) nl_rss(fun, x, y, s), numeric(1))
  starts[order(rss, seq_along(rss))][is.finite(sort(rss))]
}

#' Starting values of the 4PL: the plateaus from the means of the lowest and
#' the highest dose, slope and log EC50 from the line of logit((m - c) /
#' (d - c)) on log dose; then a grid of slopes and EC50s.
start_4pl <- function(x, y) {
  m <- tapply(y, x, mean); xx <- as.numeric(names(m))
  d0 <- unname(m[which.min(xx)]); c0 <- unname(m[which.max(xx)])
  if (!is.finite(d0 - c0) || abs(d0 - c0) < 1e-10 * max(1, abs(d0))) return(list())
  pos <- xx > 0
  if (sum(pos) < 2) return(list())
  frac <- (m - c0) / (d0 - c0)
  use <- pos & frac > 0.02 & frac < 0.98
  b0 <- NA_real_; le0 <- NA_real_
  if (sum(use) >= 2) {
    cf <- stats::coef(stats::lm(log(1 / frac[use] - 1) ~ log(xx[use])))
    if (all(is.finite(cf)) && cf[2] > 0) { b0 <- cf[2]; le0 <- -cf[1] / cf[2] }
  }
  lx <- log(xx[pos])
  if (!is.finite(b0)) {
    b0 <- 1
    le0 <- lx[which.min(abs(frac[pos] - 0.5))]
  }
  smart <- list(c = c0, d = d0, lb = log(b0), le = unname(le0))
  mids <- unique(c(lx, (utils::head(sort(lx), -1) + utils::tail(sort(lx), -1)) / 2))
  grid <- expand.grid(lb = log(c(0.5, 1, 2, 4)), le = mids)
  c(list(smart), lapply(seq_len(nrow(grid)), function(i) {
    list(c = c0, d = d0, lb = grid$lb[i], le = grid$le[i])
  }))
}

#' Starting values of Monod: mu_max a little above the largest mean, Ks
#' where the means cross half of it; then a grid.
start_monod <- function(s, y) {
  m <- tapply(y, s, mean); ss <- as.numeric(names(m))
  top <- max(m)
  if (!is.finite(top) || top <= 0) return(list())
  pos <- ss > 0
  if (sum(pos) < 2) return(list())
  mu0 <- 1.1 * top
  half <- which(m >= mu0 / 2 & pos)
  ks0 <- if (length(half)) ss[min(half)] else stats::median(ss[pos])
  smart <- list(mu = mu0, lk = log(ks0))
  grid <- expand.grid(mu = top * c(1, 1.5, 2, 4), lk = log(ss[pos]))
  c(list(smart), lapply(seq_len(nrow(grid)), function(i) list(mu = grid$mu[i], lk = grid$lk[i])))
}

#' Starting values of the Gompertz of one unit: P a little above the largest
#' value, Rm the steepest step between consecutive samplings, lambda where
#' the tangent at that step crosses zero; then a grid.
start_gompertz <- function(t, y) {
  m <- tapply(y, t, mean); tt <- as.numeric(names(m))
  top <- max(m)
  if (!is.finite(top) || top <= 0 || length(tt) < 3) return(list())
  sl <- diff(m) / diff(tt)
  j <- which.max(sl)
  r0 <- sl[j]
  if (!is.finite(r0) || r0 <= 0) return(list())
  tm <- (tt[j] + tt[j + 1]) / 2; ym <- (m[j] + m[j + 1]) / 2
  lam0 <- unname(tm - ym / r0)
  lam0 <- min(max(lam0, min(tt) - diff(range(tt))), max(tt))
  smart <- list(lp = log(1.05 * top), lr = log(unname(r0)), lam = lam0)
  grid <- expand.grid(P = top * c(1, 1.3, 2), R = unname(r0) * c(0.5, 1, 2),
                      lam = unique(c(lam0, 0, min(tt), tm)))
  c(list(smart), lapply(seq_len(nrow(grid)), function(i) {
    list(lp = log(grid$P[i]), lr = log(grid$R[i]), lam = grid$lam[i])
  }))
}

#' The profile-likelihood interval of one parameter of an nls fit; the Wald
#' interval (t with the residual degrees of freedom) when the profile fails,
#' with a bound left NA where the profile does not close.
#' @return c(low, high) with attribute "method" ("profile" or "wald").
nl_ci <- function(fit, parm, conf = 0.95) {
  pr <- tryCatch(suppressWarnings(suppressMessages(
    stats::confint(fit, parm = parm, level = conf))), error = function(e) NULL)
  if (!is.null(pr) && length(pr) == 2 && any(is.finite(pr))) {
    return(structure(as.numeric(pr), method = "profile"))
  }
  est <- stats::coef(fit)[[parm]]
  se <- sqrt(stats::vcov(fit)[parm, parm])
  q <- stats::qt(1 - (1 - conf) / 2, stats::df.residual(fit))
  structure(c(est - q * se, est + q * se), method = "wald")
}

#' Lack of fit of a curve against the dose means (pure error), when some
#' dose has replicates and there are more doses than parameters.
nl_lack_of_fit <- function(fit, x, y) {
  k <- length(unique(x)); n <- length(y); p <- length(stats::coef(fit))
  sspe <- sum(tapply(y, x, function(v) sum((v - mean(v))^2)))
  dfpe <- n - k
  if (k <= p || dfpe < 1 || sspe <= 0) return(NA_real_)
  rss <- stats::deviance(fit)
  Fv <- ((rss - sspe) / (k - p)) / (sspe / dfpe)
  stats::pf(max(0, Fv), k - p, dfpe, lower.tail = FALSE)
}

#' One dose–response curve (4PL or Monod) of one condition.
#' @return list(fit, params = data.frame, summary) or list(fit = NULL, reason).
nl_dose_fit <- function(x, y, model, conf = 0.95) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  nd <- length(unique(x))
  if (nd < NL_MIN_DOSES[[model]]) return(list(fit = NULL, reason = "too_few", n = length(y), n_doses = nd))
  d <- data.frame(x = x, y = y)
  if (model == "4pl") {
    starts <- nl_order_starts(f_4pl, x, y, start_4pl(x, y))
    fit <- if (length(starts)) nl_fit(y ~ f_4pl(x, c, d, lb, le), d, starts)
  } else {
    starts <- nl_order_starts(f_monod, x, y, start_monod(x, y))
    fit <- if (length(starts)) nl_fit(y ~ f_monod(x, mu, lk), d, starts)
  }
  if (is.null(fit)) return(list(fit = NULL, reason = "no_fit", n = length(y), n_doses = nd))
  cf <- stats::coef(fit); se <- sqrt(diag(stats::vcov(fit)))
  q <- stats::qt(1 - (1 - conf) / 2, stats::df.residual(fit))
  wald <- function(p) c(cf[[p]] - q * se[[p]], cf[[p]] + q * se[[p]])
  if (model == "4pl") {
    ci_le <- nl_ci(fit, "le", conf)
    params <- data.frame(
      Term = c("ec50", "top", "bottom", "hill"),
      Estimate = c(exp(cf[["le"]]), cf[["d"]], cf[["c"]], exp(cf[["lb"]])),
      SE = c(exp(cf[["le"]]) * se[["le"]], se[["d"]], se[["c"]], exp(cf[["lb"]]) * se[["lb"]]),
      CI_low = c(exp(ci_le[1]), wald("d")[1], wald("c")[1], exp(wald("lb")[1])),
      CI_high = c(exp(ci_le[2]), wald("d")[2], wald("c")[2], exp(wald("lb")[2])),
      CI_method = c(attr(ci_le, "method"), "wald", "wald", "wald"),
      stringsAsFactors = FALSE)
  } else {
    ci_lk <- nl_ci(fit, "lk", conf)
    ci_mu <- nl_ci(fit, "mu", conf)
    params <- data.frame(
      Term = c("mumax", "ks"),
      Estimate = c(cf[["mu"]], exp(cf[["lk"]])),
      SE = c(se[["mu"]], exp(cf[["lk"]]) * se[["lk"]]),
      CI_low = c(ci_mu[1], exp(ci_lk[1])), CI_high = c(ci_mu[2], exp(ci_lk[2])),
      CI_method = c(attr(ci_mu, "method"), attr(ci_lk, "method")),
      stringsAsFactors = FALSE)
  }
  list(fit = fit, params = params, n = length(y), n_doses = nd,
       rss = stats::deviance(fit), df = stats::df.residual(fit),
       sigma = summary(fit)$sigma, lof_p = nl_lack_of_fit(fit, x, y),
       r2 = 1 - stats::deviance(fit) / sum((y - mean(y))^2),
       x_range = range(x[x > 0]))
}

## ---------------------------------------------------------------------------
## Two conditions fitted together
## ---------------------------------------------------------------------------

#' The questions asked of each pair of conditions: the EC50 of a 4PL (as a
#' ratio), and the mu_max (difference) and Ks (ratio) of Monod.
NL_QUESTIONS <- list("4pl" = "ec50", monod = c("mumax", "ks"))

#' The parameter of the question on its fitting scale, and whether the
#' comparison is a ratio (exp of a difference of logs).
nl_question_parm <- function(q) switch(q, ec50 = "le", mumax = "mu", ks = "lk")
nl_question_ratio <- function(q) q %in% c("ec50", "ks")

#' Two conditions fitted together: every parameter of its own except the one
#' of the question, written as that of a plus delta for b. The F test of
#' delta = 0 (nested models, extra sum of squares) and the profile interval of
#' delta invert the same statistic.
#'
#' @param fa,fb the fits of each condition alone (nl_dose_fit()).
#' @return list(full, p, F, df, est) or NULL when the joint fits fail.
nl_pair_fit <- function(xa, ya, xb, yb, fa, fb, model, question) {
  d <- data.frame(x = c(xa, xb), y = c(ya, yb),
                  k = rep(1:2, c(length(xa), length(xb))))
  d$I <- as.numeric(d$k == 2)
  ca <- stats::coef(fa$fit); cb <- stats::coef(fb$fit)
  parm <- nl_question_parm(question)
  others <- setdiff(names(ca), parm)
  st_other <- lapply(stats::setNames(others, others), function(p) c(ca[[p]], cb[[p]]))
  if (model == "4pl") {
    f1 <- y ~ f_4pl(x, c[k], d[k], lb[k], le + delta * I)
    f0 <- y ~ f_4pl(x, c[k], d[k], lb[k], le)
  } else if (question == "mumax") {
    f1 <- y ~ f_monod(x, mu + delta * I, lk[k])
    f0 <- y ~ f_monod(x, mu, lk[k])
  } else {
    f1 <- y ~ f_monod(x, mu[k], lk + delta * I)
    f0 <- y ~ f_monod(x, mu[k], lk)
  }
  s1 <- c(st_other, stats::setNames(list(ca[[parm]], cb[[parm]] - ca[[parm]]), c(parm, "delta")))
  s0a <- c(st_other, stats::setNames(list(ca[[parm]]), parm))
  s0b <- c(st_other, stats::setNames(list(cb[[parm]]), parm))
  s0m <- c(st_other, stats::setNames(list((ca[[parm]] + cb[[parm]]) / 2), parm))
  full <- nl_fit(f1, d, list(s1), tries = 1L)
  null <- nl_fit(f0, d, list(s0m, s0a, s0b), tries = 3L)
  if (is.null(full) || is.null(null)) return(NULL)
  rss1 <- stats::deviance(full); rss0 <- max(stats::deviance(null), rss1)
  df1 <- stats::df.residual(full)
  Fv <- (rss0 - rss1) / (rss1 / df1)
  list(full = full, F = Fv, df = df1, p = stats::pf(Fv, 1, df1, lower.tail = FALSE),
       est = stats::coef(full)[["delta"]])
}

## ---------------------------------------------------------------------------
## Every response: dose–response
## ---------------------------------------------------------------------------

#' The curve of every response against the dose, in each condition (the
#' levels of `condition`, or one curve without it), and the comparison of
#' the parameter of interest between conditions.
#'
#' @param data one row per unit.
#' @param dose the factor whose levels are the doses (dose_values()).
#' @param condition an optional second factor whose conditions are compared.
#' @param model "4pl" or "monod".
#' @return list(kind = "nl_dose", params, fits, contrasts, lines, ...).
nonlinear_dose_analysis <- function(data, responses, dose, condition = NULL,
                                    model = "4pl", alpha = 0.05, roles = NULL,
                                    adjust = c(confirmatory = "holm", exploratory = "BH"),
                                    reference = NULL) {
  vals <- dose_values(data[[dose]])
  x <- unname(vals[trimws(as.character(data[[dose]]))])
  cond <- if (!is.null(condition) && nzchar(condition) && condition %in% names(data)) {
    as.character(data[[condition]])
  } else rep("", nrow(data))
  lv <- if (any(nzchar(cond))) levels(droplevels(as_ordered_factor(cond[nzchar(cond)]))) else ""
  if (length(lv) > 1) {
    ref <- if (!is.null(reference) && reference %in% lv) reference else default_reference(lv)$level
    lv <- c(ref, setdiff(lv, ref))
  } else ref <- lv[1]
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  conf <- 1 - alpha
  params <- list(); fits <- list(); lines <- list(); store <- list()
  for (r in responses) {
    y <- as_numeric_response(data[[r]])
    for (cl in lv) {
      i <- cond == cl & is.finite(x) & is.finite(y)
      f <- nl_dose_fit(x[i], y[i], model, conf)
      store[[r]][[cl]] <- list(fit = f, x = x[i], y = y[i])
      fits[[length(fits) + 1]] <- data.frame(
        Parameter = r, Condition = cl, Status = if (is.null(f$fit)) f$reason else "ok",
        n = f$n, n_doses = f$n_doses, df = f$df %||% NA_real_, Sigma = f$sigma %||% NA_real_,
        R2 = f$r2 %||% NA_real_, LOF_p = f$lof_p %||% NA_real_,
        Dose_min = f$x_range[1] %||% NA_real_, Dose_max = f$x_range[2] %||% NA_real_,
        Family = unname(role_of[r]), stringsAsFactors = FALSE)
      if (is.null(f$fit)) next
      params[[length(params) + 1]] <- cbind(Parameter = r, Condition = cl, f$params,
                                            Conf_level = conf, stringsAsFactors = FALSE)
      xs <- sort(unique(x[i]))
      grid <- if (model == "4pl" && any(xs > 0)) {
        lo <- min(xs[xs > 0]); hi <- max(xs)
        c(if (any(xs == 0)) 0, exp(seq(log(lo), log(hi), length.out = 80)))
      } else seq(min(xs), max(xs), length.out = 80)
      lines[[length(lines) + 1]] <- data.frame(
        Parameter = r, Condition = cl, x = grid,
        y = stats::predict(f$fit, newdata = data.frame(x = grid)), stringsAsFactors = FALSE)
    }
  }
  ## the conditions compared, question by question
  ct <- NULL
  if (length(lv) > 1) {
    pairs <- utils::combn(lv, 2)
    rows <- list(); joint <- list()
    for (r in responses) for (q in NL_QUESTIONS[[model]]) for (j in seq_len(ncol(pairs))) {
      a <- pairs[1, j]; b <- pairs[2, j]
      sa <- store[[r]][[a]]; sb <- store[[r]][[b]]
      pf_ <- if (!is.null(sa$fit$fit) && !is.null(sb$fit$fit)) {
        nl_pair_fit(sa$x, sa$y, sb$x, sb$y, sa$fit, sb$fit, model, q)
      }
      key <- paste(r, q, a, b, sep = "\u001f")
      joint[[key]] <- pf_
      rows[[length(rows) + 1]] <- data.frame(
        Parameter = r, Question = q, Contrast = paste(b, if (nl_question_ratio(q)) "/" else "−", a),
        Group_a = a, Group_b = b, Ratio = nl_question_ratio(q),
        Status = if (is.null(pf_)) "no_fit" else "ok",
        Estimate = if (is.null(pf_)) NA_real_ else if (nl_question_ratio(q)) exp(pf_$est) else pf_$est,
        F = pf_$F %||% NA_real_, df = pf_$df %||% NA_real_, P_value = pf_$p %||% NA_real_,
        Family = unname(role_of[r]), Key = key, stringsAsFactors = FALSE)
    }
    ct <- do.call(rbind, rows)
    ct$P_adj <- NA_real_; ct$P_adjust_method <- NA_character_; ct$m <- NA_integer_
    ct$Conf_level <- NA_real_; ct$CI_type <- NA_character_; ct$CI_method <- NA_character_
    ct$CI_low <- ct$CI_high <- NA_real_
    for (q in unique(ct$Question)) {
      iq <- which(ct$Question == q)
      adj <- adjust_by_family(ct$P_value[iq], ct$Family[iq], adjust)
      ct$P_adj[iq] <- adj$p_adj; ct$P_adjust_method[iq] <- adj$method; ct$m[iq] <- adj$m
      for (fam in unique(ct$Family[iq])) {
        i <- iq[ct$Family[iq] == fam & !is.na(ct$P_value[iq])]
        if (!length(i)) next
        lvl <- family_ci_level(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                               sum(ct$P_adj[i] < alpha))
        for (k in i) {
          ci <- nl_ci(joint[[ct$Key[k]]]$full, "delta", lvl$conf)
          if (ct$Ratio[k]) ci <- structure(exp(ci), method = attr(ci, "method"))
          ct$CI_low[k] <- ci[1]; ct$CI_high[k] <- ci[2]
          ct$CI_method[k] <- attr(ci, "method")
          ct$Conf_level[k] <- lvl$conf; ct$CI_type[k] <- lvl$type
        }
      }
    }
    ct$Key <- NULL
    rownames(ct) <- NULL
  }
  bind <- function(z) { z <- do.call(rbind, z); if (!is.null(z)) rownames(z) <- NULL; z }
  list(kind = "nl_dose", model = model, responses = responses, group = dose,
       condition = if (length(lv) > 1 || nzchar(lv[1])) condition, conditions = lv,
       reference = ref, values = vals, x = x, alpha = alpha, roles = role_of,
       params = bind(params), fits = bind(fits), contrasts = ct, lines = bind(lines))
}

## ---------------------------------------------------------------------------
## Every response: Gompertz curves of several units per condition
## ---------------------------------------------------------------------------

#' The modified Gompertz of one unit.
#' @return c(P, Rm, lambda, rss, n) or NULL when it does not converge.
gompertz_unit_fit <- function(t, y) {
  ok <- is.finite(t) & is.finite(y)
  t <- t[ok]; y <- y[ok]
  if (length(unique(t)) < NL_MIN_POINTS) return(NULL)
  starts <- nl_order_starts(function(t, lp, lr, lam) f_gompertz(t, lp, lr, lam), t, y,
                            start_gompertz(t, y))
  if (!length(starts)) return(NULL)
  fit <- nl_fit(y ~ f_gompertz(t, lp, lr, lam), data.frame(t = t, y = y), starts)
  if (is.null(fit)) return(NULL)
  cf <- stats::coef(fit)
  c(P = exp(cf[["lp"]]), Rm = exp(cf[["lr"]]), lambda = cf[["lam"]],
    rss = stats::deviance(fit), n = length(y))
}

#' The parameters of the Gompertz, as they are named in the tables.
GOMPERTZ_TERMS <- c("P", "Rm", "lambda")

#' A unit «does not produce» when its final value is below this percentage of
#' the mean final value of the group that produces most (Numora 1.2.1, NB-6);
#' adjustable in step 4 (options$gz_zero_pct), 0 to switch the rule off.
GZ_ZERO_PCT_DEFAULT <- 5

#' The percentage of options$gz_zero_pct, or the default when it is missing or
#' not a number between 0 and 100.
gz_zero_pct_of <- function(x) {
  x <- suppressWarnings(as.numeric(x %||% GZ_ZERO_PCT_DEFAULT))
  if (length(x) != 1 || !is.finite(x) || x < 0 || x >= 100) GZ_ZERO_PCT_DEFAULT else x
}

#' The final value of every unit (at its last sampling with a value), the
#' threshold of «does not produce» and the units below it.
#'
#' @param d curves_long(): g, u, t, y.
#' @param pct the percentage of the mean final value of the group that
#'   produces most.
#' @return list(final = named vector by unit, group = named vector by unit,
#'   top_group, top_mean, threshold (NA when the rule does not apply),
#'   zero = the units that do not produce).
gz_no_production <- function(d, pct = GZ_ZERO_PCT_DEFAULT) {
  ok <- is.finite(d$t) & is.finite(d$y)
  x <- d[ok, , drop = FALSE]
  units <- split(x, x$u, drop = TRUE)
  final <- vapply(units, function(z) z$y[which.max(z$t)], numeric(1))
  grp <- vapply(units, function(z) as.character(z$g[1]), character(1))
  means <- tapply(final, grp, mean)
  top <- if (length(means)) max(means) else NA_real_
  top_group <- if (length(means)) names(means)[which.max(means)] else NA_character_
  thr <- if (is.finite(top) && top > 0 && pct > 0) pct / 100 * top else NA_real_
  zero <- if (is.finite(thr)) names(final)[final < thr] else character(0)
  list(final = final, group = grp, top_group = top_group, top_mean = top,
       threshold = thr, zero = zero)
}

#' The values of one Gompertz parameter in one group that enter the
#' comparison: the units with a curve and, for P, the units that do not
#' produce as P = 0 (NB-6). Rm and lambda do not exist without a curve.
gz_values <- function(u, term, group) {
  x <- u[u$Group == group, , drop = FALSE]
  v <- x[[term]][x$Status == "ok"]
  if (identical(term, "P")) v <- c(v, rep(0, sum(x$Status == "no_production")))
  v
}

#' Several units per condition followed over time, each fitted with the
#' modified Gompertz; P, Rm and lambda compared between conditions with
#' Welch on the values of the units.
#'
#' @param time curves_time(): the time of every row.
#' @param zero_pct a unit whose final value is below this percentage of the
#'   mean final value of the group that produces most «does not produce»
#'   (gz_no_production(), NB-6): it enters the comparison of P with P = 0 and
#'   is left out of those of Rm and lambda. 0 switches the rule off.
#' @return list(kind = "gompertz", units, desc, contrasts, points, lines,
#'   zero (the threshold of every response), ...).
gompertz_analysis <- function(data, responses, group, id_col, time, alpha = 0.05,
                              roles = NULL,
                              adjust = c(confirmatory = "holm", exploratory = "BH"),
                              comparisons = "all", reference = NULL,
                              zero_pct = GZ_ZERO_PCT_DEFAULT) {
  zero_pct <- gz_zero_pct_of(zero_pct)
  des <- cat_design(data[[group]], reference, comparisons)
  lv <- des$levels
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  units <- list(); points <- list(); lines <- list(); desc <- list(); rows <- list()
  zero <- list()
  for (r in responses) {
    d <- curves_long(data, r, group, id_col, time$t, lv)
    if (is.null(d)) next
    points[[r]] <- data.frame(Parameter = r, Group = as.character(d$g),
                              Unit = as.character(d$u), t = d$t, y = d$y,
                              stringsAsFactors = FALSE)
    # The units that do not produce (Numora 1.2.1, NB-6): a bottle inhibited
    # by the toxicant has no curve to fit, and is not a unit missing at
    # random either. Leaving it out moved P, Rm and lambda of its group
    # towards the units that did produce (with one bottle of three inhibited,
    # P = 296 instead of 196, and «no difference»); Numora 1.2.0 did not test
    # those comparisons. Now a unit whose final value is below zero_pct % of
    # the mean of the group that produces most has produced nothing: P = 0.
    # Rm and lambda do not exist without a curve, so it is left out of them,
    # and the cards, the warnings and the methods say so.
    np <- gz_no_production(d, zero_pct)
    zero[[r]] <- data.frame(Parameter = r, Percent = zero_pct, Top_group = np$top_group,
                            Top_mean = np$top_mean, Threshold = np$threshold,
                            n_zero = length(np$zero), stringsAsFactors = FALSE)
    uv <- do.call(rbind, lapply(split(d, d$u, drop = TRUE), function(x) {
      u_id <- as.character(x$u[1])
      none <- u_id %in% np$zero
      f <- if (none) NULL else gompertz_unit_fit(x$t, x$y)
      data.frame(Parameter = r, Group = as.character(x$g[1]), Unit = u_id,
                 n_points = nrow(x), Final = unname(np$final[u_id]),
                 Status = if (none) "no_production" else if (is.null(f)) {
                   if (length(unique(x$t)) < NL_MIN_POINTS) "too_few" else "no_fit"
                 } else "ok",
                 P = if (none) 0 else f[["P"]] %||% NA_real_, Rm = f[["Rm"]] %||% NA_real_,
                 lambda = f[["lambda"]] %||% NA_real_, stringsAsFactors = FALSE)
    }))
    rownames(uv) <- NULL
    units[[r]] <- uv
    fitted <- uv[uv$Status == "ok", , drop = FALSE]
    desc[[r]] <- do.call(rbind, lapply(lv, function(l) {
      do.call(rbind, lapply(GOMPERTZ_TERMS, function(tm) {
        v <- gz_values(uv, tm, l)
        data.frame(Parameter = r, Group = l, Term = tm, n = length(v),
                   n_units = sum(uv$Group == l),
                   n_zero = sum(uv$Group == l & uv$Status == "no_production"),
                   Mean = if (length(v)) mean(v) else NA_real_,
                   SD = if (length(v) > 1) stats::sd(v) else NA_real_,
                   stringsAsFactors = FALSE)
      }))
    }))
    tr_ <- range(d$t)
    grid <- seq(tr_[1], tr_[2], length.out = 80)
    lines[[r]] <- do.call(rbind, lapply(lv, function(l) {
      x <- fitted[fitted$Group == l, , drop = FALSE]
      # the mean P of the condition counts the units that do not produce
      # (P = 0); Rm and lambda, only those with a curve
      P <- mean(gz_values(uv, "P", l))
      if (!nrow(x)) {
        if (!length(gz_values(uv, "P", l))) return(NULL)
        return(data.frame(Parameter = r, Group = l, t = grid, y = 0, stringsAsFactors = FALSE))
      }
      R <- mean(x$Rm); la <- mean(x$lambda)
      data.frame(Parameter = r, Group = l, t = grid,
                 y = f_gompertz(grid, log(P), log(R), la), stringsAsFactors = FALSE)
    }))
    # A unit that did produce but has no curve (nls did not converge) is
    # still not missing at random: the comparisons with its group are not
    # tested, and the warning says why and what to compare instead.
    lost <- unique(uv$Group[uv$Status == "no_fit"])
    for (tm in GOMPERTZ_TERMS) for (j in seq_len(nrow(des$pairs))) {
      a <- des$pairs$a[j]; b <- des$pairs$b[j]
      va <- gz_values(uv, tm, a); vb <- gz_values(uv, tm, b)
      blocked <- any(c(a, b) %in% lost)
      nv <- if (blocked) rep(NA_real_, 4) else paired_naive(va, vb, 1 - alpha)
      rows[[length(rows) + 1]] <- data.frame(
        Parameter = r, Question = tm, Contrast = paste(b, "−", a),
        Group_a = a, Group_b = b, n_a = length(va), n_b = length(vb),
        # the units that do not produce: in P as 0, out of Rm and lambda
        n_zero_a = sum(uv$Group == a & uv$Status == "no_production"),
        n_zero_b = sum(uv$Group == b & uv$Status == "no_production"),
        Status = if (blocked) "units_lost" else "ok",
        Estimate = nv[1], P_value = nv[4], CI_low = nv[2], CI_high = nv[3],
        Family = unname(role_of[r]), stringsAsFactors = FALSE)
    }
  }
  bind <- function(z) { z <- do.call(rbind, z); if (!is.null(z)) rownames(z) <- NULL; z }
  ct <- bind(rows)
  if (!is.null(ct)) {
    # P, Rm and lambda corrected together (Numora 2.0.0): up to 1.2.1 each
    # parameter was its own family, and with no difference at all one of the
    # three came out significant in 8 to 14 % of the trials
    # (tanda2a/sim_nonlinear.R). Now the family of a response holds the three
    # parameters of every pair of all its responses, and its correction (Holm
    # in the confirmatory families, BH in the exploratory one) covers them all
    # at once (Developer/Numora/tests/simulation/gompertz/).
    adj <- adjust_by_family(ct$P_value, ct$Family, adjust)
    ct$P_adj <- adj$p_adj; ct$P_adjust_method <- adj$method; ct$m <- adj$m
    ct$Conf_level <- 1 - alpha; ct$CI_type <- NA_character_
    for (fam in unique(ct$Family)) {
      i <- which(ct$Family == fam & !is.na(ct$P_value))
      if (!length(i)) next
      lvl <- family_ci_level(alpha, ct$P_adjust_method[i[1]], ct$m[i[1]],
                             sum(ct$P_adj[i] < alpha))
      for (k in i) {
        u <- units[[ct$Parameter[k]]]
        nv <- paired_naive(gz_values(u, ct$Question[k], ct$Group_a[k]),
                           gz_values(u, ct$Question[k], ct$Group_b[k]), lvl$conf)
        ct$CI_low[k] <- nv[2]; ct$CI_high[k] <- nv[3]
        ct$Conf_level[k] <- lvl$conf; ct$CI_type[k] <- lvl$type
      }
    }
  }
  list(kind = "gompertz", responses = responses, group = group, id_col = id_col,
       time_col = time$col, time_kind = time$kind, levels = lv,
       reference = des$reference, comparisons = comparisons, alpha = alpha,
       roles = role_of, units = bind(units), desc = bind(desc), contrasts = ct,
       points = bind(points), lines = bind(lines), zero_pct = zero_pct,
       zero = bind(zero))
}

## ---------------------------------------------------------------------------
## What travels with the results
## ---------------------------------------------------------------------------

#' Fits that did not converge, too few doses or samplings, a curve that does
#' not describe the dose means, an EC50 outside the doses tried, intervals
#' that do not close and units without a Gompertz curve.
nonlinear_issues <- function(nx) {
  if (is.null(nx)) return(list())
  out <- list()
  if (identical(nx$kind, "gompertz")) {
    u <- nx$units
    bad <- u[u$Status %in% c("no_fit", "too_few"), , drop = FALSE]
    if (nrow(bad)) {
      out <- c(out, list(issue("warning", "val_gz_no_fit", n = nrow(bad),
                               ids = paste(utils::head(unique(bad$Unit), 5), collapse = ", "),
                               min = NL_MIN_POINTS)))
    }
    # the units that do not produce: P = 0, out of Rm and lambda (NB-6)
    z <- nx$zero
    for (r in unique(u$Parameter[u$Status %in% "no_production"])) {
      zr <- z[z$Parameter == r, , drop = FALSE]
      ids <- u$Unit[u$Parameter == r & u$Status == "no_production"]
      out <- c(out, list(issue("warning", "val_gz_no_production",
                               var = r, n = length(ids),
                               ids = paste(utils::head(ids, 5), collapse = ", "),
                               pct = zr$Percent, group = zr$Top_group,
                               thr = signif(zr$Threshold, 3))))
    }
    # comparisons not tested: a group lost units without a curve (NB-6)
    ct <- nx$contrasts
    if (!is.null(ct) && any(ct$Status %in% "units_lost")) {
      lost <- unique(u$Group[u$Status == "no_fit"])
      out <- c(out, list(issue("warning", "val_gz_units_lost",
                               groups = paste(lost, collapse = ", "))))
    }
    neg <- u[u$Status == "ok" & u$lambda < 0, , drop = FALSE]
    if (nrow(neg)) {
      out <- c(out, list(issue("info", "val_gz_negative_lag", n = nrow(neg))))
    }
    # (Rm: only the units with a curve; P also counts those that do not produce)
    few <- nx$desc[nx$desc$Term == "Rm" & nx$desc$n < 2, , drop = FALSE]
    if (nrow(few)) {
      out <- c(out, list(issue("warning", "val_gz_few_units",
                               groups = paste(unique(few$Group), collapse = ", "))))
    }
    if (identical(nx$time_kind, "order")) {
      out <- c(out, list(issue("info", "val_curves_order", col = nx$time_col)))
    }
    return(out)
  }
  f <- nx$fits
  for (i in seq_len(nrow(f))) {
    x <- f[i, ]
    lab <- if (nzchar(x$Condition)) paste0(x$Parameter, " (", x$Condition, ")") else x$Parameter
    if (identical(x$Status, "too_few")) {
      out <- c(out, list(issue("warning", "val_nl_too_few", var = lab,
                               n = NL_MIN_DOSES[[nx$model]])))
    } else if (identical(x$Status, "no_fit")) {
      out <- c(out, list(issue("warning", "val_nl_no_fit", var = lab)))
    } else if (isTRUE(x$LOF_p < 0.05)) {
      out <- c(out, list(issue("warning", "val_nl_lof", var = lab,
                               p = format(signif(x$LOF_p, 2)))))
    }
  }
  p <- nx$params
  if (!is.null(p)) {
    ec <- p[p$Term == "ec50", , drop = FALSE]
    fx <- merge(ec, f[, c("Parameter", "Condition", "Dose_min", "Dose_max")])
    off <- fx[fx$Estimate < fx$Dose_min | fx$Estimate > fx$Dose_max, , drop = FALSE]
    for (i in seq_len(nrow(off))) {
      lab <- if (nzchar(off$Condition[i])) paste0(off$Parameter[i], " (", off$Condition[i], ")") else off$Parameter[i]
      out <- c(out, list(issue("warning", "val_nl_ec50_outside", var = lab)))
    }
    open <- p[!is.finite(p$CI_low) | !is.finite(p$CI_high), , drop = FALSE]
    if (nrow(open)) {
      out <- c(out, list(issue("info", "val_nl_ci_open",
                               vars = paste(unique(open$Parameter), collapse = ", "))))
    }
  }
  ct <- nx$contrasts
  if (!is.null(ct) && any(ct$Status == "no_fit")) {
    out <- c(out, list(issue("warning", "val_nl_pair_no_fit",
                             pairs = paste(unique(ct$Contrast[ct$Status == "no_fit"]), collapse = "; "))))
  }
  out
}

## ---------------------------------------------------------------------------
## Sources (references.R). DOIs checked against Crossref on 02-10-2026.
## ---------------------------------------------------------------------------
register_refs(
  ritz2015 = list(apa = "Ritz, C., Baty, F., Streibig, J. C., & Gerhard, D. (2015). Dose-response analysis using R. PLOS ONE, 10(12), e0146021.",
                  doi = "10.1371/journal.pone.0146021"),
  bates1988 = list(apa = "Bates, D. M., & Watts, D. G. (1988). Nonlinear regression analysis and its applications. Wiley.",
                   doi = "10.1002/9780470316757", kind = "book"),
  zwietering1990 = list(apa = "Zwietering, M. H., Jongenburger, I., Rombouts, F. M., & van 't Riet, K. (1990). Modeling of the bacterial growth curve. Applied and Environmental Microbiology, 56(6), 1875–1881.",
                        doi = "10.1128/aem.56.6.1875-1881.1990"),
  monod1949 = list(apa = "Monod, J. (1949). The growth of bacterial cultures. Annual Review of Microbiology, 3, 371–394.",
                   doi = "10.1146/annurev.mi.03.100149.002103")
)
