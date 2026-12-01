## ---------------------------------------------------------------------------
## stats_regression.R -- multiple linear regression. Tanda 2b, to-do
## N19. (UTF-8)
##
## Several continuous predictors (the inoculum, the initial load, the
## temperature as a number) and, if the analyst wants, the factors of the
## design as categorical predictors, in one additive least-squares model:
##
##     y ~ x1 + x2 + ... + factor + factor2
##
## What it reports, response by response:
##
##  * each COEFFICIENT with its interval: the change of the response per unit
##    of the predictor with the others held fixed; optionally STANDARDIZED (in
##    standard deviations of the response per standard deviation of the
##    predictor; per category for a factor, in SD of the response);
##  * the test of each TERM, classical type II F (car::Anova, as in
##    stats_twoway.R and stats_ancova.R), adjusted across the terms of the
##    family -- confirmatory families with Holm, the exploratory one with BH --
##    and the interval of each coefficient at the level that goes with that
##    adjustment (family_ci_level());
##  * R², adjusted R² and the overall F;
##  * COLLINEARITY: the variance inflation factor of each term (car::vif; for a
##    factor of several levels, GVIF^(1/(2 df)) squared, comparable with the
##    VIF of one coefficient, Fox & Monette, 1992), with a warning above 5 and
##    a stronger one above 10 (O'Brien, 2007, on why these are rules of thumb);
##  * RESIDUALS AND INFLUENCE: normality of the studentized residuals, the
##    score test of non-constant variance (car::ncvTest, Cook & Weisberg,
##    1983), Cook's distance (Cook, 1977) with the units above 4/n, and the
##    leverage above 2p/n.
##
## Calibration: Developer/Numora/tests/simulation/tanda2b/sim_regression.R
## (type I error of a null coefficient and coverage of the intervals with
## independent and with correlated predictors).
## ---------------------------------------------------------------------------

#' Fewest residual degrees of freedom that make a regression worth reporting
#' without a warning.
REG_MIN_DF <- 5L
#' Variance inflation above which collinearity is warned about, and the level
#' at which the warning becomes strong.
VIF_WARN <- 5
VIF_STRONG <- 10

#' The variance inflation of each term, comparable with the VIF of one
#' coefficient: VIF itself, or GVIF^(1/(2 df)) squared for a term of several
#' columns. NA with fewer than two terms.
regression_vif <- function(fit) {
  labs <- attr(stats::terms(fit), "term.labels")
  out <- stats::setNames(rep(NA_real_, length(labs)), labs)
  if (length(labs) < 2) return(out)
  v <- tryCatch(suppressWarnings(car::vif(fit)), error = function(e) NULL)
  if (is.null(v)) return(out)
  if (is.matrix(v)) {
    out[rownames(v)] <- v[, ncol(v)]^2
  } else {
    out[names(v)] <- v
  }
  out
}

#' The regression of one response.
#'
#' @param d data frame: y, the numeric predictors (columns `xs`) and the
#'   factors (columns `fs`), complete cases only.
regression_one <- function(d, xs, fs) {
  rhs <- paste(c(xs, fs), collapse = " + ")
  fit <- tryCatch(stats::lm(stats::as.formula(paste("y ~", rhs)), d),
                  error = function(e) NULL)
  if (is.null(fit) || fit$df.residual < 1) return(list(status = "no_df", n = nrow(d)))
  if (anyNA(stats::coef(fit))) return(list(status = "aliased", n = nrow(d)))
  av <- tryCatch(car::Anova(fit, type = "II"), error = function(e) NULL)
  if (is.null(av)) return(list(status = "no_fit", n = nrow(d)))
  df_res <- fit$df.residual
  terms <- setdiff(rownames(av), "Residuals")
  pe <- lapply(terms, function(t) partial_eta2_ci(av[t, "F value"], av[t, "Df"], df_res, stats::nobs(fit), 0.95))
  vif <- regression_vif(fit)
  tab <- data.frame(Term = terms, Term_key = terms, Df = av[terms, "Df"],
                    Df_res = df_res, F_value = av[terms, "F value"],
                    P_value = av[terms, "Pr(>F)"],
                    Partial_eta2 = vapply(pe, `[[`, numeric(1), "estimate"),
                    VIF = unname(vif[terms]), row.names = NULL,
                    stringsAsFactors = FALSE)

  ## the coefficients, with the term each belongs to
  sm <- summary(fit)
  cf <- sm$coefficients
  assign <- attr(stats::model.matrix(fit), "assign")
  labs <- attr(stats::terms(fit), "term.labels")
  term_of <- c("(Intercept)", labs)[assign + 1]
  level <- vapply(seq_along(term_of), function(i) {
    t <- term_of[i]
    if (t %in% fs) sub(paste0("^", t), "", rownames(cf)[i]) else ""
  }, character(1))
  sd_y <- stats::sd(d$y)
  scale_of <- vapply(term_of, function(t) {
    if (t %in% xs) stats::sd(d[[t]]) / sd_y else if (t %in% fs) 1 / sd_y else NA_real_
  }, numeric(1))
  coefs <- data.frame(Term = term_of, Level = level, Estimate = cf[, 1],
                      SE = cf[, 2], t = cf[, 3], df = df_res, P_value = cf[, 4],
                      Std_scale = unname(scale_of), row.names = NULL,
                      stringsAsFactors = FALSE)
  fs_ <- sm$fstatistic
  model <- data.frame(Status = "ok", N = nrow(d), Params = length(stats::coef(fit)),
                      Df_res = df_res, R2 = sm$r.squared, R2_adj = sm$adj.r.squared,
                      F_value = unname(fs_[1]), Df1 = unname(fs_[2]), Df2 = unname(fs_[3]),
                      P_value = stats::pf(fs_[1], fs_[2], fs_[3], lower.tail = FALSE),
                      Sigma = sm$sigma, stringsAsFactors = FALSE)
  list(status = "ok", fit = fit, data = d, terms = tab, coefs = coefs,
       model = model, diag = t2b_diagnostics(fit, NULL), n = nrow(d))
}

#' Multiple regression of every response.
#'
#' @param predictors numeric columns; factors categorical columns (the
#'   factors of the design, when the analyst includes them).
#' @param standardize whether the tables lead with the standardized
#'   coefficients (they are always computed).
#' @return list(kind = "regression", ...).
regression_analysis <- function(data, responses, predictors, factors = character(0),
                                alpha = 0.05, roles = NULL,
                                adjust = c(confirmatory = "holm", exploratory = "BH"),
                                standardize = FALSE) {
  responses <- unique(responses)
  factors <- setdiff(factors[nzchar(factors)], predictors)
  role_of <- t2b_roles(responses, roles)
  xs <- paste0("x", seq_along(predictors))
  fs <- if (length(factors)) paste0("f", seq_along(factors)) else character(0)
  names_of <- stats::setNames(c(predictors, factors), c(xs, fs))

  res <- lapply(responses, function(r) {
    d <- data.frame(y = as_numeric_response(data[[r]]))
    for (i in seq_along(xs)) d[[xs[i]]] <- as_numeric_response(data[[predictors[i]]])
    for (i in seq_along(fs)) d[[fs[i]]] <- as_ordered_factor(data[[factors[i]]])
    d$.row <- seq_len(nrow(data))
    d <- d[stats::complete.cases(d), , drop = FALSE]
    rownames(d) <- d$.row
    for (f in fs) d[[f]] <- droplevels(d[[f]])
    fs_ok <- fs[vapply(fs, function(f) nlevels(d[[f]]) >= 2, logical(1))]
    if (nrow(d) < 3) return(list(status = "too_few", n = nrow(d)))
    regression_one(d, xs, fs_ok)
  })
  names(res) <- responses

  bind <- function(field) {
    x <- do.call(rbind, lapply(responses, function(r) {
      o <- res[[r]][[field]]
      if (is.null(o) || !nrow(o)) return(NULL)
      cbind(data.frame(Parameter = r, Family = unname(role_of[r]),
                       stringsAsFactors = FALSE), o)
    }))
    if (!is.null(x)) rownames(x) <- NULL
    x
  }
  terms <- bind("terms")
  if (!is.null(terms)) {
    # every term is one hypothesis of the family of its response
    adj <- adjust_by_family(terms$P_value, terms$Family, adjust)
    terms$P_adj <- adj$p_adj; terms$P_adjust_method <- adj$method; terms$m <- adj$m
    terms$Term <- unname(names_of[terms$Term])
  }
  coefs <- bind("coefs")
  if (!is.null(coefs)) {
    coefs$Conf_level <- 1 - alpha; coefs$CI_type <- NA_character_
    coefs$P_adj <- NA_real_; coefs$P_adjust_method <- "none"
    for (fam in unique(coefs$Family)) {
      tf <- terms[terms$Family == fam, , drop = FALSE]
      if (!nrow(tf)) next
      lvl <- family_ci_level(alpha, tf$P_adjust_method[1], tf$m[1], sum(tf$P_adj < alpha))
      i <- which(coefs$Family == fam & coefs$Term != "(Intercept)")
      coefs$Conf_level[i] <- lvl$conf; coefs$CI_type[i] <- lvl$type
      # the term's adjusted p, for the coefficients of a one-column term
      key <- paste(tf$Parameter, tf$Term_key)
      hit <- match(paste(coefs$Parameter[i], coefs$Term[i]), key)
      one <- !is.na(hit) & tf$Df[hit] == 1
      coefs$P_adj[i[one]] <- tf$P_adj[hit[one]]
      coefs$P_adjust_method[i] <- tf$P_adjust_method[1]
    }
    q <- stats::qt(1 - (1 - coefs$Conf_level) / 2, coefs$df)
    coefs$CI_low <- coefs$Estimate - q * coefs$SE
    coefs$CI_high <- coefs$Estimate + q * coefs$SE
    coefs$Std_estimate <- coefs$Estimate * coefs$Std_scale
    coefs$Std_low <- coefs$CI_low * coefs$Std_scale
    coefs$Std_high <- coefs$CI_high * coefs$Std_scale
    coefs$Term <- ifelse(coefs$Term %in% names(names_of), unname(names_of[coefs$Term]),
                         coefs$Term)
  }
  if (!is.null(terms)) terms$Term_key <- unname(names_of[terms$Term_key])
  model <- do.call(rbind, lapply(responses, function(r) {
    o <- res[[r]]
    m <- o$model %||% data.frame(Status = o$status, N = o$n %||% NA_integer_,
                                 Params = NA_real_, Df_res = NA_real_, R2 = NA_real_,
                                 R2_adj = NA_real_, F_value = NA_real_, Df1 = NA_real_,
                                 Df2 = NA_real_, P_value = NA_real_, Sigma = NA_real_)
    data.frame(Parameter = r, Family = unname(role_of[r]), m, stringsAsFactors = FALSE)
  }))
  list(kind = "regression", responses = responses, predictors = predictors,
       factors = factors, names_of = names_of, alpha = alpha, roles = role_of,
       standardize = isTRUE(standardize), results = res, model = model,
       terms = terms, coefs = coefs, diag = bind("diag"))
}

## ---------------------------------------------------------------------------
## Sources (references.R cites them when a regression ran).
## ---------------------------------------------------------------------------
register_refs(
  fox1992 = list(apa = "Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. Journal of the American Statistical Association, 87(417), 178–183.",
                 doi = "10.1080/01621459.1992.10475190"),
  obrien2007 = list(apa = "O'Brien, R. M. (2007). A caution regarding rules of thumb for variance inflation factors. Quality & Quantity, 41(5), 673–690.",
                    doi = "10.1007/s11135-006-9018-6"),
  cook1983 = list(apa = "Cook, R. D., & Weisberg, S. (1983). Diagnostics for heteroscedasticity in regression. Biometrika, 70(1), 1–10.",
                  doi = "10.1093/biomet/70.1.1")
)
