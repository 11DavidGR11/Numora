## ---------------------------------------------------------------------------
## stats_block.R -- treatments set up in blocks. (UTF-8)
##
## Numora 2.8.0, phase B of Developer/Numora/PLAN_AMPLIACION.md. A BMP test
## repeated with three inocula, or bottles set up in two batches: the
## inoculum or the batch moves every value of its units at once. Ignored, that
## shift is added to the error and hides differences; taken as a second
## factor, it asks a question nobody had. A block is taken out of the error:
## the treatments are compared within blocks, and the comparison gains the
## precision the blocks were set up for.
##
## This file holds the checks of the block, the model of each response and
## the family of results read by the cards, the tables and the report. The
## method was chosen by simulation (Developer/Numora/tests/simulation/fase_b/)
## and revised for one unit per cell (Developer/Numora/tests/simulation/na8/).
## ---------------------------------------------------------------------------

#' Checks of a block column against the design.
#'
#'   error    the block is the factor, the second factor or the unit
#'            identifier; or every block holds a single treatment (block and
#'            treatment confounded: nothing can be compared within a block)
#'   warning  a block holding one treatment only (it adds nothing); a
#'            treatment missing from some block (incomplete blocks)
#'   info     a block column with a single level (ignored)
#'
#' @return list of issues.
validate_block <- function(df, group, block, factor2 = NULL, id_col = NULL) {
  if (is.null(block) || !nzchar(block %||% "")) return(list())
  if (!block %in% names(df)) {
    return(list(issue("error", "val_missing_columns", cols = block)))
  }
  if (identical(block, group)) return(list(issue("error", "val_block_same_factor")))
  if (!is.null(factor2) && nzchar(factor2 %||% "")) {
    return(list(issue("error", "val_block_with_factor2", block = block, f2 = factor2)))
  }
  if (identical(block, id_col)) return(list(issue("error", "val_block_is_unit", block = block)))
  b <- as.character(df[[block]]); g <- as.character(df[[group]])
  ok <- !is.na(b) & nzchar(b) & !is.na(g) & nzchar(g)
  b <- b[ok]; g <- g[ok]
  if (length(unique(b)) < 2) return(list(issue("info", "val_block_one_level", block = block)))
  per_block <- tapply(g, b, function(x) length(unique(x)))
  if (all(per_block < 2)) {
    return(list(issue("error", "val_block_confounded", block = block, group = group)))
  }
  out <- list()
  lonely <- names(per_block)[per_block < 2]
  if (length(lonely)) {
    out <- c(out, list(issue("warning", "val_block_single_treatment", block = block,
                             levels = paste(lonely, collapse = ", "))))
  }
  tab <- table(g, b)
  if (any(tab[, setdiff(colnames(tab), lonely), drop = FALSE] == 0)) {
    out <- c(out, list(issue("warning", "val_block_incomplete", block = block, group = group)))
  }
  out
}

## ---------------------------------------------------------------------------
## The model of one response
## ---------------------------------------------------------------------------

#' The additive model y ~ treatment + block, with heteroscedasticity-
#' consistent standard errors HC2 and, for each contrast, the Bell-McCaffrey
#' degrees of freedom (Bell & McCaffrey, 2002; Imbens & Kolesár, 2016;
#' stats_lm_robust.R).
#'
#' Phase B (fase_b_out.txt) had chosen HC3 with the residual degrees of
#' freedom: type I error at most 0.042 and familywise error of the three pairs
#' with Holm at most 0.038, where the classical additive model reached 0.078
#' with an unequal treatment and a GLS with one variance per treatment 0.15.
#' But with one unit per cell HC3 was very conservative (familywise error
#' 0.01-0.02) and lost half the power (NA-8, audit of 04-10-2026).
#' Developer/Numora/tests/simulation/na8/ (na8_sim_out.txt; 2 to 6 blocks, 1
#' to 3 units per cell, the scenarios of phase B) chose HC2 with
#' Bell-McCaffrey: familywise error at most 0.050 with one unit per cell
#' (0.056 and 0.052 with two and three) and, with one unit per cell and an
#' effect of 1 SD, a power of 0.088 instead of 0.036 with 4 blocks and 0.18
#' instead of 0.072 with 6. HC2 with the residual df reached 0.079.
#'
#' @return list(fit, p = the pieces of lmr_fit(), V = HC2 covariance, df =
#'   residual df) or NULL when the model has no residual degrees of freedom
#'   or a unit with leverage 1.
block_fit <- function(y, g, b) {
  d <- data.frame(y = y, g = g, b = b)
  m <- tryCatch(stats::lm(y ~ g + b, d), error = function(e) NULL)
  if (is.null(m) || m$df.residual < 1 || anyNA(stats::coef(m))) return(NULL)
  p <- lmr_fit(stats::model.matrix(m), d$y)
  if (is.null(p)) return(NULL)
  list(fit = m, p = p, V = lmr_vcov(p, "HC2"), df = m$df.residual)
}

#' Estimate, HC2 standard error and Bell-McCaffrey degrees of freedom of
#' every requested contrast of treatments.
#'
#' @param pairs data frame (a, b) of treatment levels: the contrast is b - a.
block_contrasts <- function(bf, levels, pairs) {
  cf <- stats::coef(bf$fit)
  out <- lapply(seq_len(nrow(pairs)), function(j) {
    L <- stats::setNames(numeric(length(cf)), names(cf))
    ia <- match(pairs$a[j], levels); ib <- match(pairs$b[j], levels)
    if (ib > 1) L[paste0("g", levels[ib])] <- 1
    if (ia > 1) L[paste0("g", levels[ia])] <- L[paste0("g", levels[ia])] - 1
    c(est = sum(L * cf), se = sqrt(drop(t(L) %*% bf$V %*% L)),
      df = lmr_bm_df(bf$p, L))
  })
  as.data.frame(do.call(rbind, out))
}

#' Does the effect of the treatment change from block to block? The F test of
#' the interaction treatment x block, possible only with replicates inside
#' the cells. Information, never the analysis.
block_interaction <- function(y, g, b) {
  d <- data.frame(y = y, g = g, b = b)
  if (min(table(d$g, d$b)) < 2) return(NA_real_)
  m0 <- stats::lm(y ~ g + b, d); m1 <- stats::lm(y ~ g * b, d)
  if (m1$df.residual < 1) return(NA_real_)
  stats::anova(m0, m1)[["Pr(>F)"]][2]
}

## ---------------------------------------------------------------------------
## Every response
## ---------------------------------------------------------------------------

#' Treatments compared within blocks, response by response.
#'
#' @param data the analysed units (one row per unit).
#' @param responses,group,block the columns.
#' @param comparisons "all" (every pair) or "control" (each treatment against
#'   the reference).
#' @param reference the reference level (the control), or NULL.
#' @return list(kind = "block", desc, contrasts, model, ...).
block_analysis <- function(data, responses, group, block, alpha = 0.05,
                           roles = NULL,
                           adjust = c(confirmatory = "holm", exploratory = "BH"),
                           comparisons = "all", reference = NULL) {
  g_all <- as_ordered_factor(data[[group]])
  lv <- levels(droplevels(g_all))
  b_all <- factor(as.character(data[[block]]))
  role_of <- stats::setNames(rep("primary", length(responses)), responses)
  if (length(roles)) {
    hit <- intersect(names(roles), responses)
    role_of[hit] <- roles[hit]
  }
  ref <- if (!is.null(reference) && reference %in% lv) reference else lv[1]
  pairs <- if (identical(comparisons, "control")) {
    data.frame(a = ref, b = setdiff(lv, ref), stringsAsFactors = FALSE)
  } else {
    cb <- utils::combn(seq_along(lv), 2)
    data.frame(a = lv[cb[1, ]], b = lv[cb[2, ]], stringsAsFactors = FALSE)
  }
  desc <- list(); contrasts <- list(); model <- list()
  for (r in responses) {
    y <- as_numeric_response(data[[r]])
    ok <- !is.na(y) & !is.na(g_all) & !is.na(b_all)
    yy <- y[ok]; gg <- droplevels(factor(as.character(g_all[ok]), levels = lv))
    bb <- droplevels(b_all[ok])
    desc[[r]] <- do.call(rbind, lapply(levels(gg), function(l) {
      i <- gg == l
      data.frame(Parameter = r, Group = l, n = sum(i), Mean = mean(yy[i]),
                 SD = if (sum(i) > 1) stats::sd(yy[i]) else NA_real_,
                 Blocks = length(unique(bb[i])), stringsAsFactors = FALSE)
    }))
    bf <- if (nlevels(bb) >= 2 && nlevels(gg) >= 2) block_fit(yy, gg, bb)
    # what a comparison ignoring the block (Welch) would say
    naive <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(j) {
      a <- yy[gg == pairs$a[j]]; z <- yy[gg == pairs$b[j]]
      if (length(a) < 2 || length(z) < 2) return(rep(NA_real_, 4))
      va <- stats::var(a) / length(a); vz <- stats::var(z) / length(z)
      se <- sqrt(va + vz)
      dfw <- (va + vz)^2 / (va^2 / (length(a) - 1) + vz^2 / (length(z) - 1))
      q <- stats::qt(1 - alpha / 2, dfw); e <- mean(z) - mean(a)
      c(e, e - q * se, e + q * se, 2 * stats::pt(-abs(e / se), dfw))
    }))
    est <- se <- dfc <- rep(NA_real_, nrow(pairs)); df <- NA_real_
    usable <- pairs$a %in% levels(gg) & pairs$b %in% levels(gg)
    if (!is.null(bf) && any(usable)) {
      cc <- block_contrasts(bf, levels(gg), pairs[usable, , drop = FALSE])
      est[usable] <- cc$est; se[usable] <- cc$se; dfc[usable] <- cc$df; df <- bf$df
    }
    mean_a <- desc[[r]]$Mean[match(pairs$a, desc[[r]]$Group)]
    contrasts[[r]] <- data.frame(
      Parameter = r, Contrast = paste(pairs$b, "−", pairs$a),
      Group_a = pairs$a, Group_b = pairs$b, Estimate = est, SE = se, df = dfc,
      Pct = 100 * est / abs(mean_a),
      P_value = ifelse(is.na(est), NA_real_, 2 * stats::pt(-abs(est / se), dfc)),
      Naive_est = naive[, 1], Naive_low = naive[, 2], Naive_high = naive[, 3],
      Naive_p = naive[, 4], Family = unname(role_of[r]), stringsAsFactors = FALSE)
    block_coef <- if (!is.null(bf)) {
      cf <- stats::coef(bf$fit); cf[startsWith(names(cf), "b")]
    }
    model[[r]] <- data.frame(
      Parameter = r, Status = if (is.null(bf)) "no_fit" else "ok",
      Family = unname(role_of[r]), N = length(yy), k = nlevels(gg),
      Blocks = nlevels(bb), Min_cell = min(table(gg, bb)), df = df,
      Block_sd = if (!is.null(bf)) stats::sd(c(0, block_coef)) else NA_real_,
      Resid_sd = if (!is.null(bf)) stats::sigma(bf$fit) else NA_real_,
      P_interaction = block_interaction(yy, gg, bb), stringsAsFactors = FALSE)
  }
  ct <- do.call(rbind, contrasts)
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
  rownames(ct) <- NULL
  list(kind = "block", responses = responses, group = group, block = block,
       levels = lv, reference = if (identical(comparisons, "control")) ref,
       comparisons = comparisons, alpha = alpha, roles = role_of,
       desc = do.call(rbind, desc), contrasts = ct, model = do.call(rbind, model))
}

#' What travels with the results of a blocked analysis: one unit per cell
#' (conservative, little power), no model, and a treatment effect that
#' changes between blocks.
block_issues <- function(bx) {
  if (is.null(bx)) return(list())
  out <- list()
  for (r in bx$responses) {
    m <- bx$model[bx$model$Parameter == r, , drop = FALSE]
    if (identical(m$Status, "no_fit")) {
      out <- c(out, list(issue("warning", "val_block_no_fit", var = r)))
    } else if (isTRUE(m$Min_cell < 2)) {
      out <- c(out, list(issue("info", "val_block_one_per_cell", var = r)))
    }
    if (isTRUE(m$P_interaction < 0.05)) {
      out <- c(out, list(issue("warning", "val_block_interaction", var = r,
                               p = format(signif(m$P_interaction, 2)))))
    }
  }
  out
}

## ---------------------------------------------------------------------------
## Sources (references.R), cited by the report when blocks were analysed.
## ---------------------------------------------------------------------------
register_refs(
  mackinnon1985 = list(apa = "MacKinnon, J. G., & White, H. (1985). Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. Journal of Econometrics, 29(3), 305–325.",
                       doi = "10.1016/0304-4076(85)90158-7"),
  long2000 = list(apa = "Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent standard errors in the linear regression model. The American Statistician, 54(3), 217–224.",
                  doi = "10.1080/00031305.2000.10474549")
)
