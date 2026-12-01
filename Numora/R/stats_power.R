## ---------------------------------------------------------------------------
## stats_power.R -- power and sample size before the experiment (Numora
## tanda 3, to-do N22). (UTF-8)
##
## A planning tool, separate from the analysis of data: given the effect that
## matters, the alpha and the power wanted, how many units per group; and the
## power curve over n. It is NOT the "minimum detectable difference" of the
## results (stats_control.R, mde_planning()), which reads the variability of
## an experiment already done.
##
## Exact (noncentral distributions, package stats):
##   t2       two independent groups, equal SDs        stats::power.t.test
##   paired   paired t (dz = mean / SD of the changes) stats::power.t.test
##   anova    one-way ANOVA, k groups, Cohen's f       stats::power.anova.test
##   prop     two proportions                          stats::power.prop.test
## By simulation (seeded, Arnold et al., 2011), with the test the app runs:
##   welch    two groups with different SDs and sizes  Welch's t
##   yuen     two groups, 20 % trimmed means           Yuen's test (yuen_test())
##            normal or heavy-tailed (t, 3 df) data
##   twoway   a x b balanced, a main effect or the     classical F
##            interaction of size Cohen's f
## The simulated power carries its Monte Carlo standard error. The search for
## n uses the same random numbers at every n (common random numbers), so the
## power curve is smooth and the n found is reproducible with the seed.
##
## Effect sizes (Cohen, 1988): d = difference / SD; f = SD of the group means
## (population form, divided by k) / SD within. "From a previous experiment"
## takes the means and SDs of a response of the current results; such an
## estimate is optimistic (Lakens, 2022) and the tool says so.
## ---------------------------------------------------------------------------

#' Designs of the planning tool, the exact ones first.
POWER_DESIGNS <- c("t2", "paired", "anova", "prop", "welch", "yuen", "twoway")
POWER_EXACT <- c("t2", "paired", "anova", "prop")

#' Largest n per group the search goes to.
POWER_N_MAX <- 2000L

#' Power of one design at n units per group (exact or simulated).
#'
#' @param design one of POWER_DESIGNS.
#' @param n units per group (per cell in "twoway", pairs in "paired"; in
#'   "welch" the size of the first group, the second is round(n * ratio)).
#' @param p list of parameters: d (t2, paired, yuen: difference / SD), f
#'   (anova, twoway), k (anova), p1, p2 (prop), delta, sd1, sd2, ratio
#'   (welch), dist ("normal" or "t3", yuen), a, b, effect ("A", "B", "AB",
#'   twoway).
#' @param nsim,seed simulation.
#' @return c(power, mcse) (mcse = 0 when exact).
power_at <- function(design, n, p, alpha = 0.05, nsim = 2000L, seed = 1234L) {
  n <- as.numeric(n)
  exact <- function(x) c(power = unname(x), mcse = 0)
  switch(design,
    t2 = exact(stats::power.t.test(n = n, delta = p$d, sd = 1, sig.level = alpha,
                                   type = "two.sample")$power),
    paired = exact(stats::power.t.test(n = n, delta = p$d, sd = 1, sig.level = alpha,
                                       type = "one.sample")$power),
    anova = exact(stats::power.anova.test(groups = p$k, n = n,
                                          between.var = p$f^2 * p$k / (p$k - 1),
                                          within.var = 1, sig.level = alpha)$power),
    prop = exact(stats::power.prop.test(n = n, p1 = p$p1, p2 = p$p2,
                                        sig.level = alpha)$power),
    welch = power_sim_welch(n, p, alpha, nsim, seed),
    yuen = power_sim_yuen(n, p, alpha, nsim, seed),
    twoway = power_sim_twoway(n, p, alpha, nsim, seed),
    stop("unknown design: ", design))
}

sim_result <- function(rej) {
  pw <- mean(rej, na.rm = TRUE)
  c(power = pw, mcse = sqrt(pw * (1 - pw) / sum(!is.na(rej))))
}

#' Welch's t, simulated: n units in the first group and round(n * ratio) in
#' the second, normal data, SDs sd1 and sd2, difference delta.
power_sim_welch <- function(n, p, alpha, nsim, seed) {
  n1 <- n; n2 <- max(2, round(n * (p$ratio %||% 1)))
  if (n1 < 2) return(c(power = NA_real_, mcse = NA_real_))
  rej <- with_seed(seed, {
    x <- matrix(stats::rnorm(nsim * n1, 0, p$sd1), nsim)
    y <- matrix(stats::rnorm(nsim * n2, p$delta, p$sd2), nsim)
    v1 <- rowSums((x - rowMeans(x))^2) / (n1 - 1) / n1
    v2 <- rowSums((y - rowMeans(y))^2) / (n2 - 1) / n2
    t <- (rowMeans(y) - rowMeans(x)) / sqrt(v1 + v2)
    df <- (v1 + v2)^2 / (v1^2 / (n1 - 1) + v2^2 / (n2 - 1))
    2 * stats::pt(-abs(t), df) < alpha
  })
  sim_result(rej)
}

#' Yuen's test on 20 % trimmed means, simulated with the test the app runs
#' (yuen_test()); the data are normal or t with 3 df, scaled to SD 1, and the
#' second group is shifted by d.
power_sim_yuen <- function(n, p, alpha, nsim, seed) {
  if (n < 4) return(c(power = NA_real_, mcse = NA_real_))
  draw <- if (identical(p$dist, "t3")) function(m) stats::rt(m, 3) / sqrt(3) else stats::rnorm
  rej <- with_seed(seed, {
    x <- matrix(draw(nsim * n), nsim)
    y <- matrix(draw(nsim * n), nsim) + p$d
    vapply(seq_len(nsim), function(i) {
      isTRUE(yuen_test(x[i, ], y[i, ], tr = TRIM_DEFAULT)$p.value < alpha)
    }, logical(1))
  })
  sim_result(rej)
}

#' Cell means of an a x b design whose effect of interest has Cohen's f (SD
#' within = 1): a main effect (A or B) or a pure interaction.
twoway_cell_means <- function(a, b, f, effect = "A") {
  ctr <- function(k) { z <- seq_len(k) - (k + 1) / 2; z / sqrt(mean(z^2)) }
  M <- switch(effect,
    A = matrix(ctr(a), a, b),
    B = matrix(ctr(b), a, b, byrow = TRUE),
    AB = { m <- outer(ctr(a), ctr(b)); m / sqrt(mean(m^2)) })
  f * M
}

#' The classical F of a balanced a x b design, simulated (the effect of
#' interest only; with one unit per cell there is no error term).
power_sim_twoway <- function(n, p, alpha, nsim, seed) {
  a <- p$a; b <- p$b
  if (n < 2) return(c(power = NA_real_, mcse = NA_real_))
  M <- twoway_cell_means(a, b, p$f, p$effect)
  ab <- a * b
  rej <- with_seed(seed, {
    y <- array(stats::rnorm(nsim * ab * n), c(nsim, ab, n)) +
      array(rep(as.vector(M), each = nsim), c(nsim, ab, n))
    cm <- rowMeans(y, dims = 2)                         # nsim x ab (A fastest)
    ssw <- rowSums((y - array(cm, c(nsim, ab, n)))^2)
    dfw <- ab * (n - 1)
    gm <- rowMeans(cm)
    cmat <- array(cm, c(nsim, a, b))                    # [sim, level of A, level of B]
    ma <- apply(cmat, c(1, 2), mean); mb <- apply(cmat, c(1, 3), mean)
    ss <- switch(p$effect,
      A = n * b * rowSums((ma - gm)^2),
      B = n * a * rowSums((mb - gm)^2),
      AB = n * rowSums((cmat - array(ma, c(nsim, a, b)) -
                        aperm(array(mb, c(nsim, b, a)), c(1, 3, 2)) + gm)^2))
    df1 <- switch(p$effect, A = a - 1, B = b - 1, AB = (a - 1) * (b - 1))
    Fs <- (ss / df1) / (ssw / dfw)
    stats::pf(Fs, df1, dfw, lower.tail = FALSE) < alpha
  })
  sim_result(rej)
}

#' Units per group for a target power.
#'
#' The exact designs solve for n with stats; n is rounded up. The simulated
#' ones start from the n of the nearest exact design, double it until the
#' power is reached and then bisect, with the same random numbers at every n.
#'
#' @return list(design, n, power (at that n), mcse, exact, alpha, target,
#'   curve = data.frame(n, power, mcse), params, nsim, seed, n_total) or
#'   list(error = key) when the target cannot be reached.
power_plan <- function(design, p, alpha = 0.05, power = 0.8, nsim = 2000L,
                       seed = 1234L, curve_points = 12L) {
  stopifnot(design %in% POWER_DESIGNS)
  if (!is.finite(alpha) || alpha <= 0 || alpha >= 1 || !is.finite(power) ||
      power <= alpha || power >= 1) return(list(error = "pw_err_alpha"))
  bad_effect <- switch(design,
    t2 = , paired = , yuen = !is.finite(p$d) || p$d == 0,
    anova = !is.finite(p$f) || p$f <= 0 || !is.finite(p$k) || p$k < 2,
    twoway = !is.finite(p$f) || p$f <= 0 || p$a < 2 || p$b < 2,
    prop = !is.finite(p$p1) || !is.finite(p$p2) || p$p1 == p$p2 ||
      min(p$p1, p$p2) <= 0 || max(p$p1, p$p2) >= 1,
    welch = !is.finite(p$delta) || p$delta == 0 || !is.finite(p$sd1) ||
      !is.finite(p$sd2) || p$sd1 <= 0 || p$sd2 <= 0 || !is.finite(p$ratio %||% 1) ||
      (p$ratio %||% 1) <= 0)
  if (isTRUE(bad_effect)) return(list(error = "pw_err_effect"))
  if (design %in% c("t2", "paired", "yuen")) p$d <- abs(p$d)
  pw <- function(n) power_at(design, n, p, alpha, nsim, seed)

  n_min <- switch(design, yuen = 4L, paired = 2L, 2L)
  if (design %in% POWER_EXACT) {
    n <- tryCatch(switch(design,
      t2 = stats::power.t.test(delta = p$d, sd = 1, sig.level = alpha, power = power,
                               type = "two.sample")$n,
      paired = stats::power.t.test(delta = p$d, sd = 1, sig.level = alpha, power = power,
                                   type = "one.sample")$n,
      anova = stats::power.anova.test(groups = p$k, between.var = p$f^2 * p$k / (p$k - 1),
                                      within.var = 1, sig.level = alpha, power = power)$n,
      prop = stats::power.prop.test(p1 = p$p1, p2 = p$p2, sig.level = alpha,
                                    power = power)$n), error = function(e) NA_real_)
    if (!is.finite(n) || n > POWER_N_MAX) return(list(error = "pw_err_too_large"))
    n <- max(n_min, ceiling(n - 1e-8))
  } else {
    # a start near the answer: the exact design that resembles this one
    guess <- switch(design,
      welch = stats::power.t.test(delta = p$delta, sd = sqrt((p$sd1^2 + p$sd2^2) / 2),
                                  sig.level = alpha, power = power)$n,
      yuen = stats::power.t.test(delta = p$d, sd = 1, sig.level = alpha, power = power)$n,
      twoway = {
        df1 <- switch(p$effect, A = p$a - 1, B = p$b - 1, AB = (p$a - 1) * (p$b - 1))
        stats::power.anova.test(groups = df1 + 1, between.var = p$f^2 * (df1 + 1) / df1,
                                within.var = 1, sig.level = alpha, power = power)$n *
          (df1 + 1) / (p$a * p$b)
      })
    lo <- n_min; hi <- max(n_min, ceiling(guess))
    while (pw(hi)[["power"]] < power) {
      lo <- hi; hi <- hi * 2
      if (hi > POWER_N_MAX) return(list(error = "pw_err_too_large"))
    }
    if (pw(lo)[["power"]] >= power) hi <- lo
    while (hi - lo > 1) {
      mid <- floor((lo + hi) / 2)
      if (pw(mid)[["power"]] >= power) hi <- mid else lo <- mid
    }
    n <- hi
    # A second, independent stream (seed + 1) confirms the answer: n is kept
    # only when the mean of both estimates reaches the target. One seed alone
    # can be lucky by two Monte Carlo errors, and the common random numbers
    # carry that luck to every n (tanda 3 simulation: Welch planned with seed
    # 1234 reached 0.784 instead of 0.80 with new data).
    pw2 <- function(n) power_at(design, n, p, alpha, nsim, seed + 1L)
    both <- function(n) {
      a <- pw(n); b <- pw2(n)
      c(power = (a[["power"]] + b[["power"]]) / 2,
        mcse = sqrt(a[["mcse"]]^2 + b[["mcse"]]^2) / 2)
    }
    at <- both(n)
    while (at[["power"]] < power) {
      n <- n + 1L
      if (n > POWER_N_MAX) return(list(error = "pw_err_too_large"))
      at <- both(n)
    }
  }
  n <- as.integer(n)
  if (design %in% POWER_EXACT) at <- pw(n)
  ns <- unique(round(seq(n_min, max(n_min + 2, ceiling(n * 1.6)),
                         length.out = curve_points)))
  ns <- sort(unique(c(ns, n)))
  cv <- do.call(rbind, lapply(ns, function(k) {
    x <- power_at(design, k, p, alpha, max(500L, nsim %/% 2), seed)
    data.frame(n = k, power = x[["power"]], mcse = x[["mcse"]])
  }))
  per_group <- switch(design, welch = c(n, max(2, round(n * (p$ratio %||% 1)))),
                      twoway = rep(n, p$a * p$b), anova = rep(n, p$k),
                      paired = n, rep(n, 2))
  per_group <- as.integer(per_group)
  list(design = design, n = n, n_groups = per_group, n_total = sum(per_group),
       power = at[["power"]], mcse = at[["mcse"]], exact = design %in% POWER_EXACT,
       alpha = alpha, target = power, curve = cv, params = p,
       nsim = if (design %in% POWER_EXACT) 0L else nsim, seed = seed)
}

#' Effect sizes from the current results: the means, SDs and sizes of the
#' groups of one response (oneway descriptives), to fill the tool.
#'
#' @return list(groups, means, sds, ns, d (reference vs the group farthest
#'   from it, pooled SD), f (population form), delta, sd1, sd2, ratio) or NULL.
power_from_results <- function(state, response) {
  ds <- state$oneway$desc
  if (is.null(ds) || !nrow(ds)) return(NULL)
  x <- ds[ds$Parameter == response & is.finite(ds$Mean) & is.finite(ds$SD), , drop = FALSE]
  if (nrow(x) < 2) return(NULL)
  ref <- state$oneway$reference %||% x$Group[1]
  i0 <- if (ref %in% x$Group) which(x$Group == ref) else 1L
  i1 <- setdiff(seq_len(nrow(x)), i0)
  i1 <- i1[which.max(abs(x$Mean[i1] - x$Mean[i0]))]
  sp <- sqrt(sum((x$n - 1) * x$SD^2) / sum(x$n - 1))
  if (!is.finite(sp) || sp <= 0) return(NULL)
  f <- sqrt(mean((x$Mean - mean(x$Mean))^2)) / sp
  list(groups = x$Group, means = x$Mean, sds = x$SD, ns = x$n,
       ref = x$Group[i0], other = x$Group[i1],
       d = (x$Mean[i1] - x$Mean[i0]) / sp, f = f, k = nrow(x),
       delta = x$Mean[i1] - x$Mean[i0], sd1 = x$SD[i0], sd2 = x$SD[i1],
       ratio = x$n[i1] / x$n[i0])
}
