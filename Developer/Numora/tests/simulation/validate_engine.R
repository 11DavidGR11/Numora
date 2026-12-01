## ---------------------------------------------------------------------------
## validate_engine.R -- simulation study of the statistical engine. (UTF-8)
##
##   Rscript Developer/Numora/tests/simulation/validate_engine.R
##       [--reps=1000] [--cores=24] [--chunk=50] [--label=2.4.0]
##       [--scenario=S01,S24] [--txt=file.txt] [--out=file.csv]
##
## Scenarios with a known truth, analysed with the very functions the
## application runs: analyse_family() for one factor, run_analysis() -- the
## whole pipeline -- for two factors, replicates averaged per unit and
## censored values, and hedges_g_ci() for Hedges' g (no longer shown in the
## tables, kept as a reference). Nothing is reimplemented here.
##
## S01-S20 (Numora 2.0.0, same numbering and same designs): one factor, the
## three estimands (Welch t / Welch ANOVA, Yuen / trimmed ANOVA, Mann-Whitney
## / Kruskal-Wallis), normal, skewed, heavy-tailed and contaminated data,
## equal and unequal variances, 2 to 4 groups. For each estimand: the
## rejection rate (type I error under a true null, power otherwise), with two
## groups the coverage of the 95% interval of the estimate and its bias, with
## more groups the familywise error and the simultaneous coverage of the
## pairwise comparisons (Games-Howell, Yuen + Holm, Mann-Whitney + Holm), and
## the pooled-variance test for reference. S16-S20 (three groups of three
## against a control) add the comparisons with the control: Welch t + Holm,
## Bonferroni intervals of the difference and of the percentage change, TOST
## with a margin of +/-10 % and the exact permutation test.
##
## Added in Numora 2.4.0 (to-do N9):
##   S21-S23  Games-Howell with four groups of different sizes (3/5/8/12,
##            4/6/8/10), equal and unequal SDs, null and with effects.
##   S24-S33  two factors (run_analysis(), two_way_anova()): Welch-James in
##            2x2 and 2x3, balanced and not, equal SDs and one cell with
##            three times the SD, null, a pure crossing and a main effect;
##            all cells of 2 units, where the engine uses the classical F.
##   S34-S38  coverage of the effect sizes of two groups: d_av (Welch),
##            Hedges' g, the AKP robust d (bootstrap, n >= 10) and the
##            probability of superiority (PS), with the Welch and
##            Hodges-Lehmann intervals of the difference.
##   S39-S41  the same effect sizes in the pairwise tables, individual and
##            simultaneous coverage: d_av with the Games-Howell level, AKP
##            and PS at the Bonferroni level of Holm; and the agreement of the
##            d_av interval with the Games-Howell decision.
##   S42-S45  Hodges-Lehmann with ties (integer data): type I error, power,
##            coverage of the interval that inverts the test with ties (open
##            limits honoured) and its agreement with the p-value.
##   S46-S48  technical replicates averaged per unit (run_analysis() with an
##            identifier column): type I error, coverage, N = units, and the
##            rows analysed as units (pseudoreplication) for reference.
##   S49-S51  several primary responses with two groups: the intervals at the
##            level of the corrected p (Holm: Bonferroni; BH: FCR-adjusted).
##   S52-S55  censored values (< LD) with a common limit ranked as a tie below
##            every measured value (run_analysis(), estimand of ranks).
##
## Added with the audit of 16-10-2026 (NA-3):
##   S56      equal means with skewness and spread that grow together: three
##            lognormal groups of 5 with the same mean and log SDs 0.3 / 0.6 /
##            1.0 (CV 31 %, 66 %, 131 %). Welch ANOVA, Games-Howell and the
##            permutation test that the app shows as a check (999, studentized
##            Welch), how often the permutation also rejects when Welch
##            gives a false positive, and how many of those false positives
##            the diagnostic confidence grades «baja» (apply_confidence(); the
##            reason conf_skew_spread, NA-3 decided on 17-10).
##
## Every rate comes with its target and a verdict: within two Monte Carlo
## standard errors of the target, sqrt(t (1 - t) / R) (0.007 for 0.05 and
## R = 1000), or outside it and on which side. A familywise error, an FCR or a
## simultaneous coverage has a one-sided target (<= 0.05, >= 0.95). The
## Bradley flags of the 2.0.0 table (0.025-0.075, 0.925-0.975) are printed too,
## so the two runs can be compared.
##
## Replicates are split in chunks of --chunk and run on a PSOCK cluster
## (parallel::parLapplyLB). Each chunk sets its own seed, 20260929 + 7919 *
## scenario + chunk, so the results do not depend on the number of cores or on
## the order. The version in the heading is APP_VERSION (Numora/R/i18n.R),
## or --label= / the environment variable NUMORA_SIM_LABEL when given.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = FALSE)
arg_value <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
HERE <- if (length(script)) dirname(normalizePath(script, winslash = "/")) else
  normalizePath("Developer/Numora/tests/simulation", winslash = "/")
ROOT <- normalizePath(file.path(HERE, "..", "..", "..", "..", "Numora"),
                      winslash = "/")

R_REPS <- as.integer(arg_value("reps", 1000))
CHUNK  <- as.integer(arg_value("chunk", 50))
CORES  <- suppressWarnings(as.integer(arg_value("cores", NA)))
if (is.na(CORES) || CORES < 1) {
  nc <- suppressWarnings(parallel::detectCores())
  CORES <- if (is.na(nc)) 4L else min(24L, nc)
}
ONLY   <- arg_value("scenario", "")
ALPHA  <- 0.05

source(file.path(ROOT, "R", "deps.R"), encoding = "UTF-8")
load_app_sources(file.path(ROOT, "R"))
LABEL <- arg_value("label", Sys.getenv("NUMORA_SIM_LABEL", APP_VERSION))
TXT <- arg_value("txt", file.path(HERE, "results",
                                  sprintf("validate_engine_%s_%dreps.txt",
                                          LABEL, R_REPS)))
OUT <- arg_value("out", sub("\\.txt$", ".csv", TXT))

## --- the data generators ----------------------------------------------------
gen <- list(
  normal       = function(n) stats::rnorm(n),
  lognormal    = function(n) stats::rlnorm(n, 0, 1),
  t3           = function(n) stats::rt(n, 3),
  contaminated = function(n) {
    stats::rnorm(n, 0, ifelse(stats::runif(n) < 0.1, 5, 1))
  },
  exponential  = function(n) stats::rexp(n)
)

## --- the scenarios ------------------------------------------------------------
#
# One factor (type "oneway"): `base` is added to every value (a response of
# about 10, so that a percentage of the control mean is defined); `control`
# runs the analysis against the first group as well.
sc <- function(id, label, dist, n, sd = 1, shift = 0, base = 0,
               control = FALSE) {
  k <- length(n)
  list(type = "oneway", id = id, label = label, dist = dist, n = n,
       sd = rep_len(sd, k), shift = rep_len(shift, k), base = base,
       control = control)
}
# Two factors: a x b cells (A varies fastest), n and sd per cell, mu the cell
# means.
tw <- function(id, label, a, b, n, sd = 1, mu = 0) {
  m <- a * b
  list(type = "twoway", id = id, label = label, a = a, b = b,
       n = rep_len(n, m), sd = rep_len(sd, m), mu = rep_len(mu, m))
}
# Effect sizes of two groups (normal data).
es2 <- function(id, label, n, sd, delta) {
  list(type = "es2", id = id, label = label, n = n, sd = rep_len(sd, 2),
       delta = delta, boot = min(n) >= BOOT_MIN_N)
}
# Effect sizes in the pairwise tables (normal data).
esk <- function(id, label, n, mu, sd = 1, estimands) {
  k <- length(mu)
  list(type = "esk", id = id, label = label, n = rep_len(n, k), mu = mu,
       sd = rep_len(sd, k), estimands = estimands,
       boot = "trimmed" %in% estimands)
}
# Hodges-Lehmann with ties.
hlt <- function(id, label, dist, n, delta) {
  list(type = "hl", id = id, label = label, dist = dist, n = n, delta = delta)
}
# Technical replicates: m units per group, `reps` replicate counts to draw
# from, unit and replicate SDs.
unt <- function(id, label, k, m, reps, sd_u, sd_e, shift = 0) {
  list(type = "units", id = id, label = label, k = k, m = m, reps = reps,
       sd_u = sd_u, sd_e = sd_e, shift = rep_len(shift, k))
}
# Three responses, two groups.
mlt <- function(id, label, n, delta, role) {
  list(type = "multi", id = id, label = label, n = n, delta = delta,
       role = role)
}
# Censored values below a common limit at quantile q of the null
# distribution (lognormal data).
cns <- function(id, label, n, q, shift = 0) {
  k <- length(n)
  list(type = "cens", id = id, label = label, n = n, q = q,
       shift = rep_len(shift, k))
}
# Lognormal groups with the same mean (10) and different log SDs: skewness
# and spread grow together (NA-3, 16-10).
skv <- function(id, label, n, sdlog) {
  list(type = "skewvar", id = id, label = label, n = n,
       sdlog = rep_len(sdlog, length(n)))
}

#' Equivalence margin of the control scenarios, in percent of the control mean.
SIM_MARGIN <- 10
cross2 <- c(1, -1, -1, 1)   # 2x2 pure crossing: no main effect, interaction 4
SCENARIOS <- list(
  sc("S01", "normal, equal variances, 10 + 10, null",          "normal", c(10, 10)),
  sc("S02", "normal, equal variances, 10 + 10, shift 1",       "normal", c(10, 10), shift = c(0, 1)),
  sc("S03", "normal, SD 1 vs 3, 20 + 20, null",                "normal", c(20, 20), sd = c(1, 3)),
  sc("S04", "normal, small group with large SD (8 vs 24), null", "normal", c(8, 24), sd = c(3, 1)),
  sc("S05", "normal, small group with small SD (8 vs 24), null", "normal", c(8, 24), sd = c(1, 3)),
  sc("S06", "normal, tiny groups 4 + 4, null",                 "normal", c(4, 4)),
  sc("S07", "normal, very small unbalanced 3 + 6, null",       "normal", c(3, 6)),
  sc("S08", "lognormal, 15 + 15, null",                        "lognormal", c(15, 15)),
  sc("S09", "lognormal, 15 + 15, shift 1",                     "lognormal", c(15, 15), shift = c(0, 1)),
  sc("S10", "t (3 df), 20 + 20, null",                         "t3", c(20, 20)),
  sc("S11", "t (3 df), 20 + 20, shift 1",                      "t3", c(20, 20), shift = c(0, 1)),
  sc("S12", "10% contaminated normal, 20 + 20, shift 0.8",     "contaminated", c(20, 20), shift = c(0, 0.8)),
  sc("S13", "normal, k = 3, n 6/12/18 with SD 3/2/1, null",    "normal", c(6, 12, 18), sd = c(3, 2, 1)),
  sc("S14", "normal, k = 3, 15 each, shifts 0/0.5/1",          "normal", c(15, 15, 15), shift = c(0, 0.5, 1)),
  sc("S15", "exponential, k = 4, 10 each, null",               "exponential", c(10, 10, 10, 10)),
  sc("S16", "normal, k = 3, 3 each, mean 10, SD 1, null",      "normal", c(3, 3, 3),
     base = 10, control = TRUE),
  sc("S17", "normal, k = 3, 3 each, means 10/11/12, SD 1",     "normal", c(3, 3, 3),
     shift = c(0, 1, 2), base = 10, control = TRUE),
  sc("S18", "normal, k = 3, 3 each, means 10/11/9 (ratios on the margin), SD 0.5",
     "normal", c(3, 3, 3), sd = 0.5, shift = c(0, 1, -1), base = 10, control = TRUE),
  sc("S19", "normal, k = 3, 3 each, mean 10, SD 1/2/3, null",  "normal", c(3, 3, 3),
     sd = c(1, 2, 3), base = 10, control = TRUE),
  sc("S20", "normal, k = 3, 3 each, mean 10, SD 0.3, null",    "normal", c(3, 3, 3),
     sd = 0.3, base = 10, control = TRUE),
  ## --- 2.4.0 -----------------------------------------------------------------
  sc("S21", "normal, k = 4, n 3/5/8/12, SD 1, null",           "normal", c(3, 5, 8, 12)),
  sc("S22", "normal, k = 4, n 3/5/8/12, SD 2/1.5/1/1, null",   "normal", c(3, 5, 8, 12),
     sd = c(2, 1.5, 1, 1)),
  sc("S23", "normal, k = 4, n 4/6/8/10, shifts 0/0.5/1/1.5",   "normal", c(4, 6, 8, 10),
     shift = c(0, 0.5, 1, 1.5)),
  tw("S24", "2x2, 3 per cell, SD 1, null",                     2, 2, 3),
  tw("S25", "2x2, n 2/3/4/6, SD 1, null",                      2, 2, c(2, 3, 4, 6)),
  tw("S26", "2x2, 3 per cell, one cell SD 3, null",            2, 2, 3, sd = c(1, 1, 1, 3)),
  tw("S27", "2x2, 6 per cell, one cell SD 3, null",            2, 2, 6, sd = c(1, 1, 1, 3)),
  tw("S28", "2x3, 3 per cell, SD 1, null",                     2, 3, 3),
  tw("S29", "2x3, n 3/4/5/3/4/5, one cell SD 3, null",         2, 3, c(3, 4, 5, 3, 4, 5),
     sd = c(1, 1, 1, 1, 1, 3)),
  tw("S30", "2x2, 3 per cell, pure crossing (+/-1)",           2, 2, 3, mu = cross2),
  tw("S31", "2x3, 4 per cell, main effect of A = 1",           2, 3, 4, mu = c(0, 1, 0, 1, 0, 1)),
  tw("S32", "2x2, 2 per cell (classical F), SD 1, null",       2, 2, 2),
  tw("S33", "2x3, 2 per cell (classical F), SD 1, null",       2, 3, 2),
  es2("S34", "2 groups 3 + 3, SD 1, shift 1",                  c(3, 3), 1, 1),
  es2("S35", "2 groups 3 + 3, SD 1, shift 2",                  c(3, 3), 1, 2),
  es2("S36", "2 groups 6 + 3, SD 1 / 2, shift 1",              c(6, 3), c(1, 2), 1),
  es2("S37", "2 groups 10 + 10, SD 1, shift 0.8",              c(10, 10), 1, 0.8),
  es2("S38", "2 groups 12 + 12, SD 1, shift 1.5",              c(12, 12), 1, 1.5),
  esk("S39", "k = 4, 4 each, means 0/1.5/0.75/0.75, SD 1",     4, c(0, 1.5, 0.75, 0.75),
      estimands = c("mean", "rank")),
  esk("S40", "k = 3, 10 each, means 0/1/0.5, SD 1",            10, c(0, 1, 0.5),
      estimands = c("mean", "trimmed", "rank")),
  esk("S41", "k = 4, n 4/6/8/10, means 0/1/0.5/1.5, SD 1/1/2/2", c(4, 6, 8, 10),
      c(0, 1, 0.5, 1.5), sd = c(1, 1, 2, 2), estimands = c("mean", "rank")),
  hlt("S42", "integers 0-4, 11 + 11, null",                    "u04", c(11, 11), 0),
  hlt("S43", "integers 0-4, 11 + 11, shift 1",                 "u04", c(11, 11), 1),
  hlt("S44", "integers 0-2, 10 + 12, null",                    "u02", c(10, 12), 0),
  hlt("S45", "rounded normal (SD 1.2), 12 + 12, shift 1",      "rnorm", c(12, 12), 1),
  unt("S46", "2 groups x 4 units x 3 replicates, SD unit 1 / rep. 1, null", 2, 4, 3, 1, 1),
  unt("S47", "3 groups x 4 units x 2-4 replicates, SD unit 1 / rep. 2, null", 3, 4, 2:4, 1, 2),
  unt("S48", "2 groups x 5 units x 2-4 replicates, SD unit 0.5 / rep. 1, shift 1",
      2, 5, 2:4, 0.5, 1, shift = c(0, 1)),
  mlt("S49", "3 responses, 3 + 3, shifts 0/0/0, primary (Holm)",   3, c(0, 0, 0), "primary"),
  mlt("S50", "3 responses, 5 + 5, shifts 1.5/1/0, primary (Holm)", 5, c(1.5, 1, 0), "primary"),
  mlt("S51", "3 responses, 10 + 10, shifts 1/0.5/0, exploratory (BH)", 10, c(1, 0.5, 0),
      "exploratory"),
  cns("S52", "lognormal, 8 + 8, LD at the 30% quantile, null", c(8, 8), 0.3),
  cns("S53", "lognormal, 8 + 8, LD at the 50% quantile, null", c(8, 8), 0.5),
  cns("S54", "lognormal, 8 + 8, LD at the 30% quantile, log shift 1.2", c(8, 8), 0.3,
      shift = c(0, 1.2)),
  cns("S55", "lognormal, k = 3, 8 each, LD at the 40% quantile, null", c(8, 8, 8), 0.4),
  ## --- audit of 16-10-2026 ---------------------------------------------------
  skv("S56", "lognormal, k = 3, 5 each, same mean, log SD 0.3/0.6/1.0, null",
      c(5, 5, 5), c(0.3, 0.6, 1))
)
# More replicates cost too much only where the bootstrap runs; nothing is
# reduced at 1000 (see the LEEME for the timing).
REPS_OF <- function(s) R_REPS

## --- helpers ------------------------------------------------------------------
covers <- function(lo, hi, v, lo_open = FALSE, hi_open = FALSE) {
  ok <- is.finite(lo) & is.finite(hi)
  ok & (lo < v | (lo == v & !lo_open)) & (v < hi | (v == hi & !hi_open))
}
excludes0 <- function(lo, hi, null = 0) {
  is.finite(lo) & is.finite(hi) & (lo > null | hi < null)
}
# True d_av, Hedges' g (common SD) and probability of superiority for normal
# groups.
true_dav <- function(m1, m2, s1, s2) (m2 - m1) / sqrt((s1^2 + s2^2) / 2)
true_ps  <- function(m1, m2, s1, s2) stats::pnorm((m2 - m1) / sqrt(s1^2 + s2^2))
long_row <- function(s, item, metric, value, R, target = NA_real_, note = "") {
  data.frame(Scenario = s$id, Description = s$label, Item = item,
             Metric = metric, Target = target, Value = value, R = R,
             Note = note, stringsAsFactors = FALSE)
}
rate_row <- function(s, item, x, null, note = "") {
  x <- x[!is.na(x)]
  long_row(s, item, if (null) "typeI" else "power", mean(x), length(x),
           if (null) ALPHA else NA_real_, note)
}
share_row <- function(s, item, metric, x, target, note = "") {
  x <- x[!is.na(x)]
  long_row(s, item, metric, if (length(x)) mean(x) else NA_real_, length(x),
           target, note)
}

## --- one chunk of one scenario, by type ----------------------------------------
chunk_oneway <- function(s, reps) {
  k <- length(s$n)
  lv <- letters[seq_len(k)]
  truth2 <- s$shift[2] - s$shift[1]
  mu <- s$base + s$shift
  true_diff <- mu[-1] - mu[1]
  true_pct <- 100 * (mu[-1] / mu[1] - 1)
  rec <- NULL; ctl <- NULL; ref_p <- numeric(reps)
  for (r in seq_len(reps)) {
    y <- unlist(lapply(seq_len(k), function(i) {
      s$base + s$shift[i] + s$sd[i] * gen[[s$dist]](s$n[i])
    }))
    d <- data.frame(g = factor(rep(lv, s$n), levels = lv), y = y)
    ref_p[r] <- if (k == 2) {
      stats::t.test(y ~ g, data = d, var.equal = TRUE)$p.value
    } else {
      stats::anova(stats::lm(y ~ g, data = d))[1, "Pr(>F)"]
    }
    for (e in ESTIMANDS) {
      fam <- analyse_family(d, "y", "g", estimand = e, alpha = ALPHA, n_perm = 0,
                            pairwise = "always")
      g <- fam$global
      row <- data.frame(estimand = e, test = g$Test, p = g$P_value,
                        est = NA_real_, cover = NA, fwer = NA, simcov = NA,
                        stringsAsFactors = FALSE)
      if (k == 2) {
        row$est <- g$Estimate
        row$cover <- isTRUE(covers(g$CI_low, g$CI_high, truth2,
                                   isTRUE(g$CI_low_open), isTRUE(g$CI_high_open)))
      } else {
        ph <- fam$posthoc
        if (!is.null(ph) && nrow(ph)) {
          true_d <- s$shift[match(ph$Group_2, lv)] - s$shift[match(ph$Group_1, lv)]
          row$fwer <- any(ph$P_adjusted < ALPHA, na.rm = TRUE)
          cv <- ph$CI_low <= true_d & true_d <= ph$CI_high
          row$simcov <- if (anyNA(cv)) NA else all(cv)
        }
      }
      rec <- rbind(rec, row)
    }
    if (isTRUE(s$control)) {
      fc <- analyse_family(d, "y", "g", estimand = "mean", alpha = ALPHA,
                           n_perm = 0, reference = "a", comparisons = "control",
                           tost = TRUE, tost_margin = SIM_MARGIN)
      ct <- fc$control
      ctl <- rbind(ctl, data.frame(
        reject = any(ct$P_adjusted < ALPHA, na.rm = TRUE),
        simcov = all(ct$CI_low <= true_diff & true_diff <= ct$CI_high),
        pct_cov = all(ct$Pct_low <= true_pct & true_pct <= ct$Pct_high),
        pct_err = mean(ct$Pct - true_pct),
        equiv = any(ct$Equivalent %in% TRUE),
        perm_p = permutation_test(d$y, d$g, "mean", n_perm = 999)$p))
    }
  }
  list(rec = rec, ctl = ctl, ref = data.frame(p = ref_p))
}

chunk_twoway <- function(s, reps) {
  cells <- expand.grid(A = paste0("a", seq_len(s$a)), B = paste0("b", seq_len(s$b)),
                       stringsAsFactors = FALSE)
  A <- rep(cells$A, s$n); B <- rep(cells$B, s$n)
  vars <- list(responses = "y", group = "A", factor2 = "B")
  opts <- analysis_options(modules = "twoway")
  out <- NULL
  for (r in seq_len(reps)) {
    d <- data.frame(A = A, B = B,
                    y = stats::rnorm(sum(s$n), rep(s$mu, s$n), rep(s$sd, s$n)),
                    stringsAsFactors = FALSE)
    st <- run_analysis(d, vars, opts)
    t <- st$twoway$table
    t <- t[match(c("main1", "main2", "interaction"), t$Term_key), ]
    out <- rbind(out, data.frame(term = c("A", "B", "AxB"), p = t$P_value,
                                 p_classical = t$P_classical,
                                 test = t$Test_type, stringsAsFactors = FALSE))
  }
  list(rec = out)
}

chunk_es2 <- function(s, reps) {
  lv <- c("a", "b")
  out <- NULL
  for (r in seq_len(reps)) {
    x1 <- stats::rnorm(s$n[1], 0, s$sd[1]); x2 <- stats::rnorm(s$n[2], s$delta, s$sd[2])
    d <- data.frame(g = factor(rep(lv, s$n), levels = lv), y = c(x1, x2))
    gm <- analyse_family(d, "y", "g", estimand = "mean", n_perm = 0)$global
    gr <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)$global
    gt <- if (isTRUE(s$boot)) {
      analyse_family(d, "y", "g", estimand = "trimmed", n_perm = 0)$global
    }
    hg <- hedges_g_ci(x1, x2, 0.95)
    out <- rbind(out, data.frame(
      p_mean = gm$P_value, diff_lo = gm$CI_low, diff_hi = gm$CI_high,
      dav = gm$Effect_size, dav_lo = gm$ES_low, dav_hi = gm$ES_high,
      g = hg$estimate, g_lo = hg$ci[1], g_hi = hg$ci[2],
      p_rank = gr$P_value, hl_lo = gr$CI_low, hl_hi = gr$CI_high,
      hl_lo_open = isTRUE(gr$CI_low_open), hl_hi_open = isTRUE(gr$CI_high_open),
      ps = gr$Effect_size, ps_lo = gr$ES_low, ps_hi = gr$ES_high,
      akp = if (is.null(gt)) NA_real_ else gt$Effect_size,
      akp_lo = if (is.null(gt)) NA_real_ else gt$ES_low,
      akp_hi = if (is.null(gt)) NA_real_ else gt$ES_high))
  }
  list(rec = out)
}

chunk_esk <- function(s, reps) {
  k <- length(s$mu)
  lv <- LETTERS[seq_len(k)]
  out <- NULL
  for (r in seq_len(reps)) {
    y <- stats::rnorm(sum(s$n), rep(s$mu, s$n), rep(s$sd, s$n))
    d <- data.frame(g = factor(rep(lv, s$n), levels = lv), y = y)
    for (e in s$estimands) {
      ph <- analyse_family(d, "y", "g", estimand = e, n_perm = 0)$posthoc
      i1 <- match(ph$Group_1, lv); i2 <- match(ph$Group_2, lv)
      tv <- if (e == "rank") true_ps(s$mu[i1], s$mu[i2], s$sd[i1], s$sd[i2])
            else true_dav(s$mu[i1], s$mu[i2], s$sd[i1], s$sd[i2])
      null <- if (e == "rank") 0.5 else 0
      cv <- covers(ph$ES_low, ph$ES_high, tv)
      sig <- ph$P_adjusted < ALPHA
      out <- rbind(out, data.frame(
        rep = r, estimand = e, pairs = nrow(ph),
        ind = sum(cv), n_ci = sum(is.finite(ph$ES_low) & is.finite(ph$ES_high)),
        sim = if (any(!is.finite(ph$ES_low))) NA else all(cv),
        disagree = sum(excludes0(ph$ES_low, ph$ES_high, null) != sig, na.rm = TRUE),
        stringsAsFactors = FALSE))
    }
  }
  list(rec = out)
}

chunk_hl <- function(s, reps) {
  draw <- function(n) switch(s$dist,
    u04 = sample(0:4, n, TRUE),
    u02 = sample(0:2, n, TRUE),
    rnorm = round(stats::rnorm(n, 0, 1.2)))
  lv <- c("a", "b")
  out <- NULL
  for (r in seq_len(reps)) {
    x1 <- draw(s$n[1]); x2 <- draw(s$n[2]) + s$delta
    d <- data.frame(g = factor(rep(lv, s$n), levels = lv), y = c(x1, x2))
    g <- analyse_family(d, "y", "g", estimand = "rank", n_perm = 0)$global
    has_ci <- is.finite(g$CI_low) && is.finite(g$CI_high)
    out <- rbind(out, data.frame(
      p = g$P_value, has_ci = has_ci,
      cover = has_ci && covers(g$CI_low, g$CI_high, s$delta,
                               isTRUE(g$CI_low_open), isTRUE(g$CI_high_open)),
      # an empty interval (the test rejects every shift) agrees with p < alpha
      disagree = if (has_ci) {
        !covers(g$CI_low, g$CI_high, 0, isTRUE(g$CI_low_open),
                isTRUE(g$CI_high_open)) != (g$P_value < ALPHA)
      } else g$P_value >= ALPHA))
  }
  list(rec = out)
}

chunk_units <- function(s, reps) {
  lv <- letters[seq_len(s$k)]
  vars <- list(responses = "y", group = "g", id_col = "id",
               unit_class = "technical")
  opts <- analysis_options(modules = "desc")
  truth2 <- s$shift[2] - s$shift[1]
  out <- NULL
  for (r in seq_len(reps)) {
    nu <- s$k * s$m
    per <- if (length(s$reps) == 1) rep(s$reps, nu) else
      sample(s$reps, nu, replace = TRUE)
    unit_g <- rep(lv, each = s$m)
    u <- stats::rnorm(nu, s$shift[match(unit_g, lv)], s$sd_u)
    d <- data.frame(g = factor(rep(unit_g, per), levels = lv),
                    id = rep(paste0("u", seq_len(nu)), per),
                    y = rep(u, per) + stats::rnorm(sum(per), 0, s$sd_e),
                    stringsAsFactors = FALSE)
    d <- d[sample.int(nrow(d)), ]   # rows of a unit need not be together
    st <- run_analysis(d, vars, opts)
    g <- st$oneway$global
    naive <- analyse_family(d, "y", "g", n_perm = 0)$global$P_value
    row <- data.frame(p = g$P_value, N_ok = g$N == nu, naive_p = naive,
                      cover = NA, fwer = NA, simcov = NA)
    if (s$k == 2) {
      row$cover <- covers(g$CI_low, g$CI_high, truth2)
    } else {
      ph <- st$oneway$posthoc
      true_d <- s$shift[match(ph$Group_2, lv)] - s$shift[match(ph$Group_1, lv)]
      row$fwer <- any(ph$P_adjusted < ALPHA, na.rm = TRUE)
      row$simcov <- all(covers(ph$CI_low, ph$CI_high, true_d))
    }
    out <- rbind(out, row)
  }
  list(rec = out)
}

chunk_multi <- function(s, reps) {
  resp <- paste0("y", 1:3)
  roles <- stats::setNames(rep(s$role, 3), resp)
  out <- NULL
  for (r in seq_len(reps)) {
    d <- data.frame(g = factor(rep(c("A", "B"), each = s$n)))
    for (j in 1:3) d[[resp[j]]] <- c(stats::rnorm(s$n), stats::rnorm(s$n, s$delta[j]))
    g <- analyse_family(d, resp, "g", n_perm = 0, roles = roles)$global
    g <- g[match(resp, g$Parameter), ]
    sig <- g$P_adj < ALPHA
    cv <- covers(g$CI_low, g$CI_high, s$delta)
    ex <- excludes0(g$CI_low, g$CI_high)
    ex_es <- excludes0(g$ES_low, g$ES_high)
    out <- rbind(out, data.frame(
      fwer = any(sig & s$delta == 0),
      simcov = all(cv),
      # the FCR of Benjamini and Yekutieli: non-covering among the selected
      fcr = if (any(ex)) sum(!cv & ex) / sum(ex) else 0,
      ci_ns = sum(ex & !sig), es_ns = sum(ex_es & !sig),
      sig_in = sum(!ex & sig), conf = min(g$Conf_level)))
  }
  list(rec = out)
}

chunk_cens <- function(s, reps) {
  k <- length(s$n)
  lv <- letters[seq_len(k)]
  ld <- round(exp(stats::qnorm(s$q)), 4)
  vars <- list(responses = "y", group = "g", censored_rank = "y")
  opts <- analysis_options(modules = "desc", estimand = "rank")
  out <- NULL
  for (r in seq_len(reps)) {
    x <- exp(stats::rnorm(sum(s$n), rep(s$shift, s$n)))
    cens <- x < ld
    d <- data.frame(g = factor(rep(lv, s$n), levels = lv),
                    y = ifelse(cens, sprintf("<%.4f", ld), sprintf("%.6f", x)),
                    stringsAsFactors = FALSE)
    p <- if (any(cens)) {
      tryCatch(run_analysis(d, vars, opts)$oneway$global$P_value,
               error = function(e) NA_real_)
    } else {
      analyse_family(transform(d, y = as.numeric(y)), "y", "g",
                     estimand = "rank", n_perm = 0)$global$P_value
    }
    # before 2.4.0: the censored values declared missing
    keep <- !cens
    p_na <- if (all(table(d$g[keep]) >= 2)) {
      dd <- data.frame(g = droplevels(d$g[keep]), y = x[keep])
      if (nlevels(dd$g) == k) {
        analyse_family(dd, "y", "g", estimand = "rank", n_perm = 0)$global$P_value
      } else NA_real_
    } else NA_real_
    out <- rbind(out, data.frame(p = p, p_na = p_na, n_cens = sum(cens)))
  }
  list(rec = out)
}

chunk_skewvar <- function(s, reps) {
  k <- length(s$n)
  lv <- letters[seq_len(k)]
  out <- NULL
  for (r in seq_len(reps)) {
    y <- unlist(lapply(seq_len(k), function(i) {
      10 * stats::rlnorm(s$n[i], -s$sdlog[i]^2 / 2, s$sdlog[i])
    }))
    d <- data.frame(g = factor(rep(lv, s$n), levels = lv), y = y)
    fam <- analyse_family(d, "y", "g", estimand = "mean", alpha = ALPHA,
                          n_perm = 0, pairwise = "always")
    ph <- fam$posthoc
    # the diagnostic confidence, as the app grades it without a sensitivity
    # analysis (NA-3)
    cf <- apply_confidence(fam)$global
    out <- rbind(out, data.frame(
      p = fam$global$P_value,
      fwer = if (is.null(ph) || !nrow(ph)) NA else any(ph$P_adjusted < ALPHA, na.rm = TRUE),
      simcov = if (is.null(ph) || !nrow(ph)) NA else all(ph$CI_low <= 0 & 0 <= ph$CI_high),
      perm_p = permutation_test(d$y, d$g, "mean", n_perm = 999)$p,
      conf_low = identical(cf$Confidence[1], "low"),
      skew_spread = grepl("conf_skew_spread", cf$Confidence_reasons[1], fixed = TRUE)))
  }
  list(rec = out)
}

run_chunk <- function(task) {
  s <- SCENARIOS[[task$i]]
  set.seed(20260929L + 7919L * as.integer(sub("S", "", s$id)) + task$chunk)
  options(numora.bootstrap = isTRUE(s$boot))
  f <- switch(s$type, oneway = chunk_oneway, twoway = chunk_twoway,
              es2 = chunk_es2, esk = chunk_esk, hl = chunk_hl,
              units = chunk_units, multi = chunk_multi, cens = chunk_cens,
              skewvar = chunk_skewvar)
  f(s, task$reps)
}

## --- summaries: wide tables for printing and long rows for the verdicts ----------
summ_oneway <- function(s, x) {
  k <- length(s$n)
  null <- all(s$shift == s$shift[1])
  truth2 <- s$shift[2] - s$shift[1]
  rec <- x$rec
  rows <- lapply(ESTIMANDS, function(e) {
    z <- rec[rec$estimand == e, ]
    data.frame(
      Scenario = s$id, Description = s$label, k = k,
      Truth = if (null) "null" else "effect",
      Estimand = e, Test = names(sort(table(z$test), decreasing = TRUE))[1],
      Reject = mean(z$p < ALPHA, na.rm = TRUE),
      Coverage = if (k == 2) mean(z$cover) else NA_real_,
      Bias = if (k == 2) mean(z$est, na.rm = TRUE) - truth2 else NA_real_,
      Pairwise_FWER = if (k > 2 && null) mean(z$fwer, na.rm = TRUE) else NA_real_,
      Simultaneous_cov = if (k > 2 && any(!is.na(z$simcov))) mean(z$simcov, na.rm = TRUE) else NA_real_,
      Pooled_reference = mean(x$ref$p < ALPHA, na.rm = TRUE),
      R = nrow(z), R_simcov = sum(!is.na(z$simcov)),
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  on_ctl <- isTRUE(s$control) & out$Estimand == "mean"
  ctl <- x$ctl
  put <- function(v) ifelse(on_ctl, v, NA_real_)
  mu <- s$base + s$shift
  true_pct <- 100 * (mu[-1] / mu[1] - 1)
  out$Ctrl_reject <- put(if (!is.null(ctl)) mean(ctl$reject) else NA)
  out$Ctrl_simcov <- put(if (!is.null(ctl)) mean(ctl$simcov, na.rm = TRUE) else NA)
  out$Pct_cov     <- put(if (!is.null(ctl)) mean(ctl$pct_cov, na.rm = TRUE) else NA)
  out$Pct_bias    <- put(if (!is.null(ctl)) mean(ctl$pct_err, na.rm = TRUE) else NA)
  out$Tost_equiv  <- put(if (!is.null(ctl)) mean(ctl$equiv) else NA)
  out$Perm_reject <- put(if (!is.null(ctl)) mean(ctl$perm_p < ALPHA, na.rm = TRUE) else NA)
  out$Tost_null <- isTRUE(s$control) && all(abs(true_pct) >= SIM_MARGIN - 1e-9)

  test_name <- c(mean = "Welch", trimmed = "Yuen / trimmed ANOVA",
                 rank = "Mann-Whitney / Kruskal-Wallis")
  lr <- NULL
  for (i in seq_len(nrow(out))) {
    o <- out[i, ]
    it <- paste0(o$Estimand, " (", o$Test, ")")
    lr <- rbind(lr, long_row(s, it, if (null) "typeI" else "power", o$Reject,
                             o$R, if (null) ALPHA else NA_real_))
    if (k == 2) lr <- rbind(lr, long_row(s, paste(it, "95% CI"), "coverage",
                                         o$Coverage, o$R, 0.95))
    if (!is.na(o$Pairwise_FWER)) {
      lr <- rbind(lr, long_row(s, paste(o$Estimand, "pairs"), "fwer",
                               o$Pairwise_FWER, o$R, ALPHA))
    }
    if (!is.na(o$Simultaneous_cov)) {
      lr <- rbind(lr, long_row(s, paste(o$Estimand, "pairs"), "simcov",
                               o$Simultaneous_cov, o$R_simcov, 0.95))
    }
  }
  lr <- rbind(lr, long_row(s, if (k == 2) "Student t (reference)" else
                             "classical ANOVA (reference)", "info",
                           out$Pooled_reference[1], out$R[1]))
  if (isTRUE(s$control)) {
    R <- nrow(ctl)
    lr <- rbind(lr,
      long_row(s, "control: Welch + Holm", if (null) "fwer" else "power",
               mean(ctl$reject), R, if (null) ALPHA else NA_real_),
      long_row(s, "control: Bonferroni CI of the differences", "simcov",
               mean(ctl$simcov), R, 0.95),
      long_row(s, "control: CI of the % change", "simcov",
               mean(ctl$pct_cov, na.rm = TRUE), sum(!is.na(ctl$pct_cov)), 0.95),
      long_row(s, "control: TOST +/-10 %", if (out$Tost_null[1]) "fwer" else "power",
               mean(ctl$equiv), R, if (out$Tost_null[1]) ALPHA else NA_real_),
      long_row(s, "control: exact permutation", if (null) "typeI" else "power",
               mean(ctl$perm_p < ALPHA, na.rm = TRUE), R,
               if (null) ALPHA else NA_real_))
  }
  list(wide = out, long = lr)
}

summ_twoway <- function(s, x) {
  z <- x$rec
  mu <- matrix(s$mu, s$a, s$b)
  gm <- mean(mu)
  a_null <- all(abs(rowMeans(mu) - gm) < 1e-9)
  b_null <- all(abs(colMeans(mu) - gm) < 1e-9)
  ab_null <- all(abs(mu - outer(rowMeans(mu), colMeans(mu), "+") + gm) < 1e-9)
  nulls <- c(A = a_null, B = b_null, AxB = ab_null)
  used <- table(z$test[z$term == "A"])
  note <- paste(names(used), used, sep = ": ", collapse = ", ")
  wide <- NULL; lr <- NULL
  for (t in names(nulls)) {
    zz <- z[z$term == t, ]
    wide <- rbind(wide, data.frame(Scenario = s$id, Term = t,
                                   Truth = if (nulls[[t]]) "null" else "effect",
                                   Engine = mean(zz$p < ALPHA, na.rm = TRUE),
                                   Classical_F = mean(zz$p_classical < ALPHA, na.rm = TRUE),
                                   Test_used = note, stringsAsFactors = FALSE))
    lr <- rbind(lr, rate_row(s, paste("term", t), zz$p < ALPHA, nulls[[t]], note),
                long_row(s, paste("term", t, "classical F (reference)"), "info",
                         mean(zz$p_classical < ALPHA, na.rm = TRUE), nrow(zz)))
  }
  list(wide = wide, long = lr)
}

summ_es2 <- function(s, x) {
  z <- x$rec
  eq <- s$sd[1] == s$sd[2]
  tv_dav <- true_dav(0, s$delta, s$sd[1], s$sd[2])
  tv_ps <- true_ps(0, s$delta, s$sd[1], s$sd[2])
  tv_g <- s$delta / s$sd[1]
  cov <- function(lo, hi, v, lo_o = FALSE, hi_o = FALSE) covers(lo, hi, v, lo_o, hi_o)
  lr <- rbind(
    long_row(s, "Welch CI of the difference", "coverage",
             mean(cov(z$diff_lo, z$diff_hi, s$delta)), nrow(z), 0.95),
    long_row(s, "d_av CI", "coverage", mean(cov(z$dav_lo, z$dav_hi, tv_dav)),
             nrow(z), 0.95),
    long_row(s, "d_av relative bias", "info", mean(z$dav) / tv_dav - 1, nrow(z)),
    long_row(s, "d_av CI excludes 0 != Welch p < 0.05", "zero",
             sum(excludes0(z$dav_lo, z$dav_hi) != (z$p_mean < ALPHA)), nrow(z), 0),
    long_row(s, "PS CI", "coverage", mean(cov(z$ps_lo, z$ps_hi, tv_ps)), nrow(z), 0.95),
    # with 3 + 3 the exact interval cannot reach 95 % and is "not estimable"
    if (any(is.finite(z$hl_lo))) {
      ok <- is.finite(z$hl_lo)
      long_row(s, "Hodges-Lehmann CI (when estimable)", "coverage",
               mean(cov(z$hl_lo, z$hl_hi, s$delta, z$hl_lo_open, z$hl_hi_open)[ok]),
               sum(ok), 0.95)
    } else {
      long_row(s, "Hodges-Lehmann CI: not estimable at 95 % (min. p 0.1)", "info",
               mean(!is.finite(z$hl_lo)), nrow(z))
    })
  if (eq) {
    lr <- rbind(lr,
      long_row(s, "Hedges' g CI", "coverage", mean(cov(z$g_lo, z$g_hi, tv_g)),
               nrow(z), 0.95),
      long_row(s, "Hedges' g relative bias", "info", mean(z$g) / tv_g - 1, nrow(z)))
    if (isTRUE(s$boot)) {
      ok <- is.finite(z$akp_lo)
      lr <- rbind(lr,
        long_row(s, "AKP robust d CI (bootstrap)", "coverage",
                 mean(cov(z$akp_lo, z$akp_hi, tv_g)[ok]), sum(ok), 0.95),
        long_row(s, "AKP relative bias", "info", mean(z$akp[ok]) / tv_g - 1, sum(ok)))
    }
  }
  list(wide = NULL, long = lr)
}

summ_esk <- function(s, x) {
  z <- x$rec
  name <- c(mean = "d_av, Games-Howell level", trimmed = "AKP, Bonferroni (Yuen + Holm)",
            rank = "PS, Bonferroni (Mann-Whitney + Holm)")
  lr <- NULL
  for (e in s$estimands) {
    zz <- z[z$estimand == e, ]
    lr <- rbind(lr,
      long_row(s, paste(name[[e]], "- per pair"), "simcov",
               sum(zz$ind) / sum(zz$n_ci), sum(zz$n_ci), 0.95),
      long_row(s, paste(name[[e]], "- simultaneous"), "simcov",
               mean(zz$sim, na.rm = TRUE), sum(!is.na(zz$sim)), 0.95))
    if (e == "mean") {
      lr <- rbind(lr, long_row(s, "d_av CI excludes 0 != Games-Howell significant",
                               "zero", sum(zz$disagree), sum(zz$pairs), 0))
    } else {
      lr <- rbind(lr, long_row(s, paste(name[[e]], "- CI excludes null != Holm significant (pairs)"),
                               "info", sum(zz$disagree), sum(zz$pairs)))
    }
  }
  list(wide = NULL, long = lr)
}

summ_hl <- function(s, x) {
  z <- x$rec
  null <- s$delta == 0
  lr <- rbind(
    rate_row(s, "Mann-Whitney (exact with ties)", z$p < ALPHA, null),
    long_row(s, "Hodges-Lehmann CI (empty counts as not covering)", "coverage",
             mean(z$cover), nrow(z), 0.95),
    long_row(s, "no CI (the test rejects every shift)", "info",
             mean(!z$has_ci), nrow(z)),
    long_row(s, "CI excludes 0 != p < 0.05", "zero", sum(z$disagree), nrow(z), 0))
  list(wide = NULL, long = lr)
}

summ_units <- function(s, x) {
  z <- x$rec
  null <- all(s$shift == s$shift[1])
  lr <- rbind(
    rate_row(s, "Welch on unit means (run_analysis)", z$p < ALPHA, null),
    long_row(s, "N different from the number of units", "zero", sum(!z$N_ok),
             nrow(z), 0))
  if (s$k == 2) {
    lr <- rbind(lr, long_row(s, "Welch CI of the difference", "coverage",
                             mean(z$cover), nrow(z), 0.95))
  } else {
    lr <- rbind(lr,
      if (null) long_row(s, "Games-Howell pairs", "fwer", mean(z$fwer), nrow(z), ALPHA),
      long_row(s, "Games-Howell pairs", "simcov", mean(z$simcov), nrow(z), 0.95))
  }
  lr <- rbind(lr, long_row(s, "rows as units, pseudoreplication (reference)", "info",
                           mean(z$naive_p < ALPHA), nrow(z)))
  list(wide = NULL, long = lr)
}

summ_multi <- function(s, x) {
  z <- x$rec
  lvl <- sprintf("CI %s", paste(unique(round(range(z$conf), 4)), collapse = "-"))
  lr <- if (s$role == "exploratory") {
    rbind(long_row(s, paste("BH, FCR of the intervals,", lvl), "fcr",
                   mean(z$fcr), nrow(z), ALPHA))
  } else {
    rbind(long_row(s, "Holm, FWER over the null responses", "fwer",
                   mean(z$fwer), nrow(z), ALPHA),
          long_row(s, paste("Holm, simultaneous coverage,", lvl), "simcov",
                   mean(z$simcov), nrow(z), 0.95),
          long_row(s, "significant by Holm with 0 in the CI (allowed)", "info",
                   sum(z$sig_in), 3 * nrow(z)))
  }
  lr <- rbind(lr,
    long_row(s, "CI excludes 0 with corrected p >= 0.05", "zero", sum(z$ci_ns),
             3 * nrow(z), 0),
    long_row(s, "d_av CI excludes 0 with corrected p >= 0.05", "zero", sum(z$es_ns),
             3 * nrow(z), 0))
  list(wide = NULL, long = lr)
}

summ_cens <- function(s, x) {
  z <- x$rec
  null <- all(s$shift == s$shift[1])
  lr <- rbind(
    rate_row(s, if (length(s$n) == 2) "Mann-Whitney, censored as a tie (run_analysis)"
             else "Kruskal-Wallis, censored as a tie (run_analysis)", z$p < ALPHA, null),
    long_row(s, "analysis failed", "zero", sum(is.na(z$p)), nrow(z), 0),
    long_row(s, "censored declared missing (before 2.4.0, reference)", "info",
             mean(z$p_na < ALPHA, na.rm = TRUE), sum(!is.na(z$p_na))),
    long_row(s, "mean share of censored values", "info",
             mean(z$n_cens) / sum(s$n), nrow(z)))
  list(wide = NULL, long = lr)
}

summ_skewvar <- function(s, x) {
  z <- x$rec
  fp <- z$p < ALPHA & !is.na(z$p)
  lr <- rbind(
    rate_row(s, "mean (Welch ANOVA)", z$p < ALPHA, TRUE),
    share_row(s, "mean pairs (Games-Howell)", "fwer", z$fwer, ALPHA),
    share_row(s, "mean pairs (Games-Howell)", "simcov", z$simcov, 0.95),
    rate_row(s, "permutation (studentized Welch, 999)", z$perm_p < ALPHA, TRUE),
    long_row(s, "permutation also rejects, among the Welch false positives", "info",
             if (any(fp)) mean(z$perm_p[fp] < ALPHA, na.rm = TRUE) else NA_real_,
             sum(fp)),
    # the diagnostic confidence (NA-3): «baja» among the false positives of
    # Welch, by the reason conf_skew_spread, and over every replicate
    long_row(s, "confidence low, among the Welch false positives", "info",
             if (any(fp)) mean(z$conf_low[fp]) else NA_real_, sum(fp)),
    long_row(s, "reason conf_skew_spread, among the Welch false positives", "info",
             if (any(fp)) mean(z$skew_spread[fp]) else NA_real_, sum(fp)),
    long_row(s, "reason conf_skew_spread, over every replicate", "info",
             mean(z$skew_spread), nrow(z)))
  list(wide = NULL, long = lr)
}

summarise_scenario <- function(s, x) {
  switch(s$type, oneway = summ_oneway(s, x), twoway = summ_twoway(s, x),
         es2 = summ_es2(s, x), esk = summ_esk(s, x), hl = summ_hl(s, x),
         units = summ_units(s, x), multi = summ_multi(s, x),
         cens = summ_cens(s, x), skewvar = summ_skewvar(s, x))
}

verdict <- function(metric, target, value, R) {
  if (is.na(value)) return("n/a")
  if (metric == "zero") return(if (value == 0) "OK" else "FAIL")
  if (is.na(target) || !metric %in% c("typeI", "coverage", "fwer", "fcr", "simcov")) {
    return("")
  }
  se <- sqrt(target * (1 - target) / R)
  lo <- target - 2 * se; hi <- target + 2 * se
  switch(metric,
    typeI    = if (value > hi) "LIBERAL" else if (value < lo) "conservative" else "OK",
    coverage = if (value < lo) "LOW" else if (value > hi) "conservative" else "OK",
    fwer     = ,
    fcr      = if (value > hi) "LIBERAL" else "OK",
    simcov   = if (value < lo) "LOW" else "OK")
}

## --- run -------------------------------------------------------------------------
if (nzchar(ONLY)) {
  keep <- strsplit(ONLY, ",", fixed = TRUE)[[1]]
  SCENARIOS <- Filter(function(s) s$id %in% keep, SCENARIOS)
  if (!length(SCENARIOS)) stop("Unknown scenario: ", ONLY)
}
tasks <- list()
for (i in seq_along(SCENARIOS)) {
  R <- REPS_OF(SCENARIOS[[i]])
  sizes <- diff(unique(c(seq(0, R, by = CHUNK), R)))
  for (ch in seq_along(sizes)) tasks[[length(tasks) + 1]] <- list(i = i, chunk = ch,
                                                                  reps = sizes[ch])
}
# The slowest first (control scenarios with the permutation test, bootstrap).
cost <- vapply(tasks, function(t) {
  s <- SCENARIOS[[t$i]]
  (if (isTRUE(s$control) || identical(s$type, "skewvar")) 6 else 1) *
    (if (isTRUE(s$boot)) 4 else 1)
}, numeric(1))
tasks <- tasks[order(-cost)]

t0 <- Sys.time()
cl <- parallel::makeCluster(min(CORES, length(tasks)))
res <- tryCatch({
  parallel::clusterExport(cl, "ROOT")
  invisible(parallel::clusterEvalQ(cl, suppressMessages({
    source(file.path(ROOT, "R", "deps.R"), encoding = "UTF-8")
    load_app_sources(file.path(ROOT, "R"))
    NULL
  })))
  parallel::clusterExport(cl, c(
    "SCENARIOS", "gen", "ALPHA", "SIM_MARGIN", "covers", "excludes0", "true_dav",
    "true_ps", "chunk_oneway", "chunk_twoway", "chunk_es2", "chunk_esk", "chunk_hl",
    "chunk_units", "chunk_multi", "chunk_cens", "chunk_skewvar", "run_chunk"))
  parallel::parLapplyLB(cl, tasks, run_chunk)
}, finally = parallel::stopCluster(cl))
elapsed <- as.numeric(difftime(Sys.time(), t0, units = "mins"))

task_i <- vapply(tasks, `[[`, numeric(1), "i")
summ <- lapply(seq_along(SCENARIOS), function(i) {
  parts <- res[task_i == i]
  x <- lapply(stats::setNames(nm = names(parts[[1]])), function(nm) {
    do.call(rbind, lapply(parts, `[[`, nm))
  })
  summarise_scenario(SCENARIOS[[i]], x)
})
long <- do.call(rbind, lapply(summ, `[[`, "long"))
long$Verdict <- mapply(verdict, long$Metric, long$Target, long$Value, long$R)
long$MCSE <- ifelse(is.na(long$Target) | long$Metric == "zero", NA_real_,
                    sqrt(long$Target * (1 - long$Target) / long$R))

## --- report ------------------------------------------------------------------------
dir.create(dirname(TXT), showWarnings = FALSE, recursive = TRUE)
sink(TXT, split = TRUE)
cat(sprintf("Numora %s -- simulation study, %d replicates per scenario (%d scenarios)\n",
            LABEL, R_REPS, length(SCENARIOS)))
cat(sprintf("R %s, %d processes, chunks of %d, seed 20260929 + 7919 * scenario + chunk\n\n",
            getRversion(), min(CORES, length(tasks)), CHUNK))

fmt <- function(v) ifelse(is.na(v), "", formatC(v, 3, format = "f"))
op <- options(width = 220)

ow <- do.call(rbind, lapply(summ, `[[`, "wide")[vapply(SCENARIOS, function(s) s$type == "oneway", NA)])
if (!is.null(ow) && nrow(ow)) {
  in_band <- function(x, lo, hi) is.na(x) | (x >= lo & x <= hi)
  ow$Flag <- ""
  flag <- function(bad, label) {
    bad <- bad & !is.na(bad)
    ow$Flag[bad] <<- trimws(paste(ow$Flag[bad], label))
  }
  null_row <- ow$Truth == "null"
  flag(null_row & !in_band(ow$Reject, 0.025, 0.075), "type I")
  flag(!in_band(ow$Coverage, 0.925, 0.975), "coverage")
  flag(!in_band(ow$Pairwise_FWER, 0, 0.075), "FWER")
  flag(!in_band(ow$Simultaneous_cov, 0.925, 1), "sim. cov.")
  flag(null_row & !in_band(ow$Ctrl_reject, 0, 0.075), "ctrl FWER")
  flag(!in_band(ow$Ctrl_simcov, 0.925, 1), "ctrl cov.")
  flag(!in_band(ow$Pct_cov, 0.925, 1), "pct cov.")
  flag(ow$Tost_null & !in_band(ow$Tost_equiv, 0, 0.075), "TOST type I")
  flag(null_row & !in_band(ow$Perm_reject, 0, 0.075), "perm type I")
  show <- ow
  num <- c("Reject", "Coverage", "Bias", "Pairwise_FWER", "Simultaneous_cov",
           "Pooled_reference")
  show[num] <- lapply(show[num], fmt)
  show <- show[c("Scenario", "Truth", "Estimand", "Test", "Reject", "Coverage", "Bias",
                 "Pairwise_FWER", "Simultaneous_cov", "Pooled_reference", "Flag")]
  names(show) <- c("Sc", "Truth", "Estimand", "Test", "Reject", "Cover", "Bias",
                   "FWER", "SimCov", "Pooled", "Flag")
  cat("One factor (S01-S23), same layout as the 2.0.0 run\n")
  print(show, row.names = FALSE, right = FALSE)
  cat("\nReject: type I error (null) or power (effect). Cover: coverage of the 95% CI",
      "(k = 2).\nFWER / SimCov: familywise error and simultaneous coverage of the",
      "pairwise comparisons (k > 2).\nFlag: outside Bradley's band (as in 2.0.0).",
      sum(nzchar(ow$Flag)), "of", nrow(ow), "rows flagged.\n")
  ctl_rows <- !is.na(ow$Ctrl_reject)
  if (any(ctl_rows)) {
    cs <- ow[ctl_rows, c("Scenario", "Truth", "Ctrl_reject", "Ctrl_simcov",
                         "Pct_cov", "Pct_bias", "Tost_equiv", "Perm_reject")]
    cs[-(1:2)] <- lapply(cs[-(1:2)], fmt)
    cat("\nAgainst the control (mean estimand, Welch t + Holm, margin +/-",
        SIM_MARGIN, "%):\n", sep = "")
    print(cs, row.names = FALSE, right = FALSE)
  }
  cat("\n")
}

twr <- do.call(rbind, lapply(summ, `[[`, "wide")[vapply(SCENARIOS, function(s) s$type == "twoway", NA)])
if (!is.null(twr) && nrow(twr)) {
  twr$Engine <- fmt(twr$Engine); twr$Classical_F <- fmt(twr$Classical_F)
  cat("Two factors (S24-S33): rejection rate of each term (engine vs classical type II F)\n")
  print(twr, row.names = FALSE, right = FALSE)
  cat("\n")
}

label_metric <- c(typeI = "type I (0.05)", power = "power", coverage = "coverage (0.95)",
                  fwer = "FWER (<= 0.05)", fcr = "FCR (<= 0.05)",
                  simcov = "coverage (>= 0.95)", zero = "count (0)", info = "info")
show <- long
show$Expected <- label_metric[show$Metric]
show$Value <- ifelse(show$Metric == "zero" | (show$Metric == "info" & show$Value > 1.5),
                     formatC(show$Value, format = "d", big.mark = ""),
                     fmt(show$Value))
show$MCSE <- fmt(show$MCSE)
cat("All results with their targets. Verdict: OK within 2 Monte Carlo SE of the target;",
    "LIBERAL / LOW outside on the wrong side;\nconservative outside on the safe side",
    "(one-sided targets have no conservative side).\n\n")
print(show[c("Scenario", "Item", "Expected", "Value", "MCSE", "R", "Verdict", "Note")],
      row.names = FALSE, right = FALSE)
options(op)
bad <- long$Verdict %in% c("LIBERAL", "LOW", "FAIL")
cat(sprintf("\n%d results with a target: %d OK, %d conservative, %d outside on the wrong side.\n",
            sum(long$Verdict %in% c("OK", "conservative", "LIBERAL", "LOW", "FAIL")),
            sum(long$Verdict == "OK"), sum(long$Verdict == "conservative"), sum(bad)))
if (any(bad)) {
  cat("Outside on the wrong side:\n")
  print(long[bad, c("Scenario", "Description", "Item", "Value", "Target", "Verdict")],
        row.names = FALSE, right = FALSE)
}
cat(sprintf("\nElapsed: %.1f min.\n", elapsed))
sink()
utils::write.csv(long, OUT, row.names = FALSE)
cat("Results written to", TXT, "and", OUT, "\n")
