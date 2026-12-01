## ---------------------------------------------------------------------------
## sim_nonlinear.R -- calibración de la regresión no lineal (stats_nonlinear.R)
##
##   Rscript Developer/Numora/tests/simulation/tanda2a/sim_nonlinear.R
##       [--reps=1000] [--cores=N]
##
##   4PL      7 dosis (0 a 16) x r réplicas, plateaus 100 y 10, pendiente b,
##            EC50 = 2, ruido sigma: convergencia, cobertura del IC 95 % del
##            EC50 (perfil), error de tipo I de la prueba F de EC50 iguales
##            entre dos condiciones (con distinto plateau inferior) y
##            cobertura del IC de la razón con una razón real de 2.
##   Monod    7 sustratos (0 a 20), mu_max = 0.8, Ks = 2: cobertura de mu_max
##            y Ks y error de tipo I de la prueba de mu_max iguales.
##   Gompertz k botellas por condición, 9 muestreos (0 a 30 d), P = 300,
##            Rm = 40, lambda = 3, variación entre botellas (CV de P) y ruido
##            de medida: convergencia y error de tipo I (FWER de P, Rm,
##            lambda por separado) del contraste en dos etapas (Welch).
## Salida: sim_nonlinear_out.txt y sim_nonlinear.csv.
## ---------------------------------------------------------------------------

HERE <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
source(file.path(HERE, "sim_comun.R"))
REPS <- as.integer(opt("reps", "1000"))
DOSES <- c(0, 0.5, 1, 2, 4, 8, 16)

#' Whether an interval holds the true value; a bound left NA is open (the
#' profile did not close within the data: 0 or infinity), as the app shows it.
covers <- function(lo, hi, truth) {
  (is.na(lo) || lo <= truth) && (is.na(hi) || truth <= hi)
}

## --- 4PL --------------------------------------------------------------------
g4 <- expand.grid(model = "4pl", r = c(2L, 3L), b = c(1, 2), sigma = c(3, 8),
                  stringsAsFactors = FALSE)
f4 <- function(s, reps) {
  out <- data.frame(conv = logical(reps), cov_ec50 = NA, open = NA, typeI = NA,
                    cov_ratio = NA, open_ratio = NA, ci_profile = NA)
  x <- rep(DOSES, each = s$r)
  for (i in seq_len(reps)) {
    y0 <- f_4pl(x, 10, 100, log(s$b), log(2)) + stats::rnorm(length(x), 0, s$sigma)
    f <- nl_dose_fit(x, y0, "4pl")
    out$conv[i] <- !is.null(f$fit)
    if (!is.null(f$fit)) {
      e <- f$params[f$params$Term == "ec50", ]
      out$cov_ec50[i] <- covers(e$CI_low, e$CI_high, 2)
      out$open[i] <- is.na(e$CI_low) || is.na(e$CI_high)
      out$ci_profile[i] <- identical(e$CI_method, "profile")
    }
    ## dos condiciones: EC50 iguales (plateau inferior distinto) y razón 2
    xx <- c(x, x); cnd <- rep(c("A", "B"), each = length(x))
    yn <- f_4pl(xx, ifelse(cnd == "A", 10, 25), 100, log(s$b), log(2)) +
      stats::rnorm(length(xx), 0, s$sigma)
    ya <- f_4pl(xx, 10, 100, log(s$b), log(ifelse(cnd == "A", 2, 4))) +
      stats::rnorm(length(xx), 0, s$sigma)
    d <- data.frame(dose = as.character(xx), c = cnd, yn = yn, ya = ya)
    nx <- nonlinear_dose_analysis(d, c("yn"), "dose", "c", "4pl")
    if (!is.null(nx$contrasts) && is.finite(nx$contrasts$P_value[1])) {
      out$typeI[i] <- nx$contrasts$P_value[1] < 0.05
    }
    nx <- nonlinear_dose_analysis(d, c("ya"), "dose", "c", "4pl")
    if (!is.null(nx$contrasts) && is.finite(nx$contrasts$Estimate[1])) {
      ct <- nx$contrasts[1, ]
      out$cov_ratio[i] <- covers(ct$CI_low, ct$CI_high, 2)
      out$open_ratio[i] <- is.na(ct$CI_low) || is.na(ct$CI_high)
    }
  }
  out
}

## --- Monod ------------------------------------------------------------------
SUBS <- c(0, 0.5, 1, 2, 5, 10, 20)
gm <- expand.grid(model = "monod", r = c(2L, 3L), cv = c(0.05, 0.1), stringsAsFactors = FALSE)
fm <- function(s, reps) {
  out <- data.frame(conv = logical(reps), cov_mu = NA, cov_ks = NA, typeI = NA)
  x <- rep(SUBS, each = s$r)
  for (i in seq_len(reps)) {
    y <- f_monod(x, 0.8, log(2)) + stats::rnorm(length(x), 0, s$cv * 0.8)
    f <- nl_dose_fit(x, y, "monod")
    out$conv[i] <- !is.null(f$fit)
    if (!is.null(f$fit)) {
      p <- f$params
      out$cov_mu[i] <- covers(p$CI_low[1], p$CI_high[1], 0.8)
      out$cov_ks[i] <- covers(p$CI_low[2], p$CI_high[2], 2)
    }
    xx <- c(x, x); cnd <- rep(c("A", "B"), each = length(x))
    yn <- f_monod(xx, 0.8, log(ifelse(cnd == "A", 2, 4))) + stats::rnorm(length(xx), 0, s$cv * 0.8)
    nx <- nonlinear_dose_analysis(data.frame(S = as.character(xx), c = cnd, y = yn),
                                  "y", "S", "c", "monod")
    p <- nx$contrasts$P_value[nx$contrasts$Question == "mumax"]
    if (length(p) && is.finite(p)) out$typeI[i] <- p < 0.05
  }
  out
}

## --- Gompertz ---------------------------------------------------------------
TIMES <- c(0, 2, 4, 6, 8, 10, 14, 20, 30)
gg <- expand.grid(model = "gompertz", k = c(3L, 4L, 6L), cv = c(0.05, 0.15),
                  noise = c(3, 10), stringsAsFactors = FALSE)
fg <- function(s, reps) {
  out <- data.frame(conv = numeric(reps), P = NA, Rm = NA, lambda = NA, any = NA)
  for (i in seq_len(reps)) {
    gd <- do.call(rbind, lapply(seq_len(2 * s$k), function(u) {
      P <- 300 * exp(stats::rnorm(1, 0, s$cv)); R <- 40 * exp(stats::rnorm(1, 0, s$cv))
      la <- 3 + stats::rnorm(1, 0, 3 * s$cv)
      data.frame(bot = paste0("B", u), g = if (u <= s$k) "Control" else "Co", dia = TIMES,
                 y = f_gompertz(TIMES, log(P), log(R), la) + stats::rnorm(length(TIMES), 0, s$noise))
    }))
    tm <- curves_time(gd, "g", "bot", time_cols = "dia")
    gx <- gompertz_analysis(gd, "y", "g", "bot", tm)
    out$conv[i] <- mean(gx$units$Status == "ok")
    ct <- gx$contrasts
    for (q in c("P", "Rm", "lambda")) {
      p <- ct$P_value[ct$Question == q]
      if (length(p) && is.finite(p)) out[[q]][i] <- p < 0.05
    }
    out$any[i] <- any(ct$P_value < 0.05, na.rm = TRUE)
  }
  out
}

r4 <- run_grid(g4, f4, REPS, export = c("DOSES", "covers"))
rm_ <- run_grid(gm, fm, REPS, export = c("SUBS", "covers"))
rg <- run_grid(gg, fg, REPS, export = "TIMES")

summ <- function(res, grid) {
  cols <- setdiff(names(res), "scenario")
  a <- stats::aggregate(res[cols], list(scenario = res$scenario),
                        function(v) mean(v, na.rm = TRUE))
  cbind(grid[a$scenario, , drop = FALSE], round(a[cols], 4), reps = as.vector(table(res$scenario)))
}
t4 <- summ(r4, g4); tm_ <- summ(rm_, gm); tg <- summ(rg, gg)
utils::write.csv(t4, file.path(HERE, "sim_nonlinear_4pl.csv"), row.names = FALSE)
utils::write.csv(tm_, file.path(HERE, "sim_nonlinear_monod.csv"), row.names = FALSE)
utils::write.csv(tg, file.path(HERE, "sim_nonlinear_gompertz.csv"), row.names = FALSE)
sink(file.path(HERE, "sim_nonlinear_out.txt"))
cat("sim_nonlinear.R --", format(Sys.time()), "--", R.version.string, "\n")
cat("Error Monte Carlo de 0.05:", round(mcse(0.05, REPS), 4), "; de 0.95:", round(mcse(0.95, REPS), 4), "\n\n")
cat("4PL (conv = convergencia; cov_ec50 = cobertura IC 95 % del EC50, un extremo que el perfil\n")
cat("no cierra cuenta como abierto; open = fracción de IC con un extremo abierto; ci_profile =\n")
cat("fracción de IC por perfil; typeI = prueba F de EC50 iguales; cov_ratio, open_ratio = IC de la razón)\n")
print(t4, row.names = FALSE)
cat("\nMonod (cov_mu, cov_ks = cobertura; typeI = prueba F de mu_max iguales)\n")
print(tm_, row.names = FALSE)
cat("\nGompertz en dos etapas (conv = fracción de botellas ajustadas; P, Rm, lambda = tipo I\n")
cat("de cada contraste Co - Control con Welch; any = alguno de los tres)\n")
print(tg, row.names = FALSE)
sink()
cat(readLines(file.path(HERE, "sim_nonlinear_out.txt")), sep = "\n")
