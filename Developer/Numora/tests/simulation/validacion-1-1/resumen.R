## ---------------------------------------------------------------------------
## resumen.R -- tabla única de la validación global (N23): error de tipo I (o
## por familia), cobertura y potencia de cada escenario, a partir de los CSV de
## run_validacion.R. (UTF-8)
##
##   Rscript Developer/Numora/tests/simulation/validacion-1-1/resumen.R [--dir=.]
##
## Escribe resumen.csv (una fila por escenario y métrica) y resumen.txt (los
## recuentos por bloque, lo que queda fuera de la banda y la comparación del
## motor con la validación de la 2.4.0 en ../results/).
##
## Veredicto (banda de Monte Carlo, ET = sqrt(p(1 − p)/R) del objetivo):
##   tipo I / por familia  OK si ≤ 0,05 + 2 ET; «liberal» si no
##   cobertura             OK si ≥ 0,95 − 2 ET; «baja» si no
##   potencia              solo informativa
## El guion del motor trae su propio veredicto (columna Verdict); se respeta.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f, winslash = "/")) else getwd()
}
DIR <- opt("dir", here)
rd <- function(f) {
  p <- file.path(DIR, f)
  if (file.exists(p)) utils::read.csv(p, stringsAsFactors = FALSE) else NULL
}

mcse <- function(target, R) sqrt(target * (1 - target) / R)
row <- function(bloque, esc, desc, metrica, valor, R, target = NULL) {
  metrica <- rep(metrica, length.out = length(valor))
  if (!length(valor)) return(NULL)
  if (is.null(target)) {
    target <- ifelse(metrica == "cobertura", 0.95, ifelse(metrica == "potencia", NA, 0.05))
  }
  se <- ifelse(is.na(target), NA, mcse(target, R))
  ver <- ifelse(metrica == "potencia", "info",
         ifelse(is.na(valor), "sin dato",
         ifelse(metrica == "cobertura", ifelse(valor >= target - 2 * se, "OK", "baja"),
                ifelse(valor <= target + 2 * se, "OK", "liberal"))))
  data.frame(bloque = bloque, escenario = esc, descripcion = desc, metrica = metrica,
             objetivo = target, valor = round(valor, 4), R = R, MCSE = round(se, 4),
             veredicto = ver, stringsAsFactors = FALSE)
}

out <- list()

## --- motor: validate_engine.R (55 escenarios) --------------------------------
en <- rd("validate_engine.csv")
if (!is.null(en)) {
  met <- c(typeI = "tipo I", coverage = "cobertura", power = "potencia",
           fwer = "por familia", simcov = "cobertura simultanea", fcr = "FCR",
           zero = "frecuencia", info = "info")
  m <- ifelse(en$Metric %in% names(met), met[en$Metric], en$Metric)
  ver <- ifelse(is.na(en$Verdict) | en$Verdict == "", "info", en$Verdict)
  out$engine <- data.frame(bloque = "motor", escenario = en$Scenario,
                           descripcion = paste0(en$Description, " | ", en$Item),
                           metrica = m, objetivo = en$Target, valor = round(en$Value, 4),
                           R = en$R, MCSE = round(en$MCSE, 4), veredicto = ver,
                           stringsAsFactors = FALSE)
}

## --- A: reactor_analysis() ----------------------------------------------------
a <- rd("fase_a_app.csv")
if (!is.null(a)) {
  R <- 500
  desc <- sprintf("reactor k=%d n=%d rho=%.1f %s sdr=%g delta=%g", a$k, a$n, a$rho,
                  a$spacing, a$sdr, a$delta)
  nul <- a$delta == 0
  out$a <- rbind(
    row("A reactor", a$id[nul], desc[nul], "tipo I", a$reject[nul], R),
    row("A reactor", a$id[nul & a$k > 2], desc[nul & a$k > 2], "por familia",
        a$fwer[nul & a$k > 2], R),
    row("A reactor", a$id, desc, "cobertura", a$cover, R),
    row("A reactor", a$id[!nul], desc[!nul], "potencia", a$reject[!nul], R))
}

## --- B: block_analysis() ------------------------------------------------------
b <- rd("fase_b_app.csv")
if (!is.null(b)) {
  R <- 2000
  desc <- sprintf("bloques b=%d r=%d sb=%g het=%s delta=%g %s", b$b, b$r, b$sb, b$het,
                  b$delta, b$comp)
  nul <- b$delta == 0
  out$b <- rbind(
    row("B bloques", b$id[nul], desc[nul], "tipo I", b$reject_first[nul], R),
    row("B bloques", b$id[nul], desc[nul], "por familia", b$fwer[nul], R),
    row("B bloques", b$id, desc, "cobertura", b$cover_first, R),
    row("B bloques", b$id[!nul], desc[!nul], "potencia", b$reject_first[!nul], R))
}

## --- C: dose_analysis() y correlation_analysis() ------------------------------
cc <- rd("fase_c_app.csv")
if (!is.null(cc)) {
  R <- 5000
  id <- sprintf("C%03d", seq_len(nrow(cc)))
  isA <- cc$part == "A"
  desc <- ifelse(isA,
                 sprintf("dosis %s r=%s het=%s forma=%s", cc$doses, cc$r, cc$het, cc$shape),
                 sprintf("correlacion n=%s rho=%s %s", cc$n, cc$rho, cc$dist))
  nul <- ifelse(isA, cc$shape == "null", cc$rho == 0)
  out$c <- rbind(
    row("C dosis/correlacion", id[nul], desc[nul], "tipo I", cc$reject[nul], R),
    row("C dosis/correlacion", id, desc, "cobertura", cc$cover, R),
    row("C dosis/correlacion", id[!nul], desc[!nul], "potencia", cc$reject[!nul], R))
}

## --- D: paired_analysis() -----------------------------------------------------
d <- rd("fase_d_app.csv")
if (!is.null(d)) {
  desc <- sprintf("pareado k=%d n=%d %s delta=%g %s", d$k, d$n, d$dist, d$delta, d$estimand)
  # Con un cambio asimétrico de media 0, la pseudomediana y la media recortada
  # no son 0: rechazar es acertar (H0 del estimando falsa), no un error de tipo I.
  h0_falsa <- d$delta == 0 & d$estimand != "mean" & d$dist %in% c("asim05", "asim")
  nul <- d$delta == 0 & !h0_falsa
  m0 <- ifelse(d$k > 2, "por familia", "tipo I")
  out$d <- rbind(
    row("D pareado", d$id[nul], desc[nul], m0[nul], d$rech[nul], d$reps[nul]),
    row("D pareado", d$id[h0_falsa], paste(desc[h0_falsa], "| H0 del estimando falsa"),
        "potencia", d$rech[h0_falsa], d$reps[h0_falsa]),
    # Wilcoxon exacto con n ≤ 5 pares: el IC más ancho posible es el rango,
    # de nivel 1 − 2/2ⁿ (0,75; 0,875; 0,9375), y la app declara ese nivel.
    row("D pareado", d$id[d$k == 2], desc[d$k == 2], "cobertura", d$cob[d$k == 2],
        d$reps[d$k == 2],
        target = ifelse(d$estimand[d$k == 2] == "rank",
                        pmin(0.95, 1 - 2 / 2^d$n[d$k == 2]), 0.95)),
    row("D pareado", d$id[d$delta != 0], desc[d$delta != 0], "potencia",
        d$rech[d$delta != 0], d$reps[d$delta != 0]))
}

## --- D: curves_analysis() (modelo mixto) --------------------------------------
mx <- rd("fase_d_mixto_app.csv")
if (!is.null(mx)) {
  desc <- sprintf("curvas k=%d %s faltan=%g eff=%g", mx$k, mx$shape, mx$miss, mx$eff)
  nul <- mx$eff == 0
  out$mixto <- rbind(
    row("D curvas", mx$id[nul], paste(desc[nul], "| nivel"), "por familia", mx$level[nul], mx$reps[nul]),
    row("D curvas", mx$id[nul], paste(desc[nul], "| tendencia"), "por familia", mx$trend[nul], mx$reps[nul]),
    row("D curvas", mx$id[!nul], paste(desc[!nul], "| nivel"), "potencia", mx$level[!nul], mx$reps[!nul]),
    row("D curvas", mx$id[!nul], paste(desc[!nul], "| tendencia"), "potencia", mx$trend[!nul], mx$reps[!nul]))
}

res <- do.call(rbind, out)
rownames(res) <- NULL
utils::write.csv(res, file.path(DIR, "resumen.csv"), row.names = FALSE, fileEncoding = "UTF-8")

## --- texto --------------------------------------------------------------------
options(width = 250)
sink(file.path(DIR, "resumen.txt"))
cat("Validación global de Numora (N23):", nrow(res), "filas de", length(out), "bloques\n\n")
cat("== Recuento por bloque y métrica (mín, máx y veredicto) ==\n")
agg <- do.call(rbind, lapply(split(res, list(res$bloque, res$metrica), drop = TRUE), function(x) {
  data.frame(bloque = x$bloque[1], metrica = x$metrica[1], n = nrow(x),
             min = round(min(x$valor, na.rm = TRUE), 3), max = round(max(x$valor, na.rm = TRUE), 3),
             OK = sum(x$veredicto == "OK"),
             conservador = sum(x$veredicto == "conservative"),
             fuera = sum(!x$veredicto %in% c("OK", "info", "conservative")))
}))
print(agg[order(agg$bloque, agg$metrica), ], row.names = FALSE)
bad <- res[!res$veredicto %in% c("OK", "info", "conservative"), ]
cat("\n== Fuera de la banda de Monte Carlo (", nrow(bad), ") ==\n", sep = "")
if (nrow(bad)) print(bad[, c("bloque", "escenario", "descripcion", "metrica", "valor",
                             "MCSE", "veredicto")], row.names = FALSE, right = FALSE)

old <- file.path(DIR, "..", "results", "validate_engine_2.4.0_1000reps.csv")
if (!is.null(en) && file.exists(old)) {
  o <- utils::read.csv(old, stringsAsFactors = FALSE)
  k <- function(x) paste(x$Scenario, x$Item, x$Metric)
  mm <- merge(data.frame(key = k(en), nuevo = en$Value, ver_n = en$Verdict),
              data.frame(key = k(o), antes = o$Value, ver_a = o$Verdict), by = "key")
  mm$dif <- mm$nuevo - mm$antes
  cat("\n== Motor: 1.0.1 frente a la validación de la 2.4.0 (", nrow(mm),
      " métricas comunes de ", nrow(en), ") ==\n", sep = "")
  cat(sprintf("diferencia absoluta: mediana %.4f, máxima %.4f\n",
              stats::median(abs(mm$dif)), max(abs(mm$dif))))
  cat("veredictos:\n"); print(table(antes = mm$ver_a, ahora = mm$ver_n))
  ch <- mm[mm$ver_a != mm$ver_n, ]
  if (nrow(ch)) { cat("\ncambian de veredicto:\n"); print(ch, row.names = FALSE) }
  big <- mm[abs(mm$dif) > 0.03, ]
  if (nrow(big)) { cat("\ndiferencias mayores de 0,03:\n"); print(big[order(-abs(big$dif)), ], row.names = FALSE) }
}
tp <- file.path(DIR, "tiempos.csv")
if (file.exists(tp)) { cat("\n== Tiempos ==\n"); print(utils::read.csv(tp), row.names = FALSE) }
sink()
cat(readLines(file.path(DIR, "resumen.txt"), encoding = "UTF-8"), sep = "\n")
