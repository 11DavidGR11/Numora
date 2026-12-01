## ---------------------------------------------------------------------------
## generar_esperados.R -- escribe los datos publicados de esta carpeta y sus
## valores de referencia (esperados.csv). (UTF-8)
##
##   Rscript Developer/Numora/tests/fixtures/publicados/generar_esperados.R
##
## Cada valor esperado sale de un paquete de referencia independiente de Numora
## (stats, car, WRS2, PMCMRplus, MBESS), con toda su precisión. Cuando el mismo
## número está publicado (libro, artículo o ejemplo de la ayuda de R), se
## comprueba aquí que el paquete lo reproduce con el redondeo publicado; si no,
## el guion se para. Las pruebas (test-publicados.R) solo leen los CSV: no
## necesitan ninguno de estos paquetes.
## ---------------------------------------------------------------------------

here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f, winslash = "/")) else getwd()
}
for (p in c("WRS2", "PMCMRplus", "MBESS", "car")) {
  if (!requireNamespace(p, quietly = TRUE)) stop("Falta el paquete ", p)
}
pv <- function(p) as.character(utils::packageVersion(p))

rows <- list()
add <- function(caso, analisis, magnitud, valor, tol, origen, publicado = NA,
                fuente = "") {
  rows[[length(rows) + 1]] <<- data.frame(
    caso = caso, analisis = analisis, magnitud = magnitud,
    esperado = sprintf("%.12g", valor), tolerancia = tol, origen = origen,
    publicado = if (is.na(publicado)) "" else as.character(publicado),
    fuente = fuente, stringsAsFactors = FALSE)
}
# Un valor publicado con d decimales debe coincidir con el calculado.
check_pub <- function(calc, pub, d) {
  if (abs(calc - pub) > 0.5 * 10^-d + 1e-12) {
    stop(sprintf("El valor publicado %s no coincide con el calculado %.8g", pub, calc))
  }
}
w <- function(df, file) utils::write.csv(df, file.path(here, file), row.names = FALSE)

## --- 1. sleep (Cushny y Peebles, 1905; Student, 1908) -----------------------
sl <- datasets::sleep
sl$group <- paste0("droga", sl$group)
w(sl, "sleep.csv")
tp <- stats::t.test(sl$extra[sl$group == "droga2"], sl$extra[sl$group == "droga1"],
                    paired = TRUE)
check_pub(-unname(tp$statistic), -4.0621, 4)
check_pub(tp$p.value, 0.002833, 6)
src_sleep <- "datasets::sleep; ejemplo de ?t.test (R): t = -4.0621, df = 9, p = 0.002833 (droga1 - droga2)"
add("sleep", "pareado_media", "t", tp$statistic, 1e-8, paste("stats", getRversion()), "4.0621 (signo cambiado)", src_sleep)
add("sleep", "pareado_media", "estimacion", tp$estimate, 1e-10, paste("stats", getRversion()), "", src_sleep)
add("sleep", "pareado_media", "p", tp$p.value, 1e-8, paste("stats", getRversion()), "0.002833", src_sleep)
tw <- stats::t.test(sl$extra[sl$group == "droga2"], sl$extra[sl$group == "droga1"])
check_pub(-unname(tw$statistic), -1.8608, 4); check_pub(tw$parameter, 17.776, 3)
check_pub(tw$p.value, 0.07939, 5)
src_w <- "datasets::sleep; ejemplo de ?t.test (R): Welch t = -1.8608, df = 17.776, p = 0.07939"
add("sleep", "welch_t", "t", tw$statistic, 1e-8, paste("stats", getRversion()), "1.8608 (signo cambiado)", src_w)
add("sleep", "welch_t", "gl", tw$parameter, 1e-8, paste("stats", getRversion()), "17.776", src_w)
add("sleep", "welch_t", "p", tw$p.value, 1e-8, paste("stats", getRversion()), "0.07939", src_w)
add("sleep", "welch_t", "ic_bajo", tw$conf.int[1], 1e-8, paste("stats", getRversion()), "", src_w)
add("sleep", "welch_t", "ic_alto", tw$conf.int[2], 1e-8, paste("stats", getRversion()), "", src_w)

## --- 2. PlantGrowth (Dobson, 1983) -------------------------------------------
pg <- datasets::PlantGrowth
w(pg, "plantgrowth.csv")
src_pg <- "datasets::PlantGrowth (Dobson, 1983, tabla 7.1); Games-Howell de PMCMRplus, IC de omega^2 de MBESS::ci.pvaf"
ow <- stats::oneway.test(weight ~ group, pg)
add("plantgrowth", "welch_anova", "F", ow$statistic, 1e-8, paste("stats", getRversion()), "", src_pg)
add("plantgrowth", "welch_anova", "gl2", ow$parameter[2], 1e-8, paste("stats", getRversion()), "", src_pg)
add("plantgrowth", "welch_anova", "p", ow$p.value, 1e-8, paste("stats", getRversion()), "", src_pg)
af <- stats::anova(stats::lm(weight ~ group, pg))
check_pub(af$`F value`[1], 4.846, 3); check_pub(af$`Pr(>F)`[1], 0.01591, 5)
gh <- PMCMRplus::gamesHowellTest(weight ~ group, pg)$p.value
add("plantgrowth", "games_howell", "p_trt1-ctrl", gh["trt1", "ctrl"], 1e-6, paste("PMCMRplus", pv("PMCMRplus")), "", src_pg)
add("plantgrowth", "games_howell", "p_trt2-ctrl", gh["trt2", "ctrl"], 1e-6, paste("PMCMRplus", pv("PMCMRplus")), "", src_pg)
add("plantgrowth", "games_howell", "p_trt2-trt1", gh["trt2", "trt1"], 1e-6, paste("PMCMRplus", pv("PMCMRplus")), "", src_pg)
ci <- MBESS::ci.pvaf(F.value = unname(ow$statistic), df.1 = 2, df.2 = unname(ow$parameter[2]),
                     N = nrow(pg))
add("plantgrowth", "welch_anova", "omega2_ic_bajo", ci$Lower.Limit.Proportion.of.Variance.Accounted.for, 1e-6, paste("MBESS", pv("MBESS")), "", src_pg)
add("plantgrowth", "welch_anova", "omega2_ic_alto", ci$Upper.Limit.Proportion.of.Variance.Accounted.for, 1e-6, paste("MBESS", pv("MBESS")), "", src_pg)

## --- 3. InsectSprays (Beall, 1942) -------------------------------------------
is <- datasets::InsectSprays
w(is, "insectsprays.csv")
kw <- stats::kruskal.test(count ~ spray, is)
check_pub(kw$statistic, 54.691, 3)
src_is <- "datasets::InsectSprays (Beall, 1942); ejemplo de ?kruskal.test (R): chi2 = 54.691, gl = 5, p = 1.511e-10"
add("insectsprays", "kruskal", "H", kw$statistic, 1e-8, paste("stats", getRversion()), "54.691", src_is)
add("insectsprays", "kruskal", "p", kw$p.value, 1e-6, paste("stats", getRversion()), "1.511e-10", src_is)

## --- 4. ToothGrowth (Crampton, 1947): dos factores ---------------------------
tg <- datasets::ToothGrowth
tg$dose <- paste0("d", tg$dose)
w(tg, "toothgrowth.csv")
a2 <- car::Anova(stats::lm(len ~ supp * dose, tg), type = 2)
check_pub(a2["supp", "F value"], 15.572, 3); check_pub(a2["dose", "F value"], 92.000, 3)
check_pub(a2["supp:dose", "F value"], 4.107, 3)
src_tg <- "datasets::ToothGrowth (Crampton, 1947); F clasica supp 15.572, dose 92.000, supp:dose 4.107 (gl 1, 2, 2 y 54), disenio equilibrado; Welch-James con WRS2::t2way(tr = 0)"
for (tm in c("supp", "dose", "supp:dose")) {
  add("toothgrowth", "dos_factores_clasica", paste0("F_", tm), a2[tm, "F value"], 1e-8,
      paste("car", pv("car")), c(supp = "15.572", dose = "92.000", `supp:dose` = "4.107")[tm], src_tg)
}
t2 <- WRS2::t2way(len ~ supp * dose, data = transform(tg, dose = factor(dose)), tr = 0)
add("toothgrowth", "welch_james", "Q_supp", t2$Qa, 1e-8, paste("WRS2", pv("WRS2")), "", src_tg)
add("toothgrowth", "welch_james", "Q_dose", t2$Qb, 1e-8, paste("WRS2", pv("WRS2")), "", src_tg)
add("toothgrowth", "welch_james", "Q_supp:dose", t2$Qab, 1e-8, paste("WRS2", pv("WRS2")), "", src_tg)

## --- 5. Gafas de cerveza (Field, Miles y Field, 2012; WRS2::goggles) ---------
gg <- WRS2::goggles
w(gg, "goggles.csv")
g2 <- car::Anova(stats::lm(attractiveness ~ gender * alcohol, gg), type = 2)
check_pub(g2["gender", "F value"], 2.03, 2); check_pub(g2["alcohol", "F value"], 20.07, 2)
check_pub(g2["gender:alcohol", "F value"], 11.91, 2)
src_gg <- "WRS2::goggles = Field, Miles y Field (2012), cap. 12: F(1, 42) = 2.03, F(2, 42) = 20.07, F(2, 42) = 11.91"
for (tm in c("gender", "alcohol", "gender:alcohol")) {
  add("goggles", "dos_factores_clasica", paste0("F_", tm), g2[tm, "F value"], 1e-8,
      paste("car", pv("car")), c(gender = "2.03", alcohol = "20.07", `gender:alcohol` = "11.91")[tm], src_gg)
}
t2g <- WRS2::t2way(attractiveness ~ gender * alcohol, data = gg, tr = 0)
add("goggles", "welch_james", "Q_gender", t2g$Qa, 1e-8, paste("WRS2", pv("WRS2")), "", src_gg)
add("goggles", "welch_james", "Q_alcohol", t2g$Qb, 1e-8, paste("WRS2", pv("WRS2")), "", src_gg)
add("goggles", "welch_james", "Q_gender:alcohol", t2g$Qab, 1e-8, paste("WRS2", pv("WRS2")), "", src_gg)

## --- 6. Viagra (Field et al., 2012; WRS2::viagra): un factor ------------------
vg <- WRS2::viagra
w(vg, "viagra.csv")
src_vg <- "WRS2::viagra = Field, Miles y Field (2012), cap. 10; Mair y Wilcox (2020) para t1way y lincon"
ov <- stats::anova(stats::lm(libido ~ dose, vg))
check_pub(ov$`F value`[1], 5.12, 2)
owv <- stats::oneway.test(libido ~ dose, vg)
check_pub(owv$statistic, 4.32, 2); check_pub(owv$parameter[2], 7.94, 2)
add("viagra", "welch_anova", "F", owv$statistic, 1e-8, paste("stats", getRversion()), "4.32", paste(src_vg, "; Welch F(2, 7.94) = 4.32"))
add("viagra", "welch_anova", "gl2", owv$parameter[2], 1e-8, paste("stats", getRversion()), "7.94", src_vg)
t1 <- WRS2::t1way(libido ~ dose, vg, tr = 0.2)
add("viagra", "anova_recortada", "F", t1$test, 1e-8, paste("WRS2", pv("WRS2")), "", src_vg)
add("viagra", "anova_recortada", "gl2", t1$df2, 1e-8, paste("WRS2", pv("WRS2")), "", src_vg)
add("viagra", "anova_recortada", "p", t1$p.value, 1e-8, paste("WRS2", pv("WRS2")), "", src_vg)
lc <- WRS2::lincon(libido ~ dose, vg, tr = 0.2, method = "holm")$comp
lv <- levels(vg$dose)
for (i in seq_len(nrow(lc))) {
  nm <- paste0(lv[lc[i, 2]], "-", lv[lc[i, 1]])
  add("viagra", "yuen_holm", paste0("dif_", nm), -lc[i, "psihat"], 1e-8, paste("WRS2", pv("WRS2")), "", src_vg)
  add("viagra", "yuen_holm", paste0("p_holm_", nm), lc[i, "p.value"], 1e-8, paste("WRS2", pv("WRS2")), "", src_vg)
}
ghv <- PMCMRplus::gamesHowellTest(libido ~ dose, vg)$p.value
add("viagra", "games_howell", "p_high-placebo", ghv["high", "placebo"], 1e-6, paste("PMCMRplus", pv("PMCMRplus")), "", src_vg)

## --- 7. Hollander y Wolfe (1973): Wilcoxon (ejemplos de ?wilcox.test) --------
hw1 <- data.frame(paciente = rep(paste0("p", 1:9), 2),
                  visita = rep(c("primera", "segunda"), each = 9),
                  hamilton = c(1.83, 0.50, 1.62, 2.48, 1.68, 1.88, 1.55, 3.06, 1.30,
                               0.878, 0.647, 0.598, 2.05, 1.06, 1.29, 1.06, 3.14, 1.29))
w(hw1, "hollander_wolfe_depresion.csv")
x <- hw1$hamilton[1:9]; y <- hw1$hamilton[10:18]
wp <- stats::wilcox.test(y, x, paired = TRUE, conf.int = TRUE)
check_pub(stats::wilcox.test(x, y, paired = TRUE, alternative = "greater")$p.value, 0.01953, 5)
src_hw1 <- "Hollander y Wolfe (1973), p. 29; ejemplo de ?wilcox.test (R): V = 40, p unilateral = 0.01953 (bilateral el doble)"
add("hw_depresion", "pareado_rangos", "p", wp$p.value, 1e-8, paste("stats", getRversion()), "0.01953 x 2", src_hw1)
add("hw_depresion", "pareado_rangos", "estimacion", wp$estimate, 1e-8, paste("stats", getRversion()), "", src_hw1)
add("hw_depresion", "pareado_rangos", "ic_bajo", wp$conf.int[1], 1e-8, paste("stats", getRversion()), "", src_hw1)
add("hw_depresion", "pareado_rangos", "ic_alto", wp$conf.int[2], 1e-8, paste("stats", getRversion()), "", src_hw1)
hw2 <- data.frame(grupo = rep(c("normal", "hidropesia"), c(10, 5)),
                  permeabilidad = c(0.80, 0.83, 1.89, 1.04, 1.45, 1.38, 1.91, 1.64, 0.73, 1.46,
                                    1.15, 0.88, 0.90, 0.74, 1.21))
w(hw2, "hollander_wolfe_permeabilidad.csv")
a <- hw2$permeabilidad[1:10]; b <- hw2$permeabilidad[11:15]
check_pub(stats::wilcox.test(a, b, alternative = "greater")$p.value, 0.1272, 4)
w2 <- stats::wilcox.test(b, a, conf.int = TRUE)
src_hw2 <- "Hollander y Wolfe (1973), p. 69; ejemplo de ?wilcox.test (R): W = 35, p unilateral = 0.1272"
add("hw_permeabilidad", "mann_whitney", "p", w2$p.value, 1e-8, paste("stats", getRversion()), "0.1272 x 2", src_hw2)
add("hw_permeabilidad", "mann_whitney", "estimacion", w2$estimate, 1e-8, paste("stats", getRversion()), "", src_hw2)
add("hw_permeabilidad", "mann_whitney", "ic_bajo", w2$conf.int[1], 1e-8, paste("stats", getRversion()), "", src_hw2)
add("hw_permeabilidad", "mann_whitney", "ic_alto", w2$conf.int[2], 1e-8, paste("stats", getRversion()), "", src_hw2)

## --- 8. Arañas (Field et al., 2012; WRS2::spider): Yuen y AKP ----------------
sp <- WRS2::spider
w(sp, "spider.csv")
src_sp <- "WRS2::spider = Field, Miles y Field (2012); Mair y Wilcox (2020) para yuen y akp.effect"
yu <- WRS2::yuen(Anxiety ~ Group, data = sp)
lvs <- levels(sp$Group)
add("spider", "yuen", "dif", -yu$diff, 1e-8, paste("WRS2", pv("WRS2")), "", paste(src_sp, "; dif =", lvs[2], "-", lvs[1]))
add("spider", "yuen", "t", yu$test, 1e-8, paste("WRS2", pv("WRS2")), "", src_sp)
add("spider", "yuen", "gl", yu$df, 1e-8, paste("WRS2", pv("WRS2")), "", src_sp)
add("spider", "yuen", "p", yu$p.value, 1e-8, paste("WRS2", pv("WRS2")), "", src_sp)
ak <- WRS2::akp.effect(Anxiety ~ Group, data = sp, EQVAR = TRUE)
add("spider", "yuen", "akp", -ak$AKPeffect, 1e-8, paste("WRS2", pv("WRS2")), "", src_sp)

out <- do.call(rbind, rows)
w(out, "esperados.csv")
cat(nrow(out), "valores en", file.path(here, "esperados.csv"), "\n")
