## ---------------------------------------------------------------------------
## test-publicados.R -- ejemplos publicados con su resultado (N14). (UTF-8)
##
## Los datos y los valores esperados están en tests/fixtures/publicados/ (ver
## su LEEME.md): conjuntos clásicos de R (datasets::) y de libros (Field et al.,
## 2012; Hollander y Wolfe, 1973; Mair y Wilcox, 2020, por WRS2), y cada valor
## calculado con un paquete independiente de Numora y, cuando está publicado,
## comprobado contra el número del libro o de la ayuda de R
## (generar_esperados.R). Esta prueba solo lee los CSV: no necesita esos
## paquetes. Se llama a las funciones del motor que usa la app.
## ---------------------------------------------------------------------------

pub_dir <- file.path("..", "fixtures", "publicados")
pub_data <- function(name) {
  utils::read.csv(file.path(pub_dir, name), stringsAsFactors = FALSE,
                  check.names = FALSE, encoding = "UTF-8")
}
pub_exp <- utils::read.csv(file.path(pub_dir, "esperados.csv"),
                           stringsAsFactors = FALSE, encoding = "UTF-8")

#' Comprueba un valor de Numora contra su fila de esperados.csv (tolerancia
#' relativa de la columna tolerancia; absoluta cerca de cero).
expect_pub <- function(value, caso, analisis, magnitud) {
  r <- pub_exp[pub_exp$caso == caso & pub_exp$analisis == analisis &
                 pub_exp$magnitud == magnitud, ]
  stopifnot(nrow(r) == 1)
  e <- as.numeric(r$esperado)
  tol <- max(r$tolerancia * abs(e), r$tolerancia)
  expect_true(is.finite(value) && abs(value - e) <= tol,
              info = sprintf("%s / %s / %s: Numora %.10g, referencia %.10g (%s)",
                             caso, analisis, magnitud, value, e, r$origen))
}

#' La fila de un par en una tabla de comparaciones, con el signo de b - a.
pair_row <- function(tab, a, b) {
  i <- which(tab$Group_1 == a & tab$Group_2 == b)
  if (length(i) == 1) return(list(row = tab[i, ], sign = 1))
  i <- which(tab$Group_1 == b & tab$Group_2 == a)
  stopifnot(length(i) == 1)
  list(row = tab[i, ], sign = -1)
}

test_that("los valores esperados están todos y con su fuente", {
  expect_true(nrow(pub_exp) >= 50)
  expect_true(all(nzchar(pub_exp$fuente)))
  expect_true(all(is.finite(as.numeric(pub_exp$esperado))))
})

test_that("sleep (Student, 1908): t pareado y t de Welch como en la ayuda de R", {
  sl <- pub_data("sleep.csv")
  px <- paired_analysis(sl, "extra", "group", "ID", reference = "droga1")
  ct <- px$contrasts
  expect_identical(ct$Contrast, "droga2 − droga1")
  expect_pub(ct$Estimate / ct$SE, "sleep", "pareado_media", "t")
  expect_pub(ct$Estimate, "sleep", "pareado_media", "estimacion")
  expect_pub(ct$P_value, "sleep", "pareado_media", "p")

  g <- analyse_family(sl, "extra", "group", n_perm = 0, reference = "droga1")$global
  expect_pub(g$Statistic, "sleep", "welch_t", "t")
  expect_pub(g$df1, "sleep", "welch_t", "gl")
  expect_pub(g$P_value, "sleep", "welch_t", "p")
  expect_pub(g$CI_low, "sleep", "welch_t", "ic_bajo")
  expect_pub(g$CI_high, "sleep", "welch_t", "ic_alto")
})

test_that("PlantGrowth (Dobson, 1983): Welch, Games-Howell (PMCMRplus) y omega² (MBESS)", {
  pg <- pub_data("plantgrowth.csv")
  f <- analyse_family(pg, "weight", "group", n_perm = 0, reference = "ctrl")
  g <- f$global
  expect_pub(g$Statistic, "plantgrowth", "welch_anova", "F")
  expect_pub(g$df2, "plantgrowth", "welch_anova", "gl2")
  expect_pub(g$P_value, "plantgrowth", "welch_anova", "p")
  expect_identical(g$ES_type, "omega2_welch")
  expect_pub(g$ES_low, "plantgrowth", "welch_anova", "omega2_ic_bajo")
  expect_pub(g$ES_high, "plantgrowth", "welch_anova", "omega2_ic_alto")
  for (pr in list(c("ctrl", "trt1"), c("ctrl", "trt2"), c("trt1", "trt2"))) {
    x <- pair_row(f$posthoc, pr[1], pr[2])
    expect_pub(x$row$P_adjusted, "plantgrowth", "games_howell",
               paste0("p_", pr[2], "-", pr[1]))
  }
})

test_that("InsectSprays (Beall, 1942): Kruskal-Wallis como en la ayuda de R", {
  g <- analyse_family(pub_data("insectsprays.csv"), "count", "spray",
                      estimand = "rank", n_perm = 0)$global
  expect_pub(g$Statistic, "insectsprays", "kruskal", "H")
  expect_pub(g$P_value, "insectsprays", "kruskal", "p")
})

#' La F clásica y el estadístico de Welch-James sin dividir (el Q de
#' WRS2::t2way): F · c, con c = r + 2A − 6A/(r + 2) y A = r(r + 2)/(3 gl2).
check_twoway <- function(tw, caso, terms) {
  tab <- tw$table
  expect_true(all(tab$Test_type == "welch_james"))
  for (i in seq_len(nrow(tab))) {
    tm <- terms[[tab$Term_key[i]]]
    expect_pub(tab$F_classical[i], caso, "dos_factores_clasica", paste0("F_", tm))
    r <- tab$Df[i]; A <- r * (r + 2) / (3 * tab$Df_res[i])
    expect_pub(tab$F_value[i] * (r + 2 * A - 6 * A / (r + 2)), caso, "welch_james",
               paste0("Q_", tm))
  }
}

test_that("ToothGrowth (Crampton, 1947): F clásica (car) y Welch-James (WRS2)", {
  tw <- two_way_anova(pub_data("toothgrowth.csv"), "len", "supp", "dose")
  check_twoway(tw, "toothgrowth", list(main1 = "supp", main2 = "dose",
                                       interaction = "supp:dose"))
})

test_that("gafas de cerveza (Field et al., 2012): F clásica del libro y Welch-James", {
  tw <- two_way_anova(pub_data("goggles.csv"), "attractiveness", "gender", "alcohol")
  check_twoway(tw, "goggles", list(main1 = "gender", main2 = "alcohol",
                                   interaction = "gender:alcohol"))
})

test_that("viagra (Field et al., 2012): Welch del libro, t1way y lincon (WRS2), Games-Howell", {
  vg <- pub_data("viagra.csv")
  g <- analyse_family(vg, "libido", "dose", n_perm = 0, reference = "placebo")
  expect_pub(g$global$Statistic, "viagra", "welch_anova", "F")
  expect_pub(g$global$df2, "viagra", "welch_anova", "gl2")
  x <- pair_row(g$posthoc, "placebo", "high")
  expect_pub(x$row$P_adjusted, "viagra", "games_howell", "p_high-placebo")

  tr <- analyse_family(vg, "libido", "dose", estimand = "trimmed", n_perm = 0,
                       reference = "placebo")
  expect_pub(tr$global$Statistic, "viagra", "anova_recortada", "F")
  expect_pub(tr$global$df2, "viagra", "anova_recortada", "gl2")
  expect_pub(tr$global$P_value, "viagra", "anova_recortada", "p")
  for (pr in list(c("placebo", "low"), c("placebo", "high"), c("low", "high"))) {
    x <- pair_row(tr$posthoc, pr[1], pr[2])
    nm <- paste0(pr[2], "-", pr[1])
    expect_pub(x$sign * x$row$Estimate, "viagra", "yuen_holm", paste0("dif_", nm))
    expect_pub(x$row$P_adjusted, "viagra", "yuen_holm", paste0("p_holm_", nm))
  }
})

test_that("Hollander y Wolfe (1973): Wilcoxon pareado y Mann-Whitney con su IC", {
  hw <- pub_data("hollander_wolfe_depresion.csv")
  ct <- paired_analysis(hw, "hamilton", "visita", "paciente", estimand = "rank",
                        reference = "primera")$contrasts
  expect_identical(ct$Contrast, "segunda − primera")
  expect_pub(ct$P_value, "hw_depresion", "pareado_rangos", "p")
  expect_pub(ct$Estimate, "hw_depresion", "pareado_rangos", "estimacion")
  expect_pub(ct$CI_low, "hw_depresion", "pareado_rangos", "ic_bajo")
  expect_pub(ct$CI_high, "hw_depresion", "pareado_rangos", "ic_alto")

  g <- analyse_family(pub_data("hollander_wolfe_permeabilidad.csv"), "permeabilidad",
                      "grupo", estimand = "rank", n_perm = 0, reference = "normal")$global
  expect_identical(g$Contrast, "hidropesia − normal")
  expect_pub(g$P_value, "hw_permeabilidad", "mann_whitney", "p")
  expect_pub(g$Estimate, "hw_permeabilidad", "mann_whitney", "estimacion")
  expect_pub(g$CI_low, "hw_permeabilidad", "mann_whitney", "ic_bajo")
  expect_pub(g$CI_high, "hw_permeabilidad", "mann_whitney", "ic_alto")
})

test_that("arañas (Field et al., 2012): Yuen y d de AKP como WRS2", {
  g <- analyse_family(pub_data("spider.csv"), "Anxiety", "Group",
                      estimand = "trimmed", n_perm = 0, reference = "Picture")$global
  expect_pub(g$Estimate, "spider", "yuen", "dif")
  expect_pub(g$Statistic, "spider", "yuen", "t")
  expect_pub(g$df1, "spider", "yuen", "gl")
  expect_pub(g$P_value, "spider", "yuen", "p")
  expect_pub(g$Effect_size, "spider", "yuen", "akp")
})
