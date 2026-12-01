## ---------------------------------------------------------------------------
## i18n_guion_censored.R -- texts of the section of the reproducible R script
## for the censored values analysed with survival methods
## (rscript_censored.R). (UTF-8)
##
## Loaded after i18n.R, which defines the dictionary this file extends.
## ---------------------------------------------------------------------------

I18N <- c(I18N, list(

  ## the section (rscript_register(id = "censored_surv"))
  rs_sec_censored_surv = c(es = "Censurados con métodos de supervivencia: Kaplan-Meier o Turnbull, mediana, media de Kaplan-Meier, Peto-Peto global y por pares, y ajuste",
      en = "Censored values with survival methods: Kaplan-Meier or Turnbull, median, Kaplan-Meier mean, Peto-Peto test overall and by pairs, and adjustment"),

  ## what it does not redo
  rs_lim_cens_surv_check = c(es = "con varios límites de detección, la comprobación interna con el algoritmo EM de Turnbull (columna Check): el guion da la forma cerrada del estimador, la que usa Numora para sus números",
      en = "with several detection limits, the internal check with Turnbull's EM algorithm (column Check): the script gives the closed form of the estimator, the one Numora uses for its numbers"),
  rs_lim_cens_surv_notes = c(es = "las notas que acompañan a los censurados (mediana por debajo del menor valor medido, media que es solo una cota superior): en el guion son Median = NA y Mean_upper_bound = TRUE",
      en = "the notes that go with the censored values (median below the smallest measured value, mean that is only an upper bound): in the script they are Median = NA and Mean_upper_bound = TRUE")
))
