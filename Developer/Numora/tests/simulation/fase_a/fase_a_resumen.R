## fase_a_resumen.R -- tablas legibles de fase_a_out.csv (ver fase_a_sim.R).
##   Rscript Developer/Numora/tests/simulation/fase_a/fase_a_resumen.R [fichero.csv]
args <- commandArgs(trailingOnly = TRUE)
here <- {
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grepl("^--file=", a)])
  if (length(f)) dirname(normalizePath(f)) else getwd()
}
f <- if (length(args)) args[1] else file.path(here, "fase_a_out.csv")
r <- utils::read.csv(f, stringsAsFactors = FALSE)
meths <- c("naive", "gls", "gls_eq", "gls_neff", "gls_up", "gls_up_neff", "batch", "nw")
wide <- function(x, value, rows) {
  x$key <- do.call(paste, c(x[rows], sep = " "))
  out <- stats::reshape(x[c("key", "method", value)], idvar = "key",
                        timevar = "method", direction = "wide")
  names(out) <- sub(paste0("^", value, "\\."), "", names(out))
  out[c("key", intersect(meths, names(out)))]
}
show <- function(title, x) {
  cat("\n## ", title, "\n", sep = "")
  num <- vapply(x, is.numeric, TRUE)
  x[num] <- lapply(x[num], function(v) sprintf("%.3f", v))
  print(x, row.names = FALSE)
}
null2 <- r[r$k == 2 & r$delta == 0 & r$drift == 0, ]
null2 <- null2[order(null2$sdr, null2$spacing, null2$rho, null2$n), ]
show("Error de tipo I, dos etapas (sdr spacing rho n)",
     wide(null2, "reject", c("sdr", "spacing", "rho", "n")))
show("Cobertura del IC 95 %, dos etapas",
     wide(null2, "cover", c("sdr", "spacing", "rho", "n")))
fails <- unique(null2[c("sdr", "spacing", "rho", "n", "gls_fail", "r_boundary")])
show("GLS que no converge / r > 0,95", fails)
k3 <- r[r$k == 3, ]
show("Tres etapas: error por familia (Holm)", wide(k3, "fwer", c("sdr", "rho", "n")))
pw <- r[r$delta != 0, ]
show("Potencia con 1 DE (rho n)", wide(pw, "reject", c("rho", "n")))
show("Anchura mediana del IC con 1 DE", wide(pw, "width", c("rho", "n")))
dr <- r[r$drift != 0, ]
show("Deriva sin efecto de la etapa: 'significativo' (drift)", wide(dr, "reject", "drift"))
