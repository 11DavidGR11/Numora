## N13 (Numora 2.6.0): when do Welch's ANOVA and Games-Howell reject too often
## with a small group among larger ones?  Normal data, no effect, equal SD
## (and the S22 pattern: the small group noisier). 20000 replicates per design.
## The rejection rate of the global test (stats::oneway.test, var.equal =
## FALSE, as the app), the familywise error of Games-Howell (every pair) and of
## Welch + Holm against the first group (the control family), and of
## Welch's t for two groups. Expected 0.05; with 20000 replicates the Monte
## Carlo SE is 0.0015, so 0.047-0.053 is compatible with 0.05.
##
##   Rscript Developer/Numora/tests/simulation/n13/n13_sim.R
library(parallel)
designs <- list(
  "3/3/3"         = c(3, 3, 3),
  "3/3/6"         = c(3, 3, 6),
  "3/4/4"         = c(3, 4, 4),
  "3/5/5"         = c(3, 5, 5),
  "3/6/6"         = c(3, 6, 6),
  "3/8/8"         = c(3, 8, 8),
  "3/12/12"       = c(3, 12, 12),
  "3/5/8/12"      = c(3, 5, 8, 12),
  "3/3/12/12"     = c(3, 3, 12, 12),
  "3/6/6/6"       = c(3, 6, 6, 6),
  "3/6/9"         = c(3, 6, 9),
  "2/6/6"         = c(2, 6, 6),
  "4/4/8"         = c(4, 4, 8),
  "4/8/12"        = c(4, 8, 12),
  "4/6/8/10"      = c(4, 6, 8, 10),
  "5/10/15"       = c(5, 10, 15),
  "2 groups 3/6"  = c(3, 6),
  "2 groups 3/12" = c(3, 12))
sds <- list(equal = function(n) rep(1, length(n)),
            small_noisy = function(n) c(2, rep(1, length(n) - 1)))
grid <- expand.grid(design = names(designs), sd = names(sds),
                    stringsAsFactors = FALSE)
one <- function(i) {
  n <- designs[[grid$design[i]]]; s <- sds[[grid$sd[i]]](n)
  k <- length(n); R <- 20000
  set.seed(20261001 + i)
  g <- factor(rep(seq_len(k), n))
  pairs <- utils::combn(k, 2)
  gh_any <- ctl_any <- glob <- logical(R)
  for (r in seq_len(R)) {
    y <- stats::rnorm(sum(n), 0, rep(s, n))
    parts <- split(y, g)
    m <- vapply(parts, mean, 0); v <- vapply(parts, stats::var, 0) / n
    pw <- function(a, b) {
      se <- sqrt(v[a] + v[b]); t <- (m[b] - m[a]) / se
      df <- (v[a] + v[b])^2 / (v[a]^2 / (n[a] - 1) + v[b]^2 / (n[b] - 1))
      c(t = unname(t), df = unname(df))
    }
    if (k == 2) {
      x <- pw(1, 2)
      glob[r] <- 2 * stats::pt(-abs(x[1]), x[2]) < 0.05
      next
    }
    glob[r] <- stats::oneway.test(y ~ g)$p.value < 0.05
    ph <- apply(pairs, 2, function(p) {
      x <- pw(p[1], p[2])
      stats::ptukey(abs(x[1]) * sqrt(2), k, x[2], lower.tail = FALSE)
    })
    gh_any[r] <- any(ph < 0.05)
    pc <- vapply(2:k, function(j) {
      x <- pw(1, j); 2 * stats::pt(-abs(x[1]), x[2])
    }, 0)
    ctl_any[r] <- any(stats::p.adjust(pc, "holm") < 0.05)
  }
  data.frame(design = grid$design[i], sd = grid$sd[i],
             n_min = min(n), ratio = max(n) / min(n),
             global = mean(glob),
             gh_fwer = if (k > 2) mean(gh_any) else NA,
             ctl_fwer = if (k > 2) mean(ctl_any) else NA)
}
cl <- makeCluster(min(22, nrow(grid)))
clusterExport(cl, c("grid", "designs", "sds"))
res <- parLapply(cl, seq_len(nrow(grid)), one)
stopCluster(cl)
out <- do.call(rbind, res)
out <- out[order(out$sd, out$n_min, out$ratio), ]
cat("N13 -- Welch / Games-Howell with a small group, 20000 replicates, normal, null\n")
cat("R", paste(R.version$major, R.version$minor, sep = "."), "\n\n")
print(format(out, digits = 3), row.names = FALSE)
