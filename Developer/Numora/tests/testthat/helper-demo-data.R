## ---------------------------------------------------------------------------
## helper-demo-data.R -- a synthetic dataset for the tests (it was the
## demonstration data of the application until Numora 2.5.0).
##
## Every value produced here is artificial, drawn from a random number generator
## with a fixed seed. It comes from no real experiment, measurement, patient,
## sample or project, and nothing about one can be inferred from it. The column
## names are deliberately generic.
##
## The dataset is built to exercise every part of the statistical engine:
##
##   * two crossed factors, so the factorial module has something to fit
##   * an UNBALANCED design (different n per cell), like most real designs
##   * a sampling order inside each cell, for the autocorrelation diagnostic
##   * measurement_1  normal, homoscedastic, real effect  -> clean estimate
##   * measurement_2  normal, heteroscedastic             -> why Welch pools nothing
##   * measurement_3  strongly skewed                     -> robust sensitivity added
##   * measurement_4  pure noise, no effect               -> interval spanning zero
##   * a start-up transient in each cell                  -> exercises the filter
##   * scattered missing values                           -> exercises the checks
##
## Every row is a different synthetic unit, as in destructive sampling (a new
## bottle opened at each time): sample_id never repeats, and `time` is the
## sampling order inside each cell (step 2 asks for a declaration that every
## row is an independent unit, stats_design.R).
## ---------------------------------------------------------------------------

# The source name the tests give these data.
DEMO_SOURCE_NAME <- "synthetic_demo_dataset"

#' Build the synthetic demonstration dataset.
#'
#' @param seed fixed so the dataset is identical on every machine.
#' @return a data frame in long format.
make_demo_data <- function(seed = 505) {

  old <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit({
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  }, add = TRUE)

  set.seed(seed)

  groups     <- c("G1", "G2")          # first factor, plain labels
  conditions <- c("4", "10", "18")     # second factor, numeric-looking on
                                       # purpose: it must be ordered
                                       # 4 < 10 < 18, not alphabetically as
                                       # 10 < 18 < 4

  rows <- list()
  counter <- 0L

  for (g in groups) {
    for (cond in conditions) {

      n <- sample(7:13, 1)             # unbalanced cells
      cval <- as.numeric(cond)

      ## measurement_1: clear effect of the condition, equal variances
      m1 <- 50 + 1.4 * cval + ifelse(g == "G2", 6, 0) + rnorm(n, 0, 3)

      ## measurement_2: same effect, but the variance grows with the condition
      m2 <- 20 + 0.8 * cval + rnorm(n, 0, 0.5 + 0.45 * cval)

      ## measurement_3: skewed, so normality is clearly violated
      m3 <- rlnorm(n, meanlog = log(5 + 0.15 * cval), sdlog = 0.55)

      ## measurement_4: no effect at all
      m4 <- rnorm(n, 100, 18)

      ## start-up transient: the first two samples of every cell are off.
      ## This is what the intra-group stability filter is meant to remove.
      m1[1:2] <- m1[1:2] - runif(2, 12, 20)
      m2[1:2] <- m2[1:2] + runif(2, 8, 14)

      ## serial correlation: a smooth drift shared by consecutive samples, so
      ## the lag-1 diagnostic has something to see.
      m1 <- m1 + cumsum(rnorm(n, 0, 1.1))

      idx <- counter + seq_len(n)
      counter <- counter + n

      rows[[length(rows) + 1L]] <- data.frame(
        sample_id     = sprintf("S%03d", idx),
        group         = g,
        condition     = cond,
        time          = seq_len(n),        # sampling order inside the cell
        replicate     = seq_len(n),
        measurement_1 = round(m1, 3),
        measurement_2 = round(m2, 3),
        measurement_3 = round(m3, 3),
        measurement_4 = round(m4, 3),
        stringsAsFactors = FALSE
      )
    }
  }

  dat <- do.call(rbind, rows)
  rownames(dat) <- NULL

  ## scattered missing values (about 4% of the response cells)
  for (v in paste0("measurement_", 1:4)) {
    na_idx <- sample(seq_len(nrow(dat)), size = round(0.04 * nrow(dat)))
    dat[na_idx, v] <- NA_real_
  }

  dat
}
