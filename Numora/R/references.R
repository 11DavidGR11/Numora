## ---------------------------------------------------------------------------
## references.R -- bibliographic references and the citations of the report.
## (UTF-8)
##
## Every procedure that produced a number in the report cites its sources by
## KEY (welch1938, games1976...). The full references (APA 7) live here, once,
## and the report lists at the end only the ones it cited, so the references
## always travel inside the report file. A procedure the analysis did not run
## cites nothing: report_procedures() reads the state, not the options.
##
## Each entry: apa (APA 7 text without the DOI link), doi (without
## https://doi.org/), url (only when there is no DOI) and kind (article, book,
## chapter, software). The DOIs were checked against Crossref
## (research/refs_numora.json); Holm (1979) and Iglewicz & Hoaglin (1993) have
## no DOI and are cited without one. Cohen (1988) is the second edition as
## Lawrence Erlbaum Associates published it, also without a DOI: the DOI
## 10.4324/9780203771587 belongs to the 2013 Routledge reissue, a different
## year, and the citation "(Cohen, 1988)" names the 1988 edition.
##
## The explanations of the interface (explain.R) cite with the same "(Author,
## year)" form; EXPLAIN_REFS names the key of each work they cite, and the
## explanation panel lists the full references from this registry.
##
## In the text, every citation is "(Author, year)" with an internal anchor to
## its entry in the list (#ref-<key>). The DOI is printed as text, never as a
## link: the report does not point to any network resource.
## ---------------------------------------------------------------------------

REFS <- list()
REF_KINDS <- c("article", "book", "chapter", "software")

#' Add or replace references: register_refs(key = list(apa = , doi = ), ...).
register_refs <- function(...) {
  x <- list(...)
  if (length(x) == 1 && is.null(names(x)) && is.list(x[[1]])) x <- x[[1]]
  for (k in names(x)) {
    r <- x[[k]]
    stopifnot(grepl("^[a-z][a-z0-9]*$", k), is.character(r$apa), nzchar(r$apa))
    new <- list(apa = r$apa, doi = if (is.null(r$doi)) "" else r$doi,
                url = if (is.null(r$url)) "" else r$url,
                kind = if (is.null(r$kind)) "article" else r$kind)
    stopifnot(new$kind %in% REF_KINDS, !grepl("^https?://", new$doi))
    REFS[[k]] <<- new
  }
  invisible(names(x))
}

## --- the registry -------------------------------------------------------------

register_refs(
  welch1938 = list(apa = "Welch, B. L. (1938). The significance of the difference between two means when the population variances are unequal. Biometrika, 29(3–4), 350–362.", doi = "10.1093/biomet/29.3-4.350"),
  welch1947 = list(apa = "Welch, B. L. (1947). The generalization of \"Student's\" problem when several different population variances are involved. Biometrika, 34(1–2), 28–35.", doi = "10.1093/biomet/34.1-2.28"),
  welch1951 = list(apa = "Welch, B. L. (1951). On the comparison of several mean values: An alternative approach. Biometrika, 38(3–4), 330–336.", doi = "10.1093/biomet/38.3-4.330"),
  satterthwaite1946 = list(apa = "Satterthwaite, F. E. (1946). An approximate distribution of estimates of variance components. Biometrics Bulletin, 2(6), 110–114.", doi = "10.2307/3002019"),
  delacre2017 = list(apa = "Delacre, M., Lakens, D., & Leys, C. (2017). Why psychologists should by default use Welch's t-test instead of Student's t-test. International Review of Social Psychology, 30(1), 92–101.", doi = "10.5334/irsp.82"),
  delacre2019 = list(apa = "Delacre, M., Leys, C., Mora, Y. L., & Lakens, D. (2019). Taking parametric assumptions seriously: Arguments for the use of Welch's F-test instead of the classical F-test in one-way ANOVA. International Review of Social Psychology, 32(1), Article 13.", doi = "10.5334/irsp.198"),
  games1976 = list(apa = "Games, P. A., & Howell, J. F. (1976). Pairwise multiple comparison procedures with unequal N's and/or variances: A Monte Carlo study. Journal of Educational Statistics, 1(2), 113–125.", doi = "10.3102/10769986001002113"),
  yuen1974 = list(apa = "Yuen, K. K. (1974). The two-sample trimmed t for unequal population variances. Biometrika, 61(1), 165–170.", doi = "10.1093/biomet/61.1.165"),
  wilcox2017 = list(apa = "Wilcox, R. R. (2017). Introduction to robust estimation and hypothesis testing (4th ed.). Elsevier.", kind = "book"),
  holm1979 = list(apa = "Holm, S. (1979). A simple sequentially rejective multiple test procedure. Scandinavian Journal of Statistics, 6(2), 65–70.", url = "https://www.jstor.org/stable/4615733"),
  benjamini1995 = list(apa = "Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. Journal of the Royal Statistical Society Series B: Statistical Methodology, 57(1), 289–300.", doi = "10.1111/j.2517-6161.1995.tb02031.x"),
  dunn1961 = list(apa = "Dunn, O. J. (1961). Multiple comparisons among means. Journal of the American Statistical Association, 56(293), 52–64.", doi = "10.1080/01621459.1961.10482090"),
  dunnett1955 = list(apa = "Dunnett, C. W. (1955). A multiple comparison procedure for comparing several treatments with a control. Journal of the American Statistical Association, 50(272), 1096–1121.", doi = "10.1080/01621459.1955.10501294"),
  benjamini2005 = list(apa = "Benjamini, Y., & Yekutieli, D. (2005). False discovery rate–adjusted multiple confidence intervals for selected parameters. Journal of the American Statistical Association, 100(469), 71–81.", doi = "10.1198/016214504000001907"),
  strassburger2008 = list(apa = "Strassburger, K., & Bretz, F. (2008). Compatible simultaneous lower confidence bounds for the Holm procedure and other Bonferroni-based closed tests. Statistics in Medicine, 27(24), 4914–4927.", doi = "10.1002/sim.3338"),
  wilcoxon1945 = list(apa = "Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics Bulletin, 1(6), 80–83.", doi = "10.2307/3001968"),
  mann1947 = list(apa = "Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random variables is stochastically larger than the other. The Annals of Mathematical Statistics, 18(1), 50–60.", doi = "10.1214/aoms/1177730491"),
  kruskal1952 = list(apa = "Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion variance analysis. Journal of the American Statistical Association, 47(260), 583–621.", doi = "10.1080/01621459.1952.10483441"),
  holliger2016 = list(apa = "Holliger, C., Alves, M., Andrade, D., Angelidaki, I., Astals, S., Baier, U., Bougrier, C., Buffière, P., Carballa, M., de Wilde, V., Ebertseder, F., Fernández, B., Ficara, E., Fotidis, I., Frigon, J.-C., de Laclos, H. F., Ghasimi, D. S. M., Hack, G., Hartel, M., … Wierinck, I. (2016). Towards a standardization of biomethane potential tests. Water Science and Technology, 74(11), 2515–2522.", doi = "10.2166/wst.2016.336"),
  hodges1963 = list(apa = "Hodges, J. L., & Lehmann, E. L. (1963). Estimates of location based on rank tests. The Annals of Mathematical Statistics, 34(2), 598–611.", doi = "10.1214/aoms/1177704172"),
  bauer1972 = list(apa = "Bauer, D. F. (1972). Constructing confidence sets using rank statistics. Journal of the American Statistical Association, 67(339), 687–690.", doi = "10.1080/01621459.1972.10481279"),
  hedges1981 = list(apa = "Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107–128.", doi = "10.3102/10769986006002107"),
  cumming2001 = list(apa = "Cumming, G., & Finch, S. (2001). A primer on the understanding, use, and calculation of confidence intervals that are based on central and noncentral distributions. Educational and Psychological Measurement, 61(4), 532–574.", doi = "10.1177/0013164401614002"),
  steiger2004 = list(apa = "Steiger, J. H. (2004). Beyond the F test: Effect size confidence intervals and tests of close fit in the analysis of variance and contrast analysis. Psychological Methods, 9(2), 164–182.", doi = "10.1037/1082-989X.9.2.164"),
  olejnik2003 = list(apa = "Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. Psychological Methods, 8(4), 434–447.", doi = "10.1037/1082-989X.8.4.434"),
  vargha2000 = list(apa = "Vargha, A., & Delaney, H. D. (2000). A critique and improvement of the CL common language effect size statistics of McGraw and Wong. Journal of Educational and Behavioral Statistics, 25(2), 101–132.", doi = "10.3102/10769986025002101"),
  cureton1956 = list(apa = "Cureton, E. E. (1956). Rank-biserial correlation. Psychometrika, 21(3), 287–290.", doi = "10.1007/BF02289138"),
  kerby2014 = list(apa = "Kerby, D. S. (2014). The simple difference formula: An approach to teaching nonparametric correlation. Comprehensive Psychology, 3, Article 11.IT.3.1.", doi = "10.2466/11.IT.3.1"),
  newcombe2006 = list(apa = "Newcombe, R. G. (2006). Confidence intervals for an effect size measure based on the Mann–Whitney statistic. Part 2: Asymptotic methods and evaluation. Statistics in Medicine, 25(4), 559–573.", doi = "10.1002/sim.2324"),
  helsel2012 = list(apa = "Helsel, D. R. (2012). Statistics for censored environmental data using Minitab and R (2nd ed.). John Wiley & Sons.", doi = "10.1002/9781118162729", kind = "book"),
  algina2005 = list(apa = "Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to Cohen's standardized mean difference effect size: A robust parameter and confidence interval in the two independent groups case. Psychological Methods, 10(3), 317–328.", doi = "10.1037/1082-989X.10.3.317"),
  efron1979 = list(apa = "Efron, B. (1979). Bootstrap methods: Another look at the jackknife. The Annals of Statistics, 7(1), 1–26.", doi = "10.1214/aos/1176344552"),
  efron1993 = list(apa = "Efron, B., & Tibshirani, R. J. (1993). An introduction to the bootstrap. Springer US.", doi = "10.1007/978-1-4899-4541-9", kind = "book"),
  cohen1988 = list(apa = "Cohen, J. (1988). Statistical power analysis for the behavioral sciences (2nd ed.). Lawrence Erlbaum Associates.", kind = "book"),
  langsrud2003 = list(apa = "Langsrud, Ø. (2003). ANOVA for unbalanced data: Use type II instead of type III sums of squares. Statistics and Computing, 13(2), 163–167.", doi = "10.1023/A:1023260610025"),
  johansen1980 = list(apa = "Johansen, S. (1980). The Welch–James approximation to the distribution of the residual sum of squares in a weighted linear regression. Biometrika, 67(1), 85–92.", doi = "10.1093/biomet/67.1.85"),
  keselman2003 = list(apa = "Keselman, H. J., Wilcox, R. R., & Lix, L. M. (2003). A generally robust approach to hypothesis testing in independent and correlated groups designs. Psychophysiology, 40(4), 586–596.", doi = "10.1111/1469-8986.00060"),
  shapiro1965 = list(apa = "Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3–4), 591–611.", doi = "10.1093/biomet/52.3-4.591"),
  royston1995 = list(apa = "Royston, P. (1995). Remark AS R94: A remark on algorithm AS 181: The W-test for normality. Applied Statistics, 44(4), 547–551.", doi = "10.2307/2986146"),
  brownforsythe1974 = list(apa = "Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364–367.", doi = "10.1080/01621459.1974.10482955"),
  joanes1998 = list(apa = "Joanes, D. N., & Gill, C. A. (1998). Comparing measures of sample skewness and kurtosis. Journal of the Royal Statistical Society: Series D (The Statistician), 47(1), 183–189.", doi = "10.1111/1467-9884.00122"),
  iglewicz1993 = list(apa = "Iglewicz, B., & Hoaglin, D. C. (1993). How to detect and handle outliers (ASQC Basic References in Quality Control: Statistical Techniques, Vol. 16). ASQC Quality Press.", kind = "book"),
  leys2013 = list(apa = "Leys, C., Ley, C., Klein, O., Bernard, P., & Licata, L. (2013). Detecting outliers: Do not use standard deviation around the mean, use absolute deviation around the median. Journal of Experimental Social Psychology, 49(4), 764–766.", doi = "10.1016/j.jesp.2013.03.013"),
  belsley1980 = list(apa = "Belsley, D. A., Kuh, E., & Welsch, R. E. (1980). Regression diagnostics. Wiley.", doi = "10.1002/0471725153", kind = "book"),
  bartlett1946 = list(apa = "Bartlett, M. S. (1946). On the theoretical specification and sampling properties of autocorrelated time-series. Journal of the Royal Statistical Society Series B: Statistical Methodology, 8(1), 27–41.", doi = "10.2307/2983611"),
  janssen1997 = list(apa = "Janssen, A. (1997). Studentized permutation tests for non-i.i.d. hypotheses and the generalized Behrens-Fisher problem. Statistics & Probability Letters, 36(1), 9–21.", doi = "10.1016/S0167-7152(97)00043-6"),
  chungromano2013 = list(apa = "Chung, E., & Romano, J. P. (2013). Exact and asymptotically robust permutation tests. The Annals of Statistics, 41(2), 484–507.", doi = "10.1214/13-AOS1090"),
  ernst2004 = list(apa = "Ernst, M. D. (2004). Permutation methods: A basis for exact inference. Statistical Science, 19(4), 676–685.", doi = "10.1214/088342304000000396"),
  phipson2010 = list(apa = "Phipson, B., & Smyth, G. K. (2010). Permutation p-values should never be zero: Calculating exact p-values when permutations are randomly drawn. Statistical Applications in Genetics and Molecular Biology, 9(1), Article 39.", doi = "10.2202/1544-6115.1585"),
  piepho2004 = list(apa = "Piepho, H.-P. (2004). An algorithm for a letter-based representation of all-pairwise comparisons. Journal of Computational and Graphical Statistics, 13(2), 456–466.", doi = "10.1198/1061860043515"),
  hurlbert1984 = list(apa = "Hurlbert, S. H. (1984). Pseudoreplication and the design of ecological field experiments. Ecological Monographs, 54(2), 187–211.", doi = "10.2307/1942661"),
  lazic2018 = list(apa = "Lazic, S. E., Clarke-Williams, C. J., & Munafò, M. R. (2018). What exactly is 'N' in cell culture and animal experiments? PLOS Biology, 16(4), Article e2005282.", doi = "10.1371/journal.pbio.2005282"),
  wasserstein2019 = list(apa = "Wasserstein, R. L., Schirm, A. L., & Lazar, N. A. (2019). Moving to a world beyond \"p < 0.05\". The American Statistician, 73(sup1), 1–19.", doi = "10.1080/00031305.2019.1583913"),
  fieller1954 = list(apa = "Fieller, E. C. (1954). Some problems in interval estimation. Journal of the Royal Statistical Society Series B: Statistical Methodology, 16(2), 175–185.", doi = "10.1111/j.2517-6161.1954.tb00159.x"),
  dilba2006 = list(apa = "Dilba, G., Bretz, F., & Guiard, V. (2006). Simultaneous confidence sets and confidence intervals for multiple ratios. Journal of Statistical Planning and Inference, 136(8), 2640–2658.", doi = "10.1016/j.jspi.2004.11.009"),
  schuirmann1987 = list(apa = "Schuirmann, D. J. (1987). A comparison of the two one-sided tests procedure and the power approach for assessing the equivalence of average bioavailability. Journal of Pharmacokinetics and Biopharmaceutics, 15(6), 657–680.", doi = "10.1007/BF01068419"),
  lakens2017 = list(apa = "Lakens, D. (2017). Equivalence tests: A practical primer for t tests, correlations, and meta-analyses. Social Psychological and Personality Science, 8(4), 355–362.", doi = "10.1177/1948550617697177"),
  lakens2022 = list(apa = "Lakens, D. (2022). Sample size justification. Collabra: Psychology, 8(1), Article 33267.", doi = "10.1525/collabra.33267"),
  weissgerber2015 = list(apa = "Weissgerber, T. L., Milic, N. M., Winham, S. J., & Garovic, V. D. (2015). Beyond bar and line graphs: Time for a new data presentation paradigm. PLOS Biology, 13(4), Article e1002128.", doi = "10.1371/journal.pbio.1002128")
)

#' Version and publication year of an installed package, falling back to the
#' values of the verified catalogue: the reference names the version that ran,
#' the same one the provenance table records.
pkg_version_year <- function(pkg, version, year) {
  d <- tryCatch(suppressWarnings(utils::packageDescription(pkg)),
                error = function(e) NULL)
  if (is.list(d)) {
    if (!is.null(d$Version)) version <- d$Version
    pub <- d[["Date/Publication"]]
    if (!is.null(pub) && grepl("^\\d{4}", pub)) year <- substr(pub, 1, 4)
  }
  list(version = version, year = year)
}

#' Software references, built from the running R and the installed packages.
software_refs <- function() {
  car <- pkg_version_year("car", "3.1-5", "2026")
  mcv <- pkg_version_year("multcompView", "0.1-12", "2026")
  list(
    rcore = list(
      apa = sprintf(paste("R Core Team. (%s). R: A language and environment for",
                          "statistical computing (Version %s) [Computer software].",
                          "R Foundation for Statistical Computing."),
                    R.version$year, paste(R.version$major, R.version$minor, sep = ".")),
      url = "https://www.R-project.org/", kind = "software"),
    car = list(
      apa = sprintf(paste("Fox, J., Weisberg, S., & Price, B. (%s). car: Companion",
                          "to applied regression (Version %s) [R package]. The R Foundation."),
                    car$year, car$version),
      doi = "10.32614/CRAN.package.car", kind = "software"),
    multcompview = list(
      apa = sprintf(paste("Graves, S., Piepho, H.-P., & Selzer, L. (%s). multcompView:",
                          "Visualizations of paired comparisons (Version %s) [R package].",
                          "The R Foundation."),
                    mcv$year, mcv$version),
      doi = "10.32614/CRAN.package.multcompView", kind = "software")
  )
}
## --- Tanda 3 (N20 censored values with survival methods, N21 two-stage
## procedures, N22 power): DOIs checked against the Crossref API on 02-10-2026.
register_refs(
  kaplan1958 = list(apa = "Kaplan, E. L., & Meier, P. (1958). Nonparametric estimation from incomplete observations. Journal of the American Statistical Association, 53(282), 457–481.", doi = "10.1080/01621459.1958.10501452"),
  turnbull1976 = list(apa = "Turnbull, B. W. (1976). The empirical distribution function with arbitrarily grouped, censored and truncated data. Journal of the Royal Statistical Society: Series B (Methodological), 38(3), 290–295.", doi = "10.1111/j.2517-6161.1976.tb01597.x"),
  peto1972 = list(apa = "Peto, R., & Peto, J. (1972). Asymptotically efficient rank invariant test procedures. Journal of the Royal Statistical Society: Series A (General), 135(2), 185–207.", doi = "10.2307/2344317"),
  harrington1982 = list(apa = "Harrington, D. P., & Fleming, T. R. (1982). A class of rank test procedures for censored survival data. Biometrika, 69(3), 553–566.", doi = "10.1093/biomet/69.3.553"),
  rochon2012 = list(apa = "Rochon, J., Gondan, M., & Kieser, M. (2012). To test or not to test: Preliminary assessment of normality when comparing two independent samples. BMC Medical Research Methodology, 12, Article 81.", doi = "10.1186/1471-2288-12-81"),
  arnold2011 = list(apa = "Arnold, B. F., Hogan, D. R., Colford, J. M., Jr., & Hubbard, A. E. (2011). Simulation methods to estimate design power: An overview for applied research. BMC Medical Research Methodology, 11, Article 94.", doi = "10.1186/1471-2288-11-94")
)
## --- end of Tanda 3

register_refs(software_refs())

#' Works cited by the explanations of the interface (explain.R), by explanation
#' key. The text cites "(Author, year)"; the panel lists the full references
#' from the registry (explain_refs(), explain_item()).
EXPLAIN_REFS <- list(
  effect_size = "newcombe2006",
  multiplicity = c("benjamini2005", "strassburger2008"),
  plot_groups = "weissgerber2015",
  control     = c("dunnett1955", "hasler2008"),
  pct_change  = c("dilba2006", "fieller1954"),
  equivalence = c("lakens2017", "schuirmann1987"),
  planning    = "lakens2022",
  small_n     = "wasserstein2019"
)

#' Tanda 3 (N22): works cited by the help of the planning page (power and
#' sample size, ui_tanda3.R), in the order of the reference list.
POWER_REFS <- c("cohen1988", "arnold2011", "lakens2022")

#' Full references (APA 7 with the DOI as text) cited by one explanation, in
#' the order of the reference list; character(0) if it cites none.
explain_refs <- function(key) {
  k <- EXPLAIN_REFS[[key]]
  k <- k[k %in% names(REFS)]
  if (!length(k)) return(character(0))
  ref_apa(k)[ref_order(k)]
}

## --- short citations: (Author, year) -------------------------------------------

#' Surnames (or group author) and year of an APA text: the authors are
#' everything before the first "(year)", without initials and "&".
ref_parse <- function(apa) {
  m <- regexpr("\\(\\d{4}\\)", apa)
  year <- if (m > 0) substr(apa, m + 1, m + 4) else "n.d."
  au <- if (m > 0) substr(apa, 1, m - 1) else apa
  tok <- trimws(strsplit(gsub("&", ",", au, fixed = TRUE), ",", fixed = TRUE)[[1]])
  tok <- tok[nzchar(tok)]
  ini <- grepl("^(\\p{L}{1,2}\\.[ -]?)+$", tok, perl = TRUE)
  list(surnames = sub("\\.$", "", tok[!ini]), year = year)
}

#' Short citation "Author, year" of each key (APA 7: one author, "A"; two,
#' "A & B"; three or more, "A et al."). An unknown key is returned as it is.
ref_cite <- function(keys) {
  vapply(keys, function(k) {
    r <- REFS[[k]]
    if (is.null(r)) return(k)
    p <- ref_parse(r$apa)
    s <- p$surnames
    au <- if (length(s) <= 1) s[1] else if (length(s) == 2) {
      paste(s[1], "&", s[2])
    } else paste(s[1], "et al.")
    paste0(au, ", ", p$year)
  }, character(1), USE.NAMES = FALSE)
}

#' HTML citation for the text of the report, "(A, 2019; B et al., 2020)",
#' each one an internal link to its entry in the list and in the order of that
#' list (APA 7, 8.12: "Efron, 1979" before "Efron & Tibshirani, 1993").
ref_cite_html <- function(keys) {
  keys <- unique(keys[!is.na(keys) & nzchar(keys)])
  if (!length(keys)) return("")
  txt <- ref_cite(keys)
  o <- ref_order(keys)
  paste0("(", paste0("<a href='#ref-", keys[o], "'>", html_escape(txt[o]), "</a>",
                     collapse = "; "), ")")
}

## --- the reference list --------------------------------------------------------

#' Full APA text of each key, with the DOI (or the URL) at the end as text.
ref_apa <- function(keys) {
  vapply(keys, function(k) {
    r <- REFS[[k]]
    if (is.null(r)) return(k)
    link <- if (nzchar(r$doi)) paste0("https://doi.org/", r$doi) else r$url
    if (nzchar(link)) paste(r$apa, link) else r$apa
  }, character(1), USE.NAMES = FALSE)
}

#' HTML reference list in alphabetical order, each entry with its anchor
#' (id='ref-<key>') for the citations of the text. The DOI is text, not a
#' link: the report points to no network resource.
refs_html <- function(keys) {
  keys <- unique(keys[!is.na(keys) & nzchar(keys)])
  if (!length(keys)) return("")
  txt <- ref_apa(keys)
  o <- ref_order(keys)
  paste0("<ul class='refs'>",
         paste0("<li id='ref-", keys[o], "'>", html_escape(txt[o]), "</li>",
                collapse = ""), "</ul>")
}

#' Alphabetical order of the reference list (by the full APA text).
ref_order <- function(keys) order(tolower(ref_apa(keys)))

#' Style of the sources and reference lists, shared by both report routes.
refs_css <- function() {
  paste("ul.sources { padding-left:1.2rem; font-size:.9rem; }",
        "ul.sources li { margin:.15rem 0; }",
        "ul.refs { list-style:none; padding:0; margin:.5rem 0; font-size:.9rem; }",
        "ul.refs li { padding-left:1.8em; text-indent:-1.8em; margin:.35rem 0; }",
        "ul.refs li:target { background:#fef9c3; }")
}

## --- what this analysis used ----------------------------------------------------

#' Sources of each test of the global table (also when it runs as the robust
#' counterpart). The label of each one is its dictionary entry "test_<name>".
TEST_REFS <- list(
  welch_t       = c("welch1938", "welch1947", "satterthwaite1946", "delacre2017"),
  welch_anova   = c("welch1951", "delacre2019"),
  yuen          = c("yuen1974", "wilcox2017"),
  trimmed_anova = "wilcox2017",
  mann_whitney  = c("wilcoxon1945", "mann1947"),
  kruskal       = "kruskal1952"
)

#' Sources of each effect size (label: dictionary entry "es_<type>").
ES_REFS <- list(
  # Interval: noncentral t at Welch's t; J only on the estimate, at the
  # Satterthwaite df of the average of the two variances.
  d_av             = c("cumming2001", "hedges1981", "satterthwaite1946"),
  akp_d            = "algina2005",
  prob_superiority = c("vargha2000", "cureton1956", "kerby2014", "newcombe2006"),
  omega2_welch     = c("olejnik2003", "steiger2004"),
  epsilon2_rank    = "kruskal1952"
)

#' Pairwise methods (the Method column of the pairwise table) and their label.
#' Welch with Holm is only run against a control: it shares that label.
POSTHOC_REFS <- list(
  "Games-Howell"        = list(label = "src_ph_games_howell", keys = "games1976"),
  "Welch (Holm)"        = list(label = "src_control",
                               keys = c("welch1938", "holm1979", "dunn1961", "strassburger2008")),
  "Yuen (Holm)"         = list(label = "src_ph_yuen_holm",
                               keys = c("yuen1974", "holm1979", "dunn1961", "strassburger2008")),
  "Mann-Whitney (Holm)" = list(label = "src_ph_mw_holm",
                               keys = c("mann1947", "hodges1963", "holm1979", "dunn1961")),
  # Numora 2.0.0: the maximum |t| against the control (NA-14) and Dunn's
  # test with its permutation p when Mann-Whitney cannot reach alpha (NA-4)
  "Welch (Dunnett)"     = list(label = "src_control_maxt",
                               keys = c("welch1938", "dunnett1955", "hasler2008", "westfall1993")),
  "Dunn (Holm)"         = list(label = "src_ph_dunn_holm",
                               keys = c("dunn1964", "holm1979", "ernst2004"))
)

#' Multiplicity adjustments within the hypothesis families.
ADJUST_REFS <- list(
  holm       = list(label = "src_adj_holm", keys = "holm1979"),
  BH         = list(label = "src_adj_bh", keys = "benjamini1995"),
  bonferroni = list(label = "src_adj_bonf", keys = "dunn1961")
)

#' The procedures behind the results of `state`, in the order the report
#' shows them.
#'
#' Reads what the engine actually ran, not the options: a test that was not
#' run, an interval that was not computed (a bootstrap below ten units per
#' group), a correction that was not applied or a module that is off cites
#' nothing.
#'
#' @return named list: names are dictionary keys (the label of each
#'   procedure), values the reference keys that support it.
report_procedures <- function(state) {
  out <- list()
  add <- function(label, keys) {
    if (length(keys)) out[[label]] <<- unique(c(out[[label]], keys))
  }
  fin <- function(x) !is.null(x) && any(is.finite(suppressWarnings(as.numeric(x))))
  st <- state
  ## --- Tanda 5 (02-10-2026): the complementary analyses (stats_tanda5.R) -----
  t5 <- st$tanda5
  if (!is.null(t5$agreement) && identical(t5$agreement$status, "ok")) {
    add("src_t5_agreement", c("bland1986", "bland1999"))
    if (isTRUE(t5$agreement$repeated)) add("src_t5_agreement_rep", c("bland2007", "zou2013"))
    else add("src_t5_agreement_ci", "carkeet2015")
  }
  if (!is.null(t5$partial)) add("src_t5_partial", c("baba2004", "fisher1915", "bonett2000", "holm1979"))
  if (!is.null(t5$friedman)) {
    add("src_t5_friedman", c("friedman1937", "kendall1939"))
    add("src_t5_friedman_posthoc", if (identical(t5$friedman$posthoc, "wilcoxon"))
      c("wilcoxon1945", "holm1979") else c("conover1981", "pereira2015", "holm1979"))
  }
  if (!is.null(t5$rank2)) add("src_t5_rank2", c("wobbrock2011", "akritas1997", "brunner1997", "brunner2017"))
  if (!is.null(t5$bayes)) {
    add("src_t5_bayes", c("rouder2009", if (!is.null(t5$bayes$anova)) "rouder2012"))
    add("src_t5_bayes_scale", c("jeffreys1961", "lee2013"))
  }
  ## --- end of Tanda 5 -----------------------------------------------------------
  res <- st$oneway
  g <- res$global
  tw <- st$twoway
  tested <- if (!is.null(g) && nrow(g)) {
    g[!is.na(g$Test) & g$Test %in% names(TEST_REFS), , drop = FALSE]
  } else NULL
  n_tested <- if (is.null(tested)) 0L else nrow(tested)
  has_tw <- !is.null(tw) && !is.null(tw$table) && nrow(tw$table) > 0
  ## Tanda 3 (N20, N21): censored values with survival methods; the
  ## pre-tests that choose the method make a two-stage procedure.
  cs <- st$censored_surv
  if (!is.null(cs)) {
    add("src_censored_surv", c("helsel2012", "kaplan1958",
                               if (any(cs$global$Method == "turnbull")) "turnbull1976",
                               "peto1972", "harrington1982"))
    # the permutation p with small groups (Numora 2.0.0)
    pm <- c(cs$global$P_method, cs$pairs$P_method)
    if (any(pm %in% c("exact", "monte_carlo"))) {
      add("src_cs_perm", c("ernst2004", if (any(pm %in% "monte_carlo")) "phipson2010"))
    }
  }
  # Gompertz: P, Rm and lambda corrected together (Numora 2.0.0)
  if (!is.null(st$nonlinear) && identical(st$nonlinear$kind, "gompertz") &&
      !is.null(st$nonlinear$contrasts) && any(st$nonlinear$contrasts$m > 1, na.rm = TRUE)) {
    add("src_gz_joint", "holm1979")
  }
  if (!is.null(analysis_pretests(st))) add("src_two_stage", "rochon2012")
  ## end of Tanda 3
  # --- tanda 2a: categorical and count responses (stats_categorical.R) and
  # non-linear curves (stats_nonlinear.R); t2a_procedure_flags() says which
  # procedures ran, the keys are written here for test-refs.R.
  if (!is.null(st$categorical) || !is.null(st$nonlinear)) {
    fl <- t2a_procedure_flags(st)
    add("src_unit", c("hurlbert1984", "lazic2018"))
    if (fl$categorical) add("src_cat_independence", c("pearson1900", "cochran1954"))
    if (fl$fisher) add("src_cat_fisher", c("fisher1922", "mehta1983"))
    if (fl$binary) {
      add("src_cat_proportions", c("wilson1927", "newcombe1998", "woolf1955", "zou2008",
                                   "fagerland2015"))
    }
    if (fl$glm) add("src_cat_glm", c("nelder1972", "warton2011"))
    if (fl$quasi) add("src_cat_quasi", c("wedderburn1974", "verhoef2007"))
    if (fl$dose4) add("src_nl_4pl", c("ritz2015", "bates1988"))
    if (fl$monod) add("src_nl_monod", c("monod1949", "bates1988"))
    if (fl$nl_compare) add("src_nl_compare", "bates1988")
    if (fl$gompertz) {
      add("src_nl_gompertz", c("zwietering1990", "bates1988"))
      add("src_curves_units", c("matthews1990", "welch1938"))
    }
    for (a in intersect(names(ADJUST_REFS), fl$adjust)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
    return(out)
  }
  # --- end tanda 2a
  # One reactor through its stages (Numora 2.7.0): pseudoreplication, the
  # model with serial correlation and the correction within each family.
  rx <- st$reactor
  if (!is.null(rx)) {
    add("src_unit", c("hurlbert1984", "lazic2018"))
    add("src_reactor_model", c("pinheiro2000", "zuur2009"))
    adj <- unique(rx$contrasts$P_adjust_method)
    for (a in intersect(names(ADJUST_REFS), adj)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
    return(out)
  }
  if (!is.null(st$correlation)) add("src_correlation", c("bonett2000", "fieller1957"))
  px <- st$paired
  if (!is.null(px)) {
    add("src_unit", c("hurlbert1984", "lazic2018"))
    meths <- unique(c(px$contrasts$Method, px$contrasts$Alt_method))
    if ("t" %in% meths) add("src_paired_t", "student1908")
    if ("wilcoxon" %in% meths) add("src_paired_rank", c("wilcoxon1945", "hodges1963"))
    if ("trimmed" %in% meths) add("src_paired_trimmed", "wilcox2017")
    if (identical(px$scale, "log")) add("src_paired_log", "keene1995")
    add("src_paired_naive", "welch1938")
    adj <- unique(px$contrasts$P_adjust_method)
    for (a in intersect(names(ADJUST_REFS), adj)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
    return(out)
  }
  cx <- st$curves
  if (!is.null(cx)) {
    add("src_unit", c("hurlbert1984", "lazic2018"))
    if (any(cx$fits$Method != "units")) add("src_curves_model", c("laird1982", "pinheiro2000"))
    add("src_curves_units", c("matthews1990", "welch1938"))
    adj <- unique(cx$contrasts$P_adjust_method)
    for (a in intersect(names(ADJUST_REFS), adj)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
    return(out)
  }
  dx <- st$dose
  if (!is.null(dx)) {
    add("src_unit", c("hurlbert1984", "lazic2018"))
    add("src_dose_model", c("satterthwaite1946", "welch1938", "johansen1980"))
    # a dose without variance of its own: least squares with HC3 (NB-7)
    if (any(dx$slopes$Method %in% "hc3")) add("src_dose_hc3", c("mackinnon1985", "long2000"))
    adj <- unique(dx$slopes$P_adjust_method)
    for (a in intersect(names(ADJUST_REFS), adj)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
    return(out)
  }
  bx <- st$block
  if (!is.null(bx)) {
    add("src_unit", c("hurlbert1984", "lazic2018"))
    add("src_block_model", c("bell2002", "imbens2016"))
    adj <- unique(bx$contrasts$P_adjust_method)
    for (a in intersect(names(ADJUST_REFS), adj)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
    if (identical(st$validation$status, "out") && bmp_assay(st)) add("src_validation", "holliger2016")
    return(out)
  }
  ## --- Tanda 2b (N19): ANCOVA, multiple regression, three factors ------------
  tx <- st$t2b
  if (!is.null(tx)) {
    add("src_unit", c("hurlbert1984", "lazic2018"))
    if (identical(tx$kind, "ancova")) {
      add("src_t2b_ancova", c("searle1980", "pustejovsky2018", "bell2002", "imbens2016", "wu1986", "davidson2008", "car"))
      add("src_t2b_emm", "searle1980")
      add("src_t2b_cov_checks", "miller2001")
      if (t2b_nonparallel(tx) && !is.null(tx$jn) && nrow(tx$jn)) add("src_t2b_jn", "bauer2005")
      adj <- unique(tx$contrasts$P_adjust_method)
    } else if (identical(tx$kind, "regression")) {
      add("src_t2b_regression", c("langsrud2003", "car"))
      if (any(is.finite(tx$terms$VIF))) add("src_t2b_vif", c("fox1992", "obrien2007"))
      if (any(is.finite(tx$diag$NCV_p))) add("src_t2b_ncv", "cook1983")
      adj <- unique(tx$terms$P_adjust_method)
    } else {
      add("src_t2b_threeway", c("searle1980", "car"))
      if (any(tx$table$Test_type %in% "welch_james")) {
        add("src_welch_james", c("johansen1980", "keselman2003"))
      }
      add("src_tw_contrasts", c("satterthwaite1946", "welch1947", "holm1979", "dunn1961",
                                "strassburger2008"))
      adj <- unique(tx$table$P_adjust_method)
    }
    if (any(is.finite(tx$diag$Cook_max))) add("src_t2b_cook", c("cook1977", "belsley1980"))
    if (fin(tx$diag$Shapiro_p) || fin(tx$assumptions$Shapiro_p)) {
      add("src_shapiro", c("shapiro1965", "royston1995"))
    }
    if (fin(tx$diag$Levene_p) || fin(tx$assumptions$Levene_p)) {
      add("src_levene", c("brownforsythe1974", "car"))
    }
    for (a in intersect(names(ADJUST_REFS), adj)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
    add("src_software", "rcore")
    return(out)
  }
  ## --- end of tanda 2b --------------------------------------------------------
  if (!n_tested && !has_tw && is.null(res)) return(out)

  ## design
  if (!is.null(st$unit)) add("src_unit", c("hurlbert1984", "lazic2018"))
  # validation controls set aside and described (N10)
  if (identical(st$validation$status, "out") && bmp_assay(st)) add("src_validation", "holliger2016")

  ## primary tests, their robust counterparts and the effect sizes
  if (n_tested > 0) {
    for (t in unique(tested$Test)) add(paste0("test_", t), TEST_REFS[[t]])
    if ("mann_whitney" %in% tested$Test) add("src_hodges_lehmann", c("hodges1963", "bauer1972"))
    rob <- unique(tested$Robust_test[!is.na(tested$Robust_test)])
    for (t in intersect(rob, names(TEST_REFS))) add(paste0("test_", t), TEST_REFS[[t]])
  }
  es_rows <- list(tested, res$posthoc, res$control, st$sensitivity$long)
  es_rows <- es_rows[vapply(es_rows, function(x) !is.null(x) && nrow(x) > 0 &&
                              !is.null(x$ES_type), logical(1))]
  es_used <- unique(unlist(lapply(es_rows, function(x) {
    x$ES_type[!is.na(x$ES_type) & is.finite(x$Effect_size)]
  })))
  for (e in intersect(names(ES_REFS), es_used)) add(paste0("es_", e), ES_REFS[[e]])
  boot <- any(vapply(es_rows, function(x) {
    any(x$ES_type %in% c("akp_d", "epsilon2_rank") & is.finite(x$ES_low))
  }, logical(1)))
  if (boot) add("src_bootstrap", c("efron1979", "efron1993"))
  if (isTRUE(st$options$show_magnitude) && length(es_used)) {
    add("src_magnitude", c("cohen1988", if ("prob_superiority" %in% es_used) "vargha2000"))
  }
  if (n_tested > 0) add("src_interpretation", c("wasserstein2019", "cumming2001"))

  ## multiplicity
  adj <- unique(c(if (n_tested > 0) tested$P_adjust_method,
                  if (has_tw) tw$table$P_adjust_method))
  for (a in intersect(names(ADJUST_REFS), adj)) add(ADJUST_REFS[[a]]$label, ADJUST_REFS[[a]]$keys)
  # The interval of a two-group contrast adjusted like its p (N5): the
  # Bonferroni level with Holm (no compatible interval of its own), the
  # FCR-adjusted level with Benjamini-Hochberg.
  ci_adj <- if (n_tested > 0 && !is.null(tested$CI_type)) {
    tested[!is.na(tested$CI_type), , drop = FALSE]
  }
  if (!is.null(ci_adj) && nrow(ci_adj)) {
    if (any(ci_adj$P_adjust_method == "holm")) {
      add("src_adj_holm", c("dunn1961", "strassburger2008"))
    }
    if (any(ci_adj$CI_type == "fcr")) add("src_adj_bh", "benjamini2005")
  }

  ## pairwise comparisons and compact letters
  if (!is.null(res$posthoc) && nrow(res$posthoc)) {
    ph <- res$posthoc
    for (m in intersect(names(POSTHOC_REFS), unique(ph$Method))) {
      add(POSTHOC_REFS[[m]]$label, POSTHOC_REFS[[m]]$keys)
    }
    # the pairs of trimmed means or ranks of a family of several responses,
    # corrected together with Holm (NA-3)
    fp <- ph$Family_pairs %||% rep(NA_real_, nrow(ph))
    if (any(!is.na(fp))) add("src_pairs_family", c("holm1979", "strassburger2008"))
  }
  # Same rule as table_desc(): with pairwise "never" the letters of k = 2 are
  # computed but not shown, so they are not cited.
  lt <- if (!identical(res$pairwise, "never")) res$desc
  lt <- if (!is.null(lt$Letter)) lt[!is.na(lt$Letter), , drop = FALSE]
  if (!is.null(lt) && nrow(lt)) {
    add("src_letters", "piepho2004")
    # multcompView draws them only with more than two groups and some
    # adjusted pairwise p below alpha (compact_letters); otherwise all "a".
    k3 <- names(which(table(lt$Parameter) > 2))
    ph <- res$posthoc
    if (!is.null(ph) && any(ph$Parameter %in% k3 & ph$P_adjusted < (res$alpha %||% 0.05),
                            na.rm = TRUE)) {
      add("src_letters", "multcompview")
    }
  }

  ## against the control: contrasts, percentage change, equivalence
  ct <- res$control
  if (!is.null(ct) && nrow(ct)) {
    # several treatments: the maximum |t| (NA-14); one: Welch's t
    # (results saved before 2.0.0 have no Method: Holm and Bonferroni)
    if (is.null(ct$Method)) {
      add("src_control", c("welch1938", "holm1979", "dunn1961", "strassburger2008"))
    } else if (any(ct$Method %in% "Welch (Dunnett)")) {
      add("src_control_maxt", c("welch1938", "dunnett1955", "hasler2008", "westfall1993"))
    } else add("src_control_one", "welch1938")
    pm <- ct$Pct_method[!is.na(ct$Pct_method)]
    if ("fieller" %in% pm) add("src_fieller", c("fieller1954", "dilba2006", "satterthwaite1946"))
    if ("log" %in% pm) add("src_log_ratio", "welch1938")
    if (isTRUE(res$tost) && fin(ct$P_tost)) {
      add("src_tost", c("schuirmann1987", "lakens2017", "fieller1954"))
    }
  }
  if (!is.null(res$planning) && nrow(res$planning)) add("src_planning", c("lakens2022", "cohen1988"))

  ## censored values ranked as a tie below a common limit (N8)
  if (any(g$Shapiro_status %in% "censored")) add("src_censored", "helsel2012")

  ## descriptives and diagnostics (informative: none of them chose the test)
  if (fin(res$desc$Trimmed_mean)) add("src_desc", "wilcox2017")
  tw_as <- if (has_tw) tw$assumptions
  if (any(g$Shapiro_status %in% "computed") || fin(tw_as$Shapiro_p)) {
    add("src_shapiro", c("shapiro1965", "royston1995"))
  }
  if (fin(g$Levene_p) || fin(tw_as$Levene_p)) add("src_levene", c("brownforsythe1974", "car"))
  if (fin(g$Max_skew)) add("src_skew", "joanes1998")
  if (!is.null(g$N_extreme) && any(!is.na(g$N_extreme))) add("src_extremes", c("iglewicz1993", "leys2013"))
  if (fin(g$Influence)) add("src_influence", "belsley1980")
  if (!is.null(st$independence) && fin(st$independence$r1)) add("src_independence", "bartlett1946")

  ## permutation sensitivity test
  if (n_tested > 0 && fin(tested$P_perm)) {
    pr <- tested[is.finite(tested$P_perm), , drop = FALSE]
    add("src_perm", c("ernst2004",
                      if (any(pr$Perm_stat %in% c("perm_welch", "perm_trimmed"))) {
                        c("janssen1997", "chungromano2013")
                      },
                      if (any(pr$Perm_exact %in% FALSE)) "phipson2010"))
  }

  ## sensitivity scenarios and figures
  sl <- st$sensitivity$long
  if (!is.null(sl) && any(sl$Scenario != "primary")) add("src_sensitivity", "wasserstein2019")
  if (!is.null(res)) add("src_plots", "weissgerber2015")

  ## two-way model
  if (has_tw) {
    add("src_twoway", c("searle1980", "car"))
    if (any(tw$table$Test_type %in% "welch_james")) add("src_welch_james", c("johansen1980", "keselman2003"))
    if (fin(tw$table$Partial_eta2)) add("src_eta2p", c("olejnik2003", "steiger2004"))
    if (!is.null(tw$contrasts) && nrow(tw$contrasts)) {
      add("src_tw_contrasts", c("satterthwaite1946", "welch1947", "holm1979", "dunn1961",
                                "strassburger2008"))
    }
  }

  add("src_software", "rcore")
  out
}

#' Reference keys cited by the report of `state`: those of its procedures.
report_refs_used <- function(state) {
  unique(unlist(report_procedures(state), use.names = FALSE))
}

#' The "Procedures and sources" list of the methods section: every procedure
#' of this analysis with its citation, linked to the reference list.
report_sources_html <- function(state, lang = DEFAULT_LANG) {
  pr <- report_procedures(state)
  if (!length(pr)) return("")
  items <- vapply(names(pr), function(k) {
    paste0("<li>", html_escape(tr(k, lang)), ": ", ref_cite_html(pr[[k]]), "</li>")
  }, character(1))
  paste0("<ul class='sources'>", paste(items, collapse = ""), "</ul>")
}
