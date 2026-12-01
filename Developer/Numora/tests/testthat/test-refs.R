## References of the report (R/references.R): the registry, the citations and
## the rule that only what the analysis ran is cited.

## The string literals of references.R (read as text: the parse data of
## getParseData() is not kept when the minimal runner evaluates a test).
refs_src <- function() {
  src <- readLines(file.path(numora_root(), "R", "references.R"), encoding = "UTF-8",
                   warn = FALSE)
  src <- src[!grepl("^\\s*#", src)]
  s <- unlist(regmatches(src, gregexpr("\"(?:[^\"\\\\]|\\\\.)*\"", src, perl = TRUE)))
  gsub("^\"|\"$", "", s)
}
report_of <- function(st, lang) {
  f <- tempfile(fileext = ".html")
  render_report_html(st, f, lang, meta = list(title = "t", author = "a", source = "s",
                                              methods = methods_paragraph(st, lang)))
  on.exit(unlink(f))
  paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}
d3 <- sim_groups(n = c(10, 12, 11), mean = c(0, 0.5, 1))
st_mean <- run_analysis(d3, one_way_vars(), source_name = "test.csv")
used_mean <- report_refs_used(st_mean)

test_that("every key the code cites is registered, and every registered key is cited", {
  s <- refs_src()
  keys <- unique(s[grepl("^[a-z]+[0-9]{4}$", s)])
  expect_true(length(keys) > 40)
  expect_true(all(keys %in% names(REFS)), info = paste(setdiff(keys, names(REFS)), collapse = " "))
  tables <- unlist(c(TEST_REFS, ES_REFS, lapply(POSTHOC_REFS, `[[`, "keys"),
                     lapply(ADJUST_REFS, `[[`, "keys")))
  expect_true(all(tables %in% names(REFS)))
  # No dead entries: each registered key is used as a citation somewhere.
  expect_true(all(names(REFS) %in% s), info = paste(setdiff(names(REFS), s), collapse = " "))
})

test_that("every procedure label is a dictionary entry in both languages", {
  s <- refs_src()
  labels <- unique(c(s[grepl("^src_", s)], paste0("test_", names(TEST_REFS)),
                     paste0("es_", names(ES_REFS)),
                     vapply(POSTHOC_REFS, `[[`, "", "label"),
                     vapply(ADJUST_REFS, `[[`, "", "label")))
  expect_bilingual(labels)
  expect_identical(tr("rep_references", "es"), "Referencias")
  expect_identical(tr("rep_references", "en"), "References")
})

test_that("the registry is complete APA with a DOI, a URL or a book", {
  for (k in names(REFS)) {
    r <- REFS[[k]]
    expect_true(r$kind %in% REF_KINDS, info = k)
    expect_true(nzchar(r$doi) || nzchar(r$url) || r$kind %in% c("book", "chapter"), info = k)
    if (nzchar(r$doi)) expect_match(r$doi, "^10\\.[0-9]{4,9}/\\S+$", info = k)
    expect_match(r$apa, "\\([0-9]{4}\\)\\. ", info = k)
    expect_match(r$apa, "\\.$", info = k)
    expect_no_match(r$apa, "https?://", info = k)
  }
  dois <- vapply(REFS, `[[`, "", "doi")
  expect_false(any(duplicated(dois[nzchar(dois)])))
  titles <- vapply(REFS, function(r) tolower(sub("^.*?\\([0-9]{4}\\)\\. ", "", r$apa, perl = TRUE)), "")
  expect_false(any(duplicated(titles)))
  cites <- ref_cite(names(REFS))
  expect_false(any(duplicated(cites)))
  # APA 7 sentence case also capitalises the first word of a subtitle ("...: A commentary").
  first <- vapply(REFS, function(r) sub("(?<=[.?]) .*$", "", sub("^.*?\\([0-9]{4}\\)\\. ", "", r$apa, perl = TRUE), perl = TRUE), "")
  for (k in names(first)) expect_true(!grepl(": (?!pH\\b)\\p{Ll}", first[[k]], perl = TRUE), info = k)
})

test_that("register_refs adds entries and refuses a DOI written as a link", {
  old <- REFS
  on.exit(assign("REFS", old, envir = globalenv()))
  register_refs(zzprueba2001 = list(apa = "Zeta, A. (2001). A test. Journal, 1, 1-2.",
                                    doi = "10.1234/zz"))
  expect_identical(REFS$zzprueba2001$doi, "10.1234/zz")
  expect_identical(REFS$zzprueba2001$kind, "article")
  expect_error(register_refs(zzmala2001 = list(apa = "Zeta, A. (2001). B.",
                                               doi = "https://doi.org/10.1/x")))
  expect_error(register_refs(zzmala2002 = list(apa = "Zeta, A. (2002). C.", kind = "blog")))
})

test_that("short citations follow APA 7", {
  expect_identical(ref_cite("welch1938"), "Welch, 1938")
  expect_identical(ref_cite("games1976"), "Games & Howell, 1976")
  expect_identical(ref_cite("algina2005"), "Algina et al., 2005")
  expect_identical(ref_cite("langsrud2003"), "Langsrud, 2003")
  expect_identical(ref_cite("rcore"), paste0("R Core Team, ", R.version$year))
  expect_identical(ref_cite("nokey"), "nokey")
  p <- ref_parse("Piepho, H.-P. (2004). An algorithm. J, 1, 2.")
  expect_identical(p$surnames, "Piepho")
  expect_identical(p$year, "2004")
})

test_that("citations link to the list and follow its order", {
  h <- ref_cite_html(c("efron1993", "efron1979", "efron1979"))
  expect_identical(h, paste0("(<a href='#ref-efron1979'>Efron, 1979</a>; ",
                             "<a href='#ref-efron1993'>Efron &amp; Tibshirani, 1993</a>)"))
  expect_identical(ref_cite_html(character(0)), "")
  expect_identical(ref_order(c("welch1951", "benjamini1995")), c(2L, 1L))
})

test_that("the reference list prints the DOI as text and never links out", {
  expect_match(ref_apa("welch1951"), "330\u2013336\\. https://doi\\.org/10\\.1093/biomet/38\\.3-4\\.330$")
  expect_match(ref_apa("holm1979"), "65\u201370\\. https://www\\.jstor\\.org/stable/4615733$")
  expect_match(ref_apa("iglewicz1993"), "Press\\.$")
  l <- refs_html(c("welch1951", "games1976", "games1976"))
  expect_identical(l, paste0("<ul class='refs'><li id='ref-games1976'>", html_escape(ref_apa("games1976")),
                             "</li><li id='ref-welch1951'>", html_escape(ref_apa("welch1951")),
                             "</li></ul>"))
  expect_no_match(refs_html(names(REFS)), "<a ", fixed = TRUE)
  expect_identical(refs_html(character(0)), "")
  expect_match(refs_css(), "ul.refs", fixed = TRUE)
})

test_that("software references name the versions that ran", {
  expect_match(ref_apa("rcore"), paste0("(Version ", R_version_string(), ")"), fixed = TRUE)
  expect_match(ref_apa("car"), paste0("(Version ", utils::packageDescription("car")$Version, ")"),
               fixed = TRUE)
  pv <- pkg_version_year("no.such.package", "9.9", "1999")
  expect_identical(pv, list(version = "9.9", year = "1999"))
  expect_setequal(names(software_refs()), c("rcore", "car", "multcompview"))
})

test_that("a mean analysis cites Welch and Games-Howell and nothing it did not run", {
  pr <- report_procedures(st_mean)
  expect_true(all(c("test_welch_anova", "src_ph_games_howell", "es_omega2_welch",
                    "src_unit", "src_software") %in% names(pr)))
  expect_true(all(c("welch1951", "games1976", "olejnik2003", "rcore", "hurlbert1984") %in% used_mean))
  # d of the pairs: average SD with Hedges' J.
  expect_true(all(c("cumming2001", "hedges1981") %in% pr$es_d_av))
  # Not run: ranks, equivalence, control, two-way, permutations; one response,
  # so no family adjustment either.
  expect_false(any(c("kruskal1952", "mann1947", "hodges1963", "schuirmann1987",
                     "fieller1954", "langsrud2003", "ernst2004", "holm1979",
                     "benjamini1995") %in% used_mean))
  expect_identical(report_refs_used(list()), NULL)
  expect_identical(report_sources_html(list()), "")
})

test_that("each option cites its own procedure only when it ran", {
  d2 <- sim_groups(n = c(12, 15), mean = c(0, 1))
  rk <- report_refs_used(run_analysis(d2, one_way_vars(), analysis_options(estimand = "rank")))
  expect_true(all(c("mann1947", "wilcoxon1945", "hodges1963", "vargha2000") %in% rk))
  expect_false(any(c("welch1951", "games1976", "kruskal1952") %in% rk))
  # Letters of two groups: cited when the table shows them, not with "never".
  expect_true("piepho2004" %in% rk)
  st_nv <- run_analysis(d2, one_way_vars(), analysis_options(pairwise = "never"))
  expect_false(any(is.na(st_nv$oneway$desc$Letter)))
  expect_false("Letter" %in% names(table_desc(st_nv$oneway, "en")))
  expect_false("piepho2004" %in% report_refs_used(st_nv))
  expect_null(report_procedures(st_nv)$src_letters)

  pm <- report_refs_used(run_analysis(d3, one_way_vars(), analysis_options(n_perm = 99)))
  expect_true(all(c("ernst2004", "janssen1997", "chungromano2013", "phipson2010") %in% pm))

  ctl <- analysis_options(comparisons = "control", reference_level = "a")
  d3p <- transform(d3, y = y + 10)
  c0 <- report_refs_used(run_analysis(d3p, one_way_vars(), ctl))
  # since Numora 2.0.0 (NA-14) the maximum |t|, not Holm with Bonferroni
  expect_true(all(c("fieller1954", "dilba2006", "satterthwaite1946", "dunnett1955", "hasler2008") %in% c0))
  expect_false("schuirmann1987" %in% c0)
  c1 <- report_refs_used(run_analysis(d3p, one_way_vars(), utils::modifyList(ctl, list(tost = TRUE))))
  expect_true(all(c("schuirmann1987", "lakens2017") %in% c1))

  set.seed(3)
  dd <- data.frame(g = factor(rep(c("a", "b"), each = 12)), h = factor(rep(c("x", "y"), 12)),
                   y = stats::rnorm(24), z = stats::rnorm(24))
  tw <- report_refs_used(run_analysis(dd, one_way_vars(responses = c("y", "z"), factor2 = "h"),
                                      analysis_options(modules = c("desc", "diag", "oneway", "twoway"))))
  expect_true(all(c("searle1980", "car", "olejnik2003", "holm1979") %in% tw))
  ex <- report_refs_used(run_analysis(dd, one_way_vars(responses = c("y", "z")),
                                      analysis_options(roles = list(y = "exploratory", z = "exploratory"))))
  expect_true("benjamini1995" %in% ex)
  expect_false(any(c("holm1979", "searle1980") %in% ex))
})

test_that("the report lists the cited references, anchored, and nothing else", {
  for (lang in c("es", "en")) {
    html <- report_of(st_mean, lang)
    expect_match(html, paste0("<h2>", tr("rep_references", lang), "</h2><ul class='refs'>"), fixed = TRUE)
    expect_match(html, paste0("<h3>", tr("rep_sources", lang), "</h3><ul class='sources'>"), fixed = TRUE)
    cited <- unique(regmatches(html, gregexpr("(?<=href='#ref-)[a-z0-9]+", html, perl = TRUE))[[1]])
    listed <- regmatches(html, gregexpr("(?<=<li id='ref-)[a-z0-9]+", html, perl = TRUE))[[1]]
    expect_setequal(cited, used_mean)
    expect_setequal(listed, used_mean)
    expect_identical(listed, used_mean[ref_order(used_mean)])
    expect_match(html, "https://doi.org/10.1093/biomet/38.3-4.330", fixed = TRUE)
    expect_no_match(html, "<a href=[\"']?http")
    expect_no_match(html, "ref-kruskal1952", fixed = TRUE)
  }
})

test_that("the report has a single route, which carries the sources and references (NC-1)", {
  expect_false(file.exists(file.path(numora_root(), "inst", "report", "report.Rmd")))
  expect_false(exists("system_report_template", mode = "function"))
  expect_identical(body(render_report)[[2]][[1]], as.name("render_report_html"))
})

test_that("Cohen (1988) is the Erlbaum edition, without the DOI of the 2013 reissue", {
  r <- REFS$cohen1988
  expect_identical(r$doi, "")
  expect_identical(r$kind, "book")
  expect_match(r$apa, "^Cohen, J\\. \\(1988\\)\\. Statistical power analysis .*\\(2nd ed\\.\\)\\. Lawrence Erlbaum Associates\\.$")
  expect_identical(ref_cite("cohen1988"), "Cohen, 1988")
  expect_no_match(ref_apa("cohen1988"), "Routledge|doi\\.org|9780203771587")
})

test_that("Dunnett (1955), cited by the comparisons with a control, is registered", {
  expect_identical(REFS$dunnett1955$doi, "10.1080/01621459.1955.10501294")
  expect_identical(ref_cite("dunnett1955"), "Dunnett, 1955")
})

test_that("every explanation cites registered works, in APA 7 form", {
  expect_true(all(unlist(EXPLAIN_REFS) %in% names(REFS)))
  expect_true(all(names(EXPLAIN_REFS) %in% names(EXPLANATIONS)))
  # Each mapped work is cited in the text of its explanation, in both languages,
  # as "(Author, year)" or narratively as "Author (year".
  for (k in names(EXPLAIN_REFS)) for (lang in c("es", "en")) {
    txt <- paste(unlist(explain(k, lang)), collapse = " ")
    for (key in EXPLAIN_REFS[[k]]) {
      cite <- ref_cite(key)
      narr <- sub(", ([0-9]{4})$", " (\\1", cite)
      expect_true(grepl(cite, txt, fixed = TRUE) || grepl(narr, txt, fixed = TRUE),
                  info = paste(k, lang, key))
    }
    expect_identical(length(explain_refs(k)), length(EXPLAIN_REFS[[k]]))
  }
  # Every citation of the explanations and of the dictionary is a registered
  # work with that year; "et al." (not "y col.") in both languages; no
  # possessive with the year after the noun ("Newcombe's score interval (2006").
  txt <- c(unlist(EXPLANATIONS), unlist(I18N))
  au <- "(?:(?:de|van|von) )?\\p{Lu}[\\p{L}'’-]+(?: \\p{Lu}[\\p{L}'’-]+)?"
  rx <- paste0(au, "(?: et al\\.| (?:&|y|and) ", au, ")?(?:,? \\(|, )(?:1[89]|20)[0-9]{2}(?![0-9:])")
  hits <- unique(unlist(regmatches(txt, gregexpr(rx, txt, perl = TRUE))))
  reg <- sub(", ", " ", ref_cite(names(REFS)), fixed = TRUE)
  norm <- gsub(" (?:y|and) ", " & ", sub("(?:,? \\(|, )([0-9]{4})$", " \\1", hits, perl = TRUE), perl = TRUE)
  known <- vapply(norm, function(h) any(h == reg | endsWith(h, paste0(" ", reg))), TRUE)
  expect_true(length(hits) >= 10)
  expect_true(all(known), info = paste(hits[!known], collapse = "; "))
  expect_false(any(grepl("\\by col\\.", txt, perl = TRUE)))
  expect_false(any(grepl("\\p{L}'s [\\p{L} ]+\\((?:1[89]|20)[0-9]{2}", txt, perl = TRUE)))
  # Several works in one parenthesis follow the order of the reference list
  # (APA 7, 8.12): "(Dunnett, 1955; Holm, 1979)", not "(Holm, 1979; Dunnett, 1955)".
  multi <- unique(unlist(regmatches(txt, gregexpr("\\([^()]*?(?:1[89]|20)[0-9]{2}[a-z]?(?:; [^()]*?(?:1[89]|20)[0-9]{2}[a-z]?)+\\)", txt, perl = TRUE))))
  unsorted <- Filter(function(m) is.unsorted(tolower(trimws(strsplit(gsub("^\\(|\\)$", "", m), ";", fixed = TRUE)[[1]]))), multi)
  expect_true(length(multi) >= 3)
  expect_true(!length(unsorted), info = paste(unsorted, collapse = "; "))
})

test_that("the explanation panel lists the full references from the registry", {
  h <- as.character(explain_item("control", "en"))
  expect_match(h, "<dt>References</dt>", fixed = TRUE)
  expect_match(h, ref_apa("dunnett1955"), fixed = TRUE)
  expect_match(h, "https://doi.org/10.1080/01621459.1955.10501294", fixed = TRUE)
  expect_match(as.character(explain_item("control", "es")), "<dt>Referencias</dt>", fixed = TRUE)
  expect_no_match(as.character(explain_item("descriptives", "es")), "<dt>Referencias</dt>", fixed = TRUE)
  expect_identical(explain_refs("descriptives"), character(0))
})
