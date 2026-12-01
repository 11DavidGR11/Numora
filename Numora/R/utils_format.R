## ---------------------------------------------------------------------------
## utils_format.R -- small, dependency-free formatting and coercion helpers.
##
## Everything here is pure: same input, same output, no side effects, no I/O.
## (The one exception is the decimal mark, which a file export can pin with
## with_decimal_mark().) These functions are used by the statistical core and
## by the table layer.
## ---------------------------------------------------------------------------

#' Null-coalescing operator
`%||%` <- function(a, b) if (is.null(a)) b else a

#' Decimal mark of a language: a comma in Spanish, a point in English.
#'
#' A NULL language keeps the point, which is what every file written for
#' another program uses (CSV, JSON). A block that builds such a file from the
#' printed tables sets options(numora.decimal = ".") around it
#' (with_decimal_mark()): that is the only state this file ever reads.
decimal_mark <- function(lang = NULL) {
  forced <- getOption("numora.decimal")
  if (is.character(forced) && length(forced) == 1) return(forced)
  if (identical(lang, "es")) "," else "."
}

#' Evaluate `expr` with a fixed decimal mark, whatever the language.
with_decimal_mark <- function(mark, expr) {
  old <- options(numora.decimal = mark)
  on.exit(options(old), add = TRUE)
  expr
}

#' Write the decimal point of formatted numbers in the style of the language.
#'
#' @param x character vector produced by formatC() (one point at most).
localise_decimal <- function(x, lang = NULL) {
  mark <- decimal_mark(lang)
  if (identical(mark, ".")) x else sub(".", mark, x, fixed = TRUE)
}

#' Separator between the numbers of a list or an interval: with a decimal
#' comma, "[0,12, 0,50]" cannot be read, so Spanish uses "[0,12; 0,50]".
list_sep <- function(lang = NULL) {
  if (identical(decimal_mark(lang), ",")) "; " else ", "
}

#' p-values as plain, readable numbers.
#'
#' Scientific notation is unreadable in a results table, so anything below
#' 0.001 is reported as "<0.001" ("<0,001" in Spanish).
#'
#' @param alpha when a sentence reads the p against alpha: a p that would print
#'   as alpha itself gets the decimals that tell them apart (Numora 1.2.0,
#'   NA-13), «0.0496 < α = 0.05», never «0.050 < α = 0.05».
p_fmt <- function(p, digits = 3, lang = NULL, alpha = NULL) {
  out <- ifelse(is.na(p), "-",
    ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = digits)))
  if (length(alpha) == 1 && is.finite(alpha)) {
    for (i in which(!is.na(p) & p >= 0.001 & p != alpha)) {
      d <- digits
      while (d < 6 && identical(out[i], formatC(alpha, format = "f", digits = d))) {
        d <- d + 1
        out[i] <- formatC(p[i], format = "f", digits = d)
      }
    }
  }
  localise_decimal(out, lang)
}

#' Fixed-decimal formatting that never prints "NA".
#'
#' @param lang "es" writes a decimal comma, "en" or NULL a decimal point.
num_fmt <- function(x, digits = 2, lang = NULL) {
  localise_decimal(ifelse(is.na(x), "-", formatC(x, format = "f", digits = digits)),
                   lang)
}

#' A unit written for reading: "NmL CH4 g VS-1" becomes "NmL CH₄ g VS⁻¹".
#'
#' Only for what is shown on a page. Column names, CSV files and figures keep
#' the plain form: a PDF figure cannot draw these characters with R's own
#' fonts, and a program reading a file expects the text it was given.
#'   - a negative exponent ("VS-1", "d-1", "m-3") is raised: VS⁻¹;
#'   - a length unit with a digit ("m3", "cm2") is raised: m³;
#'   - the digits of a formula that starts with a capital ("CH4", "CO2",
#'     "H2S", "BOD5") are lowered: CH₄.
pretty_unit <- function(u) {
  sup_d <- c("⁰", "¹", "²", "³", "⁴", "⁵", "⁶", "⁷", "⁸", "⁹")
  sub_d <- c("₀", "₁", "₂", "₃", "₄", "₅", "₆", "₇", "₈", "₉")
  map <- function(digits, set) {
    paste(set[as.integer(strsplit(digits, "")[[1]]) + 1], collapse = "")
  }
  one <- function(t) {
    if (grepl("^[A-Za-zµ]+-[0-9]+$", t)) {
      return(paste0(sub("-[0-9]+$", "", t), "⁻", map(sub("^.*-", "", t), sup_d)))
    }
    if (grepl("^(m|cm|mm|dm|km|µm|nm)[0-9]$", t)) {
      return(paste0(sub("[0-9]$", "", t), map(sub("^[^0-9]+", "", t), sup_d)))
    }
    if (grepl("^[A-Z][A-Za-z0-9]*[0-9]", t) && !grepl("-", t, fixed = TRUE)) {
      m <- gregexpr("(?<=[A-Za-z])[0-9]+", t, perl = TRUE)
      regmatches(t, m) <- list(vapply(regmatches(t, m)[[1]], map, character(1),
                                      set = sub_d))
    }
    t
  }
  vapply(as.character(u), function(s) {
    if (is.na(s) || !nzchar(s)) return(s)
    parts <- regmatches(s, gregexpr("[^ /·()\\[\\],;]+|[ /·()\\[\\],;]+", s,
                                    perl = TRUE))[[1]]
    paste(vapply(parts, one, character(1)), collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

#' Number of decimals needed to show `sig` significant digits.
#'
#' Two response variables measured on very different scales (say a ratio in
#' [0, 1] and a concentration in the hundreds) cannot share the same number of
#' decimals: one would print as "0.51 +/- 0.00" and the other as "127.4312".
#' The number of decimals is therefore decided per variable, from its own range.
auto_digits <- function(x, sig = 3, default = 2) {
  x <- x[is.finite(x) & x != 0]
  if (!length(x)) return(default)
  max(0, min(6, sig - 1 - floor(log10(max(abs(x))))))
}

#' Split a data frame by a key, preserving the order in which keys appear.
split_ordered <- function(d, key) {
  split(d, factor(key, levels = unique(as.character(key))))
}

#' Coerce a grouping column to a factor with a sensible level order.
#'
#' A grouping column holding numbers must keep its numeric order:
#' as.factor(c("4", "10", "18")) would order the levels as 10 < 18 < 4, which
#' silently scrambles every table, every plot and every post-hoc letter.
#'
#' The levels are the labels AS WRITTEN, ordered by their value (Numora 1.2.0,
#' NB-2). Up to 1.1.0 they were rebuilt from the number, as.character(1) = "1",
#' so a label written otherwise ("01", "1.0", "0.50", text that Excel keeps)
#' matched no level: its rows became NA and the group vanished without a word.
#' Two labels with the same value ("1" and "1.0") stay two groups;
#' label_variants() finds them and the validation says so.
as_ordered_factor <- function(x) {
  if (is.factor(x))  return(droplevels(x))
  if (is.numeric(x)) return(factor(x, levels = sort(unique(x[!is.na(x)]))))
  s <- as.character(x)
  xn <- suppressWarnings(as.numeric(s))
  if (!anyNA(xn[!is.na(s)])) {
    u <- unique(s[!is.na(s)])
    factor(s, levels = u[order(suppressWarnings(as.numeric(u)), u)])
  } else {
    factor(x)
  }
}

#' Labels of a grouping column that are written differently but are very
#' likely the same condition: «Control» and «control», «Lodo A» and «Lodo  A»,
#' «1» and «1.0» (Numora 1.2.0, NA-7 and NB-2). Each is a group of its own, so
#' a control split in two, or a dose in two, would go unnoticed.
#'
#' Labels are compared by their value when every label is a number, and
#' otherwise without case, accents or repeated, leading and trailing blanks.
#'
#' @return list of character vectors, one per set of variants (each with two
#'   labels or more, the most frequent first); empty when there is none.
label_variants <- function(x) {
  if (is.null(x) || is.numeric(x) || is.logical(x) ||
      inherits(x, c("Date", "POSIXt", "difftime"))) return(list())
  s <- as.character(x)
  s <- s[!is.na(s) & nzchar(trimws(s))]
  if (!length(s)) return(list())
  freq <- table(s)
  u <- names(freq)
  if (length(u) < 2) return(list())
  num <- suppressWarnings(as.numeric(u))
  key <- if (!anyNA(num)) format(num, digits = 15) else {
    tolower(strip_accents(gsub("[[:space:] ]+", " ", trimws(u, whitespace = "[\\h\\v]"))))
  }
  out <- lapply(split(u, key), function(v) v[order(-freq[v], v)])
  unname(out[lengths(out) > 1])
}

#' Coerce a response column to numeric without noisy warnings.
#'
#' Every cell that is not a plain number becomes NA: a censored value ("<0,5",
#' "n.d."), a number written with a decimal comma ("12,5") or any other text.
#' Nothing is ever replaced by a number (the limit, half of it, zero). That is
#' only safe because the validation audits those cells first (cell_kinds()):
#' censored values and decimal commas block the analysis of the column, and
#' other text is counted and reported before it is read as missing.
#'
#' «Inf», «-Inf» and «NaN» (a division by zero or the logarithm of 0 in the
#' program that wrote the file) are not measurements either: they are missing
#' too, counted and reported like the other text (NB-5 of the audit of
#' 16-10-2026). An infinite value used to stop the analysis with an error of R
#' in English, «missing value where TRUE/FALSE needed».
as_numeric_response <- function(x) {
  y <- if (is.numeric(x)) x else suppressWarnings(as.numeric(as.character(x)))
  if (any(is.infinite(y) | is.nan(y))) y[!is.finite(y)] <- NA
  y
}

#' The cells of a column that are «Inf», «-Inf» or «NaN» (as a number, or as a
#' text that reads as one), with a few examples as written (NB-5).
#'
#' @return list(n, examples): examples already quoted (quote_examples()).
nonfinite_cells <- function(x, max_examples = 3) {
  if (!is.numeric(x) && !is.character(x) && !is.factor(x)) {
    return(list(n = 0L, examples = ""))
  }
  k <- cell_kinds(x)
  hit <- k == "nonfinite"
  s <- if (is.numeric(x)) format(x[hit]) else trimws(as.character(x[hit]))
  list(n = sum(hit),
       examples = quote_examples(utils::head(unique(trimws(s)), max_examples)))
}

#' Proportion of a vector that can be read as a number.
numeric_share <- function(x) {
  if (is.numeric(x)) return(1)
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (!length(x)) return(0)
  mean(!is.na(suppressWarnings(as.numeric(x))))
}

## ---------------------------------------------------------------------------
## What the text cells of a numeric column really hold
##
## A laboratory sheet rarely fails by holding letters where numbers should be.
## It fails in three quieter ways, and each needs its own answer:
##
##   censored  a result beyond a limit: "<0,5", "< 0.5", "<LD", "<LOQ", ">2000",
##             "BDL", "n.d.", "ND", "trazas". It was measured; it is not
##             missing, and it is not a number either. Replacing it by the
##             limit, half the limit or zero is a modelling decision that
##             belongs to the source, so it is never done here.
##   comma     a number written with a decimal comma, "12,5". It is read as
##             text when the file was opened with "." as decimal mark. The
##             comma could also be a thousands separator ("1,250"), so it is
##             not guessed: the user re-reads the file or fixes the source.
##   text      anything else ("error", "-", "12 mg/L"): read as missing, and
##             counted so that the loss is reported instead of silent.
##
## and, in a column R already reads as numbers too, a fourth (NB-5 of the
## audit of 16-10-2026):
##
##   nonfinite «Inf», «-Inf», «NaN»: what a division by zero or the logarithm
##             of 0 leaves in a CSV written by R, Python or Excel. Not a
##             measurement: read as missing, and counted like the text.
## ---------------------------------------------------------------------------

#' A value written as a comparison with a limit: "<0,5", "< LD", ">2000", "≤0.1".
CENSORED_PREFIX_PATTERN <- "^(<|>|≤|≥)"

#' Words and abbreviations that stand for a non-detect or a trace, matched
#' after removing case, accents, spaces and punctuation ("n.d." -> "nd",
#' "No detectado" -> "nodetectado", "bajo L.D." -> "bajold").
CENSORED_WORD_PATTERN <- paste0(
  "^(nd|bdl|bld|bql|blq|nq|ld|lod|loq|lq|dl|ql|mdl|lc|tr|trace|traces|",
  "traza|trazas|",
  "(no|not|non)(detect|cuantific|quantif)[a-z]*|",
  "(below|bajo|under|inferior|menor|debajo)[a-z]*",
  "(lod|loq|ld|lq|dl|limit|detec|cuantif|quantif)[a-z]*)$")

#' A number with a comma as decimal mark, optionally with dots grouping the
#' thousands: "12,5", "-0,03", ",5", "1.250,75", "1,5e3".
DECIMAL_COMMA_PATTERN <-
  "^[+-]?([0-9]{1,3}([.][0-9]{3})+|[0-9]*),[0-9]+([eE][+-]?[0-9]+)?$"

#' The Spanish accented letters, replaced by their plain ASCII letter.
strip_accents <- function(x) {
  chartr("áéíóúüñÁÉÍÓÚÜÑ",
         "aeiouunAEIOUUN", x)
}

#' Lower case, without accents, spaces or punctuation: the form in which the
#' censored words are compared.
fold_token <- function(x) {
  gsub("[^a-z0-9]", "", tolower(strip_accents(x)))
}

#' What each cell of a column holds, when it is meant to be a number.
#'
#' @param x a column.
#' @return character vector, one entry per cell: "missing", "number", "comma",
#'   "censored", "nonfinite" («Inf», «-Inf», «NaN», NB-5) or "text".
cell_kinds <- function(x) {
  if (is.numeric(x)) {
    return(ifelse(is.infinite(x) | is.nan(x), "nonfinite",
                  ifelse(is.na(x), "missing", "number")))
  }
  s <- trimws(as.character(x))
  kind <- rep("text", length(s))
  kind[is.na(s) | !nzchar(s)] <- "missing"
  if (!is.character(x) && !is.factor(x)) return(kind)   # dates, logicals

  open <- kind == "text"
  num <- suppressWarnings(as.numeric(s))
  kind[open & is.finite(num)] <- "number"
  kind[open & (is.infinite(num) | is.nan(num))] <- "nonfinite"
  open <- kind == "text"
  kind[open & grepl(DECIMAL_COMMA_PATTERN, s)] <- "comma"
  open <- kind == "text"
  kind[open & (grepl(CENSORED_PREFIX_PATTERN, s) |
                 grepl(CENSORED_WORD_PATTERN, fold_token(s)))] <- "censored"
  kind
}

#' Count the cells of each kind in a column, with a few examples of each
#' problem, exactly as they are written in the file.
#'
#' @param max_examples how many distinct examples to keep per kind.
#' @return list with n_number, n_comma, n_censored, n_limit (censored cells
#'   written as a comparison, "<0,5"), n_text, n_missing, n_nonfinite
#'   («Inf», «NaN»: NB-5) and ex_comma, ex_censored, ex_text.
numeric_audit <- function(x, max_examples = 3) {
  k <- cell_kinds(x)
  s <- trimws(as.character(x))
  ex <- function(kind) utils::head(unique(s[k == kind]), max_examples)
  list(n_number = sum(k == "number"), n_comma = sum(k == "comma"),
       n_censored = sum(k == "censored"),
       n_limit = sum(k == "censored" & grepl(CENSORED_PREFIX_PATTERN, s)),
       n_text = sum(k == "text"), n_missing = sum(k == "missing"),
       n_nonfinite = sum(k == "nonfinite"),
       ex_comma = ex("comma"), ex_censored = ex("censored"),
       ex_text = ex("text"))
}

#' Is a column meant to hold numbers?
#'
#' A numeric column is. A text column is when most of its filled cells are
#' numbers, numbers with a decimal comma or censored values, and at least one
#' of them is an actual figure or a comparison with a limit: a column holding
#' only "ND" and "LD" is more likely a code than a measurement.
numeric_like <- function(x, audit = numeric_audit(x)) {
  if (is.numeric(x)) return(TRUE)
  if (!is.character(x) && !is.factor(x)) return(FALSE)
  useful <- audit$n_number + audit$n_comma + audit$n_censored
  useful > audit$n_text &&
    audit$n_number + audit$n_comma + audit$n_limit > 0
}

#' Examples of problem cells, quoted, for a message.
quote_examples <- function(x) {
  if (!length(x)) return("")
  paste0("\"", x, "\"", collapse = ", ")
}
