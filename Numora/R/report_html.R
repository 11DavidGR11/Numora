## ---------------------------------------------------------------------------
## report_html.R -- the self-contained HTML report. (UTF-8)
##
## The report is built directly in R: one standalone HTML file, with the
## stylesheet inlined and every figure embedded as a data URI. It fetches
## nothing from the network and needs no external tool (no pandoc). It is the
## only route since Numora 1.2.0 (NC-1): the rmarkdown template it once stood
## in for had fallen behind the designs added since.
## ---------------------------------------------------------------------------

#' Encode a ggplot as a PNG data URI, so the report needs no side-car files.
plot_data_uri <- function(plot, width_cm = 16, height_cm = 9, dpi = 130) {
  if (is.null(plot)) return(NULL)
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch({
    save_plot(plot, tmp, width_cm = width_cm, height_cm = height_cm, dpi = dpi)
    TRUE
  }, error = function(e) FALSE)
  if (!ok || !file.exists(tmp)) return(NULL)

  raw_png <- readBin(tmp, "raw", file.size(tmp))
  b64 <- gsub("[\r\n[:space:]]", "", jsonlite::base64_enc(raw_png))
  paste0("data:image/png;base64,", b64)
}

#' Escape text that goes into the HTML body or into an attribute.
#'
#' Quotes are escaped too (Numora 1.2.0, NC-5): the labels of the figures go
#' into alt='...' and the help texts into title='...', and an apostrophe
#' («Hoagland's») closed the attribute, or a name prepared for it opened
#' another one. As htmltools::htmlEscape(attribute = TRUE), with line breaks
#' and tabs kept as characters.
html_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  gsub("'", "&#39;", x, fixed = TRUE)
}

#' Render one data frame as an HTML table.
html_table <- function(tab) {
  if (is.null(tab) || !nrow(tab)) return("")
  head_cells <- paste0("<th>", html_escape(names(tab)), "</th>", collapse = "")
  body <- apply(tab, 1, function(row) {
    paste0("<tr>", paste0("<td>", html_escape(row), "</td>", collapse = ""),
           "</tr>")
  })
  paste0("<div class='tw'><table><thead><tr>", head_cells,
         "</tr></thead><tbody>", paste(body, collapse = ""),
         "</tbody></table></div>")
}

#' A titled section with an optional italic lead paragraph.
html_section <- function(title, ..., level = 2, lead = NULL) {
  parts <- c(...)
  parts <- parts[!vapply(parts, function(x) is.null(x) || !nzchar(x), logical(1))]
  if (!length(parts)) return("")
  paste0("<h", level, ">", html_escape(title), "</h", level, ">",
         if (!is.null(lead)) paste0("<p class='lead'>", html_escape(lead), "</p>"),
         paste(parts, collapse = ""))
}

#' What was done with the validation controls (N10), as the sentence the
#' results show above the cards; "" when none was set aside or included.
validation_note_text <- function(state, lang = DEFAULT_LANG) {
  v <- state$validation
  if (is.null(v) || !length(v$levels) ||
      !(v$status %||% "none") %in% c("out", "in_family")) {
    return("")
  }
  tr(paste0("val_validation_", v$status), lang,
     levels = paste(v$levels, collapse = ", "))
}

#' validation_note_text() as a paragraph of the HTML report.
validation_note_html <- function(state, lang = DEFAULT_LANG) {
  txt <- validation_note_text(state, lang)
  if (nzchar(txt)) paste0("<p class='caveat'>", html_escape(txt), "</p>") else NULL
}

#' Origin section of the report, when the data come from an Excel for Numora.
#'
#' Where the data come from, for an Excel for Numora: its experiments, their
#' SHA-256 and the BioTracker version, and its parameters with their labels,
#' units and cell states. Empty for any other file.
report_origin_html <- function(state, lang = DEFAULT_LANG) {
  src <- state$provenance[["source", exact = TRUE]]
  if (!identical(src$kind, BX_KIND)) return("")
  paste0(
    html_section(tr("bx_origin", lang), html_table(bx_origin_table(src, lang)),
                 level = 2, lead = tr("bx_origin_lead", lang)),
    html_section(tr("bx_variables", lang), html_table(bx_variables_table(src, lang)),
                 level = 3)
  )
}

#' Build the whole report as one standalone HTML file: every design writes its
#' section here.
render_report_html <- function(state, path, lang = DEFAULT_LANG,
                               meta = list()) {

  st <- state
  L <- function(key, ...) tr(key, lang, ...)
  ex <- function(key) explain(key, lang)
  mag <- isTRUE(st$options$show_magnitude)
  p_html <- function(x, cls = NULL) {
    if (is.null(x) || !nzchar(x)) return("")
    paste0("<p", if (!is.null(cls)) paste0(" class='", cls, "'"), ">",
           html_escape(x), "</p>")
  }
  h3 <- function(key) paste0("<h3>", html_escape(L(key)), "</h3>")
  # Tables and figures name every response by its label and unit when the data
  # come from an Excel for Numora (with_response_units, tables.R). The report
  # is a UTF-8 page read on screen or printed from the browser, like the
  # application, so its tables and cards write the unit for reading ("NmL CH₄
  # g VS⁻¹", pretty_unit()); the figures, and the headings that name them,
  # keep the plain unit their axis shows. An output that is not HTML would pass
  # pretty = FALSE.
  pretty <- TRUE
  plain_table <- html_table
  html_table <- function(tab) {
    plain_table(with_response_units(tab, st, lang, pretty = pretty))
  }

  body <- character(0)

  ## --- header ---------------------------------------------------------------
  # The logo beside the title, as in BioTracker's report: the two reports are
  # recognisably from the same family when they sit side by side (teal and blue).
  body <- c(body, paste0(
    "<header class='rp-head'>", logo_svg(56), "<div>",
    "<h1>", html_escape(meta$title %||% L("app_title")), "</h1>",
    "<p class='meta'>",
    if (nzchar(meta$author %||% "")) paste0(html_escape(meta$author), " · "),
    format(Sys.Date(), "%d/%m/%Y"), " · ", html_escape(APP_NAME), " ",
    html_escape(APP_VERSION), "</p></div></header>",
    "<p class='privacy'>", html_escape(L("privacy_note")), "</p>",
    "<p class='meta'>",
    html_escape(L("rep_source")), ": <strong>",
    html_escape(meta$source %||% "-"), "</strong> · ",
    html_escape(L("prov_rows_analysed")), ": <strong>",
    if (!is.null(st$data)) nrow(st$data) else "-", "</strong> · ",
    html_escape(L("an_alpha")), ": <strong>",
    localise_decimal(format(st$options$alpha), lang),
    "</strong> · ", html_escape(L("an_estimand")), ": <strong>",
    html_escape(L(paste0("estimand_", st$options$estimand %||% "mean"))),
    "</strong></p>"
  ))

  ## --- origin (Excel for Numora) ---------------------------------------------
  body <- c(body, report_origin_html(st, lang))

  ## --- methods --------------------------------------------------------------
  # Every procedure this analysis ran, with its sources (references.R).
  sources <- report_sources_html(st, lang)
  body <- c(body, html_section(L("rep_methods"), p_html(meta$methods),
                               if (nzchar(sources)) paste0(h3("rep_sources"), sources),
                               level = 2))
  ## Tanda 3 (N20, N21): censored responses (survival) and two-stage procedures
  body <- c(body, t3_report_main_html(st, lang, html_table))

  # Everything that was removed is declared here, whether it was a rule, a
  # manual exclusion or the stability filter. An undeclared exclusion is not
  # reproducible.
  if (!is.null(st$filter_summary) || length(st$exclusions$rules %||% list()) ||
      length(st$exclusions$manual %||% integer(0)) ||
      isTRUE(st$filter$enabled)) {
    body <- c(body, html_section(
      L("clean_title"),
      p_html(data_handling_sentence(st, lang)),
      if (length(st$exclusions$rules %||% list())) {
        html_table(table_rules(st$exclusions$rules, lang = lang))
      },
      p_html(ex("exclusions")$care, "caveat"),
      html_table(table_filter_summary(st$filter_summary, lang)),
      level = 3))
  }

  ## --- the designs: one reactor, paired units, curves, categorical and
  ## non-linear responses, dose, correlation, blocks, linear models -------------
  # Each section comes from its entry in the registry of results
  # (results_registry.R): the same cards, tables and figures as on screen.
  body <- c(body, results_report_html(st, lang, "design", html_table, pretty, p_html))

  ## --- primary results --------------------------------------------------------
  if (!is.null(st$oneway) && "oneway" %in% (st$options$modules %||% "")) {
    # The cards are drawn exactly as the application draws them: same builder,
    # same stylesheet, so the report and the screen cannot disagree.
    body <- c(body, html_section(
      L("res_global"),
      if (small_n_results(st$oneway)) p_html(L("note_small_n_ci_first"), "caveat"),
      validation_note_html(st, lang),
      result_cards_html(st$oneway, lang, mag, source = st, pretty_units = pretty),
      html_table(table_global(st$oneway, lang, mag)),
      h3("res_why"),
      html_table(table_rationale(st$oneway, lang)),
      h3("res_confidence"),
      p_html(ex("confidence")$means),
      html_table(table_confidence(st$oneway, lang)),
      p_html(ex("multiplicity")$why),
      p_html(ex("effect_size")$care),
      lead = ex("global_test")$means))
  }

  ## --- pairwise ---------------------------------------------------------------
  if (!is.null(st$oneway$posthoc)) {
    e <- ex("posthoc")
    body <- c(body, html_section(
      L("res_posthoc"),
      html_table(table_posthoc(st$oneway, lang, mag)),
      p_html(e$means),
      lead = e$what))
  }

  ## --- against the control ---------------------------------------------------
  if (!is.null(st$oneway$control)) {
    e <- ex("control")
    figs <- unlist(lapply(st$oneway$responses, function(nm) {
      lab <- column_axis_label(st, nm, lang)
      uri <- plot_data_uri(plot_control(st$oneway, nm, lang, title = lab),
                           height_cm = 6)
      if (is.null(uri)) return(NULL)
      paste0("<img alt='", html_escape(lab), "' src='", uri, "'/>")
    }))
    body <- c(body, html_section(
      L("res_control"),
      p_html(L("res_control_help", level = st$oneway$control$Control[1])),
      html_table(table_control(st$oneway, lang)),
      p_html(ex("pct_change")$means),
      if (isTRUE(st$oneway$tost)) p_html(ex("equivalence")$care, "caveat"),
      paste(figs, collapse = ""),
      lead = e$what))
  }

  ## --- planning the next trial ----------------------------------------------
  if (!is.null(st$oneway$planning)) {
    body <- c(body, html_section(
      L("res_planning"),
      html_table(table_planning(st$oneway, lang)),
      p_html(ex("planning")$care, "caveat"),
      lead = L("res_planning_help", power = round(100 * MDE_POWER))))
  }

  ## --- descriptives ---------------------------------------------------------
  if (!is.null(st$oneway)) {
    e <- ex("descriptives")
    body <- c(body, html_section(
      L("res_desc"), html_table(table_desc(st$oneway, lang, source = st)),
      lead = paste(e$what, e$means)))
  }

  ## --- validation controls (N10) -------------------------------------------
  vt <- table_validation(st, lang)
  if (!is.null(vt)) {
    body <- c(body, html_section(
      L("res_validation"), html_table(vt),
      lead = L("res_validation_intro")))
  }

  ## --- diagnostics ------------------------------------------------------------
  if (!is.null(st$oneway)) {
    e <- ex("assumptions")
    body <- c(body, html_section(
      L("res_diag"),
      html_table(table_diagnostics(st$oneway, lang)),
      if (!is.null(table_robust(st$oneway, lang))) {
        paste0(h3("res_robust"), html_table(table_robust(st$oneway, lang)))
      },
      if (!is.null(st$independence)) {
        paste0(h3("res_indep"),
               html_table(table_independence(st$independence, lang, source = st)),
               p_html(ex("independence")$care, "caveat"))
      },
      lead = paste(e$what, e$why)))
  }

  ## --- figures --------------------------------------------------------------
  if (!is.null(st$oneway)) {
    figs <- unlist(lapply(st$oneway$responses, function(nm) {
      lab <- column_axis_label(st, nm, lang)
      uri <- plot_data_uri(plot_groups(
        st$oneway$results[[nm]], ylab = lab,
        xlab = column_label(st, st$oneway$results[[nm]]$group, lang),
        conf = 1 - (st$oneway$alpha %||% 0.05), lang = lang))
      if (is.null(uri)) return(NULL)
      paste0("<h3>", html_escape(lab), "</h3>",
             "<img alt='", html_escape(lab), "' src='", uri, "'/>")
    }))
    body <- c(body, html_section(L("res_plots"), paste(figs, collapse = ""),
                                 lead = ex("plot_groups")$what))
  }

  ## --- factorial ------------------------------------------------------------
  if (!is.null(st$twoway) && !is.null(st$twoway$table)) {
    e <- ex("twoway")
    inter <- if (!is.null(st$data)) {
      unlist(lapply(st$twoway$responses, function(nm) {
        lab <- column_axis_label(st, nm, lang)
        uri <- plot_data_uri(plot_interaction(
          st$data, nm, st$vars$group, st$vars$factor2, ylab = lab,
          xlab = column_label(st, st$vars$factor2, lang),
          reference = st$oneway$reference,
          colour_lab = column_label(st, st$vars$group, lang)),
          height_cm = 8)
        if (is.null(uri)) return(NULL)
        paste0("<h3>", html_escape(lab), "</h3>",
               "<img alt='", html_escape(lab), "' src='", uri, "'/>")
      }))
    } else NULL

    # The cards of the factorial model lead the section, as they lead the
    # results on screen (twoway_cards_html(), ui_helpers.R).
    body <- c(body, html_section(
      L("res_twoway"),
      if (small_n_twoway(st$twoway)) p_html(L("note_small_n_ci_first"), "caveat"),
      twoway_cards_html(st$twoway, lang, source = st, pretty_units = pretty),
      html_table(table_twoway(st$twoway, lang, source = st)),
      h3("res_tw_cells"),
      html_table(table_twoway_cells(st$twoway, lang, source = st)),
      h3("res_tw_contrasts"),
      p_html(L("res_tw_contrasts_help")),
      html_table(table_twoway_contrasts(st$twoway, lang, source = st)),
      h3("res_diag"),
      html_table(table_twoway_assumptions(st$twoway, lang)),
      p_html(e$care, "caveat"),
      if (!is.null(inter)) {
        paste0(h3("res_interaction"), p_html(ex("plot_interaction")$means, "lead"),
               paste(inter, collapse = ""))
      },
      lead = paste(e$what, e$means)))
  }

  ## --- sensitivity ----------------------------------------------------------
  if (!is.null(st$sensitivity) && !is.null(st$sensitivity$long)) {
    e <- ex("sensitivity")
    body <- c(body, html_section(
      L("res_sens"),
      html_table(table_sens_summary(st$sensitivity, lang)),
      h3("res_sens_detail"),
      html_table(table_sensitivity(st$sensitivity, lang)),
      p_html(e$care, "caveat"),
      lead = paste(e$what, e$means)))
  }

  ## --- what the caller adds, already built (30-11-2026): BioTracker's same
  ## analysis with its other criterion (analisis.R, an_sens_report_html()),
  ## which until then was only on its screen ----------------------------------
  extra <- meta$extra_html %||% character(0)
  if (length(extra) && any(nzchar(extra))) body <- c(body, paste(extra, collapse = ""))

  ## --- Tanda 5: the complementary analyses and the edited cells (results_registry.R) ---
  body <- c(body, results_report_html(st, lang, "complement", html_table, pretty, p_html))

  ## --- warnings -------------------------------------------------------------
  notes <- c(notes_as_text(st$oneway$notes, lang, source = st),
             notes_as_text(st$twoway$notes, lang, source = st),
             notes_as_text(st$sensitivity$notes, lang, source = st))
  iss <- issues_as_df(st$issues, lang, source = st)
  iss <- iss[iss$level != "info", , drop = FALSE]

  warn_html <- if (!length(notes) && !nrow(iss)) {
    paste0("<p class='ok'>", html_escape(L("res_no_notes")), "</p>")
  } else {
    items <- c(
      vapply(notes, function(x) paste0("<li>", html_escape(x), "</li>"),
             character(1)),
      if (nrow(iss)) paste0("<li><strong>", html_escape(level_label(iss$level, lang)),
                            ":</strong> ", html_escape(iss$text), "</li>") else character(0)
    )
    paste0("<ul class='warnings'>", paste(items, collapse = ""), "</ul>")
  }
  body <- c(body, html_section(L("res_notes"), warn_html))

  ## Tanda 3 (N21): the history of the runs of the session
  body <- c(body, t3_report_history_html(st, lang, html_table))

  ## --- provenance -----------------------------------------------------------
  body <- c(body, html_section(
    L("res_provenance"),
    html_table(provenance_table(st$provenance, lang)),
    lead = L("res_provenance_help")))

  ## --- references: only the ones cited above -------------------------------
  body <- c(body, html_section(L("rep_references"), refs_html(report_refs_used(st))))

  html <- paste0(
    "<!DOCTYPE html><html lang='", lang, "'><head><meta charset='utf-8'/>",
    "<meta name='viewport' content='width=device-width, initial-scale=1'/>",
    "<title>", html_escape(meta$title %||% L("app_title")), "</title>",
    "<style>", report_css(), "</style></head><body><main>",
    paste(body, collapse = "\n"), "</main></body></html>"
  )

  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(html)), con)
  invisible(path)
}

#' Stylesheet of the standalone report, inlined so the file stands alone.
report_css <- function() {
  paste0(cards_css(), "
  :root { --ink:#1e293b; --muted:#475569; --line:#d6deea; --accent:#1d4ed8; --accent2:#1e3a8a; }
  * { box-sizing: border-box; }
  body { margin:0; background:#f1f4f9; color:var(--ink);
         font-family: 'Segoe UI', system-ui, -apple-system, Roboto, Arial, sans-serif;
         font-size:15px; line-height:1.55; }
  header.rp-head { display:flex; gap:16px; align-items:center; border-bottom:3px solid var(--accent);
                   padding-bottom:14px; margin-bottom:18px; }
  header.rp-head svg { flex:none; }
  header.rp-head h1 { color:var(--accent2); }
  header.rp-head p.meta { margin:.15rem 0 0; }
  a { color:var(--accent); }
  main { max-width:52rem; margin:0 auto; padding:2rem 1.25rem 4rem;
         background:#fff; border-left:1px solid var(--line);
         border-right:1px solid var(--line); min-height:100vh; }
  h1 { font-size:1.7rem; margin:0 0 .25rem; }
  h2 { font-size:1.25rem; margin:2rem 0 .5rem; padding-bottom:.25rem;
       color:var(--accent2); border-bottom:1px solid var(--line); }
  h3 { font-size:1.02rem; margin:1.25rem 0 .4rem; color:var(--muted); }
  p { margin:.5rem 0; }
  p.lead { font-style:italic; color:var(--muted); }
  p.meta { color:var(--muted); font-size:.88rem; }
  p.small { font-size:.8rem; }
  p.privacy { background:#eef4ff; border-left:3px solid var(--accent);
              padding:.6rem .8rem; font-size:.85rem; color:var(--muted); }
  p.caveat { background:#fff6e5; border-left:3px solid #E69F00;
             padding:.6rem .8rem; font-size:.9rem; }
  p.ok { background:#eaf6ef; border-left:3px solid #009E73;
         padding:.6rem .8rem; }
  .tw { overflow-x:auto; margin:.6rem 0 1rem; }
  table { border-collapse:collapse; width:100%; font-size:.88rem; }
  th, td { border-bottom:1px solid var(--line); padding:.35rem .5rem;
           text-align:right; white-space:nowrap; }
  th { background:#eef3fb; font-weight:600; text-align:center; }
  td:first-child, th:first-child { text-align:left; }
  tbody tr:nth-child(even) { background:#f8faff; }
  img { max-width:100%; height:auto; display:block; margin:.5rem auto 1rem;
        border:1px solid var(--line); border-radius:6px; }
  ul.warnings { background:#fff6e5; border-left:3px solid #E69F00;
                padding:.7rem 1rem .7rem 2rem; border-radius:0 6px 6px 0; }
  ul.warnings li { margin:.2rem 0; font-size:.9rem; }
  hr { border:0; border-top:1px solid var(--line); margin:2rem 0 1rem; }
  @media print { body { background:#fff; } main { border:0; max-width:none; } }
  ", refs_css())
}

