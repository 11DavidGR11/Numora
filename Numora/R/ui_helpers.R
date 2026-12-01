## ---------------------------------------------------------------------------
## ui_helpers.R -- reusable interface pieces. (UTF-8)
##
## LANGUAGE SWITCHING
##
## Every static label is rendered as an element carrying a data-i18n attribute
## holding its key. A small script swaps the text of those elements in the
## browser when the language changes. Rebuilding the interface server-side would
## have been simpler to write, but it would reset every control the user had
## already filled in, so the swap is done in the client and the inputs keep
## their state. Server-rendered content (tables, messages, explanations) simply
## re-renders, because it depends on the language reactive.
## ---------------------------------------------------------------------------

#' A translatable inline label.
i18n <- function(key, tag = "span", ...) {
  htmltools::tag(tag, list(`data-i18n` = key, tr(key, DEFAULT_LANG), ...))
}

#' A translatable block of explanatory text.
i18n_p <- function(key, class = "text-muted small") {
  htmltools::tag("p", list(`data-i18n` = key, class = class,
                           tr(key, DEFAULT_LANG)))
}

#' A small help marker whose tooltip is translatable.
help_tip <- function(key) {
  htmltools::tag("span", list(
    class = "help-tip",
    `data-i18n-title` = key,
    title = tr(key, DEFAULT_LANG),
    `aria-label` = tr(key, DEFAULT_LANG),
    tabindex = "0",
    "?"
  ))
}

#' A field label with an optional help marker next to it.
labelled <- function(key, help_key = NULL) {
  htmltools::tagList(i18n(key), if (!is.null(help_key)) help_tip(help_key))
}

## The emblem, drawn in the same hand and the same box as BioTracker's flask:
## a thick dark outline, pale glass, a saturated fill and the small yellow
## hexagon in the top-right corner that both marks share. BioTracker is teal
## and mint; Numora is blue. Numora is the sibling that compares what BioTracker
## measured, so its plate holds a distribution with three group estimates
## above it, each with its confidence interval -- the effect and its
## uncertainty, which is what the application reports.
##
## Nothing is loaded from disk or from the network. The page, the favicon and
## the files in www/ (logo.svg, logo-64.png, logo-32.png, Numora.ico) are all
## drawn from the single string below, so they can never disagree.
LOGO_INK  <- "#0b1f3a"
LOGO_SVG_BODY <- paste0(
  "<rect x='5' y='12' width='45' height='45' rx='10' fill='#cfe3ff' stroke='", LOGO_INK, "' stroke-width='3.4'/>",
  "<path d='M10.5 19.5 v6' stroke='#ffffff' stroke-width='2.6' stroke-linecap='round' opacity='.9'/>",
  "<path d='M8.8 51.5 C 17 51.5 19.5 37.5 27.5 37.5 C 35.5 37.5 38 51.5 46.2 51.5 Z' fill='#3b82f6' stroke='",
  LOGO_INK, "' stroke-width='2.8' stroke-linejoin='round'/>",
  "<g stroke='", LOGO_INK, "' stroke-width='2.4' stroke-linecap='round'>",
  "<path d='M16.5 26 V 38 M13.6 26 H 19.4 M13.6 38 H 19.4'/>",
  "<path d='M27.5 17.5 V 29.5 M24.6 17.5 H 30.4 M24.6 29.5 H 30.4'/>",
  "<path d='M38.5 22 V 34 M35.6 22 H 41.4 M35.6 34 H 41.4'/></g>",
  "<g fill='#ffffff' stroke='", LOGO_INK, "' stroke-width='2.2'>",
  "<circle cx='16.5' cy='32' r='2.7'/><circle cx='27.5' cy='23.5' r='2.7'/><circle cx='38.5' cy='28' r='2.7'/></g>",
  "<path d='M53 4 L58.2 7 L58.2 13 L53 16 L47.8 13 L47.8 7 Z' fill='none' stroke='", LOGO_INK,
  "' stroke-width='4.8' stroke-linejoin='round'/>",
  "<path d='M53 4 L58.2 7 L58.2 13 L53 16 L47.8 13 L47.8 7 Z' fill='none' stroke='#fbbf24' stroke-width='2.4' stroke-linejoin='round'/>"
)

#' The whole emblem as an SVG document (for www/logo.svg and the favicon).
logo_svg <- function(size = 64) {
  paste0("<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 64 64' width='", size,
         "' height='", size, "'>", LOGO_SVG_BODY, "</svg>")
}

#' The emblem, drawn inline.
#'
#' @param id_suffix kept for the callers that pass it; the drawing has no
#'   gradients any more, so no ids can collide.
app_logo <- function(size = 30, title = NULL, id_suffix = "") {
  htmltools::tags$svg(
    xmlns = "http://www.w3.org/2000/svg", viewBox = "0 0 64 64",
    width = size, height = size, class = "app-logo",
    role = if (is.null(title)) "presentation" else "img",
    `aria-hidden` = if (is.null(title)) "true",
    if (!is.null(title)) htmltools::tags$title(title),
    htmltools::HTML(LOGO_SVG_BODY)
  )
}

#' A favicon built from the same emblem, embedded as a data URI.
#'
#' A link to a file would mean a request; the mark is small enough to travel
#' inside the page itself. "#" has to be percent-encoded for the URI to
#' survive: it would otherwise start a fragment and cut the document in half.
app_favicon <- function() {
  htmltools::tags$link(rel = "icon", type = "image/svg+xml",
                       href = paste0("data:image/svg+xml,", gsub("#", "%23", logo_svg(64), fixed = TRUE)))
}

#' The bar above every page: identity on the left, controls on the right.
#'
#' It replaces the row of tab links a navbar would draw. Naming the six steps
#' twice, once in a navbar and once in the progress strip below it, made the
#' reader choose between two identical navigations; the strip is the one that
#' also says how far along they are, so it is the one that stays.
app_topbar <- function(lang = DEFAULT_LANG) {
  htmltools::tags$header(
    class = "app-topbar",
    # The mark and, beside it, that everything stays on this computer: said
    # once, where it is always seen, in the place and with the icon of
    # BioTracker (FA-6 of the evaluation of 13-11-2026).
    htmltools::tags$div(
      class = "topbar-id",
      htmltools::tags$button(
        type = "button", class = "brand",
        title = tr("nav_intro", lang),
        onclick = "Shiny.setInputValue('nav_goto', 'intro', {priority: 'event'})",
        app_logo(34, id_suffix = "-bar"),   # the size of BioTracker's mark in its bar
        htmltools::tags$span(
          class = "brand-text",
          htmltools::tags$span(class = "brand-name", APP_NAME),
          i18n("app_subtitle", tag = "span", class = "brand-tag")
        )
      ),
      htmltools::tags$span(
        class = "topbar-local", `data-i18n-title` = "topbar_local_title",
        title = tr("topbar_local_title", lang),
        shiny::icon("laptop"), " ", i18n("topbar_local", tag = "span")
      )
    ),
    htmltools::tags$div(
      class = "topbar-actions",
      htmltools::tags$button(
        type = "button", class = "topbar-link",
        onclick = "Shiny.setInputValue('nav_goto', 'intro', {priority: 'event'})",
        i18n("nav_intro")
      ),
      # Tanda 3 (N22): planning a new experiment (power and sample size)
      htmltools::tags$button(
        type = "button", class = "topbar-link",
        onclick = "Shiny.setInputValue('nav_goto', 'power', {priority: 'event'})",
        i18n("nav_power")
      ),
      # The language as two pills, as in BioTracker: one click, no menu; and
      # then the dark mode, in BioTracker's order.
      htmltools::tags$span(
        class = "topbar-lang", role = "group", `aria-label` = "Idioma / Language",
        lapply(names(LANGUAGES), function(nm) {
          code <- LANGUAGES[[nm]]
          htmltools::tags$button(
            type = "button", `data-lang` = code, title = nm,
            class = if (identical(code, lang)) "on",
            `aria-pressed` = if (identical(code, lang)) "true" else "false",
            onclick = sprintf("Shiny.setInputValue('lang', '%s', {priority: 'event'})", code),
            toupper(code)
          )
        })
      ),
      bslib::input_dark_mode(id = "dark_mode", mode = "light")
    )
  )
}

#' The icon of each step card, drawn as in BioTracker: a Font Awesome icon in
#' a small tinted square (shiny::icon() serves it from the installed package,
#' never from a network). The callers name the icon by a glyph, which stays the
#' fallback for any glyph not listed here.
STEP_ICONS <- c(
  "\u2630" = "table-list",       "\u25a4" = "table",           "\u2317" = "table-columns",
  "\u21f2" = "box-open",         "\u2687" = "vials",           "\u25c8" = "shapes",
  "\u2211" = "calculator",       "\u2713" = "circle-check",    "\u2715" = "circle-xmark",
  "\u26a0" = "triangle-exclamation", "\u26e8" = "shield-halved", "<" = "less-than",
  "{ }" = "code",               "\u00b6" = "book-open",       "\u21c4" = "right-left",
  "\u229e" = "table-cells",      "\u2326" = "eraser",          "\u25c7" = "diagram-project",
  "\u25d4" = "chart-line",       "\u2611" = "square-check",    "\u2696" = "scale-balanced",
  "\u2750" = "file-lines",       "\u29d7" = "filter"
)
#' Cards that say what applies, what does not and where the limits are take
#' the colour of that answer; every other card takes the accent.
STEP_TONES <- c("\u2713" = "ok", "\u2715" = "danger", "\u26a0" = "warn")

#' A numbered step card: the visual unit of every page.
#'
#' @param icon optional glyph naming the icon of the header (STEP_ICONS), a
#'   silent landmark that lets the eye find a card again without reading it.
step_card <- function(title_key, ..., subtitle_key = NULL, icon = NULL) {
  fa <- if (!is.null(icon)) unname(STEP_ICONS[icon]) else NA_character_
  tone <- if (!is.null(icon)) unname(STEP_TONES[icon]) else NA_character_
  bslib::card(
    class = paste("step-card", if (!is.na(tone)) paste0("tone-", tone)),
    bslib::card_header(
      if (!is.null(icon)) {
        htmltools::tags$span(class = "step-icon", `aria-hidden` = "true",
                             if (!is.na(fa)) shiny::icon(fa) else icon)
      },
      htmltools::tags$span(class = "step-title", i18n(title_key)),
      if (!is.null(subtitle_key)) {
        htmltools::tags$span(class = "step-subtitle", i18n(subtitle_key))
      }
    ),
    bslib::card_body(...)
  )
}

#' One collapsible explanation, titled with its own subject.
#'
#' The summary names what the explanation is about. A row of identical "how to
#' read this" links tells the reader nothing about which of them covers the
#' table they are looking at.
explain_item <- function(key, lang = DEFAULT_LANG) {
  e <- explain(key, lang)
  if (is.null(e)) return(NULL)
  htmltools::tags$details(
    class = "explain-item",
    htmltools::tags$summary(e$subject),
    htmltools::tags$dl(
      htmltools::tags$dt(tr("expl_what", lang)),
      htmltools::tags$dd(e$what),
      htmltools::tags$dt(tr("expl_why", lang)),
      htmltools::tags$dd(e$why),
      htmltools::tags$dt(tr("expl_means", lang)),
      htmltools::tags$dd(e$means),
      htmltools::tags$dt(tr("expl_care", lang)),
      htmltools::tags$dd(e$care),
      # The works the text cites, in full, from the registry (references.R).
      if (length(refs <- explain_refs(key)))
        htmltools::tagList(htmltools::tags$dt(tr("rep_references", lang)),
                           htmltools::tags$dd(lapply(refs, htmltools::tags$div)))
    )
  )
}

#' A titled block gathering the explanations that belong to one section.
#'
#' Rendering the explanations inside a labelled box anchors them to the content
#' they describe, instead of leaving loose links floating between tables.
explain_group <- function(keys, lang = DEFAULT_LANG) {
  items <- Filter(Negate(is.null), lapply(keys, explain_item, lang = lang))
  if (!length(items)) return(NULL)
  htmltools::tags$section(
    class = "explain-group",
    `aria-label` = tr("how_to_read", lang),
    htmltools::tags$h6(class = "explain-head",
                       htmltools::tags$span(class = "explain-icon",
                                            `aria-hidden` = "true", "?"),
                       tr("how_to_read", lang)),
    items
  )
}

#' Render a list of validation issues as accessible alert boxes.
#'
#' Errors first: they are the ones that block the analysis. Nothing is ever
#' hidden, and nothing is downgraded to a silent console message.
#'
#' @param source what the labels of the columns are read from (the manifest,
#'   the analysis state; column_label()); NULL keeps the column names.
alert_box <- function(issues, lang = DEFAULT_LANG, show_info = TRUE,
                      source = NULL) {
  if (!length(issues)) return(NULL)
  df <- issues_as_df(issues, lang, source)
  if (!show_info) df <- df[df$level != "info", , drop = FALSE]
  df <- df[!duplicated(df$text), , drop = FALSE]
  if (!nrow(df)) return(NULL)

  cls <- c(error = "alert-danger", warning = "alert-warning",
           info = "alert-info")
  icon <- c(error = "⚠", warning = "⚠", info = "ℹ")

  one_alert <- function(level, text) {
    htmltools::tags$div(
      class = paste("alert app-alert", cls[[level]]),
      role = if (level == "error") "alert" else "status",
      htmltools::tags$span(class = "alert-icon", `aria-hidden` = "true",
                           icon[[level]]),
      htmltools::tags$span(text)
    )
  }

  loud <- df[df$level != "info", , drop = FALSE]
  loud <- loud[order(match(loud$level, c("error", "warning"))), , drop = FALSE]
  quiet <- df[df$level == "info", , drop = FALSE]

  # Several informational notes at once drown the errors that matter, so they
  # are folded into one collapsible line. Nothing is dropped: the user can open
  # it, and they all travel to the report as well.
  quiet_ui <- if (nrow(quiet) == 1) {
    one_alert("info", quiet$text[1])
  } else if (nrow(quiet) > 1) {
    htmltools::tags$details(
      class = "alert app-alert alert-info info-group",
      htmltools::tags$summary(tr("alert_info_group", lang, n = nrow(quiet))),
      htmltools::tags$ul(lapply(quiet$text, htmltools::tags$li))
    )
  }

  htmltools::tagList(
    lapply(seq_len(nrow(loud)), function(i) one_alert(loud$level[i],
                                                      loud$text[i])),
    quiet_ui
  )
}

#' A plain informational note (already translated text).
note_box <- function(text, level = "info") {
  cls <- c(error = "alert-danger", warning = "alert-warning",
           info = "alert-info", ok = "alert-success")[level]
  htmltools::tags$div(class = paste("alert app-alert", cls), role = "status",
                      htmltools::tags$span(text))
}

#' A compact "key figure" tile used in the file summary.
#'
#' @param tone "neutral", "ok", "warn" or "accent". The tone colours a thin rule
#'   on the left of the tile, never the number itself: a coloured figure reads
#'   as a value, and these tiles are counts, not verdicts.
#' @param hint optional already-translated second line, for the detail that
#'   would otherwise force the reader to open a table.
stat_tile <- function(label_key, value, tone = "neutral", hint = NULL) {
  htmltools::tags$div(
    class = paste0("stat-tile tone-", tone),
    htmltools::tags$div(class = "stat-value", value),
    htmltools::tags$div(class = "stat-label", i18n(label_key)),
    if (!is.null(hint)) htmltools::tags$div(class = "stat-hint", hint)
  )
}

#' Row of tiles.
#'
#' The card body is a flex column, which turns every child into a full-width
#' block; the tiles need their own flex row to sit side by side.
stat_row <- function(...) {
  htmltools::tags$div(class = "stat-row", ...)
}

#' The empty state of a step: what is missing and what to do about it.
#'
#' A bare "no file loaded yet" tells the user they are stuck without telling
#' them how to get out. The glyph gives the page a centre of gravity, and the
#' optional action puts the way forward inside the message itself.
hero_box <- function(glyph, title, text, action = NULL) {
  htmltools::tags$div(
    class = "hero-box",
    htmltools::tags$div(class = "hero-glyph", `aria-hidden` = "true", glyph),
    htmltools::tags$h5(class = "hero-title", title),
    htmltools::tags$p(class = "hero-text", text),
    if (!is.null(action)) htmltools::tags$div(class = "hero-action", action)
  )
}

#' The progress bar of the whole application, rendered above every step.
#'
#' Six tabs in a navbar say what the steps are called; they do not say which of
#' them are already satisfied, which one is being worked on, and which cannot be
#' reached yet. That is the question a user actually has, so it gets its own
#' strip: a done step is filled, the current one is ringed, an unreachable one
#' is dimmed and does not respond to a click.
#'
#' @param steps list of lists with value, key, state ("done", "current",
#'   "todo"), enabled, and an optional flag for an optional step.
#' @param input_id name of the Shiny input the click reports the step to.
app_stepper <- function(steps, lang = DEFAULT_LANG, input_id = "nav_goto") {
  item <- function(i, s) {
    on <- isTRUE(s$enabled)
    htmltools::tags$li(
      class = paste0("wiz-step is-", s$state, if (!on) " is-locked"),
      htmltools::tags$button(
        type = "button",
        class = "wiz-btn",
        disabled = if (!on) "disabled",
        onclick = if (on) {
          paste0("Shiny.setInputValue('", input_id, "', '", s$value,
                 "', {priority: 'event'})")
        },
        `aria-current` = if (identical(s$state, "current")) "step",
        htmltools::tags$span(
          class = "wiz-mark", `aria-hidden` = "true",
          if (identical(s$state, "done")) "✓" else as.character(i)),
        htmltools::tags$span(
          class = "wiz-label",
          htmltools::tags$span(class = "wiz-name", tr(s$key, lang)),
          if (isTRUE(s$optional)) {
            htmltools::tags$span(class = "wiz-opt", tr("wiz_optional", lang))
          }
        )
      )
    )
  }
  htmltools::tags$nav(
    class = "wizard-wrap", `aria-label` = tr("wiz_progress", lang),
    htmltools::tags$ol(
      class = "wizard",
      lapply(seq_along(steps), function(i) item(i, steps[[i]]))
    )
  )
}

#' A DT table with the look the rest of the application uses.
#'
#' Every result table in the application is built the same way, so the search
#' box and the paging threshold are decided once here instead of drifting apart
#' output by output.
#'
#' @param sig_col already-translated name of the significance column, coloured
#'   when it is present.
#' @param lang language of the table's own texts ("Filas 1 a 7 de 7",
#'   "Buscar:", "Siguiente") and of its decimal mark; by default, the language
#'   the current session is using (dt_session_lang()).
dt_table <- function(tab, page = 15, sig_col = NULL, selection = "none",
                     dom = NULL, lang = NULL) {
  if (is.null(tab) || !nrow(tab)) return(NULL)
  lang <- lang %||% dt_session_lang()
  layout <- dom %||% (if (nrow(tab) > page) "tip" else "t")
  d <- DT::datatable(
    tab, rownames = FALSE, selection = selection,
    class = "compact stripe hover row-border",
    options = list(
      dom = layout,
      # A table with no paging control must not page silently: it would hide
      # rows behind a button that is not on the screen.
      paging = grepl("p", layout, fixed = TRUE),
      pageLength = page, scrollX = TRUE, autoWidth = FALSE,
      columnDefs = dt_wrap_defs(tab),
      language = dt_language(lang)
    )
  )
  if (!is.null(sig_col) && sig_col %in% names(tab)) {
    d <- DT::formatStyle(
      d, sig_col,
      fontWeight = "bold",
      color = DT::styleEqual(c("***", "**", "*", "ns", "-"),
                             c("#0a6b4f", "#0a6b4f", "#0a6b4f",
                               "#6b7684", "#9aa3ad"))
    )
  }
  d
}

#' The texts DataTables writes around a table, in the language of the page.
#'
#' Given inline, from the dictionary: DataTables can also fetch a translation
#' file from a URL, and the application never reaches the network. `decimal`
#' is what lets a column of "0,967" sort as numbers in Spanish.
dt_language <- function(lang = DEFAULT_LANG) {
  if (length(lang) != 1 || is.na(lang) || !lang %in% LANGUAGES) lang <- DEFAULT_LANG
  L <- function(key) tr(key, lang)
  list(
    emptyTable = L("dt_empty"), info = L("dt_info"),
    infoEmpty = L("dt_info_empty"), infoFiltered = L("dt_info_filtered"),
    lengthMenu = L("dt_length_menu"), loadingRecords = L("dt_loading"),
    processing = L("dt_processing"), search = L("dt_search"),
    zeroRecords = L("dt_zero"),
    paginate = list(first = L("dt_first"), last = L("dt_last"),
                    `next` = L("dt_next"), previous = L("dt_previous")),
    aria = list(sortAscending = L("dt_sort_asc"),
                sortDescending = L("dt_sort_desc")),
    decimal = decimal_mark(lang), thousands = L("dt_thousands")
  )
}

#' The language of the session a table is rendered for.
#'
#' The top bar sets input$lang (app.R copies it into rv$lang), so a table
#' rendered without an explicit language follows the page, and is redrawn when
#' the language changes. Outside a session: the default language.
dt_session_lang <- function() {
  session <- shiny::getDefaultReactiveDomain()
  if (is.null(session)) return(DEFAULT_LANG)
  root <- tryCatch(session$rootScope(), error = function(e) session)
  lang <- tryCatch(root$input$lang, error = function(e) NULL)
  if (length(lang) == 1 && lang %in% LANGUAGES) lang else DEFAULT_LANG
}

#' Which columns keep their cells on one line and which may wrap.
#'
#' Numbers and intervals must not break; a long text cell (a test name, an
#' estimate with its contrast) wraps, instead of widening the table until its
#' last columns hide behind the horizontal scroll.
dt_wrap_defs <- function(tab, max_chars = 28) {
  long <- vapply(tab, function(x) {
    x <- as.character(x)
    x <- x[!is.na(x)]
    length(x) > 0 && max(nchar(x, type = "chars")) > max_chars
  }, logical(1))
  idx <- seq_along(long) - 1L
  defs <- list()
  if (any(!long)) defs <- c(defs, list(list(className = "dt-body-nowrap",
                                             targets = as.list(idx[!long]))))
  if (any(long)) defs <- c(defs, list(list(className = "dt-wrap",
                                          targets = as.list(idx[long]))))
  defs
}

#' Keep the current value of a selector if it is still valid, else fall back.
#'
#' A select with no choices yet reports "" rather than NULL, so the usual
#' null-coalescing test silently keeps the empty string and the control ends up
#' showing nothing at all. Membership in the choices is the reliable check.
keep_or_default <- function(value, choices, default = choices[1]) {
  if (length(value) == 1 && !is.na(value) && nzchar(value) &&
      value %in% choices) value else default
}

#' The footer of a step: back on the left, continue on the right.
#'
#' Every step had a way forward and none had a way back, so returning to fix a
#' choice meant hunting for the right tab in the navbar. The pair is rendered as
#' one strip, at the same place on every page, so the eye stops looking for it.
#'
#' @param back_target step the back button asks the shell to move to; the button
#'   is left out when there is nothing behind this step.
step_nav <- function(forward_id, back_target = NULL, forward_key = "btn_continue",
                     input_id = "nav_goto") {
  # Both slots are always rendered, empty if need be, so that "back" stays on
  # the left and "continue" on the right whichever of them a step offers.
  htmltools::tags$div(
    class = "step-navrow",
    htmltools::tags$div(
      class = "nav-slot",
      if (!is.null(back_target)) {
        htmltools::tags$button(
          type = "button", class = "btn btn-outline-secondary step-nav",
          onclick = paste0("Shiny.setInputValue('", input_id, "', '",
                           back_target, "', {priority: 'event'})"),
          htmltools::tags$span(`aria-hidden` = "true", "← "),
          i18n("btn_back")
        )
      }
    ),
    htmltools::tags$div(
      class = "nav-slot",
      if (!is.null(forward_id)) {
        shiny::actionButton(
          forward_id,
          label = htmltools::tagList(
            i18n(forward_key),
            htmltools::tags$span(`aria-hidden` = "true", " →")),
          class = "btn btn-primary step-nav")
      }
    )
  )
}

#' The client-side translation machinery.
#'
#' The dictionary is embedded in the page, so the switch is instantaneous and
#' needs no server round trip for the static labels. Nothing is fetched from the
#' network.
i18n_head <- function() {
  htmltools::tagList(
    htmltools::tags$script(
      htmltools::HTML(paste0("window.__i18n = ", i18n_json(), ";",
                             "window.__lang = '", DEFAULT_LANG, "';",
                             "window.__i18n_langs = ['", paste(unname(LANGUAGES), collapse = "', '"), "'];"))
    ),
    htmltools::tags$script(htmltools::HTML("
      (function () {
        var applying = false;
        function applyI18n(root) {
          applying = true;
          var scope = root || document;
          scope.querySelectorAll('[data-i18n]').forEach(function (el) {
            var d = window.__i18n[el.getAttribute('data-i18n')];
            // Only when it changes: rewriting the same text is a mutation, and
            // the observer below would translate the page again, and again.
            if (d && d[window.__lang] && el.textContent !== d[window.__lang]) {
              el.textContent = d[window.__lang];
            }
          });
          scope.querySelectorAll('[data-i18n-title]').forEach(function (el) {
            var d = window.__i18n[el.getAttribute('data-i18n-title')];
            if (d && d[window.__lang]) {
              el.setAttribute('title', d[window.__lang]);
              el.setAttribute('aria-label', d[window.__lang]);
            }
          });
          // bslib writes the handle that resizes the side panel, and the
          // button that folds it, in English; they follow the page here.
          var t = function (k) {
            var d = window.__i18n[k];
            return d && d[window.__lang];
          };
          scope.querySelectorAll('.bslib-sidebar-resize-handle').forEach(function (h) {
            if (t('sb_resize_label')) h.setAttribute('aria-label', t('sb_resize_label'));
            if (t('sb_resize_title')) h.setAttribute('title', t('sb_resize_title'));
            var help = h.querySelector('.visually-hidden');
            if (help && t('sb_resize_help') && help.textContent !== t('sb_resize_help')) {
              help.textContent = t('sb_resize_help');
            }
          });
          scope.querySelectorAll('.bslib-sidebar-layout > .collapse-toggle').forEach(function (b) {
            if (t('sb_toggle')) {
              b.setAttribute('title', t('sb_toggle'));
              b.setAttribute('aria-label', t('sb_toggle'));
            }
          });
          applying = false;
        }
        window.applyI18n = applyI18n;

        // Sliders with decimal steps (alpha, the MAD factor) show their
        // numbers with the decimal mark of the language, as the rest of the
        // page does. Only the label changes: the value sent to R is the same
        // number. Whole-number sliders keep their own formatting.
        function decimalSlider(el) {
          var s = window.jQuery && jQuery(el).data('ionRangeSlider');
          if (!s || el.getAttribute('data-data-type') !== 'number') return;
          if (parseFloat(el.getAttribute('data-step')) % 1 === 0) return;
          s.update({ prettify: function (n) {
            var txt = String(n);
            return window.__lang === 'es' ? txt.replace('.', ',') : txt;
          } });
        }
        function decimalSliders() {
          document.querySelectorAll('input.js-range-slider').forEach(decimalSlider);
        }
        if (window.jQuery) {
          jQuery(document).on('shiny:bound', function (e) {
            if (e.target && e.target.classList &&
                e.target.classList.contains('js-range-slider')) {
              decimalSlider(e.target);
            }
          });
        }

        document.addEventListener('DOMContentLoaded', function () {
          applyI18n();
          // Content inserted later (rendered UI, tab panels) must be
          // translated too. The observer is disabled while translating so
          // that its own text changes do not retrigger it.
          var pending = null;
          var obs = new MutationObserver(function () {
            if (applying) return;
            clearTimeout(pending);
            pending = setTimeout(function () { applyI18n(); }, 60);
          });
          obs.observe(document.body, { childList: true, subtree: true });
        });

        // The language and the dark mode chosen last, kept by this browser
        // (Numora starts on a port of its own, numora_port(): the browser
        // keeps them by address and port).
        var KL = 'numora-lang', KT = 'numora-theme', saved = null;
        try { saved = localStorage.getItem(KT); } catch (e) {}
        if (saved === 'dark') document.documentElement.setAttribute('data-bs-theme', 'dark');
        document.addEventListener('DOMContentLoaded', function () {
          var el = document.querySelector('.app-topbar bslib-input-dark-mode');
          if (el && saved === 'dark') el.setAttribute('mode', 'dark');
          new MutationObserver(function () {
            var v = document.documentElement.getAttribute('data-bs-theme');
            try { if (v) localStorage.setItem(KT, v); } catch (e) {}
          }).observe(document.documentElement, { attributes: true, attributeFilter: ['data-bs-theme'] });
        });
        if (window.jQuery) jQuery(document).on('shiny:connected', function () {
          var l = null;
          try { l = localStorage.getItem(KL); } catch (e) {}
          if (l && l !== window.__lang && window.__i18n_langs.indexOf(l) >= 0) {
            Shiny.setInputValue('lang', l, {priority: 'event'});
          }
        });

        if (window.Shiny) {
          Shiny.addCustomMessageHandler('setLang', function (lang) {
            window.__lang = lang;
            try { localStorage.setItem(KL, lang); } catch (e) {}
            document.documentElement.setAttribute('lang', lang);
            applyI18n();
            decimalSliders();
            // The language pills of the top bar follow the language in force.
            document.querySelectorAll('.topbar-lang button').forEach(function (b) {
              var on = b.getAttribute('data-lang') === lang;
              b.classList.toggle('on', on);
              b.setAttribute('aria-pressed', on ? 'true' : 'false');
            });
          });
        }
      })();
    "))
  )
}

#' The application stylesheet.
#'
#' Served from this file, not from a content delivery network: the application
#' must work with no internet connection at all.
#'
#' Every colour is a token declared twice, once for the light theme and once
#' under Bootstrap's [data-bs-theme="dark"]. No rule below names a colour
#' directly, so the dark theme is a change of eight values rather than a second
#' stylesheet to keep in sync. The exception is the figure frame, which stays
#' white in both themes because the figures themselves are drawn on white and
#' are exported that way.
app_css <- function() {
  htmltools::tags$style(htmltools::HTML(paste0(cards_css(), "
    /* The two applications are one family (the lab notebook and the
       statistics that read it): they share the structure -- the dark bar, the
       cards, the ink, the lines, the hexagon pattern -- and each has its own
       hue: BioTracker is teal, Numora is blue. Text tones meet WCAG AA on both
       surfaces: --app-faint is the lightest colour any text may take (4.8:1
       on white; the old #8b95a3 was 2.9:1). */
    :root {
      --app-accent: #1d4ed8;
      --app-accent-ink: #1e3a8a;
      --app-accent-soft: #dbeafe;
      --app-ok: #15803d;
      --app-ok-soft: #dcfce7;
      /* Status colours, BioTracker's (FA-5, decision 5a of 13-11): green
         good, amber warning, red error, grey information. */
      --app-warn: #92400e;
      --app-warn-soft: #fef3c7;
      --app-danger: #b91c1c;
      --app-danger-soft: #fee2e2;
      --app-info: #475569;
      --app-info-soft: #f1f5f9;
      --app-bg: #f1f4f9;
      --app-surface: #ffffff;
      --app-surface-2: #f6f8fc;
      --app-ink: #1e293b;
      --app-muted: #475569;
      --app-faint: #5f6b7a;
      --app-line: #d6deea;
      --app-line-soft: #e6ebf3;
      --app-line-strong: #a9b8cf;
      --app-radius: 10px;
      --app-shadow: 0 1px 3px rgba(15,30,60,.05), 0 4px 14px rgba(15,30,60,.03);
      --app-hex: url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='56' height='98' viewBox='0 0 56 98'%3E%3Cg fill='none' stroke='%231d4ed8' stroke-opacity='0.07' stroke-width='1.2'%3E%3Cpath d='M28 2 L54 17 L54 47 L28 62 L2 47 L2 17 Z'/%3E%3Cpath d='M28 62 L28 96'/%3E%3C/g%3E%3C/svg%3E\");
    }
    [data-bs-theme='dark'] {
      --app-accent: #60a5fa;
      --app-accent-ink: #93c5fd;
      --app-accent-soft: #14254a;
      --app-ok: #4ade80;
      --app-ok-soft: #12301f;
      --app-warn: #fbbf24;
      --app-warn-soft: #3b2a0c;
      --app-danger: #fca5a5;
      --app-danger-soft: #45191b;
      --app-info: #cbd5e1;
      --app-info-soft: #1d2a35;
      --app-bg: #0b1220;
      --app-surface: #111b2e;
      --app-surface-2: #16233a;
      --app-ink: #e2e8f0;
      --app-muted: #b4c0d3;
      --app-faint: #94a3b8;
      --app-line: #22324d;
      --app-line-soft: #1a2842;
      --app-line-strong: #3a4f73;
      --app-shadow: 0 1px 2px rgba(0,0,0,.35), 0 4px 14px rgba(0,0,0,.28);
      --app-hex: url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='56' height='98' viewBox='0 0 56 98'%3E%3Cg fill='none' stroke='%2393c5fd' stroke-opacity='0.05' stroke-width='1.2'%3E%3Cpath d='M28 2 L54 17 L54 47 L28 62 L2 47 L2 17 Z'/%3E%3Cpath d='M28 62 L28 96'/%3E%3C/g%3E%3C/svg%3E\");
    }

    /* The faint hexagon pattern (a molecule) behind every page, as in BioTracker, in blue. */
    body { color: var(--app-ink); background-color: var(--app-bg); background-image: var(--app-hex); background-attachment: fixed; }
    .app-main { padding: 0 clamp(.5rem, 3vw, 1.5rem) 2.5rem; }

    /* --- the bar above every page --------------------------------------------- */
    /* BioTracker's bar in Numora's blue: a dark gradient in both themes, white name with
       the subject in small capitals under it, pale blue links, the language as two
       pills and the \"local\" badge that says nothing leaves the computer. */
    .app-topbar {
      display: flex; align-items: center; justify-content: space-between;
      gap: 1rem; flex-wrap: wrap;
      padding: .45rem clamp(.5rem, 3vw, 1.5rem);
      background: linear-gradient(100deg, #0a1426 0%, #0c2044 55%, #10306a 100%);
      box-shadow: 0 2px 12px rgba(10, 26, 38, .3);
      color: #eff6ff;
    }
    .brand {
      display: inline-flex; align-items: center; gap: .6rem;
      background: none; border: 0; padding: .15rem .3rem; border-radius: var(--app-radius);
      color: #ffffff; cursor: pointer; text-align: left;
    }
    .brand:hover { background: rgba(255,255,255,.08); }
    .brand:focus-visible { outline: 2px solid #93c5fd; outline-offset: 2px; }
    .app-logo { flex: none; display: block; }
    .brand .app-logo { filter: drop-shadow(0 1px 1px rgba(0,0,0,.25)); }
    .brand-text { display: flex; flex-direction: column; line-height: 1.1; }
    .brand-name {
      font-weight: 700; font-size: 1.2rem; letter-spacing: .3px; color: #ffffff;
    }
    .brand-tag {
      font-size: .66rem; font-weight: 500; letter-spacing: 1.6px; text-transform: uppercase;
      color: #bfdbfe;
    }
    .topbar-actions { display: flex; align-items: center; gap: .5rem; flex-wrap: wrap; }
    .topbar-id { display: flex; align-items: center; gap: .75rem; flex-wrap: wrap; }
    .topbar-link {
      background: none; border: 0; padding: .3rem .6rem; border-radius: 8px;
      color: #dbeafe; font-size: .88rem; font-weight: 500; text-decoration: none;
      cursor: pointer; white-space: nowrap;
    }
    .topbar-link:hover { background: rgba(255,255,255,.08); color: #ffffff; }
    .topbar-link:focus-visible { outline: 2px solid #93c5fd; outline-offset: 1px; }
    .topbar-local {
      font-size: .8rem; color: #dbeafe; border: 1px solid rgba(219,234,254,.35);
      padding: .15rem .65rem; border-radius: 12px; white-space: nowrap;
    }
    .topbar-lang {
      display: inline-flex; border: 1px solid rgba(219,234,254,.4); border-radius: 12px; overflow: hidden;
    }
    .topbar-lang button {
      background: none; border: 0; color: #dbeafe; font-size: .8rem; font-weight: 600;
      padding: .15rem .6rem; cursor: pointer;
    }
    .topbar-lang button.on { background: #bfdbfe; color: #1e3a8a; }
    .topbar-lang button:hover:not(.on) { background: rgba(255,255,255,.1); }
    .topbar-lang button:focus-visible { outline: 2px solid #93c5fd; outline-offset: -2px; }
    /* bslib's theme switch reads its colours from these properties inside its
       own shadow DOM; on the dark bar it has to be light in both themes. */
    .app-topbar bslib-input-dark-mode {
      --text-1-light: #dbeafe; --text-2-light: #bfdbfe;
      --text-1-dark: #dbeafe; --text-2-dark: #bfdbfe;
    }
    /* Outline buttons in the dark theme: the light theme's #1d4ed8 and
       #475569 read at about 2:1 on the dark surface. They take the dark
       tokens instead (about 6.7:1 and 9:1). */
    [data-bs-theme='dark'] .btn-outline-primary {
      --bs-btn-color: var(--app-accent); --bs-btn-border-color: var(--app-accent);
      --bs-btn-hover-color: var(--app-bg); --bs-btn-hover-bg: var(--app-accent);
      --bs-btn-hover-border-color: var(--app-accent);
      --bs-btn-active-color: var(--app-bg); --bs-btn-active-bg: var(--app-accent);
      --bs-btn-active-border-color: var(--app-accent);
      --bs-btn-disabled-color: var(--app-faint); --bs-btn-disabled-border-color: var(--app-line-strong);
    }
    /* The danger outline (\"Excluir las filas seleccionadas\") would take the
       theme's red, made for light surfaces: 2.7:1 on the dark one. */
    [data-bs-theme='dark'] .btn-outline-danger {
      --bs-btn-color: var(--app-danger); --bs-btn-border-color: var(--app-danger);
      --bs-btn-hover-color: var(--app-bg); --bs-btn-hover-bg: var(--app-danger);
      --bs-btn-hover-border-color: var(--app-danger);
      --bs-btn-active-color: var(--app-bg); --bs-btn-active-bg: var(--app-danger);
      --bs-btn-active-border-color: var(--app-danger);
      --bs-btn-disabled-color: var(--app-faint); --bs-btn-disabled-border-color: var(--app-line-strong);
    }
    /* White on the dark theme's light accent (#60a5fa) reads at 2.5:1: the
       marks drawn on the accent take the dark background as their ink. */
    [data-bs-theme='dark'] .wiz-step.is-done .wiz-mark,
    [data-bs-theme='dark'] .explain-icon,
    [data-bs-theme='dark'] .flow-num { color: var(--app-bg); }
    [data-bs-theme='dark'] .btn-outline-secondary {
      --bs-btn-color: var(--app-muted); --bs-btn-border-color: var(--app-line-strong);
      --bs-btn-hover-color: var(--app-bg); --bs-btn-hover-bg: var(--app-muted);
      --bs-btn-hover-border-color: var(--app-muted);
      --bs-btn-active-color: var(--app-bg); --bs-btn-active-bg: var(--app-muted);
      --bs-btn-active-border-color: var(--app-muted);
      --bs-btn-disabled-color: var(--app-faint); --bs-btn-disabled-border-color: var(--app-line);
    }
    /* Export: the table selector and its two buttons on one line. */
    .exp-controls { display: flex; flex-wrap: wrap; gap: .25rem 1rem; align-items: flex-end; }
    .exp-controls > .shiny-input-container { flex: 1 1 18rem; max-width: 34rem; margin-bottom: .5rem; }
    .exp-buttons { display: flex; flex-wrap: wrap; gap: .5rem; margin-bottom: .5rem; }
    .exp-preview-note { font-size: .84rem; color: var(--app-faint); margin: .25rem 0 .35rem; }

    /* --- the layout of each step ----------------------------------------------- */
    /* The side panel is a white sheet, like a card: over the hexagon pattern a
       transparent panel made the controls float on the background. */
    .bslib-sidebar-layout {
      border: 1px solid var(--app-line); border-radius: 12px;
      background: transparent; box-shadow: var(--app-shadow);
    }
    .bslib-sidebar-layout > .sidebar {
      background: var(--app-surface); border-right: 1px solid var(--app-line);
    }
    /* Data and Cleaning: the side panel no longer stretches to the height of
       the tables, which left a long white sheet (or, with a short page, a long
       empty main area) at 1440 x 900. It keeps its own height, stays in view
       while the tables scroll, and scrolls itself when it is taller than the
       window. The column under it keeps the white of the panel. */
    @media (min-width: 992px) {
      .tab-pane[data-value='data'] .bslib-sidebar-layout > .sidebar,
      .tab-pane[data-value='filter'] .bslib-sidebar-layout > .sidebar {
        position: sticky; top: .75rem; align-self: start;
        max-height: calc(100vh - 1.5rem); border-right: 0;
      }
      .tab-pane[data-value='data'] .bslib-sidebar-layout:not(.sidebar-collapsed),
      .tab-pane[data-value='filter'] .bslib-sidebar-layout:not(.sidebar-collapsed) {
        background-image: linear-gradient(to right,
          var(--app-surface) calc(var(--_sidebar-width) - 1px),
          var(--app-line) calc(var(--_sidebar-width) - 1px),
          var(--app-line) var(--_sidebar-width), transparent var(--_sidebar-width));
      }
    }

    /* --- the progress strip ------------------------------------------------ */
    .wizard-wrap {
      background: var(--app-surface); border-bottom: 1px solid var(--app-line);
      padding: .5rem clamp(.5rem, 3vw, 1.5rem); margin-bottom: 1rem;
    }
    .wizard {
      display: flex; flex-wrap: wrap; gap: .15rem;
      list-style: none; margin: 0; padding: 0; counter-reset: none;
    }
    .wiz-step { flex: 1 1 8.5rem; min-width: 0; position: relative; }
    /* The line that joins two steps runs from one mark to the next (the marks
       sit in the middle of each step, 1.75rem wide), in the strong line tone,
       and turns blue once the step before it is done. */
    .wiz-step + .wiz-step::before {
      content: ''; position: absolute; top: 1.3rem; height: 2px;
      left: calc(-50% + .95rem); right: calc(50% + 1.1rem);
      background: var(--app-line-strong); border-radius: 2px;
    }
    .wiz-step.is-done + .wiz-step::before { background: var(--app-accent); }
    /* When the strip wraps onto two rows a line would point at nothing. */
    @media (max-width: 1020px) { .wiz-step + .wiz-step::before { display: none; } }
    .wiz-btn {
      width: 100%; display: flex; flex-direction: column; align-items: center;
      gap: .3rem; background: none; border: 0; padding: .45rem .25rem .5rem;
      border-radius: var(--app-radius); color: var(--app-muted);
      font-size: .82rem; cursor: pointer; transition: background .15s, color .15s;
    }
    .wiz-btn:hover:not([disabled]) { background: var(--app-surface-2); color: var(--app-ink); }
    .wiz-btn:focus-visible { outline: 2px solid var(--app-accent); outline-offset: 1px; }
    .wiz-mark {
      display: inline-flex; align-items: center; justify-content: center;
      width: 1.75rem; height: 1.75rem; border-radius: 50%;
      border: 1.5px solid var(--app-line); background: var(--app-surface);
      font-weight: 700; font-size: .82rem; line-height: 1;
      transition: background .15s, border-color .15s, color .15s;
    }
    .wiz-label { display: flex; flex-direction: column; align-items: center; line-height: 1.15; }
    .wiz-name { white-space: nowrap; overflow: hidden; text-overflow: ellipsis; max-width: 100%; }
    .wiz-opt { font-size: .8rem; color: var(--app-faint); }
    .wiz-step.is-done .wiz-mark {
      background: var(--app-accent); border-color: var(--app-accent); color: #fff;
    }
    .wiz-step.is-done .wiz-btn { color: var(--app-ink); }
    .wiz-step.is-current .wiz-mark {
      border-color: var(--app-accent); color: var(--app-accent);
      box-shadow: 0 0 0 3px var(--app-accent-soft);
    }
    .wiz-step.is-current .wiz-btn { color: var(--app-ink); font-weight: 650; }
    /* A step not reachable yet: faint but readable (the lightest text tone,
       4.8:1), never faded with opacity. */
    .wiz-step.is-locked .wiz-btn { color: var(--app-faint); cursor: not-allowed; }
    .wiz-step.is-locked .wiz-mark { border-style: dashed; }

    /* --- cards -------------------------------------------------------------- */
    /* BioTracker's card: white, a coloured left edge and the icon in a tinted
       square next to the title; no grey header band. */
    .step-card {
      margin-bottom: 1rem; border: 1px solid var(--app-line);
      border-left: 4px solid var(--app-accent);
      border-radius: 12px; box-shadow: var(--app-shadow);
      background: var(--app-surface); overflow: hidden;
    }
    .step-card > .card-header {
      background: transparent; border-bottom: 0;
      display: flex; align-items: center; flex-wrap: wrap; gap: .3rem .65rem;
      padding: .85rem 1.1rem .15rem;
    }
    .step-card > .card-body { padding: .6rem 1.1rem 1rem; }
    .step-icon {
      width: 30px; height: 30px; border-radius: 9px; flex: none;
      display: inline-flex; align-items: center; justify-content: center;
      background: var(--app-accent-soft); color: var(--app-accent);
      font-size: .9rem; line-height: 1;
    }
    .step-card.tone-ok { border-left-color: var(--app-ok); }
    .step-card.tone-ok .step-icon { background: var(--app-ok-soft); color: var(--app-ok); }
    .step-card.tone-warn { border-left-color: var(--app-warn); }
    .step-card.tone-warn .step-icon { background: var(--app-warn-soft); color: var(--app-warn); }
    .step-card.tone-danger { border-left-color: var(--app-danger); }
    .step-card.tone-danger .step-icon { background: var(--app-danger-soft); color: var(--app-danger); }
    .step-title { font-weight: 650; font-size: 1.02rem; letter-spacing: -.005em; color: var(--app-ink); }
    .step-subtitle { flex-basis: 100%; color: var(--app-muted); font-size: .88rem; font-weight: 400; }

    /* --- alerts ------------------------------------------------------------- */
    .app-alert {
      display: flex; gap: .5rem; align-items: flex-start;
      padding: .6rem .8rem; margin-bottom: .5rem; font-size: .9rem;
      border: 1px solid transparent; border-left-width: 3px;
      border-radius: var(--app-radius);
    }
    .app-alert .alert-icon { font-weight: 700; line-height: 1.35; }
    .app-alert.alert-danger { background: var(--app-danger-soft); border-color: var(--app-danger); color: var(--app-ink); }
    .app-alert.alert-warning { background: var(--app-warn-soft); border-color: var(--app-warn); color: var(--app-ink); }
    .app-alert.alert-info { background: var(--app-info-soft); border-color: var(--app-info); color: var(--app-ink); }
    .app-alert.alert-success { background: var(--app-ok-soft); border-color: var(--app-ok); color: var(--app-ink); }

    /* --- help markers and explanations -------------------------------------- */
    .help-tip {
      display: inline-flex; align-items: center; justify-content: center;
      width: 1.05em; height: 1.05em; margin-left: .35em;
      border-radius: 50%; border: 1px solid var(--app-muted);
      color: var(--app-muted); font-size: .78em; font-weight: 700;
      cursor: help; vertical-align: middle;
    }
    .help-tip:hover { border-color: var(--app-accent); color: var(--app-accent); }
    .help-tip:focus { outline: 2px solid var(--app-accent); outline-offset: 2px; }
    .explain-group {
      margin: .9rem 0; padding: .6rem .85rem; font-size: .88rem;
      background: var(--app-accent-soft); border: 1px solid var(--app-line);
      border-radius: var(--app-radius);
    }
    .explain-head {
      margin: 0 0 .35rem; font-size: .86rem; font-weight: 700;
      letter-spacing: .01em;
      color: var(--app-accent-ink); display: flex; align-items: center; gap: .4rem;
    }
    .explain-icon {
      display: inline-flex; align-items: center; justify-content: center;
      width: 1.25em; height: 1.25em; border-radius: 50%;
      background: var(--app-accent); color: #fff; font-size: .8em;
    }
    .explain-item { border-top: 1px solid var(--app-line); padding: .3rem 0; }
    .explain-item:first-of-type { border-top: 0; }
    .explain-item > summary {
      cursor: pointer; color: var(--app-ink); font-weight: 600; padding: .15rem 0;
    }
    .explain-item > summary:hover { color: var(--app-accent-ink); }
    .explain-item dl { margin: .35rem 0 .5rem .9rem; }
    .explain-item dt { font-weight: 600; margin-top: .45rem; }
    .explain-item dd { margin-left: 0; color: var(--app-muted); }

    /* --- key figures --------------------------------------------------------- */
    .stat-row { display: flex; flex-wrap: wrap; gap: .55rem; align-items: stretch; }
    .stat-tile {
      flex: 1 1 8rem; min-width: 7.5rem; position: relative;
      padding: .6rem .8rem .6rem .95rem; border: 1px solid var(--app-line);
      border-radius: var(--app-radius); background: var(--app-surface-2);
    }
    .stat-tile::before {
      content: ''; position: absolute; left: 0; top: .55rem; bottom: .55rem;
      width: 3px; border-radius: 0 3px 3px 0; background: var(--app-line);
    }
    .stat-tile.tone-accent::before { background: var(--app-accent); }
    .stat-tile.tone-ok::before { background: var(--app-ok); }
    .stat-tile.tone-warn::before { background: var(--app-warn); }
    .stat-value { font-size: 1.4rem; font-weight: 650; line-height: 1.1; letter-spacing: -.02em; }
    .stat-label { font-size: .82rem; font-weight: 600; color: var(--app-muted); letter-spacing: .01em; }
    .stat-hint { font-size: .8rem; color: var(--app-faint); margin-top: .15rem; }

    /* --- the introduction ------------------------------------------------------ */
    .intro-hero { text-align: center; padding: 2.2rem 1rem 1.6rem; }
    .intro-mark {
      color: var(--app-accent); margin-bottom: .8rem;
      display: flex; justify-content: center;
    }
    .intro-name {
      font-size: clamp(2rem, 5vw, 2.7rem); font-weight: 750;
      letter-spacing: -.03em; margin: 0;
    }
    .intro-tagline {
      color: var(--app-muted); font-size: 1.02rem; max-width: 44rem;
      margin: .4rem auto 0;
    }
    .intro-lead {
      color: var(--app-muted); font-size: .93rem; max-width: 52rem;
      margin: .9rem auto 0;
    }
    .intro-family {
      display: inline-block; max-width: 46rem; margin: .9rem auto 0; padding: .45rem .9rem;
      font-size: .9rem; color: var(--app-accent-ink); background: var(--app-accent-soft);
      border: 1px solid var(--app-line); border-radius: 12px;
    }
    .intro-actions {
      display: flex; gap: .6rem; justify-content: center; flex-wrap: wrap;
      margin-top: 1.4rem;
    }
    .intro-columns { align-items: stretch; }
    .intro-list { list-style: none; margin: 0; padding: 0; }
    .intro-list li {
      display: flex; gap: .55rem; align-items: flex-start;
      padding: .4rem 0; font-size: .9rem; line-height: 1.45;
      border-top: 1px solid var(--app-line-soft);
    }
    .intro-list li:first-child { border-top: 0; padding-top: 0; }
    .point-mark {
      flex: none; width: 1.15rem; text-align: center; font-weight: 700;
      line-height: 1.45;
    }
    .intro-list.tone-yes .point-mark { color: var(--app-ok); }
    .intro-list.tone-no .point-mark { color: var(--app-danger); }
    .intro-list.tone-warn .point-mark { color: var(--app-warn); }
    /* --- the adaptive engine ------------------------------------------------ */
    /* The connectors are borders and pseudo-elements, not an image: that is what
       lets the diagram translate itself, follow both themes, and fold into a
       single column when there is no room for two. */
    .flow { --flow-line: var(--app-line); }
    .flow-trunk {
      list-style: none; margin: 0 auto; padding: 0; max-width: 44rem;
    }
    .flow-node {
      position: relative; display: flex; gap: .7rem; align-items: flex-start;
      padding: .65rem .85rem; background: var(--app-surface-2);
      border: 1px solid var(--app-line); border-radius: var(--app-radius);
    }
    .flow-node + .flow-node { margin-top: 1.5rem; }
    .flow-node + .flow-node::before {
      content: ''; position: absolute; left: 50%; top: -1.5rem;
      width: 2px; height: 1.5rem; background: var(--flow-line);
    }
    .flow-num {
      flex: none; display: inline-flex; align-items: center;
      justify-content: center; width: 1.5rem; height: 1.5rem;
      border-radius: 50%; background: var(--app-accent); color: #fff;
      font-size: .8rem; font-weight: 700; line-height: 1;
    }
    .flow-node-title { font-size: .93rem; }
    .flow-node-sub {
      margin: .15rem 0 0; font-size: .84rem; color: var(--app-muted);
      line-height: 1.4;
    }

    .flow-branches {
      position: relative; display: grid; gap: 1rem; padding-top: 2.4rem;
      grid-template-columns: 1fr 1fr;
    }
    /* the stub coming down out of the last trunk node, then the bar that splits */
    .flow-branches::after {
      content: ''; position: absolute; top: 0; left: 50%;
      width: 2px; height: 1.2rem; background: var(--flow-line);
    }
    .flow-branches::before {
      content: ''; position: absolute; top: 1.2rem; left: 25%; right: 25%;
      height: 2px; background: var(--flow-line);
    }
    .flow-branch {
      position: relative; padding: .8rem .9rem;
      background: var(--app-surface); border: 1px solid var(--app-line);
      border-radius: var(--app-radius);
    }
    /* the stub dropping from the bar into each branch */
    .flow-branch::before {
      content: ''; position: absolute; top: -1.2rem; left: 50%;
      width: 2px; height: 1.2rem; background: var(--flow-line);
    }
    .branch-head {
      display: flex; align-items: center; gap: .5rem; flex-wrap: wrap;
      margin: 0 0 .6rem; font-size: .92rem; font-weight: 650;
    }
    .branch-k {
      font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace;
      font-size: .8rem; padding: .1rem .45rem; border-radius: 6px;
      background: var(--app-accent-soft); color: var(--app-accent-ink);
    }
    .branch-note {
      flex-basis: 100%; font-size: .8rem; font-weight: 400;
      color: var(--app-faint);
    }
    .flow-paths { list-style: none; margin: 0; padding: 0; }
    .flow-path {
      display: grid; gap: .1rem .55rem; align-items: center;
      grid-template-columns: 1fr auto 1fr;
      padding: .5rem 0; border-top: 1px dashed var(--app-line);
    }
    .flow-path:first-child { border-top: 0; padding-top: 0; }
    .path-cond { display: flex; flex-direction: column; gap: .2rem; }
    .flow-chip {
      display: inline-flex; align-items: baseline; gap: .3rem;
      font-size: .8rem; color: var(--app-muted);
    }
    .chip-mark { font-weight: 700; width: .8rem; text-align: center; }
    .flow-chip.is-yes .chip-mark { color: var(--app-ok); }
    .flow-chip.is-no .chip-mark { color: var(--app-danger); }
    .flow-chip.is-off { opacity: .55; }
    .chip-note { font-size: .8rem; font-style: italic; opacity: .8; }
    .path-arrow { color: var(--app-faint); font-size: 1rem; }
    .path-out { display: flex; flex-direction: column; gap: .15rem; }
    .test-pill {
      align-self: flex-start; font-size: .82rem; font-weight: 650;
      padding: .12rem .5rem; border-radius: 999px;
      background: var(--app-accent-soft); color: var(--app-accent-ink);
    }
    .path-es { font-size: .8rem; color: var(--app-muted); }
    .path-posthoc {
      font-size: .8rem; color: var(--app-faint);
      font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace;
    }
    .branch-foot {
      margin: .6rem 0 0; padding-top: .5rem; font-size: .8rem;
      color: var(--app-faint); border-top: 1px solid var(--app-line-soft);
    }
    .flow-always {
      display: flex; gap: .6rem; align-items: flex-start;
      margin-top: 1rem; padding: .65rem .85rem; font-size: .85rem;
      background: var(--app-accent-soft); border: 1px solid var(--app-line);
      border-radius: var(--app-radius); color: var(--app-ink);
    }
    .always-mark { color: var(--app-accent); font-weight: 700; line-height: 1.4; }
    /* the ten stages of the engine: a numbered grid, read left to right */
    .flow-stages {
      list-style: none; margin: 0; padding: 0; display: grid; gap: .5rem;
      grid-template-columns: repeat(2, minmax(0, 1fr));
    }
    .flow-stages .flow-node { padding: .5rem .7rem; }
    .flow-stages .flow-node + .flow-node { margin-top: 0; }
    .flow-stages .flow-node + .flow-node::before { display: none; }
    .flow-branches-lead {
      margin: 1.2rem 0 0; font-size: .86rem; color: var(--app-muted);
    }
    .flow-branches.three { grid-template-columns: repeat(3, minmax(0, 1fr)); }
    .flow-branches.three::before { left: 16.67%; right: 16.67%; }
    .flow-branches.three .flow-path { grid-template-columns: auto auto 1fr; }
    @media (max-width: 760px) {
      .flow-stages { grid-template-columns: 1fr; }
      .flow-branches.three { grid-template-columns: 1fr; }
      .flow-branches { grid-template-columns: 1fr; padding-top: 1.6rem; }
      .flow-branches::before { display: none; }
      .flow-branch::before { display: none; }
      .flow-path { grid-template-columns: 1fr; }
      .path-arrow { display: none; }
      .path-out { margin-top: .3rem; }
    }

    /* --- empty states --------------------------------------------------------- */
    .hero-box {
      text-align: center; padding: 2.4rem 1.2rem; border-radius: var(--app-radius);
      border: 1px dashed var(--app-line); background: var(--app-surface);
    }
    .hero-glyph { font-size: 2.4rem; line-height: 1; opacity: .55; margin-bottom: .6rem; }
    .hero-title { font-weight: 650; margin-bottom: .35rem; }
    .hero-text { color: var(--app-muted); font-size: .92rem; max-width: 40rem; margin: 0 auto; }
    .hero-action { margin-top: .9rem; }

    /* --- navigation ----------------------------------------------------------- */
    .step-navrow {
      display: flex; justify-content: space-between; align-items: center;
      gap: .5rem; margin-top: 1rem; flex-wrap: wrap;
    }
    .step-navrow .nav-slot { display: flex; }
    .step-nav { min-width: 10rem; }

    /* --- lists, tables, figures ----------------------------------------------- */
    .warning-list {
      background: var(--app-warn-soft); border-left: 3px solid var(--app-warn);
      border-radius: 0 var(--app-radius) var(--app-radius) 0;
      padding: .7rem 1rem .7rem 2rem; margin-bottom: .75rem;
    }
    .warning-list li { margin: .25rem 0; font-size: .9rem; }
    .info-group > summary { cursor: pointer; font-weight: 600; }
    .info-group ul { margin: .5rem 0 0 1rem; padding-left: .75rem; }
    .info-group li { margin: .2rem 0; }
    .table-scroll { overflow-x: auto; }
    /* Headers are set apart by weight and tone, never by a change of case:
       upper case turns mL into ML (megalitres), pH into PH and α into Α. */
    table.dataTable thead th {
      background: var(--app-surface-2); font-size: .84rem; font-weight: 650;
      color: var(--app-muted);
      border-bottom: 1px solid var(--app-line) !important;
    }
    table.dataTable tbody td { font-size: .89rem; }
    /* Short cells (numbers, intervals) stay on one line; a long cell -- a test
       name, an estimate with its contrast -- wraps instead of pushing the last
       columns out of sight behind the horizontal scroll. */
    table.dataTable td.dt-body-nowrap { white-space: nowrap; }
    table.dataTable td.dt-wrap { white-space: normal; overflow-wrap: anywhere; }
    table.dataTable thead th { white-space: normal; vertical-align: bottom; }
    .dataTables_wrapper .dataTables_info,
    .dataTables_wrapper .dataTables_paginate { font-size: .84rem; }
    .plot-frame {
      border: 1px solid var(--app-line); border-radius: var(--app-radius);
      padding: .5rem; background: #fff;
    }
    .plot-controls {
      display: flex; flex-wrap: wrap; gap: .25rem 1.5rem; align-items: flex-end;
      margin-bottom: .6rem;
    }
    .plot-controls .form-group, .plot-controls .shiny-input-container { margin-bottom: 0; }
    .plot-toggles { display: flex; flex-wrap: wrap; gap: 0 1.25rem; padding-bottom: .35rem; }
    .section-title {
      font-weight: 700; margin: 1.1rem 0 .4rem; font-size: .98rem;
      letter-spacing: .01em; color: var(--app-muted);
    }

    /* --- feedback while the server is busy ------------------------------------- */
    .app-busy {
      position: fixed; inset: 0 0 auto 0; height: 3px; z-index: 2000;
      pointer-events: none; opacity: 0; transition: opacity .2s; overflow: hidden;
    }
    html.shiny-busy .app-busy, body.shiny-busy .app-busy { opacity: 1; }
    .app-busy::before {
      content: ''; display: block; height: 100%; width: 34%;
      background: var(--app-accent); animation: app-slide 1.1s ease-in-out infinite;
    }
    @keyframes app-slide {
      0% { transform: translateX(-100%); } 100% { transform: translateX(400%); }
    }
    .shiny-output-error { color: var(--app-danger); font-size: .9rem; }
    .recalculating { opacity: .45; transition: opacity .2s ease; }
    @media (prefers-reduced-motion: reduce) {
      .app-busy::before { animation: none; width: 100%; }
      .wiz-btn, .recalculating, .stat-tile { transition: none; }
    }

    @media (max-width: 640px) {
      .stat-tile { min-width: 6rem; }
      .step-title { font-size: .95rem; }
      .wiz-name { font-size: .8rem; }
      .step-navrow > * { flex: 1 1 100%; }
    }
  ")))
}

## ---------------------------------------------------------------------------
## The result cards: what was estimated, how precisely, and why this analysis.
##
## TWO routes have to show them: the results page and the standalone HTML
## report (until Numora 1.2.0 also an rmarkdown report, which drifted: NC-1).
## The cards are built once, as a string of HTML with its own stylesheet, and
## both embed the same thing. A version per route would drift within a month.
##
## The stylesheet therefore cannot lean on the application's design tokens: the
## report knows nothing about them. It declares its own, scoped to .rcards, and
## only the dark override refers to the theme attribute -- which a report never
## carries, so it stays light there and follows the theme in the app.
##
## The cards are deliberately neutral. There is no "significant difference"
## headline and no colour for p < alpha: a card leads with the estimate and its
## interval, gives the adjusted p-value with its family, the effect size with
## its interval, the sample size behind it, one sentence of interpretation that
## says no more than the interval does, the diagnostic confidence with its
## reasons, and -- one click away -- why this analysis was selected.
## ---------------------------------------------------------------------------

#' Stylesheet of the result cards. Self-contained by design.
cards_css <- function() {
  "
  .rcards {
    --rc-line:#d6deea; --rc-muted:#475569; --rc-faint:#5f6b7a; --rc-ink:#1e293b;
    --rc-accent:#1d4ed8; --rc-soft:#e8f0fe; --rc-surface:#fff; --rc-surface2:#f6f8fc;
    --rc-high:#15803d; --rc-high-soft:#e7f7ec; --rc-mod:#92400e; --rc-mod-soft:#fff4e0;
    --rc-low:#be123c; --rc-low-soft:#fde4ea;
    display:grid; gap:.75rem; margin:.4rem 0 1rem;
    grid-template-columns:repeat(auto-fit, minmax(min(32rem, 100%), 1fr));
  }
  [data-bs-theme='dark'] .rcards {
    --rc-line:#22324d; --rc-muted:#b4c0d3; --rc-faint:#94a3b8; --rc-ink:#e2e8f0;
    --rc-accent:#60a5fa; --rc-soft:#14254a; --rc-surface:#111b2e; --rc-surface2:#16233a;
    --rc-high:#4ade80; --rc-high-soft:#12301f; --rc-mod:#f59e0b; --rc-mod-soft:#2f2412;
    --rc-low:#fb7185; --rc-low-soft:#3a1720;
  }
  .rc-card {
    border:1px solid var(--rc-line); border-radius:10px; background:var(--rc-surface);
    padding:.75rem .9rem; color:var(--rc-ink); min-width:0;
  }
  .rc-head { display:flex; flex-wrap:wrap; align-items:center; gap:.35rem; }
  .rc-name { font-weight:650; font-size:1rem; margin-right:auto; word-break:break-word; }
  .rc-badge {
    font-size: .8rem; font-weight:600; padding:.1rem .5rem; border-radius:999px;
    border:1px solid var(--rc-line); background:var(--rc-surface2); color:var(--rc-muted);
    white-space:nowrap;
  }
  .rc-badge.rc-high { background:var(--rc-high-soft); color:var(--rc-high); border-color:transparent; }
  .rc-badge.rc-moderate { background:var(--rc-mod-soft); color:var(--rc-mod); border-color:transparent; }
  .rc-badge.rc-low { background:var(--rc-low-soft); color:var(--rc-low); border-color:transparent; }
  .rc-badge[title] { cursor:help; }
  .rc-badge.rc-sig-yes { background:var(--rc-accent); color:#fff; border-color:transparent; }
  [data-bs-theme='dark'] .rc-badge.rc-sig-yes { color:#0b1220; }
  .rc-badge.rc-sig-no { background:transparent; border-style:dashed; }
  .rc-badge.rc-sig-hint.rc-sig-yes { background:var(--rc-mod-soft); color:var(--rc-mod); }
  .rc-sub { font-size:.8rem; color:var(--rc-muted); margin-top:.15rem; }
  .rc-est { margin:.55rem 0 .35rem; padding:.5rem .65rem; border-radius:8px; background:var(--rc-soft); }
  .rc-est .rc-label { display:block; font-size: .8rem; color:var(--rc-muted); }
  .rc-est .rc-value { font-size:1.25rem; font-weight:650; letter-spacing:-.01em; }
  .rc-est .rc-ci { font-size:.88rem; color:var(--rc-muted); margin-left:.35rem; }
  .rc-facts { display:grid; grid-template-columns:fit-content(48%) 1fr; gap:.15rem .7rem; margin:.4rem 0; font-size:.84rem; }
  .rc-facts dt { color:var(--rc-muted); font-weight:500; }
  .rc-facts dd { margin:0; font-variant-numeric:tabular-nums; word-break:break-word; }
  .rc-interp { font-size:.87rem; margin:.45rem 0 .3rem; }
  .rc-pairs { width:100%; border-collapse:collapse; font-size:.84rem; margin:.35rem 0 .1rem;
              font-variant-numeric:tabular-nums; color:var(--rc-ink); }
  .rc-pairs th, .rc-pairs td { border-bottom:1px solid var(--rc-line); padding:.15rem .4rem; text-align:right; white-space:nowrap; }
  .rc-pairs th:first-child, .rc-pairs td:first-child { text-align:left; padding-left:0; }
  .rc-pairs th { color:var(--rc-muted); font-weight:500; white-space:normal; vertical-align:bottom; }
  .rc-pairs tbody tr:last-child td { border-bottom:0; }
  .rc-reasons { font-size: .8rem; color:var(--rc-muted); margin:.3rem 0 0; }
  .rc-reasons ul { margin:.15rem 0 0; padding-left:1.1rem; }
  .rc-why { margin-top:.5rem; font-size:.82rem; }
  .rc-why summary { cursor:pointer; color:var(--rc-accent); font-weight:600; }
  .rc-why ol { margin:.35rem 0 0; padding-left:1.2rem; }
  .rc-why li { margin:.2rem 0; }
  .rc-scroll { overflow-x:auto; max-width:100%; }
  .rc-q { font-size:.86rem; font-weight:600; margin:.65rem 0 0; }
  .rc-details .rc-label { display:block; color:var(--rc-muted); margin-top:.35rem; }
  "
}

#' One neutral sentence of interpretation for one row of the global table.
#'
#' It never says more than the interval: whether the interval excludes zero,
#' and on which side. The words "significant" and "no effect" are avoided on
#' purpose.
interpretation_text <- function(r, lang = DEFAULT_LANG, alpha = 0.05) {
  if (is.na(r$Test) || r$Test == "not_applicable") {
    return(tr("interp_na", lang))
  }
  p_is <- function(p) {
    f <- p_fmt(p, lang = lang, alpha = alpha)   # never «0.050 < 0.05» (NA-13)
    if (startsWith(f, "<")) paste("p <", sub("^<", "", f)) else paste("p =", f)
  }
  # One decimal: an exact Hodges-Lehmann interval may reach 97.1%.
  conf <- round(100 * (r$Conf_level %||% 0.95), 1)
  if (!is.na(r$Estimate) && !is.na(r$CI_low) && !is.na(r$CI_high)) {
    dg <- auto_digits(c(r$Estimate, r$CI_low, r$CI_high))
    # An open limit at zero (Hodges-Lehmann with ties, "(0; 3]") leaves zero
    # out (N8).
    lo_open <- isTRUE(r$CI_low_open); hi_open <- isTRUE(r$CI_high_open)
    above <- r$CI_low > 0 || (r$CI_low == 0 && lo_open)
    below <- r$CI_high < 0 || (r$CI_high == 0 && hi_open)
    excl <- above || below
    key <- if (above) "interp_positive"
           else if (below) "interp_negative"
           else "interp_includes_zero"
    out <- tr(key, lang, conf = conf, lo = ci_lim_fmt(r$CI_low, dg, lang),
              hi = ci_lim_fmt(r$CI_high, dg, lang))
    if (lo_open || hi_open) {
      out <- paste(out, tr("interp_open_limit", lang,
                           ci = ci_fmt(r$CI_low, r$CI_high, dg, lang,
                                       lo_open, hi_open)))
    }
    # The sentence and the corrected p (the one the card and the letters
    # use) must not disagree in silence (N5). With Holm and its Bonferroni
    # interval only one way is possible: p below alpha with zero inside.
    padj <- r$P_adj %||% NA_real_
    a_txt <- localise_decimal(as.character(alpha), lang)
    if (is.finite(padj) && isTRUE(r$Family_size > 1)) {
      if (!excl && padj < alpha) {
        out <- paste(out, tr(if (identical(r$P_adjust_method, "holm"))
                               "interp_gap_holm" else "interp_gap_p_below", lang,
                             p = p_is(padj), alpha = a_txt))
      } else if (excl && padj >= alpha) {
        out <- paste(out, tr("interp_gap_p_above", lang, p = p_is(padj),
                             alpha = a_txt))
      }
    }
    return(out)
  }
  # Two groups without an estimate (censored values, N8): no pairs to point to.
  if (isTRUE(r$k == 2)) {
    return(tr("interp_test_only", lang, p = p_is(r$P_value),
              padj = p_is(r$P_adj %||% NA)))
  }
  tr("interp_omnibus", lang, p = p_is(r$P_value), padj = p_is(r$P_adj %||% NA))
}

#' A text with its first letter in upper case ("diferencia de medias" as a
#' heading or a label). Only Latin letters: a symbol such as the omega of
#' "ω²" keeps its case, because the capital would be another quantity.
cap_first <- function(x) {
  x <- as.character(x)
  first <- substr(x, 1, 1)
  latin <- !is.na(first) & grepl("^[a-zà-þ]$", first)
  substr(x[latin], 1, 1) <- toupper(first[latin])
  x
}

#' The comparisons that answer the question of one response, for its card.
#'
#' With two groups, the contrast (the global row). With more: each treatment
#' against the control (the control block of the mean estimand, with the
#' percentage change, or the pairs against the control of the other
#' estimands), or every pair; in both cases only when the pairs are shown
#' (pairwise "never", or "omnibus" with a global test above alpha, leave the
#' global test as the answer).
#'
#' @return list(kind = "contrast", "control", "pairs" or "global", rows =
#'   the rows of the comparisons, or NULL).
card_comparisons <- function(fam, r, res) {
  if (is.na(r$Test) || r$Test == "not_applicable") {
    return(list(kind = "none", rows = NULL))
  }
  if (r$k == 2) return(list(kind = "contrast", rows = NULL))
  vs_control <- identical(res$comparisons %||% fam$comparisons, "control")
  ct <- fam$control
  ct <- if (!is.null(ct)) ct[ct$Parameter == r$Parameter, , drop = FALSE]
  if (vs_control && !is.null(ct) && nrow(ct)) {
    return(list(kind = "control", rows = ct))
  }
  ph <- fam$posthoc
  ph <- if (!is.null(ph)) ph[ph$Parameter == r$Parameter, , drop = FALSE]
  if (!is.null(ph) && nrow(ph)) {
    return(list(kind = if (vs_control) "control" else "pairs", rows = ph))
  }
  list(kind = "global", rows = NULL)
}

#' The adjustment of a pairwise method, for the header of its p column:
#' "Games-Howell" corrects by itself, "Yuen (Holm)" is corrected by Holm.
pairwise_adjust_name <- function(method) {
  method <- as.character(method %||% "")
  if (!length(method) || is.na(method[1]) || !nzchar(method[1])) return("")
  if (grepl("Holm", method[1], fixed = TRUE)) "Holm" else method[1]
}

#' One neutral sentence about a set of pairwise intervals: how many exclude
#' zero. Like interpretation_text(), it never says more than the intervals.
pairs_interpretation <- function(lo, hi, lang = DEFAULT_LANG,
                                 lo_open = FALSE, hi_open = FALSE) {
  ok <- is.finite(lo) & is.finite(hi)
  m <- sum(ok)
  if (!m) return("")
  # an open limit at zero leaves it out (Hodges-Lehmann with ties, N8)
  x <- sum(ok & ci_excludes_zero(lo, hi, lo_open, hi_open))
  if (x == m) tr_n("interp_pairs_all", m, lang, m = m)
  else if (x == 0) tr_n("interp_pairs_none", m, lang, m = m)
  else tr("interp_pairs_some", lang, x = x, m = m)
}

#' The result cards, as one HTML string.
#'
#' Each card leads with the answer to the question that was asked: the
#' contrast with its interval (two groups), each treatment against the control
#' (difference, percentage change for the means, interval) or every pair, and
#' shows one p-value per comparison, the one that answers it, with its
#' correction. The global test, the unadjusted and permutation p-values and the
#' robust analysis are folded under "Details".
#'
#' @param fam the result of analyse_family() (with the confidence grade).
#' @param show_magnitude add the conventional magnitude word to effect sizes.
#' @param source what the labels and units of the responses are read from (the
#'   analysis state, its provenance or the manifest; column_axis_label()). NULL,
#'   or a generic dataset, keeps the column names.
#' @param pretty_units write the unit of the title for reading ("NmL CH₄
#'   g VS⁻¹", pretty_unit()).
#' @return a single HTML string, or "" when there is nothing to draw.
#' The verdict of a result card: «Significant difference» or «No significant
#' difference» when the p-value adjusted within its family is below alpha or
#' not; in the exploratory family, «Hint» instead, because a low p there only
#' points at something to confirm. The tooltip says what it means and what it
#' does not (a non-significant result is not evidence of no effect). "" when
#' there is no p.
sig_badge_html <- function(r, alpha = 0.05, lang = DEFAULT_LANG) {
  p <- r$P_adj
  if (is.null(p) || !length(p) || is.na(p)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  expl <- identical(r$Family, "exploratory")
  yes <- p < alpha
  kind <- paste0(if (expl) "hint" else "sig", if (yes) "_yes" else "_no")
  scope <- if (isTRUE(r$k > 2)) L("sig_scope_k", n = r$k) else L("sig_scope_2")
  tip <- L(paste0("sig_tip_", kind), p = p_fmt(p, lang = lang, alpha = alpha),
           alpha = num_fmt(alpha, 2, lang), scope = scope)
  paste0("<span class='rc-badge rc-sig rc-sig-", if (yes) "yes" else "no",
         if (expl) " rc-sig-hint", "' tabindex='0' title='", html_escape(tip),
         "'>", html_escape(L(paste0("sig_", kind))), "</span>")
}

result_cards_html <- function(fam, lang = DEFAULT_LANG, show_magnitude = FALSE,
                              source = NULL, pretty_units = FALSE) {
  g <- fam$global
  if (is.null(g) || !nrow(g)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value) ||
        identical(value, "-")) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }

  one <- function(i) {
    r <- g[i, , drop = FALSE]
    res <- fam$results[[r$Parameter]]
    conf <- round(100 * (r$Conf_level %||% 0.95), 1)
    dg <- auto_digits(c(r$Estimate, r$CI_low, r$CI_high))
    esd <- es_digits(r$ES_type)
    level <- if (is.null(r$Confidence)) NA_character_ else r$Confidence
    cmp <- card_comparisons(fam, r, res)

    badges <- paste0(
      sig_badge_html(r, fam$alpha %||% 0.05, lang),
      if (!is.na(r$Family)) paste0("<span class='rc-badge' tabindex='0' title='",
                                   esc(L(paste0("role_tip_", r$Family))), "'>",
                                   esc(L(paste0("role_", r$Family))), "</span>"),
      if (!is.na(level)) paste0("<span class='rc-badge rc-", level, "'>",
                                esc(L("conf_badge", level = L(paste0("conf_", level)))),
                                "</span>"))

    # The method of the answer: the pairwise one when the pairs answer.
    ph_all <- fam$posthoc_all
    ph_all <- if (!is.null(ph_all)) ph_all[ph_all$Parameter == r$Parameter, ,
                                           drop = FALSE]
    method <- if (cmp$kind %in% c("control", "pairs") && !is.null(ph_all) &&
                  nrow(ph_all)) {
      pairs_method_label(ph_all[1, , drop = FALSE], lang)
    } else if (!is.na(r$Test)) L(paste0("test_", r$Test)) else ""
    sub <- paste0(esc(L(paste0("estimand_", r$Estimand))),
                  if (nzchar(method)) paste0(" · ", esc(method)))

    omnibus_stat <- if (r$k > 2 && !is.na(r$Statistic)) {
      paste0(if (identical(r$Test, "kruskal")) "H" else "F",
             if (is.na(r$df2)) {
               paste0("(", num_fmt(r$df1, 1, lang), ") = ", num_fmt(r$Statistic, 2, lang))
             } else {
               paste0("(", num_fmt(r$df1, 0, lang), list_sep(lang), num_fmt(r$df2, 1, lang), ") = ",
                      num_fmt(r$Statistic, 2, lang))
             })
    } else ""
    es_txt <- if (!is.na(r$ES_type) && !is.na(r$Effect_size)) {
      paste0(est_ci_fmt(r$Effect_size, r$ES_low, r$ES_high, esd, lang = lang),
             es_ci_note(r$ES_low, r$ES_high, r$ES_CI_type, r$ES_conf, lang),
             if (show_magnitude && !is.na(r$ES_magnitude))
               paste0(" (", L(paste0("mag_", r$ES_magnitude)), ")"))
    } else "-"
    es_label <- if (is.na(r$ES_type)) L("tbl_effect") else
      cap_first(L(paste0("es_", r$ES_type)))
    # The one p-value of the global row: corrected within its family of
    # responses (a family of one says so).
    p_answer <- padj_fmt(r$P_adj, r$P_adjust_method, r$Family_size, lang)

    ## --- what answers the question -------------------------------------------
    lead <- ""
    main_facts <- ""
    interp <- ""
    if (cmp$kind == "contrast") {
      if (!is.na(r$Est_type) && !is.na(r$Estimate)) {
        lead <- paste0(
          "<div class='rc-est'><span class='rc-label'>",
          esc(cap_first(L(paste0("est_", r$Est_type)))), " (", esc(r$Contrast),
          ")</span><span class='rc-value'>", num_fmt(r$Estimate, dg, lang),
          "</span><span class='rc-ci'>", esc(L("ci_level", conf = conf)),
          # The kind of an interval adjusted like its p (N5): "IC 98,3 %
          # (Bonferroni)".
          if (!is.na(r$CI_type %||% NA_character_))
            esc(paste0(" (", L(paste0("ci_", r$CI_type)), ")")),
          " ",
          esc(ci_or_reason(r$Estimate, r$CI_low, r$CI_high, dg, lang,
                           r$CI_low_open %||% FALSE, r$CI_high_open %||% FALSE)),
          "</span></div>",
          control_card_html(fam, r$Parameter, lang))
      }
      main_facts <- paste0(fact(L("tbl_p"), p_answer), fact(es_label, es_txt))
      interp <- interpretation_text(r, lang, alpha = fam$alpha %||% 0.05)
    } else if (cmp$kind %in% c("control", "pairs")) {
      x <- cmp$rows
      pdg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
      is_ctl_block <- "Pct" %in% names(x)
      ci_head <- if (is_ctl_block) {
        L("ci_level", conf = round(100 * x$Conf_level[1], 1))
      } else if (!is.null(x$CI_type) && !is.na(x$CI_type[1])) {
        paste0(L("tbl_ci"), " (", L(paste0("ci_", x$CI_type[1])), ")")
      } else L("tbl_ci")
      # in a family of several responses (NA-3): means at α/m («Games-Howell
      # · α/2, m = 3»), trimmed means and ranks with the correction of the
      # family over its M pairs («Holm, m = 18»)
      fp <- x$Family_pairs %||% NA
      fm <- x$Family_m %||% NA
      adj <- if (is_ctl_block) adjust_label(x$Adjust_method[1] %||% "holm", lang)
             else if (!is.na(fp[1])) adjust_label(x$Family_adjust[1] %||% "holm", lang)
             else pairwise_adjust_name(x$Method)
      if (is.na(fp[1]) && !is.na(fm[1])) adj <- paste0(adj, " · α/", fm[1])
      m <- if (is_ctl_block) x$m[1] else if (!is.na(fp[1])) fp[1] else nrow(ph_all %||% x)
      # No line break inside «m = 3» in a narrow column.
      p_head <- paste0(L("tbl_padj"), " (",
                       if (nzchar(adj)) paste0(adj, ", "), "m\u00a0=\u00a0", m, ")")
      pct <- if (is_ctl_block) {
        vapply(seq_len(nrow(x)), function(j) {
          txt <- if (identical(x$Pct_status[j], "unbounded") &&
                     is.finite(x$Pct[j])) {
            # The estimate exists; only its interval is unbounded (N8).
            paste0(pct_change_text(x$Pct[j], NA, NA,
                                   round(100 * x$Conf_level[j], 1), lang),
                   " (", L("pct_status_unbounded"), ")")
          } else if (!identical(x$Pct_status[j], "ok")) {
            L(paste0("pct_status_", x$Pct_status[j]))
          } else {
            pct_change_text(x$Pct[j], x$Pct_low[j], x$Pct_high[j],
                            round(100 * x$Conf_level[j], 1), lang)
          }
          # The equivalence verdict, as in the control block of two groups.
          if (!is.null(x$P_tost) && !is.na(x$P_tost[j])) {
            txt <- paste0(txt, "; ", L(if (isTRUE(x$Equivalent[j])) "tost_shown"
                                       else "tost_not_shown"))
          }
          txt
        }, character(1))
      }
      rows <- paste0(
        "<tr><td>", esc(x$Contrast), "</td><td>", num_fmt(x$Estimate, pdg, lang),
        "</td><td>", esc(ci_or_reason(x$Estimate, x$CI_low, x$CI_high, pdg,
                                      lang, x$CI_low_open %||% FALSE,
                                      x$CI_high_open %||% FALSE)), "</td>",
        if (is_ctl_block) paste0("<td>", esc(pct), "</td>"),
        "<td>", esc(p_fmt(x$P_adjusted, lang = lang)), "</td></tr>", collapse = "")
      title <- if (cmp$kind == "control") {
        L("rc_lead_control", level = as.character(x$Control[1] %||%
                                                    x$Group_1[1]))
      } else L("rc_lead_pairs")
      lead <- paste0(
        "<div class='rc-est'><span class='rc-label'>", esc(title), "</span>",
        "<div class='rc-scroll'><table class='rc-pairs'><thead><tr><th>",
        esc(L("tbl_comparison")), "</th><th>",
        esc(cap_first(L(paste0("est_", x$Est_type[1])))), "</th><th>",
        esc(ci_head), "</th>",
        if (is_ctl_block) paste0("<th>", esc(L("tbl_pct_change")), "</th>"),
        "<th>", esc(p_head), "</th></tr></thead><tbody>", rows,
        "</tbody></table></div></div>")
      interp <- pairs_interpretation(x$CI_low, x$CI_high, lang,
                                     x$CI_low_open %||% FALSE,
                                     x$CI_high_open %||% FALSE)
    } else if (cmp$kind == "global") {
      lead <- if (!is.na(r$ES_type) && !is.na(r$Effect_size)) {
        paste0("<div class='rc-est'><span class='rc-label'>", esc(es_label),
               "</span><span class='rc-value'>", num_fmt(r$Effect_size, esd, lang),
               "</span>",
               if (is.finite(r$ES_low) && is.finite(r$ES_high)) {
                 paste0("<span class='rc-ci'>", esc(L("ci_level", conf = conf)),
                        " ", esc(ci_fmt(r$ES_low, r$ES_high, esd, lang)), "</span>")
               },
               if (show_magnitude && !is.na(r$ES_magnitude))
                 paste0("<span class='rc-ci'>(",
                        esc(L(paste0("mag_", r$ES_magnitude))), ")</span>"),
               "</div>")
      } else if (nzchar(omnibus_stat)) {
        paste0("<div class='rc-est'><span class='rc-label'>",
               esc(L("rc_omnibus")), "</span><span class='rc-value'>",
               esc(omnibus_stat), "</span></div>")
      } else ""
      main_facts <- fact(L("tbl_p"), p_answer)
      interp <- L(if (identical(fam$pairwise, "never")) "interp_global_never"
                  else "interp_global_gated")
    } else {
      interp <- interpretation_text(r, lang, alpha = fam$alpha %||% 0.05)
    }
    main_facts <- paste0(main_facts, fact(L("rc_n"), paste0(
      r$n_min, "–", r$n_max, " (N = ", r$N, ", k = ", r$k, ")")))

    ## --- everything else, folded -----------------------------------------------
    details <- paste0(
      if (r$k > 2) fact(L("rc_omnibus"), if (cmp$kind == "global" &&
                                              is.na(r$Effect_size)) "" else
                                            omnibus_stat),
      if (r$k > 2 && cmp$kind != "global") {
        paste0(fact(L("rc_global_p"), p_answer),
               fact(es_label, es_txt))
      },
      if (isTRUE(r$Family_size > 1) && !is.na(r$P_value)) {
        fact(L(if (r$k > 2) "rc_global_p_raw" else "rc_p_raw"),
             p_fmt(r$P_value, lang = lang))
      },
      fact(L("tbl_pperm"), if (is.na(r$P_perm)) "-" else
        paste0(p_fmt(r$P_perm, lang = lang), " (", L(r$Perm_stat), ")")),
      if (isTRUE(r$Sens_flag) && !is.na(r$Robust_p)) {
        fact(L(paste0("test_", r$Robust_test)), paste0(
          if (!is.na(r$Robust_est)) {
            rdg <- auto_digits(c(r$Robust_est, r$Robust_low, r$Robust_high))
            paste0(est_ci_fmt(r$Robust_est, r$Robust_low, r$Robust_high, rdg, lang = lang), ", ")
          }, "p = ", p_fmt(r$Robust_p, lang = lang)))
      }
    )
    details <- if (nzchar(details)) {
      paste0("<details class='rc-why rc-details'><summary>",
             esc(L("rc_details")), "</summary><dl class='rc-facts'>", details,
             "</dl></details>")
    } else ""

    reasons <- if (!is.null(r$Confidence_reasons) && !is.na(r$Confidence_reasons) &&
                   nzchar(r$Confidence_reasons)) {
      keys <- strsplit(r$Confidence_reasons, ";", fixed = TRUE)[[1]]
      paste0("<div class='rc-reasons'>", esc(L("rc_conf_reasons")), "<ul>",
             paste0("<li>", esc(tr_vec(keys, lang)), "</li>", collapse = ""),
             "</ul></div>")
    } else if (!is.na(level)) {
      paste0("<div class='rc-reasons'>", esc(L("conf_no_reasons")), "</div>")
    } else ""

    why <- if (!is.null(res) && length(res$rationale)) {
      items <- vapply(res$rationale, function(n) {
        paste0("<li>", esc(do.call(tr, c(list(n$key, lang), n$args))), "</li>")
      }, character(1))
      paste0("<details class='rc-why'><summary>", esc(L("res_why")),
             "</summary><ol>", paste(items, collapse = ""), "</ol></details>")
    } else ""

    paste0("<div class='rc-card'><div class='rc-head'><span class='rc-name'>",
           esc(column_axis_label(source, r$Parameter, lang,
                                 pretty = pretty_units)), "</span>",
           badges, "</div>",
           "<div class='rc-sub'>", sub, "</div>", lead,
           if (nzchar(main_facts)) paste0("<dl class='rc-facts'>", main_facts,
                                          "</dl>"),
           if (nzchar(interp)) paste0("<p class='rc-interp'>", esc(interp),
                                      "</p>"),
           details, reasons, why, "</div>")
  }

  paste0("<div class='rcards'>",
         paste(vapply(seq_len(nrow(g)), one, character(1)), collapse = ""),
         "</div>")
}

#' Largest number of interaction contrasts listed on the card of the
#' factorial model. With more, the card leads with the F test of the
#' interaction and the contrasts stay in their table.
TW_CARD_MAX_INTERACTIONS <- 3L

#' Whether any cell of the factorial model has SMALL_N_MAX units or fewer.
small_n_twoway <- function(tw) {
  cm <- tw$cell_means
  if (is.null(cm) || !nrow(cm)) return(FALSE)
  any(cm$n <= SMALL_N_MAX, na.rm = TRUE)
}

#' The result cards of the factorial model, as one HTML string.
#'
#' Same design as result_cards_html(), one card per response. The card leads
#' with the interaction, because it decides how the rest is read: the
#' interaction contrast with its interval and its one adjusted p-value (up to
#' TW_CARD_MAX_INTERACTIONS contrasts, as a table), or the F test of the
#' interaction with its p-value and partial eta squared when there are more
#' combinations. Then the simple effects of the first factor at each level of
#' the second, with their Bonferroni intervals and adjusted p-values (Holm
#' within the response, or the family's correction across its responses,
#' NA-5: the method and m of each contrast are fields of the result). The F
#' tests of the model and its warnings are folded under "Details". Nothing is
#' computed here: every number is a field of two_way_anova().
#'
#' @param tw the result of two_way_anova().
#' @param source as in result_cards_html(): the labels and units of the
#'   responses and the labels of the two factors.
#' @param pretty_units write the unit of the title for reading (pretty_unit()).
#' @return a single HTML string, or "" when there is nothing to draw.
twoway_cards_html <- function(tw, lang = DEFAULT_LANG, source = NULL,
                              pretty_units = FALSE) {
  if (is.null(tw) || is.null(tw$table) || !nrow(tw$table)) return("")
  L <- function(key, ...) tr(key, lang, ...)
  esc <- html_escape
  fact <- function(label, value) {
    if (is.null(value) || !length(value) || is.na(value) || !nzchar(value) ||
        identical(value, "-")) return("")
    paste0("<dt>", esc(label), "</dt><dd>", esc(value), "</dd>")
  }
  labs <- twoway_factor_labels(tw, source, lang)
  alpha <- tw$alpha %||% 0.05
  est_head <- cap_first(L("est_mean_diff"))
  # The interval of a family of m contrasts is Bonferroni's, at 1 - alpha/m.
  ci_head <- function(m) {
    conf <- round(100 * (1 - alpha / m), 1)
    if (isTRUE(m > 1)) paste0(L("ci_level", conf = conf), " (", L("ci_bonferroni"), ")")
    else L("ci_level", conf = conf)
  }
  # Results saved before NA-5 have no method: Holm within the response.
  p_head <- function(m, method = "holm") {
    paste0(L("tbl_padj"), " (", if (isTRUE(m > 1)) adjust_label(method %||% "holm", lang)
           else L("meth_no_adjust"), ", m\u00a0=\u00a0", m, ")")
  }
  # A table of contrasts in the style of the pairs of result_cards_html().
  pairs_table <- function(x, first_head = NULL, first_col = NULL) {
    dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
    m <- x$Family_size[1]
    rows <- paste0(
      "<tr>", if (!is.null(first_col)) paste0("<td>", esc(first_col), "</td>"),
      "<td>", esc(x$Contrast), "</td><td>", num_fmt(x$Estimate, dg, lang),
      "</td><td>", esc(ci_or_reason(x$Estimate, x$CI_low, x$CI_high, dg, lang)),
      "</td><td>", esc(p_fmt(x$P_adj, lang = lang)), "</td></tr>", collapse = "")
    paste0(
      "<div class='rc-scroll'><table class='rc-pairs'><thead><tr>",
      if (!is.null(first_head)) paste0("<th>", esc(first_head), "</th>"),
      "<th>", esc(L("tbl_comparison")), "</th><th>", esc(est_head), "</th><th>",
      esc(ci_head(m)), "</th><th>", esc(p_head(m, x$P_adjust_method[1])), "</th></tr></thead><tbody>",
      rows, "</tbody></table></div>")
  }
  # Degrees of freedom as "1; 8" ("1, 8" in English); a non-integer residual
  # df keeps one decimal.
  df_txt <- function(d1, d2) {
    paste0(num_fmt(d1, 0, lang), list_sep(lang),
           num_fmt(d2, if (isTRUE(d2 == round(d2))) 0 else 1, lang))
  }
  # m of an F test: the responses of its role family with a p-value for that
  # term, as adjust_by_family() counted them.
  term_m <- function(t) {
    all <- tw$table
    sum(all$Term_key == t$Term_key & all$Family %in% t$Family &
          !is.na(all$P_value))
  }
  notes_html <- function(notes) {
    txt <- notes_as_text(notes, lang)
    if (!length(txt)) return("")
    paste0("<div class='rc-reasons'>", esc(L("rc_tw_notes")), "<ul>",
           paste0("<li>", esc(txt), "</li>", collapse = ""), "</ul></div>")
  }

  one <- function(p) {
    tab <- tw$table[tw$table$Parameter == p, , drop = FALSE]
    title <- esc(column_axis_label(source, p, lang, pretty = pretty_units))
    sub <- esc(L("rc_tw_model", f1 = labs[1], f2 = labs[2]))
    notes <- tw$results[[p]]$notes
    head <- function(badge = "") {
      paste0("<div class='rc-head'><span class='rc-name'>", title, "</span>",
             badge, "</div><div class='rc-sub'>", sub, "</div>")
    }
    # A response the model could not be fitted to: its card gives the reason.
    if (!nrow(tab)) {
      return(paste0("<div class='rc-card'>", head(), notes_html(notes), "</div>"))
    }
    ct <- tw$contrasts
    ct <- if (!is.null(ct)) ct[ct$Parameter == p, , drop = FALSE]
    inter <- if (!is.null(ct)) ct[ct$Family == "interaction", , drop = FALSE]
    simple <- if (!is.null(ct)) ct[ct$Family == "simple_A", , drop = FALSE]
    cm <- tw$cell_means
    cm <- if (!is.null(cm)) cm[cm$Parameter == p, , drop = FALSE]
    badge <- if (!is.na(tab$Family[1])) {
      paste0("<span class='rc-badge' tabindex='0' title='",
             esc(L(paste0("role_tip_", tab$Family[1]))), "'>",
             esc(L(paste0("role_", tab$Family[1]))), "</span>")
    } else ""

    ## --- the interaction ----------------------------------------------------
    t_int <- tab[tab$Term_key == "interaction", , drop = FALSE]
    inter_html <- ""
    if (!is.null(inter) && nrow(inter) == 1) {
      x <- inter
      dg <- auto_digits(c(x$Estimate, x$CI_low, x$CI_high))
      inter_html <- paste0(
        "<div class='rc-est'><span class='rc-label'>",
        esc(cap_first(L("twc_interaction"))), ": ", esc(x$Contrast),
        "</span><span class='rc-value'>", num_fmt(x$Estimate, dg, lang),
        "</span><span class='rc-ci'>", esc(ci_head(x$Family_size)), " ",
        esc(ci_or_reason(x$Estimate, x$CI_low, x$CI_high, dg, lang)),
        "</span></div><dl class='rc-facts'>",
        fact(L("tbl_p"), padj_fmt(x$P_adj, x$P_adjust_method %||% "holm", x$Family_size, lang)),
        "</dl>")
    } else if (!is.null(inter) && nrow(inter) > 1 &&
               nrow(inter) <= TW_CARD_MAX_INTERACTIONS) {
      inter_html <- paste0(
        "<div class='rc-est'><span class='rc-label'>",
        esc(cap_first(L("twc_interaction"))), "</span>",
        pairs_table(inter), "</div>")
    } else if (nrow(t_int)) {
      # Too many combinations to list: the F test answers, as a whole.
      t1 <- t_int[1, , drop = FALSE]
      inter_html <- paste0(
        "<div class='rc-est'><span class='rc-label'>",
        esc(L("rc_tw_inter_test", test = L(paste0("tw_", t1$Test_type)))),
        "</span><span class='rc-value'>F(", df_txt(t1$Df, t1$Df_res), ") = ",
        num_fmt(t1$F_value, 2, lang), "</span></div><dl class='rc-facts'>",
        fact(L("tbl_p"), padj_fmt(t1$P_adj, t1$P_adjust_method, term_m(t1), lang)),
        fact(L("tbl_eta2_descriptive"),
             est_ci_fmt(t1$Partial_eta2, t1$PE2_low, t1$PE2_high, 3, lang = lang)),
        "</dl>")
    }
    inter_interp <- if (!is.null(inter) && nrow(inter) &&
                        nrow(inter) <= TW_CARD_MAX_INTERACTIONS) {
      pairs_interpretation(inter$CI_low, inter$CI_high, lang)
    } else if (nzchar(inter_html)) {
      L("rc_tw_interp_test", f1 = labs[1], f2 = labs[2])
    } else ""

    ## --- the simple effects of the first factor ---------------------------------
    simple_html <- ""
    if (!is.null(simple) && nrow(simple)) {
      lv <- twoway_at_labels(simple$At, simple$Family, tw, labs, level_only = TRUE)
      simple_html <- paste0(
        "<p class='rc-q'>", esc(L("rc_tw_simple", f1 = labs[1], f2 = labs[2])),
        "</p><div class='rc-est'>", pairs_table(simple, labs[2], lv), "</div>",
        "<p class='rc-interp'>",
        esc(pairs_interpretation(simple$CI_low, simple$CI_high, lang)), "</p>")
    }

    n_fact <- if (!is.null(cm) && nrow(cm)) {
      fact(L("rc_tw_n"), paste0(min(cm$n), "–", max(cm$n), " (N = ", sum(cm$n),
                                ", ", length(unique(cm$A)), " × ",
                                length(unique(cm$B)), ")"))
    } else ""

    ## --- the F tests of the model and its warnings, folded ------------------------
    m_t <- vapply(seq_len(nrow(tab)), function(i) term_m(tab[i, , drop = FALSE]),
                  integer(1))
    same_adj <- length(unique(paste(tab$P_adjust_method, m_t))) == 1
    padj_head <- if (same_adj) {
      paste0(L("tbl_padj"), " (", if (isTRUE(m_t[1] > 1))
        adjust_label(tab$P_adjust_method[1], lang) else L("meth_no_adjust"),
        ", m\u00a0=\u00a0", m_t[1], ")")
    } else L("tbl_padj")
    padj_cells <- if (same_adj) p_fmt(tab$P_adj, lang = lang) else {
      vapply(seq_len(nrow(tab)), function(i) {
        padj_fmt(tab$P_adj[i], tab$P_adjust_method[i], m_t[i], lang)
      }, character(1))
    }
    anova_rows <- paste0(
      "<tr><td>", esc(twoway_term_labels(tab$Term_key, tab$Term, labs)),
      "</td><td>", vapply(seq_len(nrow(tab)), function(i) {
        df_txt(tab$Df[i], tab$Df_res[i])
      }, character(1)), "</td><td>", num_fmt(tab$F_value, 2, lang),
      "</td><td>", esc(padj_cells), "</td></tr>", collapse = "")
    details <- paste0(
      "<details class='rc-why rc-details'><summary>", esc(L("rc_details")),
      "</summary><span class='rc-label'>", esc(L("rc_tw_anova")), "</span>",
      "<div class='rc-scroll'><table class='rc-pairs'><thead><tr><th>",
      esc(L("tbl_term")), "</th><th>", esc(L("tbl_df")), "</th><th>",
      esc(paste0(L("tbl_f"), " (", L(paste0("tw_", tab$Test_type[1])), ")")),
      "</th><th>", esc(padj_head), "</th></tr></thead><tbody>", anova_rows,
      "</tbody></table></div>", notes_html(notes), "</details>")

    paste0("<div class='rc-card'>", head(badge),
           if (nzchar(inter_html)) paste0(
             "<p class='rc-q'>", esc(L("rc_tw_question", f1 = labs[1], f2 = labs[2])),
             "</p>", inter_html,
             if (nzchar(inter_interp)) paste0("<p class='rc-interp'>",
                                              esc(inter_interp), "</p>")),
           simple_html,
           if (nzchar(n_fact)) paste0("<dl class='rc-facts'>", n_fact, "</dl>"),
           details, "</div>")
  }

  ps <- tw$responses %||% unique(tw$table$Parameter)
  paste0("<div class='rcards'>",
         paste(vapply(ps, one, character(1), USE.NAMES = FALSE), collapse = ""),
         "</div>")
}


#' Client-side "copy this field" handler, as an sprintf template.
#'
#' Two slots: the id of the field to copy and the word shown while the copy is
#' confirmed. The old execCommand path is tried first because it works in every
#' browser without a permission prompt, and the asynchronous clipboard API is
#' the fallback. Nothing leaves the page either way.
copy_script <- function() {
  paste0(
    "(function(b){var t=document.getElementById('%s');if(!t)return;",
    "t.focus();t.select();var ok=false;",
    "try{ok=document.execCommand('copy');}catch(e){}",
    "if(!ok&&navigator.clipboard){navigator.clipboard.writeText(t.value);ok=true;}",
    "if(ok){var o=b.textContent;b.textContent='%s';",
    "setTimeout(function(){b.textContent=o;},1500);}})(this)"
  )
}

#' The sliver of feedback that says the server is working.
#'
#' Shiny greys out an output while it recalculates, which says nothing during
#' the seconds between pressing Run and the first table appearing. This is a
#' fixed strip at the top of the window, driven purely by the class Shiny
#' already puts on the document, so it costs no reactive machinery at all.
busy_bar <- function() {
  htmltools::tags$div(class = "app-busy", `aria-hidden` = "true")
}

## --- Authorship footer ----------------------------------------------------------

APP_AUTHOR  <- "David Garrido Rodríguez"
APP_YEAR    <- "2026"
APP_LICENSE <- "GPL-3.0-or-later"

#' A small grey footer at the very bottom of every step, as in BioTracker: who
#' made the application (not the data), its version, its licence and how to
#' cite it. It does not compete with the content.
app_credit <- function(lang = DEFAULT_LANG) {
  sep <- function() htmltools::tags$span(class = "credit-sep", "\u00b7")
  htmltools::tags$footer(
    class = "app-credit", role = "contentinfo",
    `data-i18n-title` = "credit_title", title = tr("credit_title", lang),
    htmltools::tags$span(paste(APP_NAME, APP_VERSION)), sep(),
    htmltools::tags$span(sprintf("\u00a9 %s %s", APP_YEAR, APP_AUTHOR)), sep(),
    i18n("credit_license"), sep(),
    shiny::actionLink("app_cite", i18n("credit_cite"))
  )
}

#' The "how to cite" dialog, in the language in force.
app_cite_modal <- function(lang = DEFAULT_LANG) {
  shiny::modalDialog(
    title = tr("cite_title", lang), easyClose = TRUE,
    footer = shiny::modalButton(tr("cite_close", lang)),
    htmltools::tags$p(tr("cite_intro", lang)),
    htmltools::tags$pre(class = "app-cite", tr("cite_text", lang, year = APP_YEAR, version = APP_VERSION)),
    htmltools::tags$p(class = "text-muted small",
                      tr("cite_note", lang, author = APP_AUTHOR, lic = APP_LICENSE))
  )
}

app_credit_css <- function() {
  htmltools::tags$style(htmltools::HTML("
    .app-credit { display: flex; flex-wrap: wrap; justify-content: center; gap: 2px 8px;
      padding: 10px 16px 14px 16px; margin-top: 8px; font-size: .72rem; color: var(--app-faint);
      border-top: 1px solid var(--app-line); }
    .app-credit a { color: var(--app-muted); text-decoration: underline dotted; }
    .app-credit a:hover { color: var(--app-accent); }
    .app-credit .credit-sep { opacity: .6; }
    .app-cite { white-space: pre-wrap; font-size: .85rem; background: var(--app-surface-2);
      border: 1px solid var(--app-line); border-radius: 6px; padding: 8px 10px; }
  "))
}
