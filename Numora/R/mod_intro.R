## ---------------------------------------------------------------------------
## mod_intro.R -- step 0: what this application is, and what it is not. (UTF-8)
##
## The landing page, and the only page that is not part of the six steps.
##
## Half of it is a list of the designs the application does NOT cover. That is
## deliberate, and it is the most useful text in the interface: every one of
## those designs would still produce a p-value if the data were fed in anyway,
## and the number would be wrong without looking wrong. The application cannot
## detect any of it from the file — the structure of an experiment is not in its
## columns — so the only place it can be said is here, before the first upload.
##
## The page holds no state and reads nothing from the shared one. Its two
## buttons ask the shell to navigate, through the same input every other step
## uses, so this file needs no server function at all.
## ---------------------------------------------------------------------------

#' A list of points, each one a translatable key.
#'
#' @param mark the glyph in front of every item: what the application does take
#'   and what it does not are told apart at a glance, before any reading.
intro_points <- function(keys, mark = "✓", tone = "yes") {
  htmltools::tags$ul(
    class = paste0("intro-list tone-", tone),
    lapply(keys, function(k) {
      htmltools::tags$li(
        htmltools::tags$span(class = "point-mark", `aria-hidden` = "true", mark),
        i18n(k)
      )
    })
  )
}

#' One method of the engine: the number of groups on the left, the test, its
#' estimate or effect size and its pairwise comparisons on the right.
#'
#' `test_key` and `es_key` are the keys the statistical core itself emits, so
#' this diagram cannot drift away from the results table: both are rendered from
#' the same dictionary entry.
flow_path <- function(k, test_key, es_key, pairwise = NULL) {
  htmltools::tags$li(
    class = "flow-path",
    htmltools::tags$div(
      class = "path-cond",
      htmltools::tags$span(class = "branch-k", k)
    ),
    htmltools::tags$div(class = "path-arrow", `aria-hidden` = "true", "→"),
    htmltools::tags$div(
      class = "path-out",
      htmltools::tags$span(class = "test-pill", i18n(paste0("test_", test_key))),
      htmltools::tags$span(class = "path-es", i18n(es_key)),
      if (!is.null(pairwise)) {
        htmltools::tags$span(class = "path-posthoc", pairwise)
      }
    )
  )
}

#' The adaptive engine, drawn.
#'
#' The ten stages are the order in which the engine actually works: design and
#' unit first, the model only after the question has been fixed. The branches
#' underneath are chosen by the ESTIMAND -- the question the user asks of the
#' data -- and never by a normality or variance test. Nothing here is an image:
#' it is markup, which is what lets it translate itself, follow the light and
#' dark themes, and stack into one column on a narrow screen.
decision_flow <- function() {
  step <- function(n) {
    htmltools::tags$li(
      class = "flow-node",
      htmltools::tags$span(class = "flow-num", `aria-hidden` = "true", n),
      htmltools::tags$div(
        i18n(paste0("flow_stage", n), tag = "strong", class = "flow-node-title"),
        i18n(paste0("flow_stage", n, "_sub"), tag = "p",
             class = "flow-node-sub")
      )
    )
  }
  branch <- function(estimand, ...) {
    htmltools::tags$section(
      class = "flow-branch",
      htmltools::tags$h4(
        class = "branch-head",
        i18n(paste0("estimand_", estimand)),
        htmltools::tags$span(class = "branch-note",
                             i18n(paste0("flow_when_", estimand)))
      ),
      htmltools::tags$ul(class = "flow-paths", ...)
    )
  }

  htmltools::tags$div(
    class = "flow",
    htmltools::tags$ol(class = "flow-stages", lapply(1:10, step)),

    i18n_p("flow_branches_intro", class = "flow-branches-lead"),
    htmltools::tags$div(
      class = "flow-branches three",
      branch("mean",
             flow_path("k = 2", "welch_t", "flow_es_mean2"),
             flow_path("k > 2", "welch_anova", "es_omega2_welch",
                       "Games-Howell")),
      branch("trimmed",
             flow_path("k = 2", "yuen", "es_akp_d"),
             flow_path("k > 2", "trimmed_anova", "flow_es_none",
                       "Yuen (Holm)")),
      branch("rank",
             flow_path("k = 2", "mann_whitney", "flow_es_rank2"),
             flow_path("k > 2", "kruskal", "es_epsilon2_rank",
                       "Mann-Whitney + Hodges-Lehmann (Holm)"))
    ),

    htmltools::tags$div(
      class = "flow-always",
      htmltools::tags$span(class = "always-mark", `aria-hidden` = "true", "∞"),
      i18n("flow_always")
    ),

    # Built by hand rather than with note_box(): this page is static markup,
    # translated in the browser, so its text has to carry a data-i18n key. A
    # sentence rendered server-side would stay frozen in the default language.
    htmltools::tags$div(
      class = "alert app-alert alert-warning", role = "status",
      htmltools::tags$span(class = "alert-icon", `aria-hidden` = "true", "⚠"),
      i18n("flow_ceiling")
    )
  )
}

mod_intro_ui <- function(id) {
  shiny::tagList(
    htmltools::tags$section(
      class = "intro-hero",
      htmltools::tags$div(class = "intro-mark",
                          app_logo(72, id_suffix = "-hero")),
      htmltools::tags$h1(class = "intro-name", APP_NAME),
      i18n("app_tagline", tag = "p", class = "intro-tagline"),
      i18n("intro_lead", tag = "p", class = "intro-lead"),
      # The family: BioTracker records and calculates, Numora compares.
      i18n("intro_family", tag = "p", class = "intro-family"),
      htmltools::tags$div(
        class = "intro-actions",
        htmltools::tags$button(
          type = "button", class = "btn btn-primary btn-lg",
          onclick = "Shiny.setInputValue('nav_goto', 'data', {priority: 'event'})",
          i18n("intro_start"),
          htmltools::tags$span(`aria-hidden` = "true", " →")
        )
      )
    ),

    bslib::layout_columns(
      col_widths = c(6, 6),
      class = "intro-columns",

      step_card(
        "intro_fit_title", icon = "✓",
        intro_points(paste0("intro_fit_", 1:6), mark = "✓", tone = "yes")
      ),

      step_card(
        "intro_unfit_title", icon = "✕",
        i18n_p("intro_unfit_lead"),
        intro_points(paste0("intro_unfit_", 1:8), mark = "✕", tone = "no")
      )
    ),

    step_card(
      # The flowchart symbol for a decision, and one of the few glyphs that is
      # present in every font this application might land on.
      "flow_title", icon = "◇",
      i18n_p("flow_intro"),
      decision_flow()
    ),

    step_card(
      "intro_limits_title", icon = "⚠",
      intro_points(paste0("intro_limits_", 1:6), mark = "•", tone = "warn")
    ),

    step_card(
      "intro_privacy_title", icon = "⛨",
      intro_points(paste0("intro_privacy_", 1:4), mark = "•", tone = "yes")
    )
  )
}
