# =============================================================================
# dashboard_components.R
# Theme, formatting helpers and reusable UI pieces (KPI cards, notes).
# =============================================================================

COL <- list(
  navy      = "#0f2742",
  navy_2    = "#1c3a5e",
  teal      = "#0d9488",
  ink       = "#0b0b0b",
  ink_2     = "#52514e",
  muted     = "#898781",
  grid      = "#e1e0d9",
  axis      = "#c3c2b7",
  good      = "#0ca30c",   # status: within radius
  critical  = "#d03b3b"    # status: beyond radius
)

# Fixed categorical colour per attraction category (follows the entity, not
# its rank, so filtering never repaints the remaining categories).
CATEGORY_COLORS <- c(
  "Historical & Cultural"         = "#2a78d6",
  "Recreation & Special Interest" = "#eb6834",
  "Natural"                       = "#1baf7a"
)

#' bslib theme: deep navy + white with a teal accent.
dashboard_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = "#ffffff", fg = COL$ink,
    primary = COL$navy, secondary = COL$teal, success = COL$teal,
    # Plus Jakarta Sans is linked from Google Fonts in app.R; offline, the
    # system font stack is used instead.
    base_font = APP_FONT, heading_font = APP_FONT,
    "border-radius" = "0.75rem"
  )
}

# Latin glyphs come from Plus Jakarta Sans, Arabic glyphs from IBM Plex Sans
# Arabic, Thai glyphs from Noto Sans Thai (all linked from Google Fonts in app.R; system fonts offline).
APP_FONT <- "'Plus Jakarta Sans', 'IBM Plex Sans Arabic', 'Noto Sans Thai', system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif"
# Charts: plotly measures label widths when it draws; a late-loading Thai web
# font then clips long Thai labels, so charts use the system Thai font.
PLOT_FONT <- "'Plus Jakarta Sans', 'IBM Plex Sans Arabic', system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif"

# ---- Formatting -------------------------------------------------------------

fmt_int <- function(x) ifelse(is.na(x), "–", scales::comma(x, accuracy = 1))
fmt_pct <- function(x, acc = 0.1) ifelse(is.na(x), "–", scales::percent(x, accuracy = acc))
fmt_m   <- function(x) ifelse(is.na(x), "–", paste0(scales::comma(round(x)), " m"))

#' Large counts as "56.9 M".
fmt_big <- function(x) {
  if (is.na(x)) return("–")
  scales::label_number(accuracy = 0.1, scale_cut = scales::cut_short_scale())(x)
}

# ---- UI pieces --------------------------------------------------------------

#' KPI card built on bslib::value_box. The icon sits in a coloured chip; the
#' chip colour cycles by position in the KPI row (see www/custom.css).
kpi_card <- function(title, value_output, caption = NULL, icon = NULL) {
  bslib::value_box(
    title = tags$div(class = "kpi-head", tags$span(class = "kpi-icon", icon), tags$span(class = "kpi-title", title)),
    value = value_output,
    theme = bslib::value_box_theme(bg = "#ffffff", fg = COL$navy),
    class = "kpi-card",
    if (!is.null(caption)) tags$p(class = "kpi-caption", caption)
  )
}

#' Colourful page header banner (icon, title, subtitle).
page_header <- function(id, title, subtitle) {
  tags$div(class = paste("page-header", paste0("page-header-", id)),
           tags$div(class = "page-header-icon", bsicons::bs_icon(NAV_PAGES[[id]]$icon)),
           tags$div(tags$h1(class = "page-header-title", title),
                    tags$p(class = "page-header-sub", subtitle)))
}

#' Small explanatory note (methodology / limitation).
info_note <- function(...) {
  tags$div(class = "info-note", bsicons::bs_icon("info-circle"), tags$span(...))
}

#' Message shown in place of a chart/map when data is unavailable.
no_data_ui <- function(message) {
  tags$div(class = "no-data", bsicons::bs_icon("exclamation-triangle"), message)
}

#' Card with header + body.
panel_card <- function(title, ..., full_screen = TRUE, height = NULL, subtitle = NULL) {
  bslib::card(
    full_screen = full_screen, height = height,
    bslib::card_header(tags$span(class = "card-title-text", title),
                       if (!is.null(subtitle)) tags$small(class = "card-subtitle-text", subtitle)),
    bslib::card_body(...)
  )
}

#' Sidebar navigation entries (id -> icon). Labels come from R/i18n.R
#' ("nav_<id>").
NAV_PAGES <- list(
  overview   = list(icon = "bar-chart-line"),
  map        = list(icon = "geo-alt"),
  transport  = list(icon = "train-front"),
  access     = list(icon = "bullseye"),
  routes     = list(icon = "signpost-split"),
  insights   = list(icon = "lightbulb"),
  regression = list(icon = "graph-up"),
  data       = list(icon = "table")
)

#' Sidebar menu groups (label key "navgrp_<group>" in R/i18n.R).
NAV_GROUPS <- list(
  tourism  = c("overview", "map"),
  mobility = c("transport", "access", "routes"),
  analysis = c("insights", "regression", "data")
)

#' Sidebar navigation: a Shiny radio group (input `id`) laid out as a grouped
#' nav list with section labels. Built by hand so group labels can sit between
#' the options; Shiny's radio binding only needs the container class and the
#' inputs' shared `name`.
sidebar_nav <- function(id = "page", lang = "en", selected = "overview") {
  item <- function(k) {
    label <- tr(paste0("nav_", k), lang)
    tags$div(class = "radio",
             tags$label(title = label,
                        tags$input(type = "radio", name = id, value = k,
                                   checked = if (identical(k, selected)) NA),
                        tags$span(class = "nav-item",
                                  bsicons::bs_icon(NAV_PAGES[[k]]$icon, class = "nav-icon"),
                                  tags$span(class = "nav-text", label),
                                  tags$span(class = "nav-chev", bsicons::bs_icon("chevron-right")))))
  }
  tags$div(id = id, class = "side-nav shiny-input-radiogroup shiny-input-container",
           role = "radiogroup", `aria-label` = tr("menu", lang),
           lapply(names(NAV_GROUPS), function(g) {
             tags$div(class = "nav-group",
                      tags$div(class = "section-label nav-group-label", tr(paste0("navgrp_", g), lang)),
                      lapply(NAV_GROUPS[[g]], item))
           }))
}
