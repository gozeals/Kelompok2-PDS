# =============================================================================
# BANGKOK TOURISM & MOBILITY
# Tourism Statistics, Public Transportation and Spatial Accessibility Analysis
#
# Run from RStudio with the "Run App" button, or:  shiny::runApp()
# Files in R/ are loaded automatically by Shiny before this file runs.
# Interface languages: English, Bahasa Indonesia, Arabic (right-to-left).
# All interface text lives in R/i18n.R.
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(data.table)
  library(sf)
  library(leaflet)
  library(plotly)
  library(DT)
})

# ---- Data (built once, then read from data/processed cache) -----------------
DATA  <- load_dashboard_data()
ATT   <- DATA$attractions
STATS <- DATA$stats
GTFS  <- DATA$gtfs
LINES <- DATA$route_lines
PAIRS <- DATA$pairs
GRID  <- DATA$grid

HAS_ATT   <- !is.null(ATT) && nrow(ATT) > 0
HAS_STATS <- !is.null(STATS) && nrow(STATS) > 0
HAS_GTFS  <- !is.null(GTFS)
HAS_ACC   <- HAS_ATT && HAS_GTFS && !is.null(PAIRS)
HAS_GRID  <- !is.null(GRID) && nrow(GRID) > 0

BKK_ROUTES <- if (HAS_GTFS) GTFS$routes[in_bkk == TRUE] else NULL
BKK_STOPS  <- if (HAS_GTFS) GTFS$stops[in_bkk == TRUE] else NULL
MODES      <- if (HAS_GTFS) sort(unique(BKK_ROUTES$mode)) else character(0)
CATEGORIES <- if (HAS_ATT) names(CATEGORY_COLORS)[names(CATEGORY_COLORS) %in% ATT$category] else character(0)
YEARS      <- if (HAS_STATS) sort(unique(STATS$year), decreasing = TRUE) else character(0)
STATS_PRELIM <- if (HAS_STATS) grepl("^preliminary", STATS$data_status) else logical(0)
# Year as shown to users, e.g. "2025 (Preliminary)"; the internal "2025p" code is never shown.
year_label <- function(lang, sep = " ") {
  paste0(STATS$year, ifelse(STATS_PRELIM, paste0(sep, "(", tr("prelim_short", lang), ")"), ""))
}
# Year plus its NSO status; preliminary years already say so in the year label.
year_status <- function(lang) {
  lab <- year_label(lang)
  ifelse(STATS_PRELIM, lab, paste0(lab, " · ", lab_status(STATS$data_status, lang)))
}
YEAR_SPAN  <- if (HAS_STATS) paste0(min(STATS$year), "–", max(STATS$year)) else ""
FEED       <- if (HAS_GTFS) GTFS$feed_info else NULL
GRID_DF    <- if (HAS_GRID) sf::st_drop_geometry(GRID) else NULL
set_thai_data_labels(ATT)   # Thai UI uses the source's own Thai category/type labels

# ---- Data Panel catalogue -----------------------------------------------------
# Every dataset the dashboard actually reads or builds, in groups A-G.
# level: source  = rows of the file as read (no changes);
#        cleaned = after validation / cleaning;
#        derived = computed for the map, transport and accessibility analyses.
# get() returns the table; the large GTFS source tables are read from
# data/processed/source only when selected. Not listed because the dashboard
# does not use them: calendar_dates.txt, fare_attributes.txt, fare_rules.txt.
SRC_NSO  <- "National Statistical Office of Thailand (NSO), Statistical Yearbook 2024–2026, Table 17.2"
SRC_ATT  <- "Thai tourist attraction register, Tourism Authority of Thailand"
SRC_GTFS <- "GTFS feed, Office of Transport and Traffic Policy and Planning (OTP), Ministry of Transport"
SRC_CALC <- "Computed by this dashboard from the GTFS feed and the attraction register"
GTFS_DIR <- "data/raw/transport/mdb-1831-202611180112/"

ds_entry <- function(group, level, file, source, period, get, available, coords = NULL) {
  list(group = group, level = level, file = file, source = source, period = period, get = get,
       available = available, coords = coords)
}
src_entry <- function(group, id, file, coords = NULL) {
  ds_entry(group, "source", paste0(GTFS_DIR, file), SRC_GTFS, "gtfs", function() read_source_table(id),
           file.exists(source_table_path(id)), coords)
}
DATA_CATALOG <- Filter(function(e) isTRUE(e$available), list(
  # A. Tourism statistics (the only statistics source: NSO 2022-2025)
  stats = ds_entry("A", "source", PATHS$tourism_stats, SRC_NSO, "stats", function() STATS, HAS_STATS),
  # B. Tourist attractions
  attractions_src = ds_entry("B", "source", "data/raw/tourism/attraction.csv", SRC_ATT, "att",
                             function() read_source_table("attractions_src"),
                             file.exists(source_table_path("attractions_src"))),
  attractions = ds_entry("B", "cleaned", "data/raw/tourism/attraction.csv", SRC_ATT, "att",
                         function() ATT[, names(ATT)], HAS_ATT, c("lat", "lon")),
  excluded = ds_entry("B", "cleaned", "data/raw/tourism/attraction.csv", SRC_ATT, "att",
                      function() attr(ATT, "excluded"), HAS_ATT),
  # C. Transportation stops
  stops_src = src_entry("C", "stops_src", "stops.txt", c("stop_lat", "stop_lon")),
  stops = ds_entry("C", "cleaned", paste0(GTFS_DIR, "stops.txt"), SRC_GTFS, "gtfs",
                   function() as.data.frame(BKK_STOPS[, .(stop_id, stop_name_th, stop_name_en, lat, lon, visual_stop,
                                                          modes, n_routes, operators)]), HAS_GTFS, c("lat", "lon")),
  # D. Transportation routes
  routes_src = src_entry("D", "routes_src", "routes.txt"),
  routes = ds_entry("D", "cleaned", paste0(GTFS_DIR, "routes.txt"), SRC_GTFS, "gtfs",
                    function() as.data.frame(BKK_ROUTES[, .(route_id, agency_id, operator, route_short_name, route_long_th,
                                                            route_long_en, route_type, mode, route_color, n_stops, n_stops_bkk,
                                                            n_trips, service_days, service_hours, headway_min_median)]),
                    HAS_GTFS),
  # E. Trips & schedules
  trips = src_entry("E", "trips", "trips.txt"),
  stop_times = src_entry("E", "stop_times", "stop_times.txt"),
  calendar = src_entry("E", "calendar", "calendar.txt"),
  frequencies = src_entry("E", "frequencies", "frequencies.txt"),
  # F. Supporting transportation data
  agency_src = src_entry("F", "agency_src", "agency.txt"),
  agency = ds_entry("F", "cleaned", paste0(GTFS_DIR, "agency.txt"), SRC_GTFS, "gtfs",
                    function() as.data.frame(GTFS$agency), HAS_GTFS),
  feed_info = ds_entry("F", "source", paste0(GTFS_DIR, "feed_info.txt"), SRC_GTFS, "gtfs",
                       function() FEED, !is.null(FEED)),
  shapes = src_entry("F", "shapes", "shapes.txt", c("shape_pt_lat", "shape_pt_lon")),
  # G. Derived analysis data
  route_stops = ds_entry("G", "derived", "R/data_cleaning.R (clean_gtfs)", SRC_CALC, "derived",
                         function() as.data.frame(GTFS$route_stops), HAS_GTFS),
  route_lines = ds_entry("G", "derived", "R/spatial_analysis.R (build_route_lines)", SRC_CALC, "derived",
                         function() data.frame(route_id = LINES$route_id, shape_id = LINES$shape_id,
                                               length_km = round(as.numeric(sf::st_length(LINES)) / 1000, 2)),
                         !is.null(LINES)),
  nearest = ds_entry("G", "derived", "R/spatial_analysis.R (add_nearest_stop)", SRC_CALC, "derived",
                     function() attr(ATT, "nearest"), HAS_ATT && !is.null(attr(ATT, "nearest")),
                     c("stop_lat", "stop_lon")),
  pairs = ds_entry("G", "derived", "R/spatial_analysis.R (attraction_stop_pairs)", SRC_CALC, "derived",
                   function() as.data.frame(PAIRS), !is.null(PAIRS)),
  grid = ds_entry("G", "derived", "R/spatial_analysis.R (build_grid)", SRC_CALC, "derived",
                  function() GRID_DF, HAS_GRID, c("lat", "lon"))
))

#' Profile of a Data Panel table: size, missing values (NA or empty text),
#' identical full-row duplicates and per-column type. Cached per dataset.
ds_profile <- local({
  memo <- list()
  function(id, df) {
    if (is.null(memo[[id]])) {
      na <- vapply(df, function(x) if (is.character(x)) sum(is.na(x) | x == "") else sum(is.na(x)), 0)
      memo[[id]] <<- list(
        rows = nrow(df), cols = ncol(df), na = sum(na),
        dup = sum(duplicated(data.table::as.data.table(df))),
        columns = data.frame(name = names(df), type = vapply(df, function(x) class(x)[1], ""), na = na)
      )
    }
    memo[[id]]
  }
})
GAPS       <- if (HAS_GRID) well_connected_gaps(GRID_DF) else NULL

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# =============================================================================
# UI builders (rebuilt when the language changes). `t` is a translator.
# =============================================================================

kpi_row <- function(...) layout_column_wrap(width = "190px", fill = FALSE, heights_equal = "row", ...)

page_overview <- function(t) {
  tagList(
    page_header("overview", t("nav_overview"), t("sub_overview")),
    kpi_row(
      kpi_card(t("kpi_visitors"), textOutput("kpi_visitors"), t("cap_visitors"), bsicons::bs_icon("people")),
      kpi_card(t("kpi_attractions"), textOutput("kpi_attractions"), t("cap_attractions"), bsicons::bs_icon("geo-alt")),
      kpi_card(t("kpi_guests"), textOutput("kpi_guests"), t("cap_guests"), bsicons::bs_icon("building")),
      kpi_card(t("kpi_receipts"), textOutput("kpi_receipts"), t("cap_receipts"), bsicons::bs_icon("cash-coin")),
      kpi_card(t("kpi_occupancy"), textOutput("kpi_occupancy"), t("cap_occupancy"), bsicons::bs_icon("door-open"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      panel_card(t("card_visits"), plotlyOutput("ov_visits", height = "220px"),
                 subtitle = textOutput("ov_year_label", inline = TRUE)),
      panel_card(t("card_receipts"), uiOutput("ov_indicators"))
    ),
    layout_columns(
      col_widths = c(4, 4, 4),
      panel_card(t("card_trend_visits"), plotlyOutput("ov_trend_visits", height = "240px"),
                 subtitle = t("sub_trend_visits", YEAR_SPAN)),
      panel_card(t("card_trend_receipts"), plotlyOutput("ov_trend_receipts", height = "240px"),
                 subtitle = t("sub_trend_receipts", YEAR_SPAN)),
      panel_card(t("card_trend_occupancy"), plotlyOutput("ov_trend_occupancy", height = "240px"),
                 subtitle = t("sub_trend_occupancy", YEAR_SPAN))
    ),
    layout_columns(
      col_widths = c(5, 7),
      panel_card(t("card_by_category"), plotlyOutput("ov_category", height = "260px"), height = 360),
      panel_card(t("card_top_types"), plotlyOutput("ov_types", height = "260px"), height = 360)
    ),
    info_note(textOutput("ov_note", inline = TRUE))
  )
}

page_map <- function(t) {
  tagList(
    page_header("map", t("nav_map"), t("sub_map")),
    kpi_row(
      kpi_card(t("kpi_dest_shown"), textOutput("map_n"), NULL, bsicons::bs_icon("pin-map")),
      kpi_card(t("kpi_types_shown"), textOutput("map_types_n"), NULL, bsicons::bs_icon("tags")),
      kpi_card(t("kpi_districts"), textOutput("map_districts"), NULL, bsicons::bs_icon("map"))
    ),
    panel_card(t("card_dest_map"), leafletOutput("map_att", height = "520px"), subtitle = t("sub_click_marker")),
    panel_card(t("card_dest_list"), DTOutput("map_table")),
    info_note(t("note_map_valid"), " ", textOutput("map_excluded", inline = TRUE))
  )
}

page_transport <- function(t) {
  tagList(
    page_header("transport", t("nav_transport"), t("sub_transport")),
    kpi_row(
      kpi_card(t("kpi_operators"), textOutput("tr_ops_n"), t("cap_in_selection"), bsicons::bs_icon("building")),
      kpi_card(t("kpi_routes"), textOutput("tr_routes"), t("cap_serving_bkk"), bsicons::bs_icon("signpost-split")),
      kpi_card(t("kpi_stops"), textOutput("tr_stops"), t("cap_inside_bkk"), bsicons::bs_icon("pin")),
      kpi_card(t("kpi_lines"), textOutput("tr_lines"), t("cap_clipped"), bsicons::bs_icon("bezier2"))
    ),
    panel_card(t("card_network"), leafletOutput("tr_map", height = "540px"), subtitle = t("sub_gtfs_colour")),
    panel_card(t("card_routes_sel"), DTOutput("tr_table")),
    info_note(t("note_transport"), " ", textOutput("tr_feed", inline = TRUE))
  )
}

page_access <- function(t) {
  tagList(
    page_header("access", t("nav_access"), t("sub_access")),
    kpi_row(
      kpi_card(t("kpi_analysed"), textOutput("ac_n"), NULL, bsicons::bs_icon("geo-alt")),
      kpi_card(t("kpi_within"), textOutput("ac_within"), textOutput("ac_radius_lbl", inline = TRUE), bsicons::bs_icon("check-circle")),
      kpi_card(t("kpi_share_access"), textOutput("ac_pct"), t("cap_share_access"), bsicons::bs_icon("percent")),
      kpi_card(t("kpi_median_dist"), textOutput("ac_median"), t("cap_median_dist"), bsicons::bs_icon("rulers"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      panel_card(t("card_access_map"), leafletOutput("ac_map", height = "460px"), subtitle = t("sub_access_map")),
      tagList(
        panel_card(t("card_dist_hist"), plotlyOutput("ac_hist", height = "200px"), height = 270),
        panel_card(t("card_share_cat"), plotlyOutput("ac_cat", height = "140px"), height = 215)
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      panel_card(t("card_best"), DTOutput("ac_best"), subtitle = t("sub_best")),
      panel_card(t("card_worst"), DTOutput("ac_worst"), subtitle = t("sub_worst"))
    ),
    info_note(tags$b(t("method"), ": "), t("note_access"))
  )
}

page_routes <- function(t) {
  tagList(
    page_header("routes", t("nav_routes"), t("sub_routes")),
    kpi_row(
      kpi_card(t("kpi_routes_compared"), textOutput("rt_n"), NULL, bsicons::bs_icon("signpost-split")),
      kpi_card(t("kpi_routes_near"), textOutput("rt_cover"), textOutput("rt_radius_lbl", inline = TRUE), bsicons::bs_icon("geo")),
      kpi_card(t("kpi_sel_route_att"), textOutput("rt_sel_att"), t("cap_near_stops"), bsicons::bs_icon("pin-map"))
    ),
    layout_columns(
      col_widths = c(5, 7),
      panel_card(t("card_top_routes"), plotlyOutput("rt_bar", height = "540px"), height = 640, subtitle = t("sub_bar_colour")),
      panel_card(t("card_sel_route"), leafletOutput("rt_map", height = "360px"), uiOutput("rt_info"), height = 640)
    ),
    panel_card(t("card_route_cmp"), DTOutput("rt_table")),
    info_note(t("note_routes"))
  )
}

page_insights <- function(t) {
  tagList(
    page_header("insights", t("nav_insights"), t("sub_insights")),
    kpi_row(
      kpi_card(t("kpi_ins_beyond"), textOutput("in_beyond"), textOutput("in_beyond_cap", inline = TRUE), bsicons::bs_icon("sign-turn-right")),
      kpi_card(t("kpi_ins_districts"), textOutput("in_districts"), t("cap_ins_districts"), bsicons::bs_icon("map")),
      kpi_card(t("kpi_ins_top_route"), textOutput("in_top_route"), textOutput("in_top_route_cap", inline = TRUE), bsicons::bs_icon("bus-front")),
      kpi_card(t("kpi_ins_gaps"), textOutput("in_gaps"), t("cap_ins_gaps"), bsicons::bs_icon("grid-3x3"))
    ),
    # 1. Last-mile transport
    tags$h3(class = "section-title", bsicons::bs_icon("bicycle"), t("ins1_title")),
    uiOutput("in1_callout"),
    layout_columns(
      col_widths = c(6, 6),
      panel_card(t("card_ins_districts"), plotlyOutput("in1_bar", height = "320px"), height = 400, subtitle = t("sub_ins_districts")),
      panel_card(t("card_ins_remote"), DTOutput("in1_table"), height = 400, subtitle = t("sub_ins_remote"))
    ),
    # 2. Tour packages along routes
    tags$h3(class = "section-title", bsicons::bs_icon("map"), t("ins2_title")),
    uiOutput("in2_callout"),
    layout_columns(
      col_widths = c(6, 6),
      panel_card(t("card_ins_tour_mix"), plotlyOutput("in2_bar", height = "360px"), height = 440, subtitle = t("sub_ins_tour_mix")),
      panel_card(t("card_ins_tour_tbl"), DTOutput("in2_table"), height = 440)
    ),
    # 3. Category gaps
    tags$h3(class = "section-title", bsicons::bs_icon("puzzle"), t("ins3_title")),
    uiOutput("in3_callout"),
    layout_columns(
      col_widths = c(5, 7),
      panel_card(t("card_ins_rare"), plotlyOutput("in3_bar", height = "340px"), height = 420, subtitle = t("sub_ins_rare")),
      panel_card(t("card_ins_gap_map"), leafletOutput("in3_map", height = "340px"), height = 420, subtitle = t("sub_ins_gap_map"))
    ),
    panel_card(t("card_ins_gap_tbl"), DTOutput("in3_table")),
    info_note(tags$b(t("disclaimer"), ": "), t("note_insights"))
  )
}

page_regression <- function(t) {
  tagList(
    page_header("regression", t("nav_regression"), t("sub_regression")),
    kpi_row(
      kpi_card(t("kpi_reg_cells"), textOutput("rg_cells"), textOutput("rg_cells_cap", inline = TRUE), bsicons::bs_icon("grid-3x3")),
      kpi_card(t("kpi_reg_nonzero"), textOutput("rg_nonzero"), t("cap_reg_nonzero"), bsicons::bs_icon("geo-alt")),
      kpi_card(t("kpi_reg_best"), textOutput("rg_best"), t("cap_reg_best"), bsicons::bs_icon("trophy")),
      kpi_card(t("kpi_reg_r2"), textOutput("rg_r2"), textOutput("rg_r2_cap", inline = TRUE), bsicons::bs_icon("graph-up"))
    ),
    uiOutput("rg_warning"),
    panel_card(t("card_reg_spec"), uiOutput("rg_spec")),
    layout_columns(
      col_widths = c(7, 5),
      panel_card(t("card_reg_coef"), DTOutput("rg_coef"), subtitle = textOutput("rg_coef_sub", inline = TRUE)),
      panel_card(t("card_reg_irr"), plotlyOutput("rg_irr", height = "300px"), subtitle = t("sub_reg_irr"))
    ),
    panel_card(t("card_reg_interp"), uiOutput("rg_interp")),
    layout_columns(
      col_widths = c(7, 5),
      panel_card(t("card_reg_fit"), DTOutput("rg_fit"), subtitle = t("sub_reg_fit")),
      panel_card(t("card_reg_disp"), uiOutput("rg_disp"))
    ),
    tags$h3(class = "section-title", bsicons::bs_icon("clipboard2-pulse"), t("reg_diag_title")),
    layout_columns(
      col_widths = c(4, 4, 4),
      panel_card(t("card_reg_resid"), plotlyOutput("rg_resid", height = "280px"), subtitle = t("sub_reg_resid")),
      panel_card(t("card_reg_qq"), plotlyOutput("rg_qq", height = "280px"), subtitle = t("sub_reg_qq")),
      panel_card(t("card_reg_vif"), plotlyOutput("rg_vif", height = "280px"), subtitle = t("sub_reg_vif"))
    ),
    panel_card(t("card_reg_map"), leafletOutput("rg_map", height = "480px"), subtitle = t("sub_reg_map")),
    info_note(tags$b(t("method"), ": "), textOutput("rg_note", inline = TRUE))
  )
}

page_data <- function(t) {
  tagList(
    page_header("data", t("nav_data"), t("sub_data")),
    kpi_row(
      kpi_card(t("kpi_ds_rows"), textOutput("ds_rows"), NULL, bsicons::bs_icon("list-ol")),
      kpi_card(t("kpi_ds_cols"), textOutput("ds_cols"), NULL, bsicons::bs_icon("layout-three-columns")),
      kpi_card(t("kpi_ds_na"), textOutput("ds_na"), textOutput("ds_na_cap", inline = TRUE), bsicons::bs_icon("question-square")),
      kpi_card(t("kpi_ds_dup"), textOutput("ds_dup"), t("cap_ds_dup"), bsicons::bs_icon("files"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      panel_card(t("card_ds_about"), uiOutput("ds_about")),
      panel_card(t("card_ds_cols"), uiOutput("ds_columns"), subtitle = t("sub_ds_cols"))
    ),
    panel_card(t("card_ds_table"), DTOutput("ds_table"), subtitle = t("sub_ds_table")),
    conditionalPanel("output.ds_has_map",
      panel_card(t("card_ds_map"), leafletOutput("ds_map", height = "420px"),
                 subtitle = textOutput("ds_map_sub", inline = TRUE))),
    info_note(t("note_data"))
  )
}

#' Sidebar filters for every page (only the active page's filters show).
sidebar_filters <- function(t, lang, input) {
  keep <- function(id, default) isolate(input[[id]]) %||% default
  cat_choices <- function(id) checkboxGroupInput(id, t(if (id == "map_cats") "f_category" else "f_att_category"),
                                                 choiceNames = lab_cat(CATEGORIES, lang), choiceValues = CATEGORIES,
                                                 selected = keep(id, CATEGORIES))
  tagList(
    sidebar_nav("page", lang, keep("page", "overview")),
    tags$div(class = "section-label", bsicons::bs_icon("sliders"), t("filters")),
    conditionalPanel("input.page == 'overview'",
      selectInput("year", t("f_year"), choices = setNames(YEARS, rev(year_label(lang))), selected = keep("year", YEARS[1])),
      conditionalPanel(sprintf("[%s].indexOf(input.year) > -1",
                               paste0("'", STATS$year[STATS_PRELIM], "'", collapse = ",")),
                       tags$div(class = "filter-hint", t("hint_prelim"))),
      tags$div(class = "filter-hint", t("hint_year_scope", YEAR_SPAN)),
      cat_choices("ov_cats")
    ),
    conditionalPanel("input.page == 'map'",
      textInput("map_search", t("f_search"), value = keep("map_search", ""), placeholder = t("ph_search")),
      cat_choices("map_cats"),
      selectizeInput("map_types", t("f_type"), choices = NULL, multiple = TRUE, options = list(placeholder = t("ph_all_types")))
    ),
    conditionalPanel("input.page == 'transport'",
      checkboxGroupInput("tr_modes", t("f_mode"), choiceNames = lab_mode(MODES, lang), choiceValues = MODES,
                         selected = keep("tr_modes", setdiff(MODES, "Bus (type 3)"))),
      selectizeInput("tr_ops", t("f_operator"), choices = NULL, multiple = TRUE, options = list(placeholder = t("ph_all_ops"))),
      selectizeInput("tr_route", t("f_route"), choices = NULL, multiple = TRUE, options = list(placeholder = t("ph_all_routes"))),
      selectizeInput("tr_stop", t("f_find_stop"), choices = NULL, options = list(placeholder = t("ph_stop")))
    ),
    conditionalPanel("['access','routes','insights'].indexOf(input.page) > -1",
      radioButtons("radius", t("f_radius"), choices = setNames(RADIUS_CHOICES, paste(RADIUS_CHOICES, "m")),
                   selected = keep("radius", 500), inline = TRUE),
      selectInput("mode_group", t("f_transport"), choices = setNames(names(MODE_GROUPS), lab_group(names(MODE_GROUPS), lang)),
                  selected = keep("mode_group", names(MODE_GROUPS)[1])),
      cat_choices("ac_cats")
    ),
    conditionalPanel("input.page == 'routes'",
      selectizeInput("rt_ops", t("f_operator"), choices = NULL, multiple = TRUE, options = list(placeholder = t("ph_all_ops"))),
      selectizeInput("rt_route", t("f_route_map"), choices = NULL)
    ),
    conditionalPanel("input.page == 'regression'",
      selectInput("reg_y", t("f_reg_y"), choices = setNames(REG_Y, lab_var(REG_Y, lang)), selected = keep("reg_y", REG_Y[1])),
      checkboxGroupInput("reg_x", t("f_reg_x"), choiceNames = lab_var(REG_X, lang), choiceValues = REG_X,
                         selected = keep("reg_x", REG_X_DEFAULT)),
      radioButtons("reg_model", t("f_reg_model"), choiceNames = c(t("model_nb"), t("model_pois")),
                   choiceValues = c("negbin", "poisson"), selected = keep("reg_model", "negbin"))
    ),
    conditionalPanel("input.page == 'data'",
      selectInput("data_set", t("f_dataset"), selected = keep("data_set", names(DATA_CATALOG)[1]),
                  choices = local({
                    by_group <- split(names(DATA_CATALOG), vapply(DATA_CATALOG, `[[`, "", "group"))
                    out <- lapply(by_group, function(ids) setNames(ids, vapply(ids, function(k) t(paste0("ds_", k)), "")))
                    setNames(out, vapply(names(out), function(g) t(paste0("grp_", g)), ""))
                  })),
      tags$div(class = "filter-hint", t("hint_ds_levels"))
    ),
    tags$div(class = "sidebar-footer", t("footer"))
  )
}

ui <- page_sidebar(
  title = NULL,
  theme = dashboard_theme(),
  window_title = "Kelompok 2 - Bangkok Tourism & Mobility",
  fillable = FALSE,
  sidebar = sidebar(
    width = 290, bg = COL$navy, fg = "#ffffff", class = "app-sidebar",
    # Always shown (bslib's hide toggle is replaced by the icon-only toggle
    # below); on phones the menu sits above the page instead of after it.
    open = list(desktop = "always", mobile = "always-above"),
    # Round toggle on the sidebar's edge (fixed position, see custom.css).
    tags$button(type = "button", id = "sb-toggle", class = "sb-toggle", `aria-label` = "Toggle sidebar",
                title = "Toggle sidebar", onclick = "toggleMiniSidebar()", bsicons::bs_icon("chevron-left")),
    tags$div(class = "brand",
             tags$div(class = "brand-logo", bsicons::bs_icon("compass")),
             tags$div(tags$div(class = "brand-title", "BANGKOK TOURISM & MOBILITY"),
                      tags$div(class = "brand-sub", textOutput("brand_sub", inline = TRUE)))),
    tags$div(class = "lang-switch",
             radioButtons("lang", NULL, choiceNames = unname(LANG_NAMES), choiceValues = names(LANG_NAMES),
                          selected = "en", inline = TRUE)),
    uiOutput("sidebar_ui")
  ),
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans+Arabic:wght@400;500;600;700&family=Noto+Sans+Thai:wght@400;500;600;700&family=Plus+Jakarta+Sans:wght@400;500;600;700;800&display=swap"),
    # Version query so browsers fetch the stylesheet again after it changes.
    tags$link(rel = "stylesheet",
              href = paste0("custom.css?v=", as.integer(file.mtime("www/custom.css")))),
    # Switch document language and text direction (Arabic = right-to-left).
    tags$script(HTML("
      Shiny.addCustomMessageHandler('set-lang', function(x) {
        document.documentElement.lang = x.lang;
        document.documentElement.dir = x.dir;
      });
      // Minimise the sidebar to an icon-only rail; maps and charts resize after
      // the width transition.
      function resizeSoon() { setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 350); }
      function toggleMiniSidebar() {
        document.body.classList.remove('sidebar-peek');
        document.body.classList.toggle('sidebar-mini');
        resizeSoon();
      }
      // In mini mode, moving the cursor onto the rail opens the full sidebar and
      // the page re-flows beside it; leaving shrinks it again. The edge toggle
      // button is skipped so it stays clickable. Short delay avoids accidental opens.
      document.addEventListener('DOMContentLoaded', function() {
        var sb = document.querySelector('.app-sidebar'), timer = null, body = document.body;
        if (!sb) return;
        // The dashboard opens with the icon rail on desktop (phones keep the
        // full menu above the page). Set before first paint, so no animation.
        if (window.matchMedia('(min-width: 576px)').matches) body.classList.add('sidebar-mini');
        sb.addEventListener('mouseover', function(e) {
          if (!body.classList.contains('sidebar-mini') || body.classList.contains('sidebar-peek')) return;
          clearTimeout(timer);
          if (e.target.closest('.sb-toggle')) return;
          timer = setTimeout(function() { body.classList.add('sidebar-peek'); resizeSoon(); }, 120);
        });
        sb.addEventListener('mouseleave', function() {
          clearTimeout(timer);
          if (body.classList.contains('sidebar-peek')) { body.classList.remove('sidebar-peek'); resizeSoon(); }
        });
      });"))
  ),
  uiOutput("main_ui")
)

# =============================================================================
# Server
# =============================================================================

server <- function(input, output, session) {

  lang <- reactive(if (isTRUE(input$lang %in% names(LANG_NAMES))) input$lang else "en")
  tt <- function(key, ...) tr(key, lang(), ...)

  # Thai UI: show place, stop and route names in Thai (available in the
  # source data); other languages keep the English/romanised names.
  is_th <- function() lang() == "th"
  loc_att <- function(a) { if (is_th() && nrow(a)) a$display_name <- a$name_th; a }
  loc_stops <- function(s) {
    if (is_th() && nrow(s)) { en <- s$stop_name_en; s$stop_name_en <- s$stop_name_th; s$stop_name_th <- en }
    s
  }
  loc_routes <- function(r) {
    if (is_th() && nrow(r)) {
      r <- data.table::copy(r)
      r[, route_long_en := route_long_th]
      r[, route_label := paste0(route_short_name, " \u2013 ", route_long_th, " [", route_id, "]")]
    }
    r
  }
  near_name <- function(x) if (is_th() && !is.null(x$near_stop_th)) x$near_stop_th else x$near_stop

  # ---- Language: rebuild UI, set direction ----------------------------------
  # `ui_tick` increments after the rebuilt UI reached the browser, so the
  # server-side selectize inputs are refilled only once they exist.
  ui_tick <- reactiveVal(0)
  observeEvent(lang(), {
    session$sendCustomMessage("set-lang", list(lang = lang(), dir = if (lang() == "ar") "rtl" else "ltr"))
    session$onFlushed(function() ui_tick(isolate(ui_tick()) + 1), once = TRUE)
  })

  output$brand_sub <- renderText(tt("brand_sub"))
  output$sidebar_ui <- renderUI({
    t <- function(k, ...) tr(k, lang(), ...)
    sidebar_filters(t, lang(), input)
  })
  output$main_ui <- renderUI({
    t <- function(k, ...) tr(k, lang(), ...)
    navset_hidden(
      id = "pages", selected = isolate(input$page) %||% "overview",
      nav_panel_hidden("overview", page_overview(t)),
      nav_panel_hidden("map", page_map(t)),
      nav_panel_hidden("transport", page_transport(t)),
      nav_panel_hidden("access", page_access(t)),
      nav_panel_hidden("routes", page_routes(t)),
      nav_panel_hidden("insights", page_insights(t)),
      nav_panel_hidden("regression", page_regression(t)),
      nav_panel_hidden("data", page_data(t))
    )
  })
  observeEvent(input$page, nav_select("pages", input$page))

  # Leaflet maps render only when their page is first shown, and are re-created
  # when the language changes. Each map reports a unique "ready" timestamp on
  # render (see base_map()); proxy observers wait for it.
  # The map outputs depend on ui_tick(), not lang(): after a UI rebuild Shiny
  # first replays the cached map value before marking the new element as a
  # bound output, and leaflet then cannot be reached by leafletProxy(). A
  # fresh render sent after the rebuild reaches the browser fixes that.
  MAP_IDS <- c("map_att", "tr_map", "ac_map", "rt_map", "in3_map", "rg_map", "ds_map")
  map_ready <- reactiveValues()
  for (map_id in MAP_IDS) local({
    id <- map_id
    observeEvent(input[[paste0(id, "_ready")]], map_ready[[id]] <- input[[paste0(id, "_ready")]])
  })

  dt_tbl <- function(df, colnames, ..., options = list()) {
    datatable(df, colnames = colnames, rownames = FALSE, ...,
              options = modifyList(c(dt_language(lang()), list(pageLength = 10, scrollX = TRUE, dom = "ftip")), options))
  }

  # ======================================================== Overview
  stats_row <- reactive({
    req(HAS_STATS, input$year)
    STATS[STATS$year == as.numeric(input$year), ][1, ]
  })
  ov_att <- reactive({ if (HAS_ATT) ATT[ATT$category %in% input$ov_cats, ] else NULL })

  # All NSO KPIs/tiles read the same row (the selected year), so periods are never mixed.
  stat_text <- function(col, f) renderText({ if (!HAS_STATS) tt("not_available") else f(stats_row()[[col]]) })
  output$kpi_visitors  <- stat_text("total_visitors_persons", fmt_int)
  output$kpi_guests    <- stat_text("accommodation_guests_persons", fmt_int)
  output$kpi_receipts  <- stat_text("visitor_receipts_million_baht", function(x) paste0("฿", scales::comma(x, accuracy = 0.01), " M"))
  output$kpi_occupancy <- stat_text("occupancy_rate_percent", function(x) sprintf("%.2f%%", x))
  output$kpi_attractions <- renderText({ if (!HAS_ATT) tt("not_available") else fmt_int(nrow(ov_att())) })
  sel_year_lab <- reactive(year_status(lang())[STATS$year == stats_row()$year])
  output$ov_year_label <- renderText(tt("persons_year", sel_year_lab()))
  output$ov_note <- renderText(tt("note_overview", sel_year_lab(), YEAR_SPAN,
                                  if (HAS_STATS) stats_row()$source_title else ""))

  # Trend charts: every NSO year in the CSV; the selected year is emphasised.
  trend_hover <- function(lab, txt) paste0("<b>", year_status(lang()), "</b><br>", lab, ": ", txt)
  trend_x <- function() { x <- year_label(lang(), sep = "<br>"); factor(x, levels = x) }
  trend_sel <- reactive(STATS$year == as.numeric(input$year))

  output$ov_trend_visits <- renderPlotly({
    req(HAS_STATS); s <- STATS; sel <- trend_sel()
    v <- s$total_visitors_persons; g <- s$accommodation_guests_persons
    plot_ly(x = trend_x()) |>
      add_trace(y = v, type = "scatter", mode = "lines+markers+text", name = tt("total_visitors"),
                line = list(color = COL$navy, width = 2.5), marker = list(color = COL$navy, size = ifelse(sel, 13, 7)),
                text = vapply(v, fmt_big, ""), textposition = "top center", textfont = list(color = COL$ink_2, size = 11),
                hovertext = trend_hover(tt("total_visitors"), paste(fmt_int(v), tt("persons_lc"))), hoverinfo = "text") |>
      add_trace(y = g, type = "scatter", mode = "lines+markers+text", name = tt("acc_guests"),
                line = list(color = COL$teal, width = 2.5), marker = list(color = COL$teal, size = ifelse(sel, 13, 7)),
                text = vapply(g, fmt_big, ""), textposition = "bottom center", textfont = list(color = COL$ink_2, size = 11),
                hovertext = trend_hover(tt("acc_guests"), paste(fmt_int(g), tt("persons_lc"))), hoverinfo = "text") |>
      style_plotly(ytitle = tt("persons")) |>
      layout(showlegend = TRUE, legend = list(orientation = "h", x = 0, y = 1, yanchor = "bottom"),
             xaxis = list(tickangle = 0), yaxis = list(range = c(0, max(v) * 1.2)), margin = list(t = 40))
  })

  output$ov_trend_receipts <- renderPlotly({
    req(HAS_STATS); r <- STATS$visitor_receipts_million_baht
    plot_ly(x = trend_x(), y = r, type = "bar", marker = list(color = COL$teal, opacity = ifelse(trend_sel(), 1, 0.45)),
            text = scales::comma(r, accuracy = 1), textposition = "outside", cliponaxis = FALSE,
            textfont = list(color = COL$ink_2, size = 11),
            hovertext = trend_hover(tt("ind_receipts"), paste0("฿", scales::comma(r, accuracy = 0.01), " M")), hoverinfo = "text") |>
      style_plotly(ytitle = tt("million_baht")) |>
      layout(xaxis = list(tickangle = 0), yaxis = list(range = c(0, max(r) * 1.2), tickformat = ",d"))
  })

  output$ov_trend_occupancy <- renderPlotly({
    req(HAS_STATS); o <- STATS$occupancy_rate_percent
    plot_ly(x = trend_x(), y = o, type = "scatter", mode = "lines+markers+text",
            line = list(color = COL$navy_2, width = 2.5), marker = list(color = COL$navy_2, size = ifelse(trend_sel(), 13, 7)),
            text = sprintf("%.2f%%", o), textposition = ifelse(seq_along(o) == 1, "bottom right", "top center"), textfont = list(color = COL$ink_2, size = 11),
            hovertext = trend_hover(tt("ind_occupancy"), sprintf("%.2f%%", o)), hoverinfo = "text") |>
      style_plotly(ytitle = tt("pct_rooms")) |>
      layout(xaxis = list(tickangle = 0), yaxis = list(range = c(0, 100), ticksuffix = "%"))
  })

  output$ov_visits <- renderPlotly({
    req(HAS_STATS); s <- stats_row()
    labs <- c(tt("total_visitors"), tt("acc_guests"))
    vals <- c(s$total_visitors_persons, s$accommodation_guests_persons)
    plot_hbar(labs, vals, colors = c(COL$navy, COL$teal), xtitle = tt("persons"),
              hover = paste0("<b>", labs, "</b><br>", fmt_int(vals), " ", tt("persons_lc")),
              value_fmt = function(v) vapply(v, fmt_big, ""))
  })

  output$ov_indicators <- renderUI({
    if (!HAS_STATS) return(no_data_ui(tt("no_data")))
    s <- stats_row()
    per_visitor <- s$visitor_receipts_million_baht * 1e6 / s$total_visitors_persons
    occ <- s$occupancy_rate_percent
    tags$div(class = "indicator-stack",
      tags$div(class = "stat-tile",
        tags$div(class = "stat-label", tt("ind_receipts")),
        tags$div(class = "stat-value", paste0("฿", scales::comma(s$visitor_receipts_million_baht, accuracy = 0.01), " M")),
        tags$div(class = "stat-caption", tt("ind_receipts_cap"))),
      tags$div(class = "stat-tile",
        tags$div(class = "stat-label", tt("ind_per_visitor")),
        tags$div(class = "stat-value", paste0("฿", scales::comma(per_visitor, accuracy = 1))),
        tags$div(class = "stat-caption", tt("ind_per_visitor_cap"))),
      tags$div(class = "stat-tile",
        tags$div(class = "stat-label", tt("ind_occupancy")),
        tags$div(class = "meter", tags$div(class = "meter-fill", style = sprintf("width:%.2f%%", occ))),
        tags$div(class = "stat-caption", tt("ind_occupancy_cap", sprintf("%.2f", occ))))
    )
  })

  output$ov_category <- renderPlotly({
    a <- ov_att(); validate(need(!is.null(a) && nrow(a) > 0, tt("no_att_sel")))
    n <- table(a$category)
    plot_hbar(lab_cat(names(n), lang()), as.numeric(n), colors = unname(CATEGORY_COLORS[names(n)]), xtitle = tt("attractions"))
  })

  output$ov_types <- renderPlotly({
    a <- ov_att(); validate(need(!is.null(a) && nrow(a) > 0, tt("no_att_sel")))
    n <- sort(table(a$type), decreasing = TRUE)[1:min(10, length(unique(a$type)))]
    type_cat <- a$category[match(names(n), a$type)]
    plot_hbar(lab_type(names(n), lang()), as.numeric(n), colors = unname(CATEGORY_COLORS[type_cat]), xtitle = tt("attractions"),
              hover = paste0("<b>", lab_type(names(n), lang()), "</b><br>", lab_cat(type_cat, lang()), "<br>",
                             as.numeric(n), " ", tt("attractions_lc")))
  })

  # ======================================================== Destination map
  observe({
    req(HAS_ATT); ui_tick()
    types <- sort(unique(ATT$type[ATT$category %in% input$map_cats]))
    updateSelectizeInput(session, "map_types", choices = setNames(types, lab_type(types, lang())),
                         selected = intersect(isolate(input$map_types), types))
  })

  map_att <- reactive({
    req(HAS_ATT)
    a <- ATT[ATT$category %in% input$map_cats, ]
    if (length(input$map_types)) a <- a[a$type %in% input$map_types, ]
    q <- trimws(input$map_search %||% "")
    if (nzchar(q)) {
      hit <- grepl(q, a$name_th, fixed = TRUE) | grepl(tolower(q), tolower(coalesce_chr(a$name_en)), fixed = TRUE)
      a <- a[hit, ]
    }
    loc_att(a)
  })

  output$map_n <- renderText(fmt_int(nrow(map_att())))
  output$map_types_n <- renderText(fmt_int(length(unique(map_att()$type))))
  output$map_districts <- renderText(fmt_int(length(unique(map_att()$district_th))))
  output$map_excluded <- renderText({
    ex <- attr(ATT, "excluded")
    if (is.null(ex)) "" else tt("note_map_excluded", nrow(ex), attr(ATT, "n_raw_bkk"))
  })

  output$map_att <- renderLeaflet({ ui_tick(); base_map() })
  observe({
    req(map_ready$map_att)
    a <- map_att()
    m <- leafletProxy("map_att") |> clearMarkers() |> removeControl("legend")
    if (nrow(a) == 0) return()
    m <- add_attraction_markers(m, a, lang())
    if (nzchar(trimws(input$map_search %||% "")) && nrow(a) <= 20) {
      m |> fitBounds(min(a$lon) - 0.005, min(a$lat) - 0.005, max(a$lon) + 0.005, max(a$lat) + 0.005)
    }
  })

  output$map_table <- renderDT({
    a <- map_att()
    df <- data.frame(a$display_name, if (is_th()) a$name_en else a$name_th, lab_cat(a$category, lang()), lab_type(a$type, lang()),
                     a$district_th, round(a$lat, 5), round(a$lon, 5))
    dt_tbl(df, c(tt("col_name"), tt(if (is_th()) "col_en_name" else "col_thai_name"), tt("col_category"), tt("col_type"), tt("col_district"),
                 tt("col_lat"), tt("col_lon")), selection = "single")
  })

  observeEvent(input$map_table_rows_selected, {
    a <- map_att()[input$map_table_rows_selected, ]
    leafletProxy("map_att") |> setView(a$lon, a$lat, zoom = 16) |>
      clearPopups() |> addPopups(a$lon, a$lat, attraction_popup(a, lang()))
  })

  # ======================================================== Transport
  tr_routes_mode <- reactive({ req(HAS_GTFS); loc_routes(BKK_ROUTES[mode %in% input$tr_modes]) })

  observe({
    ui_tick()
    ops <- sort(unique(tr_routes_mode()$operator))
    updateSelectizeInput(session, "tr_ops", choices = ops, selected = intersect(isolate(input$tr_ops), ops))
  })

  tr_routes_op <- reactive({
    r <- tr_routes_mode()
    if (length(input$tr_ops)) r <- r[operator %in% input$tr_ops]
    r
  })

  observe({
    ui_tick()
    r <- tr_routes_op()
    updateSelectizeInput(session, "tr_route", choices = setNames(r$route_id, r$route_label), server = TRUE,
                         selected = intersect(isolate(input$tr_route), r$route_id))
  })

  tr_routes <- reactive({
    r <- tr_routes_op()
    if (length(input$tr_route)) r <- r[route_id %in% input$tr_route]
    r
  })

  tr_stops <- reactive({
    ids <- GTFS$route_stops[route_id %in% tr_routes()$route_id, unique(stop_id)]
    loc_stops(BKK_STOPS[stop_id %in% ids])
  })

  observe({
    req(HAS_GTFS); ui_tick()
    s <- tr_stops()
    updateSelectizeInput(session, "tr_stop", server = TRUE, selected = character(0),
                         choices = if (nrow(s) == 0) character(0) else
                           setNames(s$stop_id, paste0(s$stop_name_en, " – ", s$stop_name_th, " [", s$stop_id, "]")))
  })

  output$tr_ops_n  <- renderText(fmt_int(uniqueN(tr_routes()$operator)))
  output$tr_routes <- renderText(fmt_int(nrow(tr_routes())))
  output$tr_stops  <- renderText(fmt_int(nrow(tr_stops())))
  output$tr_lines  <- renderText({ if (is.null(LINES)) tt("not_available") else fmt_int(sum(LINES$route_id %in% tr_routes()$route_id)) })
  output$tr_feed <- renderText({
    if (is.null(FEED)) return(tt("feed_na"))
    d <- function(x) format(as.Date(x, "%Y%m%d"), "%Y-%m-%d")
    tt("feed_text", split_bilingual(FEED$feed_publisher_name)$th[1], FEED$feed_publisher_url[1],
       d(FEED$feed_start_date[1]), d(FEED$feed_end_date[1]), FEED$feed_version[1])
  })

  output$tr_map <- renderLeaflet({ ui_tick(); base_map() })
  observe({
    req(map_ready$tr_map)
    r <- tr_routes(); s <- tr_stops(); L <- lang()
    m <- leafletProxy("tr_map") |> clearShapes() |> clearMarkers()
    if (!is.null(LINES) && nrow(r) > 0) {
      ln <- merge(LINES[LINES$route_id %in% r$route_id, ],
                  as.data.frame(r[, .(route_id, route_label, operator, mode, route_color)]), by = "route_id")
      if (nrow(ln) > 0) m <- m |> addPolylines(
        data = ln, color = ~route_color, weight = ifelse(nrow(ln) > 200, 2, 3.5), opacity = 0.8,
        label = ~route_label,
        popup = popup_html(ln$route_label, NULL,
                           list(c(tr("col_operator", L), ln$operator), c(tr("col_mode", L), lab_mode(ln$mode, L)))))
    }
    if (nrow(s) > 0) m |> addCircleMarkers(
      data = s, lng = ~lon, lat = ~lat, radius = if (nrow(s) > 2000) 2 else 3.5,
      weight = if (nrow(s) > 2000) 0.6 else 1, color = COL$navy, fillColor = "#ffffff",
      fillOpacity = 1, label = ~stop_name_en, layerId = ~paste0("stop_", stop_id),
      popup = popup_html(s$stop_name_en, s$stop_name_th,
                         list(c(tr("col_modes", L), lab_modes_list(s$modes, L)), c(tr("col_routes", L), s$n_routes),
                              c(tr("col_operators", L), substr(s$operators, 1, 300)))))
  })

  observeEvent(input$tr_stop, {
    req(nzchar(input$tr_stop))
    s <- loc_stops(BKK_STOPS[stop_id == input$tr_stop])
    req(nrow(s) == 1)
    leafletProxy("tr_map") |> setView(s$lon, s$lat, zoom = 16) |> clearPopups() |>
      addPopups(s$lon, s$lat, popup_html(s$stop_name_en, s$stop_name_th,
                                         list(c(tr("col_modes", lang()), lab_modes_list(s$modes, lang())))))
  })

  route_cols <- function(L) c(tr("col_route", L), tr("col_name", L), tr("col_operator", L), tr("col_mode", L))
  output$tr_table <- renderDT({
    r <- tr_routes(); L <- lang()
    df <- data.frame(r$route_short_name, r$route_long_en, r$operator, lab_mode(r$mode, L), r$n_stops, r$n_stops_bkk,
                     lab_days(r$service_days, L), r$service_hours, r$headway_min_median)
    dt_tbl(df, c(route_cols(L), tr("col_stops_total", L), tr("col_stops_bkk", L), tr("col_days", L),
                 tr("col_hours", L), tr("col_headway", L)))
  })

  # ======================================================== Accessibility
  radius <- reactive(as.numeric(input$radius %||% 500))
  mode_group <- reactive(if (isTRUE(input$mode_group %in% names(MODE_GROUPS))) input$mode_group else names(MODE_GROUPS)[1])

  acc <- reactive({
    req(HAS_ACC)
    a <- ATT[ATT$category %in% input$ac_cats, ]
    attr(a, "nearest") <- attr(ATT, "nearest")
    x <- loc_att(accessibility_table(a, PAIRS, GTFS$stops, radius(), mode_group()))
    if (is_th() && nrow(x)) x$stop_name <- GTFS$stops$stop_name_th[match(x$stop_id, GTFS$stops$stop_id)]
    x
  })

  output$ac_n <- renderText(fmt_int(nrow(acc())))
  output$ac_within <- renderText(fmt_int(sum(acc()$dist_m <= radius(), na.rm = TRUE)))
  output$ac_radius_lbl <- renderText(tt("cap_nearest_within", radius()))
  output$ac_pct <- renderText({ x <- acc(); if (nrow(x) == 0) "–" else fmt_pct(mean(x$dist_m <= radius(), na.rm = TRUE)) })
  output$ac_median <- renderText(fmt_m(median(acc()$dist_m, na.rm = TRUE)))

  output$ac_map <- renderLeaflet({ ui_tick(); base_map() })
  observe({
    req(map_ready$ac_map)
    x <- acc(); r <- radius(); L <- lang()
    m <- leafletProxy("ac_map") |> clearMarkers() |> clearShapes() |> removeControl("legend")
    if (nrow(x) == 0) return()
    inside <- x$dist_m <= r
    m |>
      addCircleMarkers(
        data = x, lng = ~lon, lat = ~lat, radius = 6, weight = 1.5, color = "#ffffff",
        fillColor = ifelse(inside, COL$good, COL$critical), fillOpacity = 0.9, label = ~display_name,
        popup = paste0(attraction_popup(x, L),
                       popup_table(list(c(tr("col_nearest_stop", L), x$stop_name),
                                        c(tr("col_distance", L), paste(fmt_m(x$dist_m), tr("straight_line", L))),
                                        c(tr("col_stops_within_r", L, r), x$stops_within))))) |>
      addLegend("bottomright", colors = c(COL$good, COL$critical),
                labels = c(tr("leg_within", L, r), tr("leg_beyond", L, r)),
                title = lab_group(mode_group(), L), opacity = 1, layerId = "legend")
  })

  output$ac_hist <- renderPlotly({
    x <- acc(); validate(need(nrow(x) > 0, tt("no_att_sel")))
    plot_distance_hist(x$dist_m, radius(), labels = list(
      within = tt("leg_within_short", radius()), beyond = tt("leg_beyond_short", radius()),
      x = tt("ax_dist"), y = tt("attractions"), radius = tt("radius_lbl", radius()), unit = tt("attractions_lc")))
  })

  output$ac_cat <- renderPlotly({
    x <- acc(); validate(need(nrow(x) > 0, tt("no_att_sel")))
    r <- radius()
    s <- aggregate(list(share = x$dist_m <= r), list(category = x$category), mean)
    n <- aggregate(list(n = x$att_id), list(category = x$category), length)
    s <- merge(s, n)
    plot_hbar(lab_cat(s$category, lang()), s$share, colors = unname(CATEGORY_COLORS[s$category]),
              hover = paste0("<b>", lab_cat(s$category, lang()), "</b><br>", tt("share_of_n", fmt_pct(s$share), s$n)),
              value_fmt = fmt_pct) |>
      layout(xaxis = list(range = c(0, 1.2), tickformat = ".0%"))
  })

  access_dt <- function(x) {
    L <- lang()
    df <- data.frame(x$display_name, lab_cat(x$category, L), x$stop_name, x$dist_m, x$stops_within)
    dt_tbl(df, c(tr("col_attraction", L), tr("col_category", L), tr("col_nearest_stop", L),
                 tr("col_distance_m", L), tr("col_stops_within", L)), options = list(dom = "tp"))
  }
  output$ac_best  <- renderDT({ x <- acc(); access_dt(head(x[order(-x$stops_within, x$dist_m), ], 10)) })
  output$ac_worst <- renderDT({ x <- acc(); access_dt(head(x[order(-x$dist_m), ], 10)) })

  # ======================================================== Route analysis
  rt_all <- reactive({
    req(HAS_ACC)
    rc <- route_coverage(GTFS, PAIRS, radius(), ATT$att_id[ATT$category %in% input$ac_cats])
    loc_routes(rc[route_type %in% MODE_GROUPS[[mode_group()]]])
  })

  observe({
    ui_tick()
    ops <- sort(unique(rt_all()$operator))
    updateSelectizeInput(session, "rt_ops", choices = ops, selected = intersect(isolate(input$rt_ops), ops))
  })

  rt <- reactive({
    r <- rt_all()
    if (length(input$rt_ops)) r <- r[operator %in% input$rt_ops]
    r
  })

  observe({
    ui_tick()
    r <- rt()
    sel <- isolate(input$rt_route)
    ch <- if (nrow(r) == 0) character(0) else setNames(r$route_id, paste0(r$route_label, " (", r$attractions_covered, ")"))
    updateSelectizeInput(session, "rt_route", choices = ch,
                         server = TRUE, selected = if (!is.null(sel) && sel %in% r$route_id) sel else r$route_id[1])
  })

  output$rt_n <- renderText(fmt_int(nrow(rt())))
  output$rt_cover <- renderText(fmt_int(sum(rt()$attractions_covered > 0)))
  output$rt_radius_lbl <- renderText(tt("cap_within_of_stop", radius()))

  output$rt_bar <- renderPlotly({
    r <- head(rt(), 15)
    validate(need(nrow(r) > 0, tt("no_routes_sel")))
    plot_hbar(paste0(r$route_short_name, " [", r$route_id, "]"), r$attractions_covered, colors = r$route_color,
              hover = paste0("<b>", r$route_label, "</b><br>", r$operator, "<br>",
                             tt("hover_route", r$attractions_covered, r$n_stops)),
              xtitle = tt("ax_route_att"))
  })

  rt_sel <- reactive({
    req(input$rt_route)
    rt_all()[route_id == input$rt_route]
  })

  rt_sel_att <- reactive({
    r <- rt_sel(); req(nrow(r) == 1)
    stops <- GTFS$route_stops[route_id == r$route_id, stop_id]
    ids <- PAIRS[stop_id %in% stops & dist_m <= radius(), unique(att_id)]
    loc_att(ATT[ATT$att_id %in% ids & ATT$category %in% input$ac_cats, ])
  })

  output$rt_sel_att <- renderText(fmt_int(nrow(rt_sel_att())))

  output$rt_map <- renderLeaflet({ ui_tick(); base_map() })
  observe({
    req(map_ready$rt_map)
    r <- rt_sel(); req(nrow(r) == 1)
    s <- loc_stops(GTFS$stops[stop_id %in% GTFS$route_stops[route_id == r$route_id, stop_id] & in_bkk == TRUE])
    a <- rt_sel_att()
    m <- leafletProxy("rt_map") |> clearShapes() |> clearMarkers() |> removeControl("legend")
    ln <- if (!is.null(LINES)) LINES[LINES$route_id == r$route_id, ] else NULL
    if (!is.null(ln) && nrow(ln) > 0) m <- m |> addPolylines(data = ln, color = r$route_color, weight = 4, opacity = 0.9)
    if (nrow(s) > 0) m <- m |> addCircleMarkers(data = s, lng = ~lon, lat = ~lat, radius = 4, weight = 1.5,
                                                color = COL$navy, fillColor = "#ffffff", fillOpacity = 1,
                                                label = ~stop_name_en)
    if (nrow(a) > 0) m <- add_attraction_markers(m, a, lang())
    pts <- rbind(if (nrow(s)) data.frame(lon = s$lon, lat = s$lat), if (nrow(a)) data.frame(lon = a$lon, lat = a$lat))
    if (!is.null(pts) && nrow(pts) > 0)
      m |> fitBounds(min(pts$lon), min(pts$lat), max(pts$lon), max(pts$lat))
  })

  output$rt_info <- renderUI({
    r <- rt_sel(); req(nrow(r) == 1); L <- lang()
    item <- function(k, v) tags$div(class = "route-info-item", tags$span(k), tags$b(ifelse(is.na(v), tr("not_available", L), v)))
    tags$div(class = "route-info",
      tags$div(class = "route-info-title", r$route_label),
      item(tr("col_operator", L), r$operator), item(tr("col_mode", L), lab_mode(r$mode, L)),
      item(tr("col_stops_total_bkk", L), paste(r$n_stops, "/", r$n_stops_bkk)),
      item(tr("col_trips", L), r$n_trips), item(tr("col_days", L), lab_days(r$service_days, L)),
      item(tr("col_hours", L), r$service_hours),
      item(tr("col_headway_short", L), if (is.na(r$headway_min_median)) NA else paste(r$headway_min_median, tr("min", L))))
  })

  output$rt_table <- renderDT({
    r <- rt(); L <- lang()
    df <- data.frame(r$route_short_name, r$route_long_en, r$operator, lab_mode(r$mode, L), r$n_stops_bkk,
                     r$attractions_covered, r$n_trips, lab_days(r$service_days, L), r$service_hours, r$headway_min_median)
    dt_tbl(df, c(route_cols(L), tr("col_stops_bkk", L), tr("col_att_near", L), tr("col_trips", L),
                 tr("col_days", L), tr("col_hours", L), tr("col_headway", L)))
  })

  # ======================================================== Business insights
  ins_lastmile <- reactive({ req(HAS_ACC); last_mile_districts(acc(), radius()) })
  ins_tours <- reactive({
    req(HAS_ACC)
    tour_routes(rt_all(), GTFS, PAIRS, ATT[ATT$category %in% input$ac_cats, ], radius())
  })

  output$in_beyond <- renderText(fmt_int(sum(acc()$dist_m > radius(), na.rm = TRUE)))
  output$in_beyond_cap <- renderText(tt("cap_ins_beyond", radius()))
  output$in_districts <- renderText(fmt_int(NROW(ins_lastmile())))
  output$in_top_route <- renderText({ r <- ins_tours(); if (NROW(r) == 0) "–" else fmt_int(r$attractions_covered[1]) })
  output$in_top_route_cap <- renderText({ r <- ins_tours(); if (NROW(r) == 0) "" else tt("cap_ins_top_route", r$route_short_name[1]) })
  output$in_gaps <- renderText({ if (is.null(GAPS)) "–" else fmt_int(attr(GAPS, "n_total")) })

  callout <- function(title_key, items) {
    tags$div(class = "insight-callout",
             tags$div(class = "insight-badge", bsicons::bs_icon("lightbulb"), tt("potential")),
             tags$h4(tt(title_key)), tags$ul(lapply(items, function(x) tags$li(HTML(x)))))
  }
  esc <- function(x) htmltools::htmlEscape(x)

  output$in1_callout <- renderUI({
    d <- ins_lastmile(); x <- acc(); r <- radius()
    n_beyond <- sum(x$dist_m > r, na.rm = TRUE)
    if (NROW(d) == 0) return(callout("ins1_head", list(tt("ins1_none", r, lab_group(mode_group(), lang())))))
    far <- head(x[order(-x$dist_m), ], 1)
    callout("ins1_head", list(
      tt("ins1_a", n_beyond, nrow(x), fmt_pct(n_beyond / nrow(x)), r, esc(lab_group(mode_group(), lang()))),
      tt("ins1_b", esc(d$district_th[1]), d$n_beyond[1], d$n_att[1], fmt_m(d$median_dist_m[1])),
      tt("ins1_c", esc(far$display_name), esc(far$district_th), fmt_m(far$dist_m)),
      tt("ins1_d")))
  })

  output$in1_bar <- renderPlotly({
    d <- head(ins_lastmile(), 10)
    validate(need(NROW(d) > 0, tt("ins1_none", radius(), lab_group(mode_group(), lang()))))
    plot_hbar(d$district_th, d$n_beyond, colors = COL$critical, xtitle = tt("ax_beyond", radius()),
              hover = paste0("<b>", d$district_th, "</b><br>", tt("hover_beyond", d$n_beyond, d$n_att, fmt_pct(d$share_beyond))))
  })

  output$in1_table <- renderDT({
    x <- acc(); r <- radius(); L <- lang()
    x <- head(x[x$dist_m > r, ][order(-x$dist_m[x$dist_m > r]), ], 15)
    df <- data.frame(x$display_name, x$district_th, lab_cat(x$category, L), x$stop_name, x$dist_m)
    dt_tbl(df, c(tr("col_attraction", L), tr("col_district", L), tr("col_category", L), tr("col_nearest_stop", L),
                 tr("col_distance_m", L)), options = list(dom = "tp", pageLength = 8))
  })

  output$in2_callout <- renderUI({
    r <- ins_tours()
    if (NROW(r) == 0) return(callout("ins2_head", list(tt("no_routes_sel"))))
    top <- r[1]
    items <- list(
      tt("ins2_a", esc(top$route_short_name), esc(top$route_long_en), esc(top$operator), top$attractions_covered, radius(),
         top$n_hist, top$n_rec),
      if (!is.na(top$service_hours)) tt("ins2_b", esc(lab_days(top$service_days, lang())), top$service_hours,
                                        if (is.na(top$headway_min_median)) "–" else top$headway_min_median),
      tt("ins2_c", nrow(r), fmt_int(min(r$attractions_covered))),
      tt("ins2_d"))
    callout("ins2_head", Filter(Negate(is.null), items))
  })

  output$in2_bar <- renderPlotly({
    r <- ins_tours(); validate(need(NROW(r) > 0, tt("no_routes_sel")))
    r <- r[order(attractions_covered)]
    lbl <- factor(paste0(r$route_short_name, " – ", substr(r$route_long_en, 1, 28)), levels = unique(paste0(r$route_short_name, " – ", substr(r$route_long_en, 1, 28))))
    p <- plot_ly()
    for (k in list(list("n_hist", "Historical & Cultural"), list("n_rec", "Recreation & Special Interest"), list("n_nat", "Natural"))) {
      p <- add_bars(p, x = r[[k[[1]]]], y = lbl, orientation = "h", name = lab_cat(k[[2]], lang()),
                    marker = list(color = CATEGORY_COLORS[[k[[2]]]], line = list(color = "#ffffff", width = 1)),
                    hovertemplate = paste0("%{x} ", tt("attractions_lc"), "<extra>", lab_cat(k[[2]], lang()), "</extra>"))
    }
    p |> style_plotly(xtitle = tt("ax_route_att")) |>
      layout(barmode = "stack", showlegend = TRUE, yaxis = list(title = NULL, automargin = TRUE),
             legend = list(orientation = "h", y = -0.18))
  })

  output$in2_table <- renderDT({
    r <- ins_tours(); req(NROW(r) > 0); L <- lang()
    df <- data.frame(r$route_short_name, r$route_long_en, r$operator, lab_mode(r$mode, L), r$attractions_covered,
                     r$service_hours, r$headway_min_median)
    dt_tbl(df, c(tr("col_route", L), tr("col_name", L), tr("col_operator", L), tr("col_mode", L), tr("col_att_near", L),
                 tr("col_hours", L), tr("col_headway", L)), options = list(dom = "tp", pageLength = 10))
  })

  output$in3_callout <- renderUI({
    req(HAS_ATT)
    cats <- table(factor(ATT$category, levels = CATEGORIES))
    rare <- rare_types(ATT, 10)
    items <- list(
      tt("ins3_a", cats[["Natural"]], nrow(ATT), fmt_pct(cats[["Natural"]] / nrow(ATT))),
      tt("ins3_b", sum(rare$N <= 3), esc(paste(head(lab_type(rare$type, lang()), 4), collapse = ", "))),
      if (!is.null(GAPS) && nrow(GAPS) > 0)
        tt("ins3_c", attr(GAPS, "n_total"), esc(near_name(GAPS)[1]), GAPS$n_rail[1], GAPS$n_stops[1], sprintf("%.1f", GAPS$expected[1])),
      tt("ins3_d"))
    callout("ins3_head", Filter(Negate(is.null), items))
  })

  output$in3_bar <- renderPlotly({
    req(HAS_ATT)
    r <- rare_types(ATT, 12)
    plot_hbar(lab_type(r$type, lang()), r$N, colors = unname(CATEGORY_COLORS[r$category]), xtitle = tt("attractions"),
              hover = paste0("<b>", lab_type(r$type, lang()), "</b><br>", lab_cat(r$category, lang()), "<br>",
                             r$N, " ", tt("attractions_lc")))
  })

  output$in3_map <- renderLeaflet({ ui_tick(); base_map() })
  observe({
    req(map_ready$in3_map, HAS_GRID, !is.null(GAPS)); L <- lang()
    g <- GRID[GRID$cell_id %in% GAPS$cell_id, ]
    g <- merge(g, as.data.frame(GAPS[, .(cell_id, expected)]), by = "cell_id")
    leafletProxy("in3_map") |> clearShapes() |> clearMarkers() |>
      addPolygons(data = g, color = "#6d28d9", weight = 2, fillColor = "#a78bfa", fillOpacity = 0.55,
                  label = near_name(g),
                  popup = popup_html(paste(tr("near", L), near_name(g)), NULL,
                                     list(c(tr("var_n_rail", L), g$n_rail), c(tr("var_n_stops", L), g$n_stops),
                                          c(tr("var_n_routes", L), g$n_routes), c(tr("col_expected", L), sprintf("%.1f", g$expected))))) |>
      addCircleMarkers(data = loc_att(ATT), lng = ~lon, lat = ~lat, radius = 2.5, stroke = FALSE,
                       fillColor = COL$navy, fillOpacity = 0.35, label = ~display_name)
  })

  output$in3_table <- renderDT({
    req(!is.null(GAPS)); L <- lang()
    df <- data.frame(paste(tr("near", L), near_name(GAPS)), GAPS$n_rail, GAPS$n_stops, GAPS$n_routes,
                     GAPS$dist_center_km, round(GAPS$expected, 2))
    dt_tbl(df, c(tr("col_location", L), tr("var_n_rail", L), tr("var_n_stops", L), tr("var_n_routes", L),
                 tr("var_dist_center_km", L), tr("col_expected", L)), options = list(dom = "tp"))
  })

  # ======================================================== Regression
  reg_fits <- reactive({
    req(HAS_GRID, input$reg_y %in% REG_Y)
    xs <- intersect(input$reg_x, REG_X)
    validate(need(length(xs) >= 1, tt("reg_need_x")))
    fit_count_models(GRID_DF, input$reg_y, xs)
  })
  reg_model_name <- reactive(if (identical(input$reg_model, "poisson")) "poisson" else "negbin")
  reg_model <- reactive({ f <- reg_fits(); if (reg_model_name() == "poisson") f$pois else f$nb })
  reg_stats <- reactive(fit_stats(reg_fits()))
  var_lab <- function(v) ifelse(v == "(Intercept)", tt("intercept"), lab_var(v, lang()))

  output$rg_cells <- renderText({ req(HAS_GRID); fmt_int(nrow(GRID_DF)) })
  output$rg_cells_cap <- renderText({ req(HAS_GRID); tt("cap_reg_cells", fmt_int(attr(GRID, "area_km2"))) })
  output$rg_nonzero <- renderText({ req(HAS_GRID, input$reg_y %in% REG_Y); fmt_int(sum(GRID_DF[[input$reg_y]] > 0)) })
  output$rg_best <- renderText({
    tab <- reg_stats()$table
    if (all(is.na(tab[, "aic"]))) return("–")
    tt(if (which.min(tab[, "aic"]) == 2) "model_nb" else "model_pois")
  })
  output$rg_r2 <- renderText({ v <- reg_stats()$table[if (reg_model_name() == "poisson") 1 else 2, "pseudo_r2"]; if (is.na(v)) "–" else sprintf("%.3f", v) })
  output$rg_r2_cap <- renderText(tt("cap_reg_r2", tt(if (reg_model_name() == "poisson") "model_pois" else "model_nb")))

  output$rg_warning <- renderUI({
    f <- reg_fits(); m <- reg_model(); msgs <- list()
    if (is.null(m)) msgs <- c(msgs, tt("reg_failed", paste(f$error, collapse = "; ")))
    al <- if (!is.null(m)) names(which(is.na(stats::coef(m)))) else character(0)
    if (length(al)) msgs <- c(msgs, tt("reg_aliased", paste(var_lab(al), collapse = ", ")))
    v <- vif_table(GRID_DF, f$xs)
    if (any(is.finite(v$vif) & v$vif > 10)) msgs <- c(msgs, tt("reg_vif_high", paste(var_lab(v$term[v$vif > 10]), collapse = ", ")))
    if (length(msgs) == 0) return(NULL)
    tags$div(class = "warn-note", bsicons::bs_icon("exclamation-triangle"), tags$div(lapply(msgs, tags$div)))
  })

  output$rg_spec <- renderUI({
    f <- reg_fits()
    tags$div(class = "reg-spec",
      tags$div(tags$span(class = "spec-k", tt("spec_y")), tags$b(lab_var(f$y, lang()))),
      tags$div(tags$span(class = "spec-k", tt("spec_x")), tags$b(paste(lab_var(f$xs, lang()), collapse = " + "))),
      tags$div(tags$span(class = "spec-k", tt("spec_formula")),
               tags$code(paste0("log(E[", f$y, "]) = β₀ + ", paste0("β", seq_along(f$xs), "·", f$xs, collapse = " + ")))),
      tags$div(tags$span(class = "spec-k", tt("spec_unit")), tags$b(tt("spec_unit_val", fmt_int(nrow(GRID_DF))))))
  })

  output$rg_coef_sub <- renderText(tt(if (reg_model_name() == "poisson") "model_pois" else "model_nb"))
  output$rg_coef <- renderDT({
    ct <- coef_table(reg_model()); validate(need(!is.null(ct), tt("reg_failed", "")))
    sig <- ifelse(ct$p < 0.001, "***", ifelse(ct$p < 0.01, "**", ifelse(ct$p < 0.05, "*", ifelse(ct$p < 0.1, ".", ""))))
    df <- data.frame(var_lab(ct$term), round(ct$estimate, 4), round(ct$se, 4), round(ct$z, 2),
                     fmt_p(ct$p), sig, round(ct$irr, 3),
                     paste0("[", sprintf("%.3f", ct$irr_lo), ", ", sprintf("%.3f", ct$irr_hi), "]"))
    dt_tbl(df, c(tr("col_variable", lang()), tr("col_estimate", lang()), "SE", "z", "p", "", "IRR", tr("col_ci95", lang())),
           options = list(dom = "t", ordering = FALSE, pageLength = 20))
  })

  output$rg_irr <- renderPlotly({
    ct <- coef_table(reg_model()); req(!is.null(ct))
    ct <- ct[ct$term != "(Intercept)", ]
    req(nrow(ct) > 0)
    lab <- var_lab(ct$term)
    col <- ifelse(ct$p < 0.05, ifelse(ct$irr > 1, COL$teal, COL$critical), COL$muted)
    plot_ly(x = ct$irr, y = factor(lab, levels = rev(lab)), type = "scatter", mode = "markers",
            marker = list(size = 11, color = col, line = list(color = "#ffffff", width = 1.5)),
            error_x = list(type = "data", symmetric = FALSE, array = ct$irr_hi - ct$irr, arrayminus = ct$irr - ct$irr_lo,
                           color = COL$ink_2, thickness = 1.5, width = 4),
            hovertext = paste0("<b>", lab, "</b><br>IRR ", sprintf("%.3f", ct$irr), "<br>95% CI [", sprintf("%.3f", ct$irr_lo),
                               ", ", sprintf("%.3f", ct$irr_hi), "]<br>p ", ifelse(ct$p < 0.001, "", "= "), fmt_p(ct$p)),
            hoverinfo = "text") |>
      style_plotly(xtitle = tt("ax_irr")) |>
      layout(xaxis = list(type = "log"), yaxis = list(title = NULL, automargin = TRUE),
             shapes = list(list(type = "line", x0 = 1, x1 = 1, y0 = 0, y1 = 1, yref = "paper",
                                line = list(color = COL$navy, dash = "dash", width = 1.5))))
  })

  output$rg_interp <- renderUI({
    ct <- coef_table(reg_model()); req(!is.null(ct)); L <- lang()
    p_txt <- function(p) if (p < 0.001) "< 0.001" else paste("=", sprintf("%.3f", p))
    st <- reg_stats(); ct <- ct[ct$term != "(Intercept)", ]
    items <- lapply(seq_len(nrow(ct)), function(i) {
      v <- ct$term[i]; pct <- (ct$irr[i] - 1) * 100
      unit <- tr(if (v == "dist_center_km") "unit_km" else "unit_one", L, lab_var(v, L))
      if (ct$p[i] < 0.05) {
        tr(if (pct >= 0) "interp_pos" else "interp_neg", L, unit, sprintf("%.1f", abs(pct)), p_txt(ct$p[i]))
      } else tr("interp_ns", L, lab_var(v, L), p_txt(ct$p[i]))
    })
    tab <- st$table
    best <- if (!any(is.na(tab[, "aic"]))) tr(if (tab[2, "aic"] < tab[1, "aic"]) "interp_best_nb" else "interp_best_pois", L,
                                             sprintf("%.1f", tab[1, "aic"]), sprintf("%.1f", tab[2, "aic"])) else NULL
    tags$div(class = "interp",
      tags$ul(lapply(items, function(x) tags$li(HTML(x)))),
      if (!is.null(best)) tags$p(HTML(best)),
      tags$p(class = "interp-caveat", tr("interp_caveat", L)))
  })

  output$rg_fit <- renderDT({
    tab <- reg_stats()$table; L <- lang()
    df <- data.frame(c(tr("model_pois", L), tr("model_nb", L)), tab[, "n"], round(tab[, "loglik"], 1), round(tab[, "aic"], 1),
                     round(tab[, "bic"], 1), round(tab[, "pseudo_r2"], 3), round(tab[, "deviance"], 1))
    dt_tbl(df, c(tr("col_model", L), "n", "log-likelihood", "AIC", "BIC", tr("col_pseudo_r2", L), tr("col_deviance", L)),
           options = list(dom = "t", ordering = FALSE))
  })

  output$rg_disp <- renderUI({
    st <- reg_stats(); L <- lang()
    row <- function(k, v) tags$div(class = "route-info-item", tags$span(k), tags$b(v))
    tags$div(class = "route-info",
      row(tr("disp_pearson", L), sprintf("%.2f", st$dispersion)),
      row(tr("disp_lr", L), sprintf("%.1f", st$lr)),
      row(tr("disp_lr_p", L), fmt_p(st$lr_p)),
      row("θ (theta)", if (is.na(st$theta)) "–" else sprintf("%.3f (SE %.3f)", st$theta, st$theta_se)),
      tags$p(class = "interp-caveat", style = "margin-top:.6rem",
             tr(if (isTRUE(st$dispersion > 1.2) && isTRUE(st$lr_p < 0.05)) "disp_yes" else "disp_no", L, sprintf("%.2f", st$dispersion))))
  })

  output$rg_resid <- renderPlotly({
    m <- reg_model(); req(!is.null(m))
    fv <- stats::fitted(m); pr <- stats::residuals(m, "pearson")
    plot_ly(x = fv, y = pr, type = "scatter", mode = "markers",
            marker = list(size = 6, color = COL$teal, opacity = 0.55, line = list(color = "#ffffff", width = 0.5)),
            hovertemplate = paste0(tt("ax_fitted"), ": %{x:.2f}<br>", tt("ax_pearson"), ": %{y:.2f}<extra></extra>")) |>
      style_plotly(xtitle = tt("ax_fitted"), ytitle = tt("ax_pearson")) |>
      layout(xaxis = list(type = "log"),
             shapes = list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = 0, y1 = 0,
                                line = list(color = COL$navy, dash = "dash", width = 1.5))))
  })

  output$rg_qq <- renderPlotly({
    m <- reg_model(); req(!is.null(m))
    r <- sort(rq_residuals(m, reg_model_name())); q <- stats::qnorm(stats::ppoints(length(r)))
    lim <- range(c(r, q))
    plot_ly(x = q, y = r, type = "scatter", mode = "markers",
            marker = list(size = 5, color = COL$teal, opacity = 0.6),
            hovertemplate = paste0(tt("ax_theoretical"), ": %{x:.2f}<br>", tt("ax_sample"), ": %{y:.2f}<extra></extra>")) |>
      style_plotly(xtitle = tt("ax_theoretical"), ytitle = tt("ax_sample")) |>
      layout(shapes = list(list(type = "line", x0 = lim[1], x1 = lim[2], y0 = lim[1], y1 = lim[2],
                                line = list(color = COL$critical, dash = "dash", width = 1.5))))
  })

  output$rg_vif <- renderPlotly({
    f <- reg_fits(); v <- vif_table(GRID_DF, f$xs)
    vv <- pmin(v$vif, 50)
    plot_hbar(var_lab(v$term), vv, colors = ifelse(v$vif > 10, COL$critical, ifelse(v$vif > 5, "#ea580c", COL$teal)),
              hover = paste0("<b>", var_lab(v$term), "</b><br>VIF ", ifelse(is.finite(v$vif), sprintf("%.2f", v$vif), "∞")),
              value_fmt = function(x) ifelse(x >= 50, "≥50", sprintf("%.2f", x)), xtitle = "VIF") |>
      layout(shapes = list(
        list(type = "line", x0 = 5, x1 = 5, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#ea580c", dash = "dot")),
        list(type = "line", x0 = 10, x1 = 10, y0 = 0, y1 = 1, yref = "paper", line = list(color = COL$critical, dash = "dot"))))
  })

  output$rg_map <- renderLeaflet({ ui_tick(); base_map() })
  observe({
    req(map_ready$rg_map); m <- reg_model(); req(!is.null(m)); L <- lang()
    g <- GRID; g$resid <- stats::residuals(m, "pearson"); g$fitted <- stats::fitted(m); g$obs <- GRID_DF[[reg_fits()$y]]
    bins <- c(-Inf, -2, -1, -0.5, 0.5, 1, 2, Inf)
    pal <- colorBin(c("#1c5cab", "#5598e7", "#b7d3f6", "#e5e7eb", "#f4b4b4", "#e66767", "#b42323"), bins = bins, domain = g$resid)
    leafletProxy("rg_map") |> clearShapes() |> removeControl("legend") |>
      addPolygons(data = g, stroke = TRUE, color = "#ffffff", weight = 0.4, fillColor = ~pal(resid), fillOpacity = 0.75,
                  label = ~sprintf("%s: %d | %s: %.2f", tr("col_observed", L), obs, tr("col_expected", L), fitted),
                  popup = popup_html(paste(tr("near", L), near_name(g)), NULL,
                                     list(c(tr("col_observed", L), g$obs), c(tr("col_expected", L), sprintf("%.2f", g$fitted)),
                                          c(tr("ax_pearson", L), sprintf("%.2f", g$resid))))) |>
      addLegend("bottomright", colors = c("#1c5cab", "#5598e7", "#b7d3f6", "#e5e7eb", "#f4b4b4", "#e66767", "#b42323"),
                labels = c("< -2", "-2 – -1", "-1 – -0.5", "-0.5 – 0.5", "0.5 – 1", "1 – 2", "> 2"),
                title = tr("leg_resid", L), opacity = 1, layerId = "legend")
  })

  # ======================================================== Data panel
  ds <- reactive({
    id <- if (isTRUE(input$data_set %in% names(DATA_CATALOG))) input$data_set else names(DATA_CATALOG)[1]
    e <- DATA_CATALOG[[id]]
    list(id = id, e = e, df = e$get())
  })
  ds_prof <- reactive(ds_profile(ds()$id, ds()$df))
  output$ds_rows <- renderText(fmt_int(ds_prof()$rows))
  output$ds_cols <- renderText(fmt_int(ds_prof()$cols))
  output$ds_na <- renderText(fmt_int(ds_prof()$na))
  output$ds_na_cap <- renderText({ p <- ds_prof(); tt("cap_ds_na", fmt_pct(p$na / max(1, p$rows * p$cols))) })
  output$ds_dup <- renderText(fmt_int(ds_prof()$dup))

  ds_period <- function(key, L) {
    gtfs_d <- function(x) format(as.Date(as.character(x), "%Y%m%d"))
    switch(key,
      stats = tr("period_stats", L, YEAR_SPAN, paste(year_label(L)[STATS_PRELIM], collapse = ", ")),
      att = tr("period_att", L, format(min(ATT$updated, na.rm = TRUE)), format(max(ATT$updated, na.rm = TRUE))),
      gtfs = if (is.null(FEED)) tr("feed_na", L) else
        tr("period_gtfs", L, gtfs_d(FEED$feed_start_date[1]), gtfs_d(FEED$feed_end_date[1]), FEED$feed_version[1]),
      derived = if (is.null(FEED)) "" else
        tr("period_derived", L, gtfs_d(FEED$feed_start_date[1]), gtfs_d(FEED$feed_end_date[1])))
  }

  output$ds_about <- renderUI({
    id <- ds()$id; e <- ds()$e; L <- lang()
    row <- function(key, ...) tags$tr(tags$th(tt(key)), tags$td(...))
    # Tourism statistics: source and data status for every statistics year.
    years <- if (id == "stats") tags$ul(class = "ds-years", lapply(seq_len(nrow(STATS)), function(i) tags$li(
      tags$b(year_status(L)[i]), " \u00b7 ",
      tags$a(href = STATS$source_url[i], target = "_blank", rel = "noopener", STATS$source_title[i]))))
    tags$div(
      tags$p(class = "ds-title", tags$b(tt(paste0("ds_", id)))),
      tags$p(class = "ds-desc", tt(paste0("ds_", id, "_desc"))),
      tags$table(class = "ds-meta",
        row("ds_f_group", tt(paste0("grp_", e$group))),
        row("ds_f_status", tags$span(class = paste0("ds-badge ds-badge-", e$level), tt(paste0("lvl_", e$level))),
            " ", tt(paste0("ds_", id, "_proc"))),
        row("ds_f_source", e$source),
        row("ds_f_file", tags$code(e$file)),
        row("ds_f_period", ds_period(e$period, L))),
      years)
  })

  output$ds_columns <- renderUI({
    cl <- ds_prof()$columns
    tags$div(class = "ds-cols-wrap", tags$table(class = "ds-cols",
      tags$thead(tags$tr(tags$th("#"), tags$th(tt("dscol_name")), tags$th(tt("dscol_type")), tags$th(tt("kpi_ds_na")))),
      tags$tbody(lapply(seq_len(nrow(cl)), function(i) tags$tr(
        tags$td(i), tags$td(tags$code(cl$name[i])), tags$td(cl$type[i]), tags$td(fmt_int(cl$na[i])))))))
  })

  # Server-side table: only the visible page is sent to the browser, so the
  # large tables (stop_times, shapes) stay on the server.
  output$ds_table <- renderDT({
    d <- ds()
    tb <- dt_tbl(d$df, names(d$df), options = list(pageLength = 15, dom = "lftip", lengthMenu = c(10, 15, 25, 50, 100),
                                                   searchDelay = 600, deferRender = TRUE))
    # Display formatting only: thousands separators; the underlying values (and sorting) are unchanged.
    if (d$id == "stats") tb <- tb |>
      formatRound(c("accommodation_guests_persons", "total_visitors_persons"), digits = 0) |>
      formatRound(c("occupancy_rate_percent", "visitor_receipts_million_baht"), digits = 2)
    tb
  }, server = TRUE)

  # Map preview for datasets with coordinates: rows matching the table search,
  # up to DS_MAP_MAX points (in table order).
  DS_MAP_MAX <- 3000
  output$ds_has_map <- reactive(!is.null(ds()$e$coords))
  outputOptions(output, "ds_has_map", suspendWhenHidden = FALSE)
  ds_map_pts <- reactive({
    d <- ds(); cc <- d$e$coords; req(!is.null(cc))
    rows <- input$ds_table_rows_all
    rows <- if (is.null(rows)) seq_len(nrow(d$df)) else rows[rows <= nrow(d$df)]
    n_match <- length(rows); rows <- head(rows, DS_MAP_MAX)
    lat <- suppressWarnings(as.numeric(d$df[[cc[1]]][rows])); lon <- suppressWarnings(as.numeric(d$df[[cc[2]]][rows]))
    ok <- !is.na(lat) & !is.na(lon)
    list(lat = lat[ok], lon = lon[ok], label = as.character(d$df[[1]][rows])[ok], n_match = n_match)
  })
  output$ds_map <- renderLeaflet({ ui_tick(); base_map() })
  observe({
    req(map_ready$ds_map); p <- ds_map_pts()
    m <- leafletProxy("ds_map") |> clearMarkers()
    if (length(p$lat) == 0) return()
    m |> addCircleMarkers(lng = p$lon, lat = p$lat, radius = 4, stroke = FALSE, fillColor = COL$teal,
                          fillOpacity = 0.75, label = p$label) |>
      fitBounds(min(p$lon), min(p$lat), max(p$lon), max(p$lat))
  })
  output$ds_map_sub <- renderText({ p <- ds_map_pts(); tt("sub_ds_map", fmt_int(length(p$lat)), fmt_int(p$n_match)) })

  output$rg_note <- renderText({ req(HAS_GRID); tt("note_regression", fmt_int(attr(GRID, "area_km2")), fmt_int(nrow(GRID_DF))) })
}

#' p-value for display: "< 0.001" or "0.072".
fmt_p <- function(p) ifelse(is.na(p), "\u2013", ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p)))

#' Replace NA with "" for string matching.
coalesce_chr <- function(x) ifelse(is.na(x), "", x)

shinyApp(ui, server)
