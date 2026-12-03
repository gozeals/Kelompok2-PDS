# =============================================================================
# data_loader.R
# Read the raw source files (read-only) and orchestrate the processed cache.
#
# Raw files are never modified. The expensive pipeline (GTFS shapes, spatial
# joins) runs once and is cached to data/processed/dashboard_data.rds. The
# cache is rebuilt automatically when any raw file is newer than the cache.
# =============================================================================

PATHS <- list(
  attractions   = "data/raw/tourism/attraction.csv",
  tourism_stats = "data/raw/tourism/bangkok_tourism_statistics_2022_2025.csv",
  gtfs_dir      = "data/raw/transport/mdb-1831-202611180112",
  cache         = "data/processed/dashboard_data.rds",
  # Source tables shown on the Data Panel (one .rds each, read only when selected).
  source_dir    = "data/processed/source"
)

# Source tables saved for the Data Panel: the rows of each file the dashboard
# actually reads, kept exactly as read (all text columns).
SOURCE_TABLES <- c("attractions_src", "stops_src", "routes_src", "agency_src", "trips",
                   "stop_times", "calendar", "frequencies", "shapes")

# GTFS tables used by the dashboard. fare_attributes / fare_rules (~920k rows
# each) are not needed for any page and are not read.
GTFS_TABLES <- c("agency", "routes", "stops", "trips", "stop_times",
                 "frequencies", "calendar", "calendar_dates", "feed_info")

#' Read a CSV-like file as all-character columns (types are set in cleaning).
#' Returns NULL with a warning if the file is missing, so one absent optional
#' file does not crash the whole app.
read_raw <- function(path, select = NULL) {
  if (!file.exists(path)) {
    warning("File not found: ", path)
    return(NULL)
  }
  data.table::fread(path, encoding = "UTF-8", colClasses = "character",
                    na.strings = c("", "NA"), select = select, showProgress = FALSE)
}

#' Read the attraction master list (all of Thailand, 71 columns).
read_attractions_raw <- function() read_raw(PATHS$attractions)

#' Read the NSO tourism statistics table (one row per year, 2022-2025).
read_tourism_stats_raw <- function() read_raw(PATHS$tourism_stats)

#' Read the GTFS tables (excluding shapes, which is read separately).
read_gtfs_raw <- function(dir = PATHS$gtfs_dir) {
  out <- lapply(GTFS_TABLES, function(t) read_raw(file.path(dir, paste0(t, ".txt"))))
  names(out) <- GTFS_TABLES
  out
}

#' Read shapes.txt (~3.9M rows, 150 MB) once, with typed columns.
#' Only the shape_ids in `keep_ids` are retained to save memory.
read_gtfs_shapes <- function(keep_ids, dir = PATHS$gtfs_dir) {
  path <- file.path(dir, "shapes.txt")
  if (!file.exists(path)) {
    warning("shapes.txt not found; route lines will not be drawn.")
    return(NULL)
  }
  sh <- data.table::fread(path, colClasses = c("character", "numeric", "numeric", "integer"),
                          showProgress = FALSE)
  sh[shape_id %in% keep_ids]
}

#' TRUE if the raw source files are present (they are excluded from the
#' shinyapps.io deploy bundle via .rscignore, so they are absent on the server).
raw_data_available <- function() {
  file.exists(PATHS$attractions) && dir.exists(PATHS$gtfs_dir)
}

#' TRUE if the cache is missing or older than any raw input file or any of
#' the processing scripts. Without raw files (deployed app) an existing cache
#' is always used: it cannot be rebuilt there, and upload resets file times.
cache_is_stale <- function() {
  if (!file.exists(PATHS$cache)) return(TRUE)
  if (!raw_data_available()) return(FALSE)
  if (!all(file.exists(source_table_path(SOURCE_TABLES)))) return(TRUE)
  raw_files <- c(PATHS$attractions, PATHS$tourism_stats,
                 file.path(PATHS$gtfs_dir, paste0(c(GTFS_TABLES, "shapes"), ".txt")),
                 file.path("R", c("data_loader.R", "data_cleaning.R", "spatial_analysis.R")))
  raw_files <- raw_files[file.exists(raw_files)]
  max(file.mtime(raw_files)) > file.mtime(PATHS$cache)
}

#' Build every dataset the dashboard needs, from raw files.
#' Returns a named list; components that cannot be built are NULL.
build_dashboard_data <- function() {
  message("Building processed data from raw files (first run only)...")

  att_raw <- read_attractions_raw()
  gtfs_raw <- read_gtfs_raw()
  attractions <- tryCatch(clean_attractions(att_raw),
                          error = function(e) { warning("Attractions: ", conditionMessage(e)); NULL })
  stats <- tryCatch(clean_tourism_stats(read_tourism_stats_raw()),
                    error = function(e) { warning("Tourism stats: ", conditionMessage(e)); NULL })
  gtfs <- tryCatch(clean_gtfs(gtfs_raw),
                   error = function(e) { warning("GTFS: ", conditionMessage(e)); NULL })
  tryCatch(save_source_tables(att_raw, gtfs_raw, gtfs),
           error = function(e) warning("Source tables: ", conditionMessage(e)))

  route_lines <- NULL
  pairs <- NULL
  grid <- NULL
  if (!is.null(gtfs)) {
    route_lines <- tryCatch(build_route_lines(gtfs),
                            error = function(e) { warning("Shapes: ", conditionMessage(e)); NULL })
  }
  if (!is.null(gtfs) && !is.null(attractions)) {
    attractions <- add_nearest_stop(attractions, gtfs$stops)
    pairs <- attraction_stop_pairs(attractions, gtfs$stops, max_dist_m = max(RADIUS_CHOICES))
    grid <- tryCatch(build_grid(attractions, gtfs),
                     error = function(e) { warning("Grid: ", conditionMessage(e)); NULL })
  }

  list(
    attractions  = attractions,
    stats        = stats,
    gtfs         = gtfs,
    route_lines  = route_lines,
    pairs        = pairs,
    grid         = grid,
    built_at     = Sys.time()
  )
}

source_table_path <- function(id) file.path(PATHS$source_dir, paste0(id, ".rds"))

#' Save the source tables used by the dashboard for the Data Panel:
#' Bangkok rows of attraction.csv, and the GTFS files the pipeline reads.
#' shapes.txt keeps only the shapes drawn on the maps (same ids as
#' build_route_lines()); the full file has ~3.9M rows.
save_source_tables <- function(att_raw, g, gtfs) {
  dir.create(PATHS$source_dir, showWarnings = FALSE, recursive = TRUE)
  shape_ids <- if (!is.null(gtfs)) unique(gtfs$routes[in_bkk == TRUE & !is.na(shape_id)]$shape_id) else character(0)
  tabs <- list(
    attractions_src = if (!is.null(att_raw)) att_raw[ATT_PROVINCE_ID == BKK_PROVINCE_ID],
    stops_src = g$stops, routes_src = g$routes, agency_src = g$agency, trips = g$trips,
    stop_times = g$stop_times, calendar = g$calendar, frequencies = g$frequencies,
    shapes = read_gtfs_shapes(shape_ids)
  )
  for (id in names(tabs)) if (!is.null(tabs[[id]])) saveRDS(as.data.frame(tabs[[id]]), source_table_path(id))
}

#' Read one Data Panel source table (cached in memory after the first read).
#' Returns NULL when the file is absent. Text columns that hold only numbers
#' become numeric, but only when every value prints back exactly as the
#' original text (so "0012" or "13.50" stay text): values are unchanged and
#' the table sorts numerically.
read_source_table <- local({
  memo <- list()
  as_exact_number <- function(x) {
    if (!is.character(x)) return(x)
    v <- x[!is.na(x)]
    n <- suppressWarnings(as.numeric(v))
    if (length(v) && !anyNA(n) && all(as.character(n) == v)) as.numeric(x) else x
  }
  function(id) {
    if (is.null(memo[[id]]) && file.exists(source_table_path(id))) {
      d <- readRDS(source_table_path(id))
      d[] <- lapply(d, as_exact_number)
      memo[[id]] <<- d
    }
    memo[[id]]
  }
})

#' Load dashboard data from the cache, rebuilding it when stale.
load_dashboard_data <- function() {
  if (cache_is_stale()) {
    data <- build_dashboard_data()
    dir.create(dirname(PATHS$cache), showWarnings = FALSE, recursive = TRUE)
    saveRDS(data, PATHS$cache)
    data
  } else {
    readRDS(PATHS$cache)
  }
}
