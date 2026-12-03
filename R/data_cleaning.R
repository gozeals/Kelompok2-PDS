# =============================================================================
# data_cleaning.R
# Turn raw tables into typed, validated tables. No values are invented:
# records that fail validation are excluded and logged with a reason.
# =============================================================================

# Bangkok extent used for geographic validation. Neither dataset ships an
# administrative boundary polygon, so a bounding box around Bangkok Metropolis
# (approx. 13.49-13.96 N, 100.32-100.94 E) is used. It also touches small edges
# of neighbouring provinces (Nonthaburi, Pathum Thani, Samut Prakan).
BKK_BBOX <- c(xmin = 100.32, ymin = 13.49, xmax = 100.94, ymax = 13.96)
BKK_PROVINCE_ID <- "1001"  # ATT_PROVINCE_ID of PROVINCE_NAME_TH = Bangkok

in_bkk_bbox <- function(lat, lon) {
  !is.na(lat) & !is.na(lon) &
    lat >= BKK_BBOX["ymin"] & lat <= BKK_BBOX["ymax"] &
    lon >= BKK_BBOX["xmin"] & lon <= BKK_BBOX["xmax"]
}

# English translations of the Thai category/type labels (keyed by code).
# These are translations of ATT_CATEGORY_LABEL / ATT_TYPE_LABEL written for
# this dashboard; the original Thai labels are kept alongside them.
ATT_CATEGORY_EN <- c(
  "1" = "Natural",
  "2" = "Historical & Cultural",
  "3" = "Recreation & Special Interest"
)
ATT_TYPE_EN <- c(
  "2"  = "Wildlife sanctuary",            "8"  = "Flower field / plant species",
  "17" = "Nature study centre",           "31" = "City wall / moat",
  "32" = "Ancient community / ruins",     "33" = "Historical background site",
  "34" = "Royal residence / palace",      "35" = "Museum",
  "36" = "Religious site (temple, church, mosque)",
  "37" = "Historical study centre",       "38" = "Monument / memorial",
  "40" = "Local learning centre",         "41" = "Cultural centre",
  "42" = "Handicraft centre",             "43" = "Community way of life",
  "44" = "Village",                       "45" = "Floating / old market",
  "61" = "Convention centre",             "62" = "Sports venue",
  "63" = "Agricultural research station", "64" = "Royal project",
  "65" = "Farm / agricultural garden",    "66" = "Public park / garden",
  "67" = "Zoo / animal centre",           "68" = "Amusement / water park",
  "69" = "Theme park",                    "70" = "Meditation centre",
  "71" = "Theatre / show venue",          "73" = "Shopping / market / walking street",
  "74" = "Health & beauty",               "75" = "Border checkpoint"
)

# GTFS route_type codes as defined by the GTFS specification. Labels come from
# the spec, not from guessing: e.g. BTS is coded 0 in this feed, so it is shown
# as "Tram / Light rail (type 0)" exactly as the feed declares it.
GTFS_ROUTE_TYPE <- c(
  "0" = "Tram / Light rail (type 0)",
  "1" = "Subway / Metro (type 1)",
  "2" = "Rail (type 2)",
  "3" = "Bus (type 3)",
  "4" = "Ferry / Boat (type 4)"
)

THAI_NONE <- "ไม่มี"  # "ไม่มี" ("none"), used as a placeholder name

#' Split bilingual GTFS text "Thai;English" into its parts.
#' Returns list(th, en); if there is no ';' both parts are the full string.
split_bilingual <- function(x) {
  parts <- strsplit(x, ";", fixed = TRUE)
  th <- trimws(vapply(parts, function(p) p[1], ""))
  en <- trimws(vapply(parts, function(p) if (length(p) > 1) paste(p[-1], collapse = ";") else p[1], ""))
  list(th = th, en = ifelse(en == "", th, en))
}

# -----------------------------------------------------------------------------
# Tourism attractions
# -----------------------------------------------------------------------------

#' Clean the attraction list down to valid Bangkok records.
#' Returns a data.frame of kept records with attribute "excluded" holding the
#' dropped records and the reason for each.
clean_attractions <- function(raw) {
  stopifnot(!is.null(raw))
  a <- data.table::as.data.table(raw)[ATT_PROVINCE_ID == BKK_PROVINCE_ID]

  # Coordinates are stored as one text field "lat, lon".
  loc <- strsplit(gsub("\\s", "", a$ATT_LOCATION), ",", fixed = TRUE)
  a[, lat := suppressWarnings(as.numeric(vapply(loc, function(p) p[1], "")))]
  a[, lon := suppressWarnings(as.numeric(vapply(loc, function(p) if (length(p) > 1) p[2] else NA_character_, "")))]

  a[, exclusion_reason := NA_character_]
  a[grepl("^(test|ทดสอบ)", ATT_NAME_TH, ignore.case = TRUE),  # "Test" / "ทดสอบ"
    exclusion_reason := "Test record (name starts with 'Test'/'ทดสอบ')"]
  a[is.na(exclusion_reason) & (is.na(lat) | is.na(lon)),
    exclusion_reason := "Invalid or missing coordinate"]
  a[is.na(exclusion_reason) & !in_bkk_bbox(lat, lon),
    exclusion_reason := "Coordinate outside Bangkok extent"]

  # Duplicates: same Thai name within 100 m -> keep the most recently updated.
  a[, updated := as.Date(ATT_UPDATED_DATE, format = "%m/%d/%Y")]
  ok <- a[is.na(exclusion_reason)]
  data.table::setorder(ok, ATT_NAME_TH, -updated)
  dup_ids <- character(0)
  for (nm in unique(ok$ATT_NAME_TH[duplicated(ok$ATT_NAME_TH)])) {
    g <- ok[ATT_NAME_TH == nm]
    keep <- g[1]
    d <- haversine_m(keep$lat, keep$lon, g$lat[-1], g$lon[-1])
    dup_ids <- c(dup_ids, g$ATT_ID[-1][d <= 100])
  }
  a[ATT_ID %in% dup_ids, exclusion_reason := "Duplicate (same name within 100 m)"]

  excluded <- a[!is.na(exclusion_reason),
                .(ATT_ID, name = ATT_NAME_TH, location = ATT_LOCATION, reason = exclusion_reason)]
  a <- a[is.na(exclusion_reason)]

  name_en <- trimws(sub("^\\?", "", a$ATT_NAME_EN))
  name_en[is.na(name_en) | name_en == THAI_NONE | name_en == a$ATT_NAME_TH] <- NA

  out <- data.frame(
    att_id        = a$ATT_ID,
    name_th       = a$ATT_NAME_TH,
    name_en       = name_en,
    display_name  = ifelse(is.na(name_en), a$ATT_NAME_TH, name_en),
    category_code = a$ATT_CATEGORY,
    category      = unname(ATT_CATEGORY_EN[a$ATT_CATEGORY]),
    category_th   = a$ATT_CATEGORY_LABEL,
    type_code     = a$ATT_TYPE,
    type          = ifelse(is.na(ATT_TYPE_EN[a$ATT_TYPE]), a$ATT_TYPE_LABEL, ATT_TYPE_EN[a$ATT_TYPE]),
    type_th       = a$ATT_TYPE_LABEL,
    district_th   = a$DISTRICT_NAME_TH,
    address       = a$ATT_ADDRESS,
    road          = a$ATT_ADDRESS_ROAD,
    opening_hours = gsub("[\r\n]+", " ", a$ATT_START_END),
    phone         = a$ATT_TEL,
    website       = a$ATT_WEBSITE,
    lat           = a$lat,
    lon           = a$lon,
    updated       = a$updated,
    stringsAsFactors = FALSE
  )
  attr(out, "excluded") <- as.data.frame(excluded)
  attr(out, "n_raw_bkk") <- nrow(a) + nrow(excluded)
  out
}

#' Great-circle distance in metres (used only for the duplicate check).
haversine_m <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  dlat <- (lat2 - lat1) * r; dlon <- (lon2 - lon1) * r
  h <- sin(dlat / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin(dlon / 2)^2
  2 * 6371000 * asin(sqrt(h))
}

# -----------------------------------------------------------------------------
# Tourism statistics
# -----------------------------------------------------------------------------

#' Type the NSO statistics table (one row per year). Numeric columns are
#' converted; the source columns (incl. data_status) are kept as provided.
clean_tourism_stats <- function(raw) {
  stopifnot(!is.null(raw))
  s <- as.data.frame(raw)
  num <- c("year", "accommodation_guests_persons", "occupancy_rate_percent",
           "total_visitors_persons", "visitor_receipts_million_baht")
  missing <- setdiff(c(num, "data_status", "source_title"), names(s))
  if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "))
  s[num] <- lapply(s[num], as.numeric)
  if (anyNA(s$year) || anyDuplicated(s$year)) stop("Year must be present and unique per row")
  s <- s[order(s$year), ]
  rownames(s) <- NULL
  s
}

# -----------------------------------------------------------------------------
# GTFS
# -----------------------------------------------------------------------------

#' Convert "HH:MM:SS" (may exceed 24h in GTFS) to seconds after midnight.
gtfs_time_to_sec <- function(x) {
  p <- strsplit(x, ":", fixed = TRUE)
  vapply(p, function(v) sum(as.numeric(v) * c(3600, 60, 1)), 0)
}

sec_to_hhmm <- function(s) ifelse(is.na(s), NA, sprintf("%02d:%02d", s %/% 3600, (s %% 3600) %/% 60))

#' Clean and link the GTFS tables. Returns a list of data.tables:
#' agency, routes (with service summary), stops, route_stops, feed_info.
clean_gtfs <- function(g) {
  required <- c("agency", "routes", "stops", "trips", "stop_times")
  missing <- required[vapply(g[required], is.null, TRUE)]
  if (length(missing)) stop("Missing GTFS tables: ", paste(missing, collapse = ", "))
  dt <- data.table::as.data.table

  # Agency: agency_id is NOT unique in this feed (CCT and SBT each appear
  # twice with different operators), so names are combined per id.
  ag <- dt(g$agency)
  ag[, c("agency_th", "agency_en") := split_bilingual(agency_name)]
  agency <- ag[, .(agency_en = paste(unique(agency_en), collapse = " / "),
                   agency_th = paste(unique(agency_th), collapse = " / "),
                   agency_url = agency_url[1]), by = agency_id]
  agency[, operator := paste0(agency_en, " (", agency_id, ")")]

  ro <- dt(g$routes)
  ro[, c("route_long_th", "route_long_en") := split_bilingual(route_long_name)]
  ro[, route_type := as.character(route_type)]
  ro[, mode := ifelse(is.na(GTFS_ROUTE_TYPE[route_type]), paste("Other (type", route_type, ")"),
                      GTFS_ROUTE_TYPE[route_type])]
  ro[, route_color := ifelse(grepl("^[0-9A-Fa-f]{6}$", route_color), paste0("#", route_color), "#5b6b7f")]
  ro <- merge(ro, agency[, .(agency_id, operator)], by = "agency_id", all.x = TRUE)

  st <- dt(g$stops)
  st[, `:=`(lat = as.numeric(stop_lat), lon = as.numeric(stop_lon))]
  st[, c("stop_name_th", "stop_name_en") := split_bilingual(stop_name)]
  # "จุดขึ้นลง;visual stop" = unnamed boarding point in the source.
  st[, visual_stop := stop_name_en == "visual stop"]
  st <- st[!is.na(lat) & !is.na(lon)]

  tr <- dt(g$trips)
  stt <- dt(g$stop_times)[, .(trip_id, stop_id, stop_sequence = as.integer(stop_sequence), departure_time)]

  # Which routes serve which stops (unique pairs).
  route_stops <- unique(merge(stt[, .(trip_id, stop_id)], tr[, .(trip_id, route_id)], by = "trip_id")[
    , .(route_id, stop_id)])
  route_stops <- route_stops[stop_id %in% st$stop_id]

  # Only stops actually served by a trip are used.
  st <- st[stop_id %in% route_stops$stop_id]
  st[, in_bkk := in_bkk_bbox(lat, lon)]

  # Modes / operators serving each stop.
  rs <- merge(route_stops, ro[, .(route_id, route_type, mode, operator)], by = "route_id")
  stop_modes <- rs[, .(modes = paste(sort(unique(mode)), collapse = ", "),
                       route_types = list(sort(unique(route_type))),
                       operators = paste(sort(unique(operator)), collapse = ", "),
                       n_routes = data.table::uniqueN(route_id)), by = stop_id]
  st <- merge(st, stop_modes, by = "stop_id", all.x = TRUE)

  # Bangkok scope: routes that serve at least one stop inside the Bangkok extent.
  bkk_stop_ids <- st[in_bkk == TRUE, stop_id]
  route_stats <- route_stops[, .(n_stops = .N, n_stops_bkk = sum(stop_id %in% bkk_stop_ids)), by = route_id]
  ro <- merge(ro, route_stats, by = "route_id", all.x = TRUE)
  ro[is.na(n_stops), `:=`(n_stops = 0L, n_stops_bkk = 0L)]
  ro[, in_bkk := n_stops_bkk > 0]

  ro <- merge(ro, summarise_service(g, tr, stt), by = "route_id", all.x = TRUE)

  # Representative shape per route: the shape used by the most trips.
  rep_shape <- tr[, .N, by = .(route_id, shape_id)][order(route_id, -N)][, .SD[1], by = route_id][
    , .(route_id, shape_id)]
  ro <- merge(ro, rep_shape, by = "route_id", all.x = TRUE)

  # route_id is appended because several routes share a name (variants/directions).
  ro[, route_label := paste0(route_short_name, " – ", route_long_en, " [", route_id, "]")]

  feed <- if (!is.null(g$feed_info)) as.data.frame(g$feed_info) else NULL

  list(agency = agency, routes = ro, stops = st, route_stops = route_stops,
       trips = tr[, .(route_id, trip_id, shape_id)], feed_info = feed)
}

#' Per-route service summary from trips, calendar and frequencies.
#' Frequency-based trips in this feed store stop_times relative to 00:00:00,
#' so their clock times come from frequencies.txt; only trips not listed in
#' frequencies.txt use the absolute first departure in stop_times.txt.
summarise_service <- function(g, tr, stt) {
  dt <- data.table::as.data.table
  day_cols <- c("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")
  days_short <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")

  svc <- tr[, .(n_trips = .N), by = route_id]

  if (!is.null(g$calendar)) {
    ca <- dt(g$calendar)
    tr_days <- merge(tr[, .(route_id, service_id)], ca, by = "service_id")
    days <- tr_days[, lapply(.SD, function(x) any(x == "1")), by = route_id, .SDcols = day_cols]
    days[, service_days := apply(.SD, 1, function(r) {
      d <- days_short[as.logical(r)]
      if (length(d) == 7) "Daily" else paste(d, collapse = ", ")
    }), .SDcols = day_cols]
    svc <- merge(svc, days[, .(route_id, service_days)], by = "route_id", all.x = TRUE)
  }

  fr <- if (!is.null(g$frequencies)) unique(dt(g$frequencies)) else NULL
  if (!is.null(fr)) {
    fr[, `:=`(start_s = gtfs_time_to_sec(start_time), end_s = gtfs_time_to_sec(end_time),
              headway = as.numeric(headway_secs))]
    fr <- merge(fr, tr[, .(trip_id, route_id)], by = "trip_id")
    f <- fr[, .(first_s = min(start_s), last_s = max(end_s),
                headway_min_median = if (any(headway > 0)) median(headway[headway > 0]) / 60 else NA_real_),
            by = route_id]
  } else {
    f <- data.table::data.table(route_id = character(), first_s = numeric(), last_s = numeric(),
                                headway_min_median = numeric())
  }

  # Scheduled (non-frequency) trips: absolute first departure per trip.
  sched_trips <- if (is.null(fr)) tr$trip_id else setdiff(tr$trip_id, fr$trip_id)
  s <- stt[trip_id %in% sched_trips][order(trip_id, stop_sequence)][, .SD[1], by = trip_id]
  s[, dep_s := gtfs_time_to_sec(departure_time)]
  s <- merge(s, tr[, .(trip_id, route_id)], by = "trip_id")[
    , .(sched_first_s = min(dep_s), sched_last_s = max(dep_s)), by = route_id]

  if (!"service_days" %in% names(svc)) svc[, service_days := NA_character_]
  out <- merge(svc, f, by = "route_id", all.x = TRUE)
  out <- merge(out, s, by = "route_id", all.x = TRUE)
  out[, first_s := pmin(first_s, sched_first_s, na.rm = TRUE)]
  out[, last_s := pmax(last_s, sched_last_s, na.rm = TRUE)]
  out[, service_hours := data.table::fcase(
    is.na(first_s), NA_character_,
    first_s == last_s, sec_to_hhmm(first_s),
    default = paste(sec_to_hhmm(first_s), "–", sec_to_hhmm(last_s)))]
  out[, .(route_id, n_trips, service_days, service_hours,
          headway_min_median = round(headway_min_median, 1))]
}
