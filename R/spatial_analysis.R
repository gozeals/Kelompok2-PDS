# =============================================================================
# spatial_analysis.R
# Accessibility analysis with sf. Distances are computed in a projected,
# metre-based CRS (WGS 84 / UTM zone 47N, EPSG:32647, which covers Bangkok),
# and geometries are returned in WGS 84 (EPSG:4326) for Leaflet.
#
# All distances are STRAIGHT-LINE (Euclidean) distances, not walking
# distances along the street network.
# =============================================================================

CRS_WGS84  <- 4326
CRS_METRIC <- 32647
RADIUS_CHOICES <- c(300, 500, 1000)

# Mode groups for accessibility, built from GTFS route_type codes.
MODE_GROUPS <- list(
  "All public transport"         = c("0", "1", "2", "3", "4"),
  "Rail (route_type 0, 1, 2)"    = c("0", "1", "2"),
  "Bus (route_type 3)"           = "3",
  "Boat (route_type 4)"          = "4"
)

#' data.frame with lon/lat -> sf points in WGS 84.
to_sf_points <- function(df, lon = "lon", lat = "lat") {
  sf::st_as_sf(df, coords = c(lon, lat), crs = CRS_WGS84, remove = FALSE)
}

#' Stops that belong to a mode group (served by >= 1 route of those types).
stops_in_group <- function(stops, types) {
  stops[vapply(stops$route_types, function(t) any(t %in% types), TRUE)]
}

#' Nearest stop for every attraction, for each mode group.
#' Adds a long table attribute "nearest": att_id, mode_group, stop_id,
#' stop_name, dist_m. The attractions data.frame itself is returned unchanged
#' otherwise.
add_nearest_stop <- function(attractions, stops) {
  att_m <- sf::st_transform(to_sf_points(attractions), CRS_METRIC)
  res <- lapply(names(MODE_GROUPS), function(grp) {
    s <- stops_in_group(stops, MODE_GROUPS[[grp]])
    if (nrow(s) == 0) return(NULL)
    s_m <- sf::st_transform(to_sf_points(as.data.frame(s)), CRS_METRIC)
    idx <- sf::st_nearest_feature(att_m, s_m)
    d <- as.numeric(sf::st_distance(att_m, s_m[idx, ], by_element = TRUE))
    data.frame(att_id = attractions$att_id, mode_group = grp,
               stop_id = s$stop_id[idx], stop_name = s$stop_name_en[idx],
               stop_lat = s$lat[idx], stop_lon = s$lon[idx],
               dist_m = round(d), stringsAsFactors = FALSE)
  })
  attr(attractions, "nearest") <- do.call(rbind, res)
  attractions
}

#' All attraction-stop pairs within `max_dist_m` (straight line).
#' The result is filtered reactively for smaller radii, so the expensive
#' spatial join runs only once.
attraction_stop_pairs <- function(attractions, stops, max_dist_m = 1000) {
  att_m <- sf::st_transform(to_sf_points(attractions), CRS_METRIC)
  s_m <- sf::st_transform(to_sf_points(as.data.frame(stops)), CRS_METRIC)
  hits <- sf::st_is_within_distance(att_m, s_m, dist = max_dist_m)
  i <- rep(seq_along(hits), lengths(hits)); j <- unlist(hits)
  d <- as.numeric(sf::st_distance(att_m[i, ], s_m[j, ], by_element = TRUE))
  data.table::data.table(att_id = attractions$att_id[i], stop_id = stops$stop_id[j], dist_m = round(d))
}

#' Representative route geometry (one shape per route) for Bangkok-scope
#' routes, clipped to the Bangkok extent (intercity routes otherwise run to
#' other provinces) and simplified to ~15 m tolerance to keep the map light.
build_route_lines <- function(gtfs) {
  ro <- gtfs$routes[in_bkk == TRUE & !is.na(shape_id)]
  sh <- read_gtfs_shapes(unique(ro$shape_id))
  if (is.null(sh) || nrow(sh) == 0) return(NULL)
  data.table::setorder(sh, shape_id, shape_pt_sequence)
  sh <- sh[, if (.N >= 2) .SD, by = shape_id]
  geoms <- sh[, .(geometry = list(sf::st_linestring(cbind(shape_pt_lon, shape_pt_lat)))), by = shape_id]
  lines <- sf::st_sf(shape_id = geoms$shape_id, geometry = sf::st_sfc(geoms$geometry, crs = CRS_WGS84))
  bbox <- sf::st_as_sfc(sf::st_bbox(BKK_BBOX, crs = sf::st_crs(CRS_WGS84)))
  lines <- suppressWarnings(sf::st_intersection(lines, bbox))
  lines <- sf::st_transform(sf::st_simplify(sf::st_transform(lines, CRS_METRIC), dTolerance = 15), CRS_WGS84)
  lines <- lines[!sf::st_is_empty(lines), ]
  # Clipping can yield mixed LINESTRING/MULTILINESTRING (or stray points);
  # keep the line parts as one geometry type that Leaflet draws reliably.
  lines <- sf::st_cast(suppressWarnings(sf::st_collection_extract(lines, "LINESTRING")), "MULTILINESTRING")
  out <- merge(lines, as.data.frame(ro[, .(route_id, shape_id)]), by = "shape_id")
  out[, c("route_id", "shape_id")]
}

#' 1 km analysis grid for the regression and business-insight pages.
#'
#' Study area: no Bangkok boundary polygon is available, so it is
#' approximated by the concave hull of the 625 Bangkok attractions buffered
#' by 1 km (~1,650 km2; Bangkok's official area is ~1,569 km2). Cells whose
#' centroid lies inside that area are kept. City centre = BTS Siam (stop_id
#' "12"), the interchange of the BTS Sukhumvit and Silom lines in the feed.
#' Returns an sf in WGS 84 with one row per cell and its counts.
build_grid <- function(attractions, gtfs, cell_m = 1000) {
  att <- sf::st_transform(to_sf_points(attractions), CRS_METRIC)
  stops <- gtfs$stops
  stp <- sf::st_transform(to_sf_points(as.data.frame(stops)), CRS_METRIC)

  area <- sf::st_buffer(sf::st_concave_hull(sf::st_union(att), ratio = 0.3), cell_m)
  cells <- sf::st_make_grid(area, cellsize = cell_m, square = TRUE)
  grid <- sf::st_sf(cell_id = seq_along(cells), geometry = cells)
  cent <- suppressWarnings(sf::st_centroid(sf::st_geometry(grid)))
  grid <- grid[lengths(sf::st_intersects(cent, area)) > 0, ]
  grid$cell_id <- seq_len(nrow(grid))
  cent <- suppressWarnings(sf::st_centroid(sf::st_geometry(grid)))

  count_in <- function(pts) lengths(sf::st_intersects(grid, pts))
  served_by <- function(types) vapply(stops$route_types, function(t) any(t %in% types), TRUE)
  grid$n_att      <- count_in(att)
  grid$n_att_hist <- count_in(att[attractions$category == "Historical & Cultural", ])
  grid$n_att_rec  <- count_in(att[attractions$category == "Recreation & Special Interest", ])
  grid$n_stops    <- count_in(stp)
  grid$n_rail     <- count_in(stp[served_by(c("0", "1", "2")), ])
  grid$n_bus      <- count_in(stp[served_by("3"), ])
  grid$n_boat     <- count_in(stp[served_by("4"), ])
  hits <- sf::st_intersects(grid, stp)
  grid$n_routes <- vapply(hits, function(i) {
    if (length(i) == 0) return(0L)
    data.table::uniqueN(gtfs$route_stops[stop_id %in% stops$stop_id[i], route_id])
  }, 0L)

  centre <- stp[stops$stop_id == "12", ]
  grid$dist_center_km <- if (nrow(centre) == 1) round(as.numeric(sf::st_distance(cent, centre)) / 1000, 2) else NA_real_

  # Readable location label: nearest named stop to the cell centre.
  named <- stp[!stops$visual_stop, ]
  near <- sf::st_nearest_feature(cent, named)
  grid$near_stop <- stops$stop_name_en[!stops$visual_stop][near]
  grid$near_stop_th <- stops$stop_name_th[!stops$visual_stop][near]

  ll <- sf::st_coordinates(sf::st_transform(cent, CRS_WGS84))
  grid$lon <- round(ll[, 1], 5); grid$lat <- round(ll[, 2], 5)
  grid <- sf::st_transform(grid, CRS_WGS84)
  attr(grid, "area_km2") <- round(as.numeric(sf::st_area(area)) / 1e6)
  grid
}

#' Accessibility table for one radius and mode group.
#' Returns one row per attraction with nearest distance, stop count within
#' the radius, and an access class.
accessibility_table <- function(attractions, pairs, stops, radius_m, mode_group) {
  nearest <- attr(attractions, "nearest")
  nearest <- nearest[nearest$mode_group == mode_group, ]
  grp_stops <- stops_in_group(stops, MODE_GROUPS[[mode_group]])$stop_id
  within <- pairs[stop_id %in% grp_stops & dist_m <= radius_m, .(stops_within = .N), by = att_id]

  out <- merge(attractions, nearest[, c("att_id", "stop_id", "stop_name", "stop_lat", "stop_lon", "dist_m")],
               by = "att_id", all.x = TRUE)
  out <- merge(out, as.data.frame(within), by = "att_id", all.x = TRUE)
  out$stops_within[is.na(out$stops_within)] <- 0L
  out$access <- ifelse(!is.na(out$dist_m) & out$dist_m <= radius_m,
                       paste0("Within ", radius_m, " m"), paste0("Beyond ", radius_m, " m"))
  out
}

#' Route coverage: for each Bangkok-scope route, the number of attractions
#' within `radius_m` (straight line) of at least one of its stops.
#' NOTE: this means "an attraction is near a stop of this route", NOT that
#' the route passes the attraction.
route_coverage <- function(gtfs, pairs, radius_m, att_ids) {
  near <- pairs[dist_m <= radius_m & att_id %in% att_ids]
  rc <- merge(gtfs$route_stops, near, by = "stop_id", allow.cartesian = TRUE)[
    , .(attractions_covered = data.table::uniqueN(att_id)), by = route_id]
  ro <- gtfs$routes[in_bkk == TRUE]
  out <- merge(ro, rc, by = "route_id", all.x = TRUE)
  out[is.na(attractions_covered), attractions_covered := 0L]
  out[order(-attractions_covered)]
}
