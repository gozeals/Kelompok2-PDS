# =============================================================================
# insights.R
# Business-opportunity indicators derived only from location and transport
# access data. They point to POTENTIAL opportunities; the data contain no
# visitor numbers, spending or market size, so nothing here estimates demand
# or revenue.
# =============================================================================

#' Last-mile gap by district: attractions whose nearest stop (selected mode
#' group) is beyond the radius. `acc` comes from accessibility_table().
last_mile_districts <- function(acc, radius_m) {
  if (is.null(acc) || nrow(acc) == 0) return(NULL)
  dt <- data.table::as.data.table(acc)
  out <- dt[, .(n_att = .N,
                n_beyond = sum(dist_m > radius_m, na.rm = TRUE),
                median_dist_m = round(stats::median(dist_m, na.rm = TRUE))), by = district_th]
  out[, share_beyond := n_beyond / n_att]
  out[n_beyond > 0][order(-n_beyond, -share_beyond)]
}

#' Route candidates for hop-on hop-off style tour packages: routes ranked by
#' attractions within the radius of their stops, with the category mix.
#' Route variants sharing the same short name, long name and operator
#' (e.g. two directions) are collapsed, keeping the best-covering one.
tour_routes <- function(route_cov, gtfs, pairs, attractions, radius_m, n = 10) {
  if (is.null(route_cov) || nrow(route_cov) == 0) return(NULL)
  r <- data.table::copy(route_cov)[attractions_covered > 0]
  r <- r[order(-attractions_covered)][, .SD[1], by = .(route_short_name, route_long_en, operator)]
  r <- head(r, n)
  if (nrow(r) == 0) return(r)
  near <- pairs[dist_m <= radius_m & att_id %in% attractions$att_id]
  cats <- data.table::data.table(att_id = attractions$att_id, category = attractions$category)
  mix <- merge(merge(gtfs$route_stops[route_id %in% r$route_id], near, by = "stop_id", allow.cartesian = TRUE)[
    , .(att_id = unique(att_id)), by = route_id], cats, by = "att_id")[
    , .(n_hist = sum(category == "Historical & Cultural"),
        n_rec  = sum(category == "Recreation & Special Interest"),
        n_nat  = sum(category == "Natural")), by = route_id]
  r <- merge(r, mix, by = "route_id", all.x = TRUE)
  r[order(-attractions_covered)]
}

#' Least represented attraction types (count per type, ascending). A type can
#' occur under more than one category in the source; its most frequent
#' category is reported.
rare_types <- function(attractions, n = 10) {
  dt <- data.table::as.data.table(attractions)
  tab <- dt[, .(N = .N, category = names(sort(table(category), decreasing = TRUE))[1]), by = type][order(N, type)]
  head(tab, n)
}

#' Well-connected cells without attractions: cells with transport supply
#' (>= 1 rail station or a stop count in the top 10%) but zero attractions,
#' ranked by the attraction count a Negative Binomial model with the default
#' variables would expect there. A high expected value means "this cell
#' looks like cells that do have attractions" - a candidate for new
#' destinations or for registering existing places.
well_connected_gaps <- function(grid_df, n = 10) {
  fits <- fit_count_models(grid_df, "n_att", REG_X_DEFAULT)
  m <- if (!is.null(fits$nb)) fits$nb else fits$pois
  if (is.null(m)) return(NULL)
  df <- data.table::as.data.table(grid_df)
  df[, expected := as.numeric(stats::predict(m, newdata = grid_df, type = "response"))]
  p90 <- stats::quantile(df$n_stops, 0.9)
  gaps <- df[n_att == 0 & (n_rail >= 1 | n_stops >= p90)][order(-expected)]
  attr(gaps, "n_total") <- nrow(gaps)
  attr(gaps, "stops_p90") <- as.numeric(p90)
  head(gaps, n)
}
