# =============================================================================
# visualization.R
# Plotly charts and Leaflet map builders. Every function takes real data
# prepared elsewhere; nothing here creates or fills in values.
# =============================================================================

BKK_CENTER <- c(lng = 100.5231, lat = 13.7466)

#' Shared plotly styling: recessive grid, system font, no mode bar.
style_plotly <- function(p, xtitle = NULL, ytitle = NULL) {
  axis <- list(gridcolor = COL$grid, zerolinecolor = COL$axis, linecolor = COL$axis,
               tickfont = list(color = COL$ink_2, size = 11), titlefont = list(color = COL$ink_2, size = 12))
  p |>
    plotly::layout(
      font = list(family = PLOT_FONT, color = COL$ink),
      xaxis = c(axis, list(title = xtitle)),
      yaxis = c(axis, list(title = ytitle)),
      margin = list(l = 10, r = 20, t = 10, b = 40),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      hoverlabel = list(bgcolor = "#ffffff", bordercolor = COL$grid, font = list(color = COL$ink)),
      showlegend = FALSE, bargap = 0.35
    ) |>
    plotly::config(displayModeBar = FALSE)
}

#' Horizontal bar chart (labels on y, values on x), sorted descending.
#' `colors` may be a single colour or one per row.
plot_hbar <- function(labels, values, colors = COL$teal, hover = NULL, xtitle = NULL,
                      value_fmt = fmt_int) {
  if (length(values) == 0) return(plotly::plotly_empty())
  o <- order(values)
  labels <- labels[o]; values <- values[o]
  if (length(colors) > 1) colors <- colors[o]
  if (is.null(hover)) hover <- paste0("<b>", labels, "</b><br>", value_fmt(values)) else hover <- hover[o]
  plotly::plot_ly(
    x = values, y = factor(labels, levels = labels), type = "bar", orientation = "h",
    marker = list(color = colors), text = value_fmt(values), textposition = "outside",
    textfont = list(color = COL$ink_2, size = 11), cliponaxis = FALSE,
    hovertext = hover, hoverinfo = "text"
  ) |>
    style_plotly(xtitle = xtitle) |>
    plotly::layout(yaxis = list(title = NULL, automargin = TRUE),
                   xaxis = list(range = c(0, max(values) * 1.25)))
}

#' Histogram of straight-line distance to the nearest stop, with the
#' selected radius drawn as a reference line. `labels` holds the translated
#' texts: within, beyond, x, y, radius, unit.
plot_distance_hist <- function(dist_m, radius_m, labels) {
  dist_m <- dist_m[!is.na(dist_m)]
  if (length(dist_m) == 0) return(plotly::plotly_empty())
  cap <- 2000
  shown <- pmin(dist_m, cap)
  bins <- list(start = 0, end = cap + 50, size = 50)
  # Two traces in the same status colours as the accessibility map; radii are
  # multiples of the 50 m bin width, so no bin straddles the radius.
  trace <- function(p, x, name, color) {
    if (length(x) == 0) return(p)
    plotly::add_histogram(p, x = x, name = name, xbins = bins,
                          marker = list(color = color, line = list(color = "#ffffff", width = 1)),
                          hovertemplate = paste0("%{x} m: %{y} ", labels$unit, "<extra>", name, "</extra>"))
  }
  plotly::plot_ly() |>
    trace(shown[dist_m <= radius_m], labels$within, COL$good) |>
    trace(shown[dist_m > radius_m], labels$beyond, COL$critical) |>
    style_plotly(xtitle = labels$x, ytitle = labels$y) |>
    plotly::layout(barmode = "stack", showlegend = TRUE,
                   legend = list(orientation = "h", x = 1, xanchor = "right", y = 1.15, font = list(size = 11)),
                   shapes = list(list(type = "line", x0 = radius_m, x1 = radius_m, y0 = 0, y1 = 1,
                                      yref = "paper", line = list(color = COL$navy, width = 2, dash = "dash"))),
                   annotations = list(list(x = radius_m, y = 1, yref = "paper", text = labels$radius,
                                           showarrow = FALSE, xanchor = "left", yanchor = "top",
                                           font = list(color = COL$navy, size = 11))))
}

# ---- Leaflet ----------------------------------------------------------------

#' Base map centred on Bangkok with a light basemap (no API key required),
#' plus OpenStreetMap as an alternative layer. On render the map reports a
#' unique `<id>_ready` input so the server knows when it can draw on it.
base_map <- function() {
  leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE)) |>
    leaflet::addProviderTiles(leaflet::providers$Esri.WorldGrayCanvas, group = "Light") |>
    leaflet::addProviderTiles(leaflet::providers$OpenStreetMap, group = "OpenStreetMap") |>
    leaflet::addLayersControl(baseGroups = c("Light", "OpenStreetMap"),
                              options = leaflet::layersControlOptions(collapsed = TRUE)) |>
    leaflet::setView(BKK_CENTER[["lng"]], BKK_CENTER[["lat"]], zoom = 11) |>
    htmlwidgets::onRender("function(el) {
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(el.id + '_ready', Date.now());
    }")
}

#' Popup table rows from a list of c(label, value) vectors (values may be
#' vectors, one per feature). Empty / NA values are skipped. All text is
#' HTML-escaped.
popup_table <- function(rows) {
  cells <- lapply(rows, function(r) {
    lab <- htmltools::htmlEscape(r[[1]]); val <- r[-1]
    ifelse(is.na(val) | val == "", "", paste0("<tr><th>", lab, "</th><td>", htmltools::htmlEscape(val), "</td></tr>"))
  })
  paste0("<div class='map-popup'><table>", do.call(paste0, cells), "</table></div>")
}

#' Generic popup: title, optional subtitle, and a table of rows.
popup_html <- function(title, sub = NULL, rows = list()) {
  head <- paste0("<div class='map-popup'><div class='popup-title'>", htmltools::htmlEscape(title), "</div>",
                 if (!is.null(sub)) paste0("<div class='popup-sub'>", htmltools::htmlEscape(sub), "</div>") else "",
                 "</div>")
  paste0(head, popup_table(rows))
}

#' HTML popup for an attraction (only non-missing fields are shown).
attraction_popup <- function(a, lang = "en") {
  row <- function(label, value) ifelse(is.na(value) | value == "", "",
                                       paste0("<tr><th>", htmltools::htmlEscape(label), "</th><td>",
                                              htmltools::htmlEscape(value), "</td></tr>"))
  web <- ifelse(is.na(a$website) | !grepl("^https?://", a$website), "",
                # attribute = TRUE also escapes quotes, so a URL cannot break out of href.
                paste0("<tr><th>", htmltools::htmlEscape(tr("col_website", lang)), "</th><td><a href='",
                       htmltools::htmlEscape(a$website, attribute = TRUE),
                       "' target='_blank' rel='noopener noreferrer'>", htmltools::htmlEscape(tr("link", lang)),
                       "</a></td></tr>"))
  paste0(
    "<div class='map-popup'><div class='popup-title'>", htmltools::htmlEscape(a$display_name), "</div>",
    # Subtitle = the name in the other language (Thai UI shows the Thai name as title).
    ifelse(is.na(a$name_en), "", paste0("<div class='popup-sub'>",
                                        htmltools::htmlEscape(if (lang == "th") a$name_en else a$name_th), "</div>")),
    "<table>",
    row(tr("col_category", lang), lab_cat(a$category, lang)), row(tr("col_type", lang), lab_type(a$type, lang)),
    row(tr("col_district", lang), a$district_th),
    row(tr("col_hours_open", lang), substr(a$opening_hours, 1, 160)), row(tr("col_phone", lang), a$phone), web,
    row(tr("col_coords", lang), sprintf("%.5f, %.5f", a$lat, a$lon)),
    "</table></div>"
  )
}

#' Add attraction markers coloured by category, with legend.
add_attraction_markers <- function(map, a, lang = "en", group = "Attractions") {
  pal <- leaflet::colorFactor(unname(CATEGORY_COLORS), levels = names(CATEGORY_COLORS))
  map |>
    leaflet::addCircleMarkers(
      data = a, lng = ~lon, lat = ~lat, radius = 6, weight = 1.5, color = "#ffffff",
      fillColor = ~pal(category), fillOpacity = 0.9, group = group,
      label = ~display_name, popup = attraction_popup(a, lang), layerId = ~att_id
    ) |>
    leaflet::addLegend("bottomright", colors = unname(CATEGORY_COLORS), labels = lab_cat(names(CATEGORY_COLORS), lang),
                       title = tr("f_att_category", lang), opacity = 1, layerId = "legend")
}
