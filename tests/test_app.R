# Run: Rscript tests/test_app.R   (no network; drives the server with shiny::testServer)
for (f in list.files("R", full.names = TRUE)) source(f)
tzm <- "Australia/Melbourne"

mk <- function(incident, etas, paged, t, n_paged = length(paged)) data.frame(
  incident = incident, event_time = as.POSIXct(t, tz = tzm), incident_address = paste("ADDR", incident),
  paged = paste(paged, collapse = ", "), n_paged = n_paged, station = names(etas), station_paged = names(etas) %in% paged,
  duration_traffic_min = unname(etas), distance_km = unname(etas) / 2, traffic_delay_min = 1, stringsAsFactors = FALSE)
comparison <- rbind(
  mk("a", c(Chewton = 5, Castlemaine = 8), "Castlemaine", "2026-11-10 10:00:00"),                       # Chewton first
  mk("d", c(Chewton = 15, Castlemaine = 8), "Castlemaine", "2026-11-14 10:00:00"),                      # slower
  mk("x", c(Chewton = 5, Castlemaine = 8), c("Castlemaine", "Malmsbury"), "2026-11-16 10:00:00"))       # incomplete
data <- list(comparison = comparison,
             stations = data.frame(station = c("Chewton", "Castlemaine"), lat = c(-37.1, -37.0), lng = c(144.2, 144.3)),
             points = data.frame(incident = c("a", "d", "x"), lat = -37.05, lng = 144.25),
             polylines = data.frame(event = character(), station = character(), polyline = character()))
defaults <- list(handicap = 0, speed = 1, complete_only = TRUE, include_home_paged = TRUE)

shiny::testServer(app_server(data), {
  do.call(session$setInputs, defaults)
  stopifnot(grepl("Across 2 incidents", output$headline), grepl("1 of 2 \\(50%\\)", output$headline),
            grepl("1 incident excluded", output$headline))
  stopifnot(nrow(verdicts()) == 2, identical(unname(verdicts()$incident), c("d", "a")))
  session$setInputs(incident = "a")
  pos <- function(html, x) regexpr(x, html, fixed = TRUE)[[1]]
  stopifnot(pos(output$detail, "Chewton") > 0, pos(output$detail, "Chewton") < pos(output$detail, "Castlemaine"))  # fastest first

  session$setInputs(complete_only = FALSE)                                                    # include incomplete
  stopifnot(nrow(verdicts()) == 3, grepl("Across 3 incidents", output$headline), !grepl("excluded", output$headline))

  session$setInputs(handicap = 4)                                                             # 4 min turnout delay for Chewton
  stopifnot(verdicts()$verdict[verdicts()$incident == "a"] == "Slower than all paged")
  tab <- table_for_display(verdicts())
  stopifnot(nrow(tab) == 3, names(tab)[1:2] == c("When", "Incident"), tab$Incident[3] == "ADDR d")   # most negative last
  dt <- incidents_datatable(verdicts())$x
  stopifnot(setequal(dt$data$Incident, c("ADDR a", "ADDR d", "ADDR x")),
            identical(dt$options$order[[1]], list(0L, "desc")),
            # the hidden key is the event time, aligned with the rows shown
            identical(dt$data$`Sort key`, as.numeric(verdicts()$event_time[match(dt$data$Incident, paste("ADDR", verdicts()$incident))])))

  session$setInputs(handicap = 0, speed = 0.5)                                                # everyone twice as slow: gaps double
  stopifnot(all.equal(verdicts()$minutes_ahead[verdicts()$incident == "a"], 6))
})

# incidents where Chewton was paged count by default, and the toggle leaves them out
paged_data <- data
paged_data$comparison <- rbind(comparison[comparison$incident %in% c("a", "d"), ],
                               mk("p", c(Chewton = 5, Castlemaine = 8), c("Chewton", "Castlemaine"), "2026-11-18 10:00:00"))
paged_data$points <- data.frame(incident = c("a", "d", "p"), lat = -37.05, lng = 144.25)
shiny::testServer(app_server(paged_data), {
  do.call(session$setInputs, defaults)
  stopifnot(nrow(verdicts()) == 3, grepl("Across 3 incidents \\(1 where Chewton was paged\\)", output$headline))
  session$setInputs(include_home_paged = FALSE)
  stopifnot(nrow(verdicts()) == 2, !any(verdicts()$home_paged), grepl("Across 2 incidents:", output$headline))
})

# empty database: a message, not an error
shiny::testServer(app_server(list(comparison = comparison[0, ], stations = data$stations, points = data$points[0, ],
                                  polylines = data$polylines)), {
  do.call(session$setInputs, defaults)
  err <- tryCatch(output$headline, error = conditionMessage)
  stopifnot(grepl("No routes stored", err))
})

# filters that remove everything: a different message
shiny::testServer(app_server(list(comparison = comparison[comparison$incident == "x", ], stations = data$stations,
                                  points = data$points, polylines = data$polylines)), {
  do.call(session$setInputs, defaults)
  stopifnot(grepl("No incidents match", tryCatch(output$headline, error = conditionMessage)))
})

# turnout zones: two cells, three stations; with no grid stored the tab says so
shiny::testServer(app_server(data), {
  do.call(session$setInputs, c(defaults, list(excluded = NULL, outline_contested = TRUE)))
  stopifnot(grepl("No grid stored", tryCatch(output$zone_note, error = conditionMessage)))
})
cells <- data.frame(cell_id = rep(c("c1", "c2"), each = 3), lat = rep(c(-37.08, -37.09), each = 3), lng = 144.26,
                    station = rep(c("Chewton", "Castlemaine", "Harcourt"), 2),
                    duration_s = 60 * c(5, 10, 8,  9, 6, 12), distance_m = 1000)
far <- transform(cells[cells$cell_id == "c1", ], cell_id = "far", lat = -37.30)   # about 24 km out: not shown
shiny::testServer(app_server(c(data, list(cell_times = rbind(cells, far)))), {
  do.call(session$setInputs, c(defaults, list(excluded = NULL, outline_contested = TRUE)))
  stopifnot(identical(as.character(zones()$zone), c("First", "Second")), grepl("Of 2 squares mapped within 12 km of Chewton", output$zone_note$html))
  stopifnot(!zone_map_ready())                                                       # tab not opened yet: nothing to draw on
  session$setInputs(zone_map_bounds = list(north = -37, south = -37.2, east = 144.4, west = 144.1))
  stopifnot(zone_map_ready())                                                        # map exists: tiles are drawn
  session$setInputs(zone_map_bounds = list(north = -37, south = -37.1, east = 144.3, west = 144.2))  # panning
  stopifnot(zone_map_ready())
  session$setInputs(handicap = 4)                                                   # Chewton slower to turn out
  stopifnot(identical(as.character(zones()$zone), c("Second", "Third")))
  session$setInputs(handicap = 0, excluded = "Castlemaine")                         # Castlemaine can't respond
  stopifnot(identical(as.character(zones()$zone), c("First", "First")))
})
m <- add_zone_cells(leaflet::leaflet(), rank_cells(cell_time_matrix(cells), "Chewton"),
                    cell_bounds(unique(cells[c("cell_id", "lat", "lng")]), 1), TRUE)
stopifnot(identical(vapply(m$x$calls, `[[`, "", "method"), c("clearGroup", "addRectangles")))

# turnout area: loaded from a GeoJSON file at startup; a missing file means no overlay,
# an invalid one warns and is skipped
ta <- read_turnout_area("data/turnout_area.geojson")
stopifnot(!is.null(ta), grepl("Chewton brigade primary turnout area", ta$caption), grepl("CFAMap118", ta$caption))
stopifnot(is.null(read_turnout_area(tempfile(fileext = ".geojson"))))
bad <- tempfile(fileext = ".geojson"); writeLines("not json", bad)
stopifnot(inherits(tryCatch(read_turnout_area(bad), warning = identity), "warning"))
zm <- zone_map(data$stations, "Chewton", ta)
methods <- vapply(zm$x$calls, `[[`, "", "method")
stopifnot("addGeoJSON" %in% methods, which(methods == "addMapPane") < which(methods == "addGeoJSON"))
stopifnot(!"addGeoJSON" %in% vapply(zone_map(data$stations)$x$calls, `[[`, "", "method"))
# incident points: a toggle in the layers control, shown to begin with, built from escaped text
inc <- data.frame(incident = c("a", "d", "n"), lat = c(-37.05, -37.06, NA), lng = c(144.25, 144.26, NA),
                  event_time = as.POSIXct(c("2026-11-10 10:00:00", "2026-11-14 10:00:00", "2026-11-15 10:00:00"), tz = tzm),
                  incident_address = c("1 A ST <b>X</b>", "2 B ST", "NO COORDS"), paged = c("Castlemaine", "Harcourt", "Taradale"))
methods_of <- function(m) vapply(m$x$calls, `[[`, "", "method")
zi <- zone_map(data$stations, "Chewton", ta, inc)
calls <- zi$x$calls
markers <- Filter(function(x) x$method == "addCircleMarkers", calls)[[2]]                  # the first set is the stations
stopifnot(identical(markers$args[[5]], "Incidents"), length(markers$args[[1]]) == 2)       # the point without coordinates is dropped
stopifnot(grepl("&lt;b&gt;X&lt;/b&gt;", markers$args[[9]][1], fixed = TRUE), !grepl("<b>X</b>", markers$args[[9]][1], fixed = TRUE))  # escaped
ctl <- Filter(function(x) x$method == "addLayersControl", calls)
stopifnot(length(ctl) == 1, identical(ctl[[1]]$args[[2]], "Incidents"))                    # the only overlay is the incident points
panes <- Filter(function(x) x$method == "createMapPane", calls)
stopifnot(identical(setNames(vapply(panes, function(x) x$args[[2]], 0), vapply(panes, function(x) x$args[[1]], "")),
                    c(zone_tiles = 380, turnout_area = 450)))                              # tiles below markers (400), outline above
stopifnot(!"addLayersControl" %in% methods_of(zone_map(data$stations, "Chewton", ta, inc[0, ])),
          !"addLayersControl" %in% methods_of(zone_map(data$stations)))                    # no incidents: no toggle
tiles <- add_zone_cells(leaflet::leaflet(), rank_cells(cell_time_matrix(cells), "Chewton"),
                        cell_bounds(unique(cells[c("cell_id", "lat", "lng")]), 1), TRUE)
stopifnot("zone_tiles" %in% unlist(tiles$x$calls[[2]]$args))                               # squares are drawn in the low pane
# highlight: a ring on the selected incident, in its own group; cleared when there is none
hl <- highlight_incident(leaflet::leaflet(), inc[1, ])
stopifnot(identical(methods_of(hl), c("clearGroup", "addCircleMarkers")),
          identical(hl$x$calls[[1]]$args[[1]], "selected_incident"), hl$x$calls[[2]]$args[[1]] == -37.05, hl$x$calls[[2]]$args[[2]] == 144.25)
stopifnot(identical(methods_of(highlight_incident(leaflet::leaflet(), inc[0, ])), "clearGroup"),
          identical(methods_of(highlight_incident(leaflet::leaflet(), NULL)), "clearGroup"),
          identical(methods_of(highlight_incident(leaflet::leaflet(), inc[3, ])), "clearGroup"))   # no coordinates
shiny::testServer(app_server(c(data, list(cell_times = cells, turnout_area = ta, incidents = transform(inc, incident = c("a", "d", "n"))))), {
  do.call(session$setInputs, c(defaults, list(excluded = NULL, outline_contested = TRUE, incident = "a")))
  session$setInputs(zone_map_bounds = list(north = -37, south = -37.2, east = 144.4, west = 144.1))
  session$setInputs(incident = "d")                                                          # changing the pick re-rings without error
  session$setInputs(incident = "n")                                                          # an incident without coordinates just clears
})
shiny::testServer(app_server(c(data, list(cell_times = cells, turnout_area = ta))), {
  do.call(session$setInputs, c(defaults, list(excluded = NULL, outline_contested = TRUE)))
  stopifnot(grepl("Dashed outline: CFA Chewton brigade primary turnout area", output$zone_note$html))
})
stopifnot(!grepl("official_zones", as.character(app_ui())))                              # the upload is gone

# any brigade can be home: Castlemaine here, so no Chewton text should appear anywhere
other <- list(comparison = rbind(
  mk("a", c(Castlemaine = 5, Harcourt = 8), "Harcourt", "2026-11-10 10:00:00"),
  mk("d", c(Castlemaine = 15, Harcourt = 8), "Harcourt", "2026-11-14 10:00:00")),
  stations = data.frame(station = c("Castlemaine", "Harcourt"), lat = c(-37.0, -37.1), lng = c(144.3, 144.2)),
  points = data.frame(incident = c("a", "d"), lat = -37.05, lng = 144.25),
  polylines = data.frame(event = character(), station = character(), polyline = character()))
shiny::testServer(app_server(other, "Castlemaine", 10), {
  do.call(session$setInputs, defaults)
  stopifnot(grepl("Castlemaine would have", output$headline),
            !grepl("Chewton", output$headline), nrow(verdicts()) == 2)
  stopifnot(grepl("Castlemaine first", output$kpis$html), !grepl("Chewton", output$kpis$html))
  tab <- table_for_display(verdicts(), "Castlemaine")
  stopifnot("Castlemaine ETA (min)" %in% names(tab), "Castlemaine first" %in% tab$Verdict, !any(grepl("Chewton", names(tab))))
  dt <- incidents_datatable(verdicts(), "Castlemaine")$x
  stopifnot("Castlemaine ETA (min)" %in% names(dt$data))
  session$setInputs(incident = "a")
  stopifnot(grepl("Castlemaine", output$detail))
})
ui_html <- as.character(app_ui("Castlemaine", 10))
stopifnot(grepl("Castlemaine CFA: would we have been quicker?", ui_html, fixed = TRUE), !grepl("Chewton", ui_html), grepl("within 10 km of Castlemaine", ui_html))
stopifnot(!grepl("Chewton", paste(limits_text("Castlemaine", 10), collapse = " ")))
lm <- base_map(other$stations, "Castlemaine")$x$calls
stopifnot(any(grepl("Castlemaine first", unlist(lm), fixed = TRUE)), !any(grepl("Chewton", unlist(lm))))
stopifnot(grepl("Castlemaine ETA", incident_popup(incident_verdicts(other$comparison, "Castlemaine"), "Castlemaine")[1]))

# the UI builds
stopifnot(inherits(app_ui(), "shiny.tag.list") || inherits(app_ui(), "shiny.tag"))
cat("app tests passed\n")

# ---- location editing: only offered with an editor; saving swaps in the reloaded data
stopifnot(!grepl("Edit location", incident_popup(incident_verdicts(comparison, "Chewton"), "Chewton")[1]),
          grepl("edit_incident", incident_popup(incident_verdicts(comparison, "Chewton"), "Chewton", editable = TRUE)[1], fixed = TRUE))
saved <- NULL; added <- NULL
editor <- list(
  geocode = function(address) list(lat = -37.04, lng = 144.26),
  add_alert = function(message, time) {
    added <<- list(message = message, time = time)
    more <- data
    more$comparison <- rbind(comparison, mk("n", c(Chewton = 5, Castlemaine = 8), "Castlemaine", "2026-11-12 10:00:00"))
    more$incidents <- rbind(inc_df, transform(inc_df[1, ], incident = "n"))
    more$points <- rbind(data$points, data.frame(incident = "n", lat = -37.05, lng = 144.25))
    more
  },
  save = function(event, lat, lng) {
    saved <<- list(event = event, lat = lat, lng = lng)
    moved <- data; moved$points$lat[moved$points$incident == event] <- lat; moved$points$lng[moved$points$incident == event] <- lng
    moved
  })
inc_df <- data.frame(incident = c("a", "d", "x"), lat = -37.05, lng = 144.25, event_time = as.POSIXct("2026-11-10 10:00:00", tz = tzm),
                     incident_address = "ADDR", paged = "Castlemaine")
shiny::testServer(app_server(c(data, list(incidents = inc_df)), editor = editor), {
  do.call(session$setInputs, defaults)
  session$setInputs(incident = "a", edit_incident = "a")
  session$setInputs(edit_save = 1)                                         # nothing chosen yet: refused
  stopifnot(is.null(saved))
  session$setInputs(edit_map_click = list(lat = -30, lng = 144.25), edit_save = 2)   # far from every station: refused
  stopifnot(is.null(saved))
  session$setInputs(edit_map_click = list(lat = -37.02, lng = 144.27), edit_save = 3)
  stopifnot(identical(saved, list(event = "a", lat = -37.02, lng = 144.27)),
            current()$points$lat[current()$points$incident == "a"] == -37.02)
  # adding a missed pager message: a bad time is refused; a good one reaches the editor
  session$setInputs(add_message = "@@ALERT x", add_date = as.Date("2026-11-10"), add_time = "25:99", add_save = 1)
  stopifnot(is.null(added))
  session$setInputs(add_time = "14:35", add_save = 2)
  stopifnot(identical(added$message, "@@ALERT x"), added$time == as.POSIXct("2026-11-10 14:35:00", tz = tzm))
  session$setInputs(complete_only = FALSE)
  stopifnot("n" %in% verdicts()$incident)
})
shiny::testServer(app_server(c(data, list(incidents = inc_df))), {              # deployed app: no editor, so edits are ignored
  do.call(session$setInputs, defaults)
  session$setInputs(incident = "a", edit_incident = "a", edit_map_click = list(lat = -37.02, lng = 144.27), edit_save = 1)
  stopifnot(identical(current()$points, data$points))
  session$setInputs(add_message = "@@ALERT x", add_date = as.Date("2026-11-10"), add_time = "14:35", add_save = 1)
  stopifnot(identical(current()$points, data$points))
})
message("editor tests passed")
