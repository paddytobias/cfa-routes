# Human corrections to where an incident is. They live in config/corrections.csv (event, lat, lng),
# which is committed, so they survive the daily update and a rebuilt database. Editing is only
# offered when the app runs locally with CFA_EDIT=1 and a Google key (see edit_enabled()).

correction_radius_km <- 50   # a corrected point must be within this distance of a station

read_corrections <- function(path = "config/corrections.csv") {
  empty <- data.frame(event = character(), lat = numeric(), lng = numeric())
  if (!file.exists(path)) return(empty)
  out <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = c(event = "character"))
  if (nrow(out) == 0) empty else out[c("event", "lat", "lng")]
}

# Add or replace the correction for `event`.
write_correction <- function(path, event, lat, lng) {
  all <- read_corrections(path)
  all <- rbind(all[all$event != event, ], data.frame(event = event, lat = lat, lng = lng))
  utils::write.csv(all[order(all$event), ], path, row.names = FALSE)
  invisible(all)
}

# Why `lat`/`lng` can't be used for an incident, or NULL when it can.
correction_problem <- function(lat, lng, stations, max_km = correction_radius_km) {
  if (!is.numeric(lat) || !is.numeric(lng) || length(lat) != 1 || length(lng) != 1 || !is.finite(lat) || !is.finite(lng)) {
    return("Pick a point on the map first.")
  }
  nearest <- min(haversine_m(lat, lng, stations$lat, stations$lng)) / 1000
  if (nearest > max_km) sprintf("That point is %.0f km from the nearest station; pick one within %g km.", nearest, max_km)
}

# Put `corrections` into the database: incidents whose stored point differs are moved and have
# their routes and failure counts cleared, so the next route_pending() routes them afresh.
# Returns the events changed.
apply_corrections <- function(con, corrections) {
  changed <- character()
  for (i in seq_len(nrow(corrections))) {
    ev <- corrections$event[i]
    cur <- DBI::dbGetQuery(con, "SELECT lat, lng FROM incidents WHERE event = ?", params = list(ev))
    if (nrow(cur) == 0) next
    if (!is.na(cur$lat) && !is.na(cur$lng) && abs(cur$lat - corrections$lat[i]) < 1e-6 && abs(cur$lng - corrections$lng[i]) < 1e-6) next
    DBI::dbExecute(con, "UPDATE incidents SET lat = ?, lng = ? WHERE event = ?",
                   params = list(corrections$lat[i], corrections$lng[i], ev))
    DBI::dbExecute(con, "DELETE FROM routes WHERE event = ?", params = list(ev))
    DBI::dbExecute(con, "DELETE FROM failures WHERE kind IN ('route', 'polyline') AND key LIKE ? ESCAPE '\\'",
                   params = list(paste0(gsub("([\\\\%_])", "\\\\\\1", ev), "|%")))
    changed <- c(changed, ev)
  }
  changed
}

# Save a correction, then re-route the incident from every station and fetch its road geometry.
correct_incident <- function(con, client, event, lat, lng, home, path = "config/corrections.csv") {
  problem <- correction_problem(lat, lng, db_read_stations(con))
  if (!is.null(problem)) stop(problem, call. = FALSE)
  if (!event %in% DBI::dbGetQuery(con, "SELECT event FROM incidents")$event) stop("Unknown incident.", call. = FALSE)
  write_correction(path, event, lat, lng)
  apply_corrections(con, read_corrections(path))
  route_pending(con, client, 1L, home, with_elevation = FALSE, only = event)
  backfill_polylines(con, client, home)
  invisible(event)
}

# Corrections are only possible when the app runs locally on purpose: CFA_EDIT=1 and a Google
# key. deploy.R bundles neither, so the deployed app is always read-only.
edit_enabled <- function() identical(Sys.getenv("CFA_EDIT"), "1") && nzchar(Sys.getenv("GOOGLE_MAPS_API_KEY"))

# The editor the app is given in edit mode: how to geocode a search, how to save a correction and
# how to add a missed pager message. Both saves return the reloaded data.
make_editor <- function(cfg) {
  client <- google_client(google_key())
  list(
    geocode = function(address) parse_geocode(client$geocode(address)),
    save = function(event, lat, lng) {
      con <- db_connect(config_database(cfg))
      on.exit(DBI::dbDisconnect(con))
      correct_incident(con, client, event, lat, lng, cfg$home)
      load_case_data(con, cfg)
    },
    add_alert = function(message, time) {
      con <- db_connect(config_database(cfg))
      on.exit(DBI::dbDisconnect(con))
      add_manual_alert(con, client, message, time, cfg$home)
      load_case_data(con, cfg)
    }
  )
}
