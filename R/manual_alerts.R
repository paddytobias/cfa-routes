# Pager messages PagerMon missed, added by hand. They live in config/manual_alerts.csv (time,
# message), which is committed, so they survive the daily update and a rebuilt database. Adding
# one is only offered in local edit mode (see edit_enabled()), like location corrections.

read_manual_alerts <- function(path = "config/manual_alerts.csv") {
  empty <- data.frame(time = character(), message = character())
  if (!file.exists(path)) return(empty)
  out <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  if (nrow(out) == 0) empty else out[c("time", "message")]
}

# Parse a pasted message into one alert row shaped like parse_alerts() plus address_guess.
# Errors if it isn't a CFA alert, so only alert text is ever stored.
manual_alert <- function(message, time) {
  message <- trimws(gsub("\\s+", " ", message))
  alert <- parse_alert(list(message = message, timestamp = as.numeric(time)))
  if (is.null(alert)) {
    stop("That doesn't look like a CFA alert. Paste the whole message, starting with @@ALERT and ending with the event number (F...).", call. = FALSE)
  }
  alert$address_guess <- incident_address(alert$location_text)
  alert
}

# The time field is "HH:MM" on the given date, in Melbourne. NULL when it isn't a time.
parse_page_time <- function(date, hhmm, tz = "Australia/Melbourne") {
  hit <- regmatches(trimws(hhmm), regexec("^([01]?\\d|2[0-3])[:.]([0-5]\\d)$", trimws(hhmm)))[[1]]
  if (length(hit) == 0 || length(date) != 1 || is.na(date)) return(NULL)
  as.POSIXct(sprintf("%s %02d:%s:00", format(date), as.integer(hit[2]), hit[3]), tz = tz)
}

# Add or replace the stored message for its event.
write_manual_alert <- function(path, message, time) {
  alert <- manual_alert(message, time)
  all <- read_manual_alerts(path)
  all <- all[!vapply(all$message, function(m) identical(manual_alert(m, Sys.time())$event, alert$event), NA), ]
  all <- rbind(all, data.frame(time = format(time, "%Y-%m-%d %H:%M:%S"), message = trimws(gsub("\\s+", " ", message))))
  utils::write.csv(all[order(all$time), ], path, row.names = FALSE)
  invisible(alert)
}

# Put the stored messages into the database. Events already there are left alone.
# Returns the number added.
apply_manual_alerts <- function(con, path = "config/manual_alerts.csv", tz = "Australia/Melbourne") {
  stored <- read_manual_alerts(path)
  if (nrow(stored) == 0) return(0L)
  alerts <- do.call(rbind, Map(function(time, message) manual_alert(message, as.POSIXct(time, tz = tz)),
                               stored$time, stored$message))
  db_add_incidents(con, alerts)
}

# Save a missed message, then route the new incident from every station and fetch its road geometry.
add_manual_alert <- function(con, client, message, time, home, path = "config/manual_alerts.csv") {
  alert <- manual_alert(message, time)
  if (alert$event %in% DBI::dbGetQuery(con, "SELECT event FROM incidents")$event) {
    stop(sprintf("%s is already in the history.", alert$event), call. = FALSE)
  }
  write_manual_alert(path, message, time)
  apply_manual_alerts(con, path)
  apply_corrections(con, read_corrections())
  route_pending(con, client, 1L, home, with_elevation = FALSE, only = alert$event)
  backfill_polylines(con, client, home)
  invisible(alert$event)
}
