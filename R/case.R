# The case for Chewton: pure functions over the comparison table from
# db_read_comparison(). No I/O, no Shiny.

verdict_levels <- c("Within margin", "Outside margin", "Chewton paged", "No comparison")

# Classify one incident. `rows` are its station rows from the comparison table.
# Times are Google's predicted car times, scaled by `speed_factor`; `handicap_min`
# is extra time added to Chewton only (turnout delay); `margin_min` is how close
# Chewton's arrival must be to a paged brigade's, ahead or behind, to count as
# "within margin". One brigade is enough, not just the first to arrive: the
# estimates are uncertain, so this shows how many responders Chewton can't be
# told apart from.
incident_verdict <- function(rows, home, speed_factor, handicap_min, margin_min) {
  eta <- rows$duration_traffic_min / speed_factor
  is_home <- rows$station == home
  chewton_paged <- any(is_home & rows$station_paged %in% TRUE)
  chewton <- if (any(is_home & !is.na(eta))) eta[is_home & !is.na(eta)][1] + handicap_min else NA_real_
  paged <- !is_home & rows$station_paged %in% TRUE & !is.na(eta)
  paged_eta <- sort(setNames(eta[paged], rows$station[paged]))

  has_comparison <- !is.na(chewton) && length(paged_eta) > 0
  gap <- paged_eta - chewton                             # positive: Chewton arrives earlier
  nearest <- if (has_comparison) which.min(abs(gap)) else NA_integer_
  n_within <- if (has_comparison) sum(abs(gap) <= margin_min) else NA_integer_
  verdict <- if (chewton_paged) "Chewton paged"
    else if (!has_comparison) "No comparison"
    else if (n_within > 0) "Within margin"
    else "Outside margin"

  data.frame(
    incident = rows$incident[1], event_time = rows$event_time[1],
    incident_address = rows$incident_address[1], paged = rows$paged[1], n_paged = rows$n_paged[1],
    n_compared = length(paged_eta) + chewton_paged,
    complete = (length(paged_eta) + chewton_paged) >= rows$n_paged[1],
    chewton_eta = chewton, chewton_km = rows$distance_km[is_home][1],
    nearest_paged = if (has_comparison) names(paged_eta)[nearest] else NA_character_,
    nearest_paged_eta = if (has_comparison) paged_eta[[nearest]] else NA_real_,
    nearest_gap_min = if (has_comparison) gap[[nearest]] else NA_real_,   # positive: Chewton earlier
    n_within_margin = n_within,
    beats_some = has_comparison && chewton < max(paged_eta),   # arrives before at least one paged brigade
    chewton_rank = if (has_comparison) 1L + sum(paged_eta < chewton) else NA_integer_,
    paged_etas = paste(sprintf("%s %.1f", names(paged_eta), paged_eta), collapse = ", "),
    verdict = factor(verdict, levels = verdict_levels),
    stringsAsFactors = FALSE
  )
}

# One row per incident, newest first.
incident_verdicts <- function(comparison, home = "Chewton", speed_factor = 1,
                              handicap_min = 0, margin_min = 2) {
  if (nrow(comparison) == 0) return(NULL)
  per_incident <- lapply(split(comparison, comparison$incident), incident_verdict,
                         home, speed_factor, handicap_min, margin_min)
  verdicts <- do.call(rbind, unname(per_incident))
  verdicts[order(verdicts$event_time, decreasing = TRUE), ]
}

# Counts over the incidents where a Chewton-vs-paged comparison exists.
case_summary <- function(verdicts) {
  comparable <- verdicts[verdicts$verdict %in% c("Within margin", "Outside margin"), ]
  v <- comparable$verdict
  list(
    incidents = nrow(verdicts),
    comparable = nrow(comparable),
    chewton_paged = sum(verdicts$verdict == "Chewton paged"),
    beats_some = sum(comparable$beats_some),
    within_margin = sum(v == "Within margin"),
    outside_margin = sum(v == "Outside margin"),
    median_gap_min = if (nrow(comparable)) median(abs(comparable$nearest_gap_min)) else NA_real_
  )
}

# Plain-English summary of case_summary(), stating the limits as well as the wins.
headline <- function(summary, margin_min) {
  if (summary$comparable == 0) return("No incidents with a Chewton-versus-paged comparison yet.")
  pct <- function(n) sprintf("%d of %d (%.0f%%)", n, summary$comparable, 100 * n / summary$comparable)
  sprintf(paste0(
    "Across %d incidents where Chewton was not paged: Chewton would have arrived ahead of at least one ",
    "paged brigade in %s. Its estimated arrival was within %g min of at least one paged brigade's in %s, ",
    "and more than %g min from every paged brigade's in %s. ",
    "Median gap to the closest paged brigade: %.1f min."),
    summary$comparable, pct(summary$beats_some), margin_min, pct(summary$within_margin), margin_min,
    pct(summary$outside_margin), summary$median_gap_min)
}

# Station-by-station table for one incident, scaled the same way as the verdicts.
incident_detail <- function(comparison, incident, home = "Chewton", speed_factor = 1, handicap_min = 0) {
  rows <- comparison[comparison$incident == incident, ]
  eta <- rows$duration_traffic_min / speed_factor + ifelse(rows$station == home, handicap_min, 0)
  out <- data.frame(Brigade = rows$station,
                    Paged = ifelse(rows$station_paged %in% TRUE, "Yes", "No"),
                    `ETA (min)` = eta, `Distance (km)` = rows$distance_km,
                    `Traffic delay (min)` = rows$traffic_delay_min, check.names = FALSE)
  out[order(out$`ETA (min)`), ]
}

# Lines to draw for one incident: Chewton's route and each paged brigade's. Uses
# stored road geometry when present, else a straight line (flagged `straight`).
route_paths <- function(incident, comparison, stations, incident_point, polylines, home = "Chewton") {
  rows <- comparison[comparison$incident == incident & !is.na(comparison$duration_traffic_min) &
                       (comparison$station == home | comparison$station_paged %in% TRUE), ]
  one_path <- function(station, role) {
    encoded <- polylines$polyline[polylines$event == incident & polylines$station == station]
    from <- stations[stations$station == station, ]
    pts <- if (length(encoded)) decode_polyline(encoded[1]) else
      data.frame(lat = c(from$lat, incident_point$lat), lng = c(from$lng, incident_point$lng))
    list(station = station, role = role, straight = !length(encoded), points = pts)
  }
  Map(one_path, rows$station, ifelse(rows$station == home, "chewton", "paged"), USE.NAMES = FALSE)
}
