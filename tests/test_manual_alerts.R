# Run: Rscript tests/test_manual_alerts.R   (in-memory SQLite; no network, no API key)
for (f in list.files("R", full.names = TRUE)) source(f)
tzm <- "Australia/Melbourne"

msg <- "@@ALERT CMAI6 G&SC1 STRUCTURE FIRE 12 MAIN RD CASTLEMAINE SVC 1 A1 (123) F CCMAI CHARC F261234567"
when <- as.POSIXct("2026-11-10 14:35:00", tz = tzm)

# parsing: whitespace is tidied, non-alerts are refused
a <- manual_alert(paste0("  ", gsub(" ", "  ", msg), "\n"), when)
stopifnot(a$event == "F261234567", a$time == when, a$turnout == "CCMAI CHARC", grepl("CASTLEMAINE", a$address_guess))
stopifnot(inherits(try(manual_alert("hello there", when), silent = TRUE), "try-error"))

# time field
stopifnot(identical(parse_page_time(as.Date("2026-11-10"), "14:35"), when),
          identical(parse_page_time(as.Date("2026-11-10"), "9.05"), as.POSIXct("2026-11-10 09:05:00", tz = tzm)),
          is.null(parse_page_time(as.Date("2026-11-10"), "25:00")), is.null(parse_page_time(as.Date("2026-11-10"), "")))

# storage: written once per event (a second write replaces), applied to the database idempotently
path <- tempfile(fileext = ".csv")
stopifnot(nrow(read_manual_alerts(path)) == 0)
write_manual_alert(path, msg, when)
write_manual_alert(path, msg, when + 60)
stored <- read_manual_alerts(path)
stopifnot(nrow(stored) == 1, stored$time == "2026-11-10 14:36:00")
con <- db_connect(":memory:")
stopifnot(apply_manual_alerts(con, path) == 1, apply_manual_alerts(con, path) == 0)
inc <- db_read_incidents(con)
stopifnot(nrow(inc) == 1, inc$incident == "F261234567", inc$paged == "CCMAI, CHARC", inc$event_time == when + 60)

# an event the feed already has is refused, and nothing is written
stopifnot(inherits(try(add_manual_alert(con, NULL, msg, when, "Chewton", path = tempfile()), silent = TRUE), "try-error"))
cat("manual alert tests passed\n")
