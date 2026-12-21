# Run: Rscript tests/test_config.R   (no network)
for (f in list.files("R", full.names = TRUE)) source(f)

stations <- tempfile(fileext = ".csv")
write.csv(data.frame(station = c("Chewton", "Castlemaine", "Harcourt", "Maldon"), code = NA,
                     address = c("a", "b", "c", "d"), lat = NA_real_, lng = NA_real_), stations, row.names = FALSE)
write_cfg <- function(text) { p <- tempfile(fileext = ".yml"); writeLines(text, p); p }
read_cfg <- function(text) read_brigade_config(write_cfg(text), stations)
msg <- function(text) tryCatch(read_cfg(text), error = conditionMessage)

# a valid config, with defaults filled in
cfg <- read_cfg(c("home: Castlemaine", "neighbours: [Chewton, Harcourt]", "zone_radius_km: 8"))
stopifnot(cfg$home == "Castlemaine", identical(cfg$neighbours, c("Chewton", "Harcourt")), cfg$zone_radius_km == 8,
          cfg$grid_radius_km == 25, cfg$database == "data/cfa_routes.sqlite", length(cfg$pager_codes) == 0)
stopifnot(identical(config_stations(cfg, stations)$station, c("Castlemaine", "Chewton", "Harcourt")))   # home first, Maldon left out

# neighbours may be written as a list or one per line
stopifnot(identical(read_cfg(c("home: Chewton", "neighbours:", "  - Harcourt", "  - Maldon"))$neighbours, c("Harcourt", "Maldon")))

# mistakes are named
stopifnot(grepl("not in config/stations.csv: Nowhere", msg(c("home: Chewton", "neighbours: [Nowhere]"))))
stopifnot(grepl("not in config/stations.csv: Gone", msg(c("home: Gone", "neighbours: [Harcourt]"))))
stopifnot(grepl("can't also be a neighbour", msg(c("home: Chewton", "neighbours: [Chewton, Harcourt]"))))
stopifnot(grepl("at least one neighbour", msg(c("home: Chewton"))))
stopifnot(grepl("`home`", msg(c("neighbours: [Harcourt]"))))
stopifnot(grepl("listed twice: Harcourt", msg(c("home: Chewton", "neighbours: [Harcourt, Harcourt]"))))
stopifnot(grepl("zone_radius_km", msg(c("home: Chewton", "neighbours: [Harcourt]", "zone_radius_km: -1"))))
stopifnot(grepl("not found", tryCatch(read_brigade_config(tempfile(), stations), error = conditionMessage)))

# CFA_DB overrides the config's database
stopifnot(config_database(list(database = "x.sqlite")) == "x.sqlite")
Sys.setenv(CFA_DB = "y.sqlite"); stopifnot(config_database(list(database = "x.sqlite")) == "y.sqlite"); Sys.unsetenv("CFA_DB")

# the shipped config is valid and matches the stations file
shipped <- read_brigade_config()
stopifnot(shipped$home == "Chewton", length(shipped$neighbours) > 0, nrow(config_stations(shipped)) == 1 + length(shipped$neighbours))

# verdict labels and headline use the home brigade's name
stopifnot(identical(verdict_text(c("Home first", "Within margin", "Home paged"), "Castlemaine"),
                    c("Castlemaine first", "Within margin", "Castlemaine paged")))
stopifnot(grepl("Castlemaine would have", headline(list(comparable = 2, first = 1, within_margin = 0, beats_some = 1, slower = 1,
                                                           median_minutes_ahead = 1), 2, "Castlemaine")))
cat("config tests passed\n")
