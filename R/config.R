# Backend configuration: which brigade is "home" and which neighbours it is compared
# with. Read from config/brigade.yml (or the file named in CFA_CONFIG), never from the
# Shiny UI.

config_defaults <- list(
  database = "data/cfa_routes.sqlite", turnout_area = "data/turnout_area.geojson",
  zone_radius_km = 12, grid_radius_km = 25,
  pager_codes = character(), feed_searches = character(),
  exclude_locations = "\\b(FWY|FREEWAY)\\b"
)

# Read and check the config. `stations_path` is the directory of stations it picks from.
read_brigade_config <- function(path = Sys.getenv("CFA_CONFIG", "config/brigade.yml"),
                                stations_path = "config/stations.csv") {
  if (!file.exists(path)) stop(sprintf("Brigade config %s not found.", path), call. = FALSE)
  cfg <- yaml::read_yaml(path)
  cfg <- utils::modifyList(config_defaults, cfg)
  cfg$neighbours <- as.character(unlist(cfg$neighbours))
  cfg$pager_codes <- as.character(unlist(cfg$pager_codes))
  cfg$feed_searches <- as.character(unlist(cfg$feed_searches))
  validate_brigade_config(cfg, utils::read.csv(stations_path, stringsAsFactors = FALSE)$station)
  cfg
}

validate_brigade_config <- function(cfg, known) {
  fail <- function(...) stop(sprintf(...), call. = FALSE)
  if (!is.character(cfg$home) || length(cfg$home) != 1 || !nzchar(cfg$home)) fail("Config: `home` must be one station name.")
  if (length(cfg$neighbours) == 0) fail("Config: list at least one neighbour under `neighbours`.")
  if (anyDuplicated(cfg$neighbours)) fail("Config: neighbour listed twice: %s.", paste(cfg$neighbours[duplicated(cfg$neighbours)], collapse = ", "))
  if (cfg$home %in% cfg$neighbours) fail("Config: %s is the home brigade, so it can't also be a neighbour.", cfg$home)
  unknown <- setdiff(c(cfg$home, cfg$neighbours), known)
  if (length(unknown)) fail("Config: not in config/stations.csv: %s. Add them there first.", paste(unknown, collapse = ", "))
  for (key in c("zone_radius_km", "grid_radius_km")) {
    if (!is.numeric(cfg[[key]]) || length(cfg[[key]]) != 1 || cfg[[key]] <= 0) fail("Config: `%s` must be a positive number.", key)
  }
  invisible(cfg)
}

# The home brigade followed by its neighbours, as rows of config/stations.csv.
config_stations <- function(cfg, stations_path = "config/stations.csv") {
  all <- utils::read.csv(stations_path, stringsAsFactors = FALSE)
  all[match(c(cfg$home, cfg$neighbours), all$station), ]
}

# The database file: CFA_DB wins over the config.
config_database <- function(cfg) Sys.getenv("CFA_DB", cfg$database)
