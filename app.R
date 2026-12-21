# Run with:  shiny::runApp()   (from this folder)
# Reads config/brigade.yml (or the file named in CFA_CONFIG) for the home brigade and its
# neighbours, and the database it names (or the file named in the CFA_DB environment variable).

for (f in list.files("R", full.names = TRUE)) source(f)

cfg <- read_brigade_config()

data <- local({
  con <- db_connect(config_database(cfg))
  on.exit(DBI::dbDisconnect(con))
  load_case_data(con, cfg)
})

# Corrections are only offered locally: CFA_EDIT=1 and a Google key, neither of which is deployed.
editor <- if (edit_enabled()) make_editor(cfg)
if (is.null(editor) && identical(Sys.getenv("CFA_EDIT"), "1")) message("CFA_EDIT=1 but GOOGLE_MAPS_API_KEY is not set; location editing is off.")

shiny::shinyApp(app_ui(cfg$home, cfg$zone_radius_km), app_server(data, cfg$home, cfg$zone_radius_km, editor))
