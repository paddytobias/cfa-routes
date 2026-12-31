# Shiny UI and server. The server is a function of the data, so it can be tested
# without a database (see tests/test_app.R).

# On the turnout zones map, a square is outlined as contested when the home brigade is within this
# many minutes of the next brigade.
zone_margin_min <- 2

limits_text <- function(home, radius_km) list(
  "Times are Google's predicted travel times for the same weekday and time of day next week, not the traffic on the night. They are for ordinary cars at legal speeds, not a fire appliance with lights and sirens (use the speed factor to adjust).",
  sprintf("Times run from each station to the incident. They exclude time to get crews to the station and the truck out. Use the turnout slider to see whether %s's lead survives a delay that others don't have.", home),
  "Only the home brigade and its neighbours named in config/brigade.yml can be compared. If a paged brigade isn't one of them, the comparison is incomplete and is hidden by default.",
  sprintf("%s's pager may not be on the feed these incidents come from, so incidents where only %s was paged may not be in the data. The incidents shown are ones where neighbouring brigades were paged, which are mostly in their areas. They are not a random sample of the district.", home, home),
  sprintf("The list shows every incident, including those where %s would have been slower.", home),
  sprintf("The turnout zones map shows squares within %g km of %s and uses free-flow car times to the nearest road from the centre of each 1 km square, with no traffic. Squares in bush or off the road network are placed at the nearest road, so they can look more reachable than they are.", radius_km, home),
  sprintf("Only the brigades in config/brigade.yml compete on the zone map. Near the edge of the district a brigade that isn't listed may be closer than any shown, so %s's first and second zones are overstated there. These zones follow travel time alone, not CFA's actual pager rules.", home)
)

app_theme <- function() {
  bslib::bs_theme(
    version = 5, preset = "shiny", primary = "#B30000",
    base_font = bslib::font_google("Inter", local = FALSE),
    heading_font = bslib::font_google("Inter", wght = c(600, 700), local = FALSE)
  ) |>
    bslib::bs_add_rules("
      .bslib-value-box .value-box-title { font-size: .8rem; text-transform: uppercase; letter-spacing: .05em; opacity: .9; }
      .bslib-value-box .value-box-value { font-weight: 700; }
      .kpi-note { font-size: .85rem; color: var(--bs-secondary-color); margin: 0 0 .25rem; }
      .card { border: 0; box-shadow: 0 1px 3px rgba(0,0,0,.08), 0 1px 2px rgba(0,0,0,.06); }
      .card-header { font-weight: 600; background: transparent; }
      #map { min-height: 320px; max-height: 520px; }
      .table-responsive td, .table-responsive th { white-space: nowrap; }
      @media (max-width: 575.98px) {
        .navbar-brand { font-size: 1rem; white-space: normal; }
        .bslib-page-dashboard { padding: .5rem; }
        .bslib-value-box .value-box-showcase { display: none; }
        .bslib-value-box .value-box-value { font-size: 1.5rem; }
        .bslib-value-box .value-box-title { font-size: .7rem; }
        .bslib-value-box p { font-size: .75rem; margin-bottom: 0; }
        .card-body { padding: .75rem; }
      }
    ")
}

# Dashboard widgets for case_summary(): one value box per headline figure.
kpi_boxes <- function(s, home = "Home") {
  pct <- function(n) if (s$comparable) sprintf("%.0f%%", 100 * n / s$comparable) else "–"
  box <- function(title, value, sub, bg, icon, fg = "#FFFFFF") bslib::value_box(
    title = title, value = value, shiny::p(sub), showcase = shiny::icon(icon),
    theme = bslib::value_box_theme(bg = bg, fg = fg), height = "auto")
  bslib::layout_column_wrap(
    width = "150px", fill = FALSE,
    box("Incidents compared", s$comparable, if (s$home_paged > 0) sprintf("%d where %s was paged", s$home_paged, home) else "with a paged brigade to compare", "#343A40", "list-check"),
    box(verdict_text("Home first", home), pct(s$first), sprintf("%d of %d incidents", s$first, s$comparable), verdict_colours[["Home first"]], "trophy"),
    box("Ahead of some", pct(s$beats_some), "beats at least one paged brigade", verdict_colours[["Ahead of some paged"]], "ranking-star", "#000000"),
    box("Incidents ahead", s$beats_some, sprintf("of %d where %s would beat at least one paged brigade", s$comparable, home), "#198754", "hashtag"),
    box("Median difference", if (is.na(s$median_minutes_ahead)) "–" else sprintf("%+.1f min", s$median_minutes_ahead),
        sprintf("to first paged (+ = %s earlier)", home), "#6C757D", "clock")
  )
}

app_ui <- function(home = "Chewton", radius_km = zone_radius_km) {
  bslib::page_navbar(
    title = sprintf("%s CFA: would we have been quicker?", home),
    theme = app_theme(),
    fillable = "All incidents",
    sidebar = bslib::sidebar(
      width = 320,
      shiny::selectInput("incident", "Incident (or click a marker)", choices = NULL),
      shiny::hr(),
      shiny::sliderInput("handicap", sprintf("Extra time for %s to turn out (min)", home), 0, 10, 0, step = 0.5),
      shiny::sliderInput("speed", "Speed factor, all brigades (0.9 = trucks 10% slower than Google's car time)", 0.6, 1.2, 0.9, step = 0.05),
      shiny::checkboxInput("include_home_paged", sprintf("Include incidents where %s was paged", home), TRUE),
      shiny::checkboxInput("complete_only", "Only incidents where every paged brigade could be compared", FALSE),
      shiny::uiOutput("add_button"),
      shiny::downloadButton("download", "Download table (CSV)", class = "btn-outline-primary")
    ),
    bslib::nav_panel(
      "Overview", icon = shiny::icon("map-location-dot"), class = "bslib-page-dashboard",
      shiny::uiOutput("kpis"),
      bslib::card(
        bslib::card_header("Map"),
        full_screen = TRUE,
        leaflet::leafletOutput("map", height = "65vh")
      ),
      bslib::card(bslib::card_header("Selected incident"),
                  shiny::div(class = "table-responsive", shiny::tableOutput("detail")),
                  shiny::uiOutput("edit_button"))
    ),
    bslib::nav_panel(
      "Turnout zones", icon = shiny::icon("bullseye"), class = "bslib-page-dashboard",
      bslib::card(
        bslib::card_header(sprintf("Where would %s be first or second on scene?", home)),
        full_screen = TRUE,
        shiny::uiOutput("zone_note"),
        shiny::checkboxInput("outline_contested", sprintf("Outline squares where %s is within %g min of the next brigade", home, zone_margin_min), TRUE),
        shiny::checkboxGroupInput("excluded", "Brigades unable to respond", choices = NULL, inline = TRUE),
        leaflet::leafletOutput("zone_map", height = "65vh")
      )
    ),
    bslib::nav_panel(
      "All incidents", icon = shiny::icon("table-list"), class = "bslib-page-dashboard",
      bslib::card(bslib::card_header("All incidents"), full_screen = TRUE,
                  DT::DTOutput("table"))
    ),
    bslib::nav_panel(
      "About", icon = shiny::icon("circle-info"), class = "bslib-page-dashboard",
      bslib::card(
        bslib::card_header("How to read this, and its limits"),
        shiny::tags$p("On the map, a thick red line is the home brigade's route and thin blue lines are the brigades that were paged. Dashed lines are straight-line placeholders where road geometry hasn't been stored."),
        do.call(shiny::tags$ul, lapply(limits_text(home, radius_km), shiny::tags$li))
      )
    )
  )
}

eta_col <- function(home) sprintf("%s ETA (min)", home)

table_for_display <- function(v, home = "Home") {
  v <- v[order(-v$minutes_ahead, na.last = TRUE), ]
  out <- data.frame(
    When = format(v$event_time, "%a %d %b %H:%M"), Incident = v$incident_address, Paged = v$paged,
    `HOME_ETA` = v$home_eta, `First paged` = ifelse(is.na(v$first_paged), NA, sprintf("%s (%.1f min)", v$first_paged, v$first_paged_eta)),
    `Minutes ahead` = v$minutes_ahead, Verdict = verdict_text(v$verdict, home), check.names = FALSE
  )
  names(out)[names(out) == "HOME_ETA"] <- eta_col(home)
  out
}

# Searchable, sortable version of the table. "When" is text, so a hidden epoch column
# drives its sort order; the table opens newest first.
incidents_datatable <- function(v, home = "Home") {
  tab <- table_for_display(v, home)
  tab$`Sort key` <- as.numeric(v$event_time[order(-v$minutes_ahead, na.last = TRUE)])
  key <- ncol(tab) - 1L  # 0-based index for DataTables
  DT::datatable(
    tab, rownames = FALSE, fillContainer = TRUE, class = "table table-striped table-sm", options = list(
      order = list(list(0L, "desc")),
      columnDefs = list(
        list(orderData = key, targets = 0L),
        list(visible = FALSE, targets = key)
      ),
      pageLength = 25, scrollX = TRUE, language = list(emptyTable = "No incidents")
    )
  ) |> DT::formatRound(c(eta_col(home), "Minutes ahead"), 1)
}

# `editor` is NULL on the deployed app. When the app runs locally in edit mode (see
# edit_enabled()) it is list(geocode = function(address), save = function(event, lat, lng),
# add_alert = function(message, time)), where save() stores a location correction and add_alert()
# a missed pager message; each re-routes and returns the reloaded data.
app_server <- function(data, home = "Chewton", radius_km = zone_radius_km, editor = NULL) {
  force(data)
  editable <- !is.null(editor)
  function(input, output, session) {
    current <- shiny::reactiveVal(data)   # replaced after a correction; everything else follows it
    select_next <- shiny::reactiveVal(NULL)   # an incident the picker should switch to when it next refreshes
    has_routes <- shiny::reactive(nrow(current()$comparison) > 0)

    all_verdicts <- shiny::reactive({
      incident_verdicts(current()$comparison, home, input$speed, input$handicap)
    })
    verdicts <- shiny::reactive({
      v <- all_verdicts()
      if (!is.null(v) && input$complete_only) v <- v[v$complete, ]
      if (!is.null(v) && !input$include_home_paged) v <- v[!v$home_paged, ]
      v
    })
    selected_ok <- function() shiny::validate(
      shiny::need(has_routes(), "No routes stored yet. Run extract_incidents.R, then run.R."),
      shiny::need(!is.null(verdicts()) && nrow(verdicts()) > 0, "No incidents match the current filters.")
    )

    output$headline <- shiny::renderText({
      selected_ok()
      excluded <- nrow(all_verdicts()) - nrow(verdicts())
      paste0(headline(case_summary(verdicts()), home),
             if (excluded > 0) sprintf(" (%d incident%s excluded: a paged brigade couldn't be compared.)", excluded, if (excluded == 1) "" else "s"))
    })

    output$kpis <- shiny::renderUI({
      selected_ok()
      kpi_boxes(case_summary(verdicts()), home)
    })

    output$table <- DT::renderDT({ selected_ok(); incidents_datatable(verdicts(), home) })
    output$detail <- shiny::renderTable({
      selected_ok(); shiny::req(input$incident)
      incident_detail(current()$comparison, input$incident, home, input$speed, input$handicap)
    }, striped = TRUE, digits = 1, width = "100%")

    output$download <- shiny::downloadHandler(
      filename = function() sprintf("%s_vs_paged_%s.csv", gsub("[^a-z0-9]+", "_", tolower(home)), format(Sys.Date())),
      content = function(file) { selected_ok(); write.csv(table_for_display(verdicts(), home), file, row.names = FALSE, na = "") }
    )

    output$map <- leaflet::renderLeaflet(base_map(data$stations, home))
    shiny::observe({
      add_incident_markers(leaflet::leafletProxy("map"), verdicts(), current()$points, home, editable)
    })

    zone_times <- data$cell_times %||% data.frame(duration_s = numeric())
    if (nrow(zone_times) > 0) zone_times <- within_radius(zone_times, data$stations[data$stations$station == home, ], radius_km)
    zone_matrix <- cell_time_matrix(zone_times)
    has_zones <- nrow(zone_matrix) > 0 && home %in% colnames(zone_matrix)
    zones <- shiny::reactive({
      shiny::req(has_zones)
      rank_cells(zone_matrix, home, input$speed, input$handicap, input$excluded, zone_margin_min)
    })
    zone_cells <- if (has_zones) unique(zone_times[c("cell_id", "lat", "lng")]) else NULL
    zone_tiles <- if (has_zones) cell_bounds(zone_cells, grid_spacing_km(zone_cells)) else NULL

    output$zone_note <- shiny::renderUI({
      shiny::validate(shiny::need(has_zones, "No grid stored yet. Run fetch_grid.R to fetch travel times to a grid of points."))
      share <- zone_summary(zones())
      shiny::p(class = "kpi-note", sprintf(
        "Of %d squares mapped within %g km of %s: %s. Uses the speed factor and %s turnout time in the sidebar.%s",
        sum(share), radius_km, home, paste(sprintf("%.0f%% %s", 100 * share / max(1, sum(share)), tolower(names(share))), collapse = ", "), home,
        if (is.null(data$turnout_area)) "" else paste(" Dashed outline:", data$turnout_area$caption)))
    })
    output$zone_map <- leaflet::renderLeaflet({
      m <- zone_map(data$stations, home, data$turnout_area, shiny::isolate(current()$incidents), editable)
      if (has_zones) leaflet::fitBounds(m, min(zone_tiles$lng1), min(zone_tiles$lat1), max(zone_tiles$lng2), max(zone_tiles$lat2)) else m
    })
    shiny::updateCheckboxGroupInput(session, "excluded", choices = setdiff(data$stations$station, home))
    # The map isn't created until its tab is first shown, and proxy calls made before then are
    # lost. Leaflet reports its bounds once drawn, so wait for that; being a reactive that
    # yields TRUE/FALSE, this only re-runs the observer once, not on every pan or zoom.
    zone_map_ready <- shiny::reactive(!is.null(input$zone_map_bounds))
    shiny::observe({
      shiny::req(zone_map_ready())
      add_zone_cells(leaflet::leafletProxy("zone_map"), zones(), zone_tiles, input$outline_contested, home)
    })

    # The zones map is drawn once; this keeps its incident points up to date after a correction.
    shiny::observe({
      shiny::req(zone_map_ready())
      add_zone_incidents(leaflet::leafletProxy("zone_map"), current()$incidents, editable)
    })

    # The sidebar's incident picker also rings that incident on the zones map.
    shiny::observe({
      shiny::req(zone_map_ready(), input$incident)
      inc <- current()$incidents
      highlight_incident(leaflet::leafletProxy("zone_map"), inc[inc$incident %in% input$incident, ], editable)
    })

    # keep the picker in step with the filtered list, and let a marker click choose
    shiny::observe({
      v <- verdicts(); keep <- shiny::isolate(select_next()) %||% shiny::isolate(input$incident)
      shiny::isolate(select_next(NULL))
      choices <- if (is.null(v)) character() else
        setNames(v$incident, sprintf("%s: %s", format(v$event_time, "%d %b %H:%M"), substr(v$incident_address, 1, 50)))
      shiny::updateSelectInput(session, "incident", choices = choices,
                               selected = if (!is.null(keep) && keep %in% choices) keep else unname(choices)[1])
    })
    shiny::observeEvent(input$map_marker_click, {
      id <- input$map_marker_click$id
      if (!is.null(id) && id %in% verdicts()$incident) shiny::updateSelectInput(session, "incident", selected = id)
    })

    shiny::observe({
      shiny::req(input$incident)
      d <- current()
      point <- as.list(d$points[d$points$incident == input$incident, c("lat", "lng")])
      paths <- route_paths(input$incident, d$comparison, data$stations, point, d$polylines, home)
      add_routes(leaflet::leafletProxy("map"), paths)
    })

    # ---- Correcting an incident's location (local edit mode only) ----
    output$edit_button <- shiny::renderUI({
      if (editable) shiny::actionButton("edit_selected", "Edit location", icon = shiny::icon("location-dot"), class = "btn-outline-primary btn-sm")
    })
    editing <- shiny::reactiveVal(NULL)    # the incident being corrected
    new_point <- shiny::reactiveVal(NULL)  # list(lat, lng) chosen in the editor

    open_editor <- function(id) {
      inc <- current()$incidents
      inc <- inc[inc$incident %in% id, ]
      if (!editable || nrow(inc) != 1) return()
      editing(inc); new_point(NULL)
      shiny::showModal(shiny::modalDialog(
        title = "Correct the incident location", size = "l", easyClose = FALSE,
        shiny::p(shiny::strong(format(inc$event_time, "%a %d %b %H:%M")), inc$incident_address),
        shiny::fluidRow(
          shiny::column(9, shiny::textInput("edit_search", NULL, placeholder = "Search an address or place", width = "100%")),
          shiny::column(3, shiny::actionButton("edit_find", "Find", class = "btn-outline-primary w-100"))),
        shiny::p(class = "kpi-note", "Search, or click the map to place the incident. Orange is where it is now, red is the new spot."),
        leaflet::leafletOutput("edit_map", height = "45vh"),
        shiny::uiOutput("edit_status"),
        footer = shiny::tagList(shiny::modalButton("Cancel"),
                                shiny::actionButton("edit_save", "Save and re-route", class = "btn-primary"))
      ))
    }
    shiny::observeEvent(input$edit_incident, open_editor(input$edit_incident))
    shiny::observeEvent(input$edit_selected, open_editor(input$incident))

    output$edit_map <- leaflet::renderLeaflet({
      inc <- shiny::req(editing())
      leaflet::leaflet() |> add_basemap() |>
        leaflet::setView(inc$lng, inc$lat, 13) |>
        leaflet::addCircleMarkers(lng = inc$lng, lat = inc$lat, radius = 8, color = "#FFFFFF", weight = 2,
                                  fillColor = "#E69F00", fillOpacity = 1, label = "Current")
    })
    set_point <- function(lat, lng) {
      new_point(list(lat = lat, lng = lng))
      leaflet::leafletProxy("edit_map") |> leaflet::clearGroup("new") |>
        leaflet::addCircleMarkers(lng = lng, lat = lat, radius = 8, color = "#FFFFFF", weight = 2,
                                  fillColor = "#D55E00", fillOpacity = 1, group = "new", label = "New")
    }
    shiny::observeEvent(input$edit_map_click, {
      click <- input$edit_map_click
      set_point(click$lat, click$lng)
    })
    shiny::observeEvent(input$edit_find, {
      shiny::req(editable, nzchar(trimws(input$edit_search)))
      found <- tryCatch(editor$geocode(paste0(trimws(input$edit_search), ", VIC, Australia")), error = function(e) NULL)
      if (is.null(found)) return(shiny::showNotification("Couldn't find that place.", type = "warning"))
      set_point(found$lat, found$lng)
      leaflet::leafletProxy("edit_map") |> leaflet::setView(found$lng, found$lat, 15)
    })
    output$edit_status <- shiny::renderUI({
      pt <- new_point(); inc <- editing()
      if (is.null(pt) || is.null(inc)) return(shiny::p(class = "kpi-note", "No new location chosen yet."))
      problem <- correction_problem(pt$lat, pt$lng, data$stations)
      moved <- haversine_m(inc$lat, inc$lng, pt$lat, pt$lng)
      shiny::p(class = if (is.null(problem)) "kpi-note" else "text-danger",
               problem %||% sprintf("New location is %s from the current one (%.5f, %.5f).",
                                    if (is.na(moved)) "not comparable" else if (moved >= 1000) sprintf("%.1f km", moved / 1000) else sprintf("%.0f m", moved),
                                    pt$lat, pt$lng))
    })
    # ---- Adding a pager message PagerMon missed (local edit mode only) ----
    output$add_button <- shiny::renderUI({
      if (editable) shiny::actionButton("add_page", "Add missed pager message", icon = shiny::icon("plus"), class = "btn-outline-primary btn-sm w-100")
    })
    shiny::observeEvent(input$add_page, {
      shiny::req(editable)
      shiny::showModal(shiny::modalDialog(
        title = "Add a pager message", easyClose = FALSE,
        shiny::p(class = "kpi-note", "For an incident PagerMon didn't collect. Paste the whole alert, starting with @@ALERT, and say when it was paged."),
        shiny::textAreaInput("add_message", NULL, rows = 4, width = "100%", placeholder = "@@ALERT CMAI6 G&SC1 ... F261234567"),
        shiny::fluidRow(
          shiny::column(6, shiny::dateInput("add_date", "Date paged", value = as.Date(format(Sys.time(), tz = "Australia/Melbourne")), max = Sys.Date() + 1)),
          shiny::column(6, shiny::textInput("add_time", "Time paged (24-hour HH:MM)", placeholder = "14:35"))),
        footer = shiny::tagList(shiny::modalButton("Cancel"),
                                shiny::actionButton("add_save", "Add and route", class = "btn-primary"))
      ))
    })
    shiny::observeEvent(input$add_save, {
      shiny::req(editable)
      paged_at <- parse_page_time(input$add_date, input$add_time)
      if (is.null(paged_at)) return(shiny::showNotification("Enter the time as HH:MM, e.g. 14:35.", type = "warning"))
      if (paged_at > Sys.time()) return(shiny::showNotification("That time is in the future.", type = "warning"))
      reloaded <- tryCatch(
        shiny::withProgress(message = "Adding and routing from every station", value = 0.5,
                            editor$add_alert(input$add_message, paged_at)),
        error = function(e) { shiny::showNotification(paste("Couldn't add:", conditionMessage(e)), type = "error", duration = NULL); NULL })
      if (is.null(reloaded)) return()
      select_next(setdiff(reloaded$incidents$incident, current()$incidents$incident)[1])
      current(reloaded)
      shiny::removeModal()
      shiny::showNotification("Pager message added and routed. Check its pin, then commit config/manual_alerts.csv and the database to keep it.", type = "message")
    })

    shiny::observeEvent(input$edit_save, {
      pt <- new_point(); inc <- editing()
      shiny::req(editable, inc)
      problem <- correction_problem(pt$lat, pt$lng, data$stations)
      if (!is.null(problem)) return(shiny::showNotification(problem, type = "warning"))
      reloaded <- tryCatch(
        shiny::withProgress(message = "Re-routing from every station", value = 0.5,
                            editor$save(inc$incident, pt$lat, pt$lng)),
        error = function(e) { shiny::showNotification(paste("Couldn't save:", conditionMessage(e)), type = "error", duration = NULL); NULL })
      if (is.null(reloaded)) return()
      current(reloaded)
      shiny::removeModal()
      shiny::showNotification("Location saved and routes updated. Commit config/corrections.csv and the database to keep it.", type = "message")
    })
  }
}
