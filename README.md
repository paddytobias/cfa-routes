# CFA route comparison

Would Chewton CFA have reached local incidents faster than the brigades that were actually paged? This Shiny app compares estimated road travel times from each station to each incident and shows where Chewton would have been first.

**Live app: <https://paddytobias.shinyapps.io/cfa-routes/>**

## How it works

1. `extract_incidents.R` pulls recent alerts for the home brigade and its neighbours (set in `config/brigade.yml`; Chewton and its neighbours by default) from a [PagerMon](https://github.com/pagermon/pagermon) feed and stores new incidents in a SQLite database.
2. New incidents and stations are geocoded, then routed from every station with the Google Maps Routes API, which supplies predicted traffic-aware travel times and road geometry.
3. The app reads the database and, for each incident, compares the home brigade's estimated arrival with the first paged brigade.

The app lets you adjust:

- extra turnout time for Chewton
- the margin that counts as "within X minutes" of the first brigade
- a speed factor for all brigades, since Google's times are for ordinary cars

It shows headline figures, a map of the routes, a sortable table of all incidents and a CSV download.

> [!NOTE]
> Times are Google's predicted car travel times for the same weekday and time next week. They exclude turnout and don't reflect lights and sirens. Incidents where only Chewton was paged aren't in the feed, so the data is not a random sample of the district. The app's About tab lists the full set of limitations.

## Use for another brigade

The home brigade and its neighbours are set in `config/brigade.yml`, not in the app. The app has no brigade picker.

1. Add the home brigade and its neighbours to `config/stations.csv` if they aren't there (`station`, `code`, `address`; `lat`/`lng` are geocoded for you).
2. Edit `config/brigade.yml`:
   - `home`: the brigade whose turnout times are compared
   - `neighbours`: the brigades it is compared against (each a `station` in `stations.csv`)
   - `pager_codes` and `feed_searches`: which alerts on the PagerMon feed count as local
   - optionally `database`, `turnout_area`, `zone_radius_km` and `grid_radius_km`
3. Use a separate database for each home brigade (set `database`, or `CFA_DB`). Every station in a database is routed against every incident, so brigades sharing one would pay for each other's routes.
4. Replace `data/turnout_area.geojson` with the home brigade's turnout area, or point `turnout_area` at a file that doesn't exist to leave it out.
5. Run `extract_incidents.R`, then `fetch_grid.R`, as below.

Set `CFA_CONFIG` to use a config file somewhere else. The config is checked on start-up: a home or neighbour that isn't in `stations.csv`, or a home that is also a neighbour, stops with a message naming it.

## Run locally

Requires R and the packages in `renv.lock`.

```sh
Rscript -e 'renv::restore()'
Rscript -e 'shiny::runApp()'
```

The app reads the database named in `config/brigade.yml` (`data/cfa_routes.sqlite` by default), or the file named in the `CFA_DB` environment variable.

### Update the data

Add `GOOGLE_MAPS_API_KEY=<your key>` to `~/.Renviron`, with the Routes, Geocoding and Elevation APIs enabled on the key's project.

```sh
Rscript extract_incidents.R   # fetch, geocode and route new incidents
Rscript run.R                 # route pending incidents and write results/route_comparison.csv
```

### Turnout zones

The **Turnout zones** tab maps where the home brigade would arrive first, second or later across the district, using the speed factor, home turnout time and margin from the sidebar, plus a "brigades unable to respond" scenario. It needs travel times from every station to a 1 km grid within `grid_radius_km` (25 km by default) of the home station:

```sh
Rscript fetch_grid.R         # pilot: 600 station/cell pairs, nearest Chewton first
Rscript fetch_grid.R 20000   # the rest (about 12,000 pairs in all); re-running resumes
```

Google bills per station/cell pair, so check the charge after the pilot. To add a brigade, add it to `config/stations.csv`, list it under `neighbours` in `config/brigade.yml` and re-run: only its column is fetched. The map outlines the home brigade's primary turnout area from the `turnout_area` file, loaded at startup; replace that file to change it. Past incidents are shown as black points that can be switched on and off from the layers control on the map. The sidebar's incident picker rings the chosen incident.

If you move a station, routes and grid times measured from its old position are stale. Changing its `lat`/`lng` in `config/stations.csv` is picked up automatically. If you edit the `stations` table in the database directly, name the station so its results are cleared and fetched again (this bills Google for about 2,000 grid cells per station plus one route per incident):

```sh
Rscript refresh_stations.R Maldon "Sutton Grange"
Rscript refresh_stations.R --no-fetch Maldon   # only clear; fetch later
```

Optionally set `CARTO_BASEMAP_URL` for keyed Carto map tiles; the app falls back to the free tiles without it.

### Tests

The tests need no network access:

```sh
Rscript tests/test_pure.R
Rscript tests/test_db.R
Rscript tests/test_case.R
Rscript tests/test_app.R
Rscript tests/test_zones.R
Rscript tests/test_config.R
```

## Deployment

A [GitHub Actions workflow](.github/workflows/daily-update.yml) runs daily at 07:00 Melbourne time. It extracts and routes new incidents, commits the updated database, and redeploys to shinyapps.io with `deploy.R`. To deploy by hand, register your shinyapps.io credentials as described at the top of `deploy.R`, then run `source("deploy.R")`.

The workflow needs these repository secrets: `GOOGLE_MAPS_API_KEY`, `CARTO_BASEMAP_URL`, `SHINYAPPS_NAME`, `SHINYAPPS_TOKEN` and `SHINYAPPS_SECRET`. The Google key is never deployed with the app.

## Project layout

| Path | Purpose |
| --- | --- |
| `app.R` | Shiny entry point |
| `R/` | App UI and server, database, Google and PagerMon clients, analysis |
| `refresh_stations.R` | Clear and refetch the results of stations whose coordinates changed |
| `fetch_grid.R` | Fetch station-to-grid travel times for the turnout zones map |
| `config/brigade.yml` | Home brigade, neighbours, pager codes and feed searches |
| `config/stations.csv` | Directory of stations, their addresses and pager codes |
| `data/cfa_routes.sqlite` | Stored incidents, routes and geometry |
| `data/turnout_area.geojson` | The home brigade's primary turnout area, outlined on the Turnout zones map |
| `tests/` | Offline tests |
