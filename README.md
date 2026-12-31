# CFA route comparison

Would a fire brigade (e.g. Chewton CFA) have reached local incidents faster than the brigades that were actually paged? This Shiny app compares estimated road travel times from each station to each incident and shows where the CFA brigade would have been first.

**Live app: <https://paddytobias.shinyapps.io/cfa-routes/>**

## How it works

1. `extract_incidents.R` pulls recent alerts for the home brigade and its neighbours (set in `config/brigade.yml`; Chewton and its neighbours by default) from a [PagerMon](https://github.com/pagermon/pagermon) feed and stores new incidents in a SQLite database.
2. New incidents and stations are geocoded, then routed from every station with the Google Maps Routes API, which supplies predicted traffic-aware travel times and road geometry.
3. The app reads the database and, for each incident, compares the home brigade's estimated arrival with the first paged brigade.

The app lets you adjust:

- extra turnout time for the home brigade
- the margin that counts as "within X minutes" of the first brigade
- a speed factor for all brigades, since Google's times are for ordinary cars

It shows headline figures, a map of the routes, a sortable table of all incidents and a CSV download.

> [!NOTE]
> Times are Google's predicted car travel times for the same weekday and time next week. They exclude turnout and don't reflect lights and sirens. Incidents where only the home brigade was paged aren't in the feed, so the data is not a random sample of the district. The app's About tab lists the full set of limitations.

## Set up for a new home brigade

The home brigade and its neighbours are set in `config/brigade.yml`, not in the app, which has no brigade picker. These steps take a fresh clone to a running app for any brigade. The examples use Harcourt as the home brigade.

### 1. Install

You need R and a Google Maps Platform key. Then, from a clone of this repository:

```sh
Rscript -e 'renv::restore()'     # installs the packages pinned in renv.lock
```

`sf` and `terra` need the GDAL, GEOS and PROJ system libraries. On macOS use `brew install gdal`; on Ubuntu see the "Install system libraries" step in `.github/workflows/daily-update.yml`.

Create a key at <https://console.cloud.google.com/>, enable the Routes, Geocoding and Elevation APIs on its project, and add it to `~/.Renviron` (`usethis::edit_r_environ()`), then restart R:

```
GOOGLE_MAPS_API_KEY=<your key>
```

Never paste the key into a script or commit it.

### 2. List the stations

`config/stations.csv` is the directory of stations that `config/brigade.yml` picks from. Add a row for the home brigade and for each neighbour that isn't there yet:

| Column | What to put |
| --- | --- |
| `station` | The name used everywhere else, e.g. `Harcourt`. Must match the config exactly. |
| `code` | The brigade's pager code, e.g. `CHARC` (can be blank). It marks which brigades were paged to an incident. |
| `address` | An address Google can geocode, e.g. `Harcourt CFA, Harcourt VIC 3453`. |
| `lat`, `lng` | Leave blank to have them geocoded on the first run. Set them if Google puts the pin in the wrong place. |

After the first run, check the pins printed in the terminal. Correcting `lat`/`lng` in this file is picked up automatically on the next run.

### 3. Edit `config/brigade.yml`

```yaml
home: Harcourt
neighbours: [Castlemaine, Elphinstone, Taradale]
pager_codes: [CHARC, CCMAI, CELPH, CTARA]
feed_searches: [HARCOURT, CASTLEMAINE BRIGADE, ELPHINSTONE BRIGADE, TARADALE BRIGADE]
database: data/harcourt.sqlite
turnout_area: data/harcourt_turnout_area.geojson
```

| Key | Meaning |
| --- | --- |
| `home` | The brigade whose turnout times are compared. One `station` from `stations.csv`. |
| `neighbours` | The brigades it is compared against, each a `station` from `stations.csv`. List the brigades that are actually paged near the home brigade: an incident can only be compared if every paged brigade is listed. |
| `pager_codes` | An alert counts as local when one of these codes was turned out. Include the home brigade's and each neighbour's, in the long form (`CHARC`) and the short form (`HARC`) if the feed uses both. |
| `feed_searches` | Text searched for on the PagerMon feed. One search per brigade name is usually enough. |
| `database` | SQLite file for this brigade (default `data/cfa_routes.sqlite`). `CFA_DB` overrides it. |
| `turnout_area` | GeoJSON outline of the home brigade's turnout area, drawn on the Turnout zones map. Optional: if the file doesn't exist, no outline is drawn. |
| `zone_radius_km` | How far from the home station the Turnout zones map reaches (default 12). |
| `grid_radius_km` | How far from the home station `fetch_grid.R` fetches travel times (default 25). Keep it at or above `zone_radius_km`. |
| `exclude_locations` | Regex; alerts whose location text matches are ignored. Empty by default, which keeps everything. Set it to `\b(FWY\|FREEWAY)\b` to ignore freeway incidents, which Google often can't place; otherwise fix their pins with the local edit mode. |

Use a separate `database` for each home brigade. Every station in a database is routed against every incident, so brigades sharing one would pay for each other's routes. Set `CFA_CONFIG=path/to/other.yml` to keep a brigade's config outside `config/`.

The config is checked every time a script or the app starts. A home or neighbour that isn't in `stations.csv`, a duplicate neighbour, or a home that is also a neighbour stops with a message naming the problem.

> [!NOTE]
> The PagerMon feed address is set in `base_url` at the top of `extract_incidents.R`, not in the config. It covers the Castlemaine area. A brigade elsewhere needs a feed that carries its own and its neighbours' alerts, and must change that address.

### 4. Load data

```sh
Rscript extract_incidents.R   # fetch recent alerts, geocode and route the newest incidents
Rscript run.R                 # route any remaining incidents (5 per run by default)
Rscript fetch_grid.R          # pilot: 600 station/cell pairs for the Turnout zones map
Rscript fetch_grid.R 20000    # the rest; re-running resumes
```

Google bills per route and per grid pair, so check the charge after the pilot. The feed only keeps about a month of alerts, so run `extract_incidents.R` regularly (the daily GitHub Actions workflow does this).

### 5. Run and deploy

```sh
Rscript -e 'shiny::runApp()'
```

The title, labels, map legend, table and CSV filename all use the home brigade's name. To deploy to shinyapps.io, follow the setup notes at the top of `deploy.R`, then `source("deploy.R")`. It bundles `config/brigade.yml`, `config/stations.csv`, the database and the turnout area file. To run the daily workflow for a different brigade, commit your `config/brigade.yml` and database path, and add the repository secrets listed under Deployment.

To add or remove a neighbour later, edit `neighbours` (and `stations.csv` for a new station), then re-run `fetch_grid.R` and `run.R`. Only the new station's routes and grid column are fetched.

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

### Correct an incident's location

Google sometimes puts an incident in the wrong place. To fix one, run the app locally with editing on (it needs the Google key from the step above):

```sh
CFA_EDIT=1 Rscript -e 'shiny::runApp()'
```

Each incident popup (and the Selected incident card) then has an **Edit location** link. Search for an address or click the map to place the incident, then **Save and re-route**: the app re-routes it from every station, about 13 Routes API requests. The correction is saved to `config/corrections.csv` and the database. Commit both and redeploy to publish it; the daily update re-applies `config/corrections.csv`, so a correction survives a rebuilt database. Editing is never available on the deployed app, which has neither `CFA_EDIT` nor the Google key.

### Add a pager message PagerMon missed

PagerMon sometimes doesn't collect a page. In the same local edit mode, the sidebar has an **Add missed pager message** button. Paste the whole alert (starting with `@@ALERT`, ending with the event number) and enter the date and time it was paged. The app stores the message in `config/manual_alerts.csv`, adds the incident to the database, geocodes it and routes it from every station (about 13 Routes API requests). Check its pin afterwards and use **Edit location** if Google placed it badly. Commit `config/manual_alerts.csv` and the database and redeploy to publish it; `extract_incidents.R` re-applies the file, so the incident survives a rebuilt database. An event already in the history is refused.

### Turnout zones

The **Turnout zones** tab maps where the home brigade would arrive first, second or later across the district, using the speed factor, home turnout time and margin from the sidebar, plus a "brigades unable to respond" scenario. It needs travel times from every station to a 1 km grid within `grid_radius_km` (25 km by default) of the home station:

```sh
Rscript fetch_grid.R         # pilot: 600 station/cell pairs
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
| `config/corrections.csv` | Human corrections to incident locations, made in the app's local edit mode |
| `config/manual_alerts.csv` | Pager messages PagerMon missed, added in the app's local edit mode |
| `data/cfa_routes.sqlite` | Stored incidents, routes and geometry |
| `data/turnout_area.geojson` | The home brigade's primary turnout area, outlined on the Turnout zones map |
| `tests/` | Offline tests |
