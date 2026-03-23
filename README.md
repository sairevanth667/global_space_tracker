# Cosmos Archive

A space mission analytics dashboard built in R Shiny. Pulls real launch data from the Launch Library 2 API, models it into a star schema, and surfaces it through an interactive multi-tab interface — with a live ISS tracker running alongside.

Built as a data engineering portfolio project by **K.R. Revanth**.

---

## What it does

**7 tabs, each with a different angle on the data:**

- **Overview** — 9 interactive charts for any agency or agency pair. Timeline, orbit distribution, success rate gauges, rocket rankings, year-over-year growth. Filterable by year range, with a compare mode for head-to-head analysis.
- **Deep Dive** — Agency dossier view. Institutional metadata, mission inventory, rocket fleet reliability, and a launch activity heatmap.
- **ISS Tracker** — Live ISS position polled every 5 seconds from the Open Notify API. Shows current coordinates, velocity, altitude, and crew manifest.
- **Upcoming** — Next 10 scheduled launches pulled live from Launch Library 2, with `T-Xd Xh Xm` countdowns that update automatically every minute.
- **Pad Map** — All launch pads plotted on a world map. Bubble size = mission volume. Bubble color = success rate. Click any pad for a full stats popup.
- **Home** — Project intro and a feedback form that saves to CSV.
- **About** — Data pipeline documentation, star schema breakdown, API sources, and a changelog.

---

## Data pipeline

Data prep runs once before the app starts (`data_prep.R`). It fetches 1,500+ launches from Launch Library 2 using a paginated loop with a 1.2s rate-limit delay between pages, flattens the nested JSON, and saves everything to `.rds` files.

`global.R` loads those files and joins them into a single `full_data` frame at startup:

```
missions_df   ─── fact table (launch ID, date, status, orbit, foreign keys)
    │
    ├── agencies_df  (agency ID, name, type)
    ├── rockets_df   (rocket ID, full name)
    └── pads_df      (pad ID, name, lat/lon, country)
```

The join happens once in `global.R`, so every reactive in the server works off the same pre-joined frame — no repeated joins inside render functions.

---

## Running it locally

You need the `.rds` files before the app will start. If you're cloning fresh:

```r
# Step 1 — fetch and build the data (run once)
source("data_prep.R")

# Step 2 — launch the app
shiny::runApp()
```

`data_prep.R` makes ~15 API requests to Launch Library 2. The free tier has rate limits so it takes around 20 seconds. Don't interrupt it mid-run or you'll get partial data.

**Required packages:**

```r
install.packages(c(
  "shiny", "bslib", "dplyr", "tidyr", "ggplot2", "plotly",
  "leaflet", "DT", "httr2", "jsonlite", "scales", "shinyWidgets"
))
```

---

## Project structure

```
Space_Project/
├── global.R          # Libraries, star schema engine, data join, shared helpers
├── server.R          # All reactive logic and output renders
├── ui.R              # Layout and tab structure
├── data_prep.R       # One-time API fetch and RDS builder
├── www/
│   └── style.css     # Dark space theme, CSS variables, component styles
├── missions_df.rds   # Fact table
├── agencies_df.rds   # Agency dimension
├── rockets_df.rds    # Rocket dimension
├── pads_df.rds       # Launch pad dimension
├── master_raw.rds    # Raw API response (kept for reprocessing)
├── fetch_state.rds   # Pagination cursor for incremental updates
├── feedback.csv      # User feedback (appended on each submission)
└── wal.jpg           # Home page background
```

---

## A few implementation notes

**Why `ggplot2 + ggplotly` instead of native `plot_ly`?**
The data is already in tidy format from the dplyr pipeline, so ggplot2's grammar maps directly onto it without restructuring. `ggplotly()` converts it to interactive plotly with one call. Native `plot_ly` is faster for custom chart types but adds friction when the data is already tidy.

**Why a star schema for an R project?**
Most R dashboards just load a flat CSV. Modelling the data properly means agency, rocket, and pad attributes only live in one place — so when you filter by agency, you're filtering on a key, not a string match across thousands of rows. It also makes incremental updates straightforward: new launches go into `missions_df`, dimension tables only update when new agencies or rockets appear.

**ISS API isolation**
The Open Notify API occasionally goes down. The ISS calls use `httr2::req_timeout(3)` so a dead API returns `NULL` after 3 seconds and the rest of the app is completely unaffected. The ISS tab shows a live status banner so it's obvious when the feed is down rather than just blank.

**The `options(timeout)` issue**
Setting `options(timeout = N)` globally in R affects all HTTP connections in the session — including plotly loading chart data and leaflet fetching map tiles. It was causing all visuals to go blank when the ISS API was slow. Removed from `global.R` and replaced with per-request timeouts on only the ISS calls.

---

## Data source

[Launch Library 2](https://thespacedevs.com/llapi) by The Space Devs — free tier, no API key required, rate-limited to ~15 requests/minute.

[Open Notify](http://open-notify.org/) — community-maintained ISS position and crew APIs.

---

## Contact

koyyalareddyrevanth@gmail.com
