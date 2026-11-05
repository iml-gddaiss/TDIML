# Strategy: Baseline satellite data explorer

## Goal

Build a Shiny application that lets non-technical users explore the daily
satellite data of the Baseline program for the Estuary and Gulf of St. Lawrence,
without working in R. Users choose a variable, a period, and a region, then
read the result as an interactive map and as time series charts.

The work has three phases, ending with an operational, documented V1.

## Principles

- **Simple before complete.** A manager with no R experience must get a useful
  map without training.
- **Honest about gaps.** Clouds and ice hide much of the surface. On the dates
  tested, 77% of the SST grid was empty on 2026-04-22, land included. The
  interface must always show how much data supports what is on screen.
- **Exact dates.** A value is never shown for a date other than the one
  requested. ERDDAP returns the closest date for a missing one without saying
  so; `gulfwatch` already guards against this.
- **Data access stays in one place.** The app calls `gulfwatch`, never ERDDAP
  directly, so a change of data source does not touch the interface.

## Architecture

```
ERDDAP (OGSL)  ->  gulfwatch (R package)  ->  Shiny app  ->  Browser
                    fetch, validate           UI, map,
                    cache, summarize          charts
```

| Layer | Choice | Status |
|---|---|---|
| Data source | ERDDAP at `erddap.ogsl.ca` | 6 datasets confirmed |
| Data access | `gulfwatch`, built on `rerddap` | First version done |
| Application | Shiny with bslib | To build |
| Interactive map | leaflet | To validate in phase 1 |
| Charts | To decide in phase 1 | To build |
| Deployment | Docker, host to confirm | To decide |

### What the measurements tell us

Timings from single requests to ERDDAP for chlorophyll-a, on 2026-10-30:

| Request | Time | Size |
|---|---|---|
| Full map, one day (NetCDF) | 7 s | 4 MB |
| Full map, one day (PNG) | 6 s | 18 KB |
| 1° box, one month (CSV) | 31 s | 18 MB |
| One point, one year (CSV) | 40 s | 23 KB |

Dynamic retrieval suits maps, provided the app caches them. It does not suit
time series as is: at this rate, the full record at one point would take about
18 minutes (extrapolated, not measured). Interactive long-term charts therefore
need a prepared store of regional series, refreshed on a schedule. Phase 1
settles this with fuller measurements.

Sending a full grid of about one million cells to the browser is also unlikely
to stay responsive. Phase 1 compares downsampling with `stride` against drawing
server-side images.

## Phase 1: Architecture and prototype

**Goal:** prove that the data can be retrieved dynamically and mapped, and
settle the architecture.

- Review PhytoFit (`BIO-RSG/PhytoFit`, MIT) and record what to reuse. Priority
  topics:
  - its leaflet map and custom polygons;
  - how it structures statistics by region;
  - its Docker deployment;
  - its `data_filesize_speed_tests` folder, for lessons on data formats.
- Note one key difference: PhytoFit works from data files downloaded in advance,
  while this project calls for dynamic retrieval. Its data layer is not a direct
  model.
- Extend `gulfwatch` with region summaries: mean, spread, and share of valid
  cells for each date.
- Build a prototype: one variable, one date, one interactive map, connected to
  ERDDAP.
- Measure map and time series latency under realistic use, and set the caching
  and pre-aggregation approach.

**Done when:** the prototype displays live data, and the architecture decisions
are written down with their measurements.

## Phase 2: Exploration interface

**Goal:** a complete, simple interface for exploring all available variables.

- Selectors for variable, period, and region, including a set of predefined
  regions and a custom drawn area.
- Interactive map with date navigation.
- Time series charts for the selected region.
- Data availability shown throughout: dates with no data, and coverage for each
  map and each chart point.
- Clear messages for empty results and slow requests, including a loading state.
- Variable names, units, and short descriptions in plain language.
- Test sessions with non-technical users.

**Done when:** a non-technical user can complete the main tasks unaided, and
every chart and map states its data coverage.

## Phase 3: Deployment, documentation, and V1 delivery

**Goal:** an operational application that others can maintain.

- Deploy in a container to the chosen host.
- Automated tests for `gulfwatch`, plus functional tests of the main paths.
- Bug fixes before delivery.
- Code structure and comments that support future work.
- Concise documentation: architecture, how the app works, how to deploy it, and
  how to add a variable.

**Done when:** the V1 is online, tested, and documented, and someone other than
the authors can redeploy it from the documentation.

## Scope

**In scope for V1:** the exploration interface above, for the six variables
available on ERDDAP.

**Not in scope for V1,** though raised in the project brief:

- **In situ context:** uploading field observations and matching them to
  satellite conditions.
- **Management views:** simplified summaries or reports for managers.
- **Scientific view:** a Worldview-style tool with layered, fast navigation.
- **Bloom modelling:** PhytoFit's main function.

The V1 architecture should leave room for these, since the region and time
series building blocks are shared.

## Risks

| Risk | Effect | Response |
|---|---|---|
| ERDDAP is slow for time series | Unusable charts | Pre-aggregate regional series |
| ERDDAP lags the source files | Users see old data (SST ended 2026-04-22) | Ask DFO about the update schedule; show the latest date in the app |
| Sparse data from cloud cover | Misleading maps and averages | Show coverage; offer multi-day composites if needed |
| Server load from many users | Slow app, strain on ERDDAP | Cache requests; limit request size |
| Full-grid maps overload the browser | Sluggish interface | Downsample or draw on the server |
| Dependence on one external server | App fails during outages | Keep cached data; show a clear status message |

## Open questions

1. **Data source.** The project scope names ERDDAP, but the file server at
   `tdiml.que.digitaloceans.ca` is fresher and also holds monthly and
   climatology products. Should the app use it, alone or alongside ERDDAP?
2. **PAR.** `moo` and `par` are listed in the catalogue but return 404 on
   ERDDAP. Will they be published?
3. **Anomalies.** Should V1 compare values with the climatology? It would add
   much value for managers, but the climatology is only on the file server.
4. **Hosting.** Who hosts the application, and who maintains it after delivery?
5. **Regions.** Which predefined regions matter to users?
6. **Language.** Should the interface be French, English, or both?

## Caching: to design

gulfwatch keeps dataset metadata (`rerddap::info()`) in memory for one hour
by default, set with the option `gulfwatch.info_max_age` (in seconds), so that
dates published during a long session show up. Data files use the `rerddap`
defaults: `rerddap::griddap()` keeps each downloaded NetCDF file in its own
cache folder.

`rerddap` caches a file under a hash of the request URL and reuses it when the
hash matches, without checking the server again. A cache built on it, as
gulfwatch had before, has these problems:

- **Stale data.** Cached files never expire. Data the server reprocesses or
  corrects, most likely the latest days, keep their old values until the cache
  is cleared.
- **Gaps stay gaps.** For a missing date, ERDDAP sends the closest date, and
  that answer is cached under the URL of the date asked for. If the server fills
  the gap later, the cached answer still fails until the cache is cleared.
- **Frozen date range.** Keeping the dataset metadata (`actual_range`) for a
  whole session hides dates published after it started. In a Shiny app that
  runs for days, those dates would be rejected as out of range.
- **Exact matches only.** A smaller area or shorter period inside an earlier
  request is downloaded again, and a week requested day by day is stored as
  seven files next to the one for the whole week. With no size limit, the
  folder grows without bound under app use.

Options to weigh in phase 1, with the latency measurements:

- skip caching for requests that touch the latest days of a series, or give
  cached files a maximum age;
- cap the cache size or the age of its files;
- cache at the level of the app (one file per variable and day) rather than per
  request, so overlapping requests reuse what is already there.

## Things to know

- **Gaps:** some dates are absent from each series, and ERDDAP answers with the
  closest date when asked for one of them. gulfwatch drops those rows with a
  warning, or stops if nothing is left.
- **`stride`:** it thins time as well as space, so `stride = 2` also skips
  every other day.
- **Large requests:** requests above `max_cells` (10 million by default, about
  ten full maps) stop with an error. Long time series are slow to download,
  because the server reads one file per day.
- **Other server:** set `options(gulfwatch.url = "...")` to use another ERDDAP
  server.
