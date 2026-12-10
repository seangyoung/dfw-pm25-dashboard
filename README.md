# DFW PM2.5 Monitor Explorer

An interactive dashboard for exploring hourly fine-particulate-matter (PM2.5)
measurements from Texas Commission on Environmental Quality regulatory monitors
and City of Dallas AQMesh community sensors in the Dallas-Fort Worth region.

The **Site Overview** section groups Overview, Hourly heatmap, and Trends views
around synchronized map and dropdown station selection. It includes navigable
7–90 day windows, long-term patterns, data-quality diagnostics, and exploratory
event screening. It runs entirely in
the browser through Shinylive; no server-side R session receives user activity
or data. A synchronized selector switches between **Combined**, **TCEQ**, and
**Dallas AQMesh** networks.

At both TCEQ and Dallas AQMesh sites, a measurement selector switches the Overview, hourly
heatmap, Trends plots, and visible-data download among PM2.5, PM10,
NO2, O3, SO2, CO, TVOC, temperature, and relative humidity when those measurements are
available at the selected location. Temperature displays can switch between
Celsius and Fahrenheit, and the daily temperature graphs include minimum,
average, and maximum values. Temperature and humidity are presented as
environmental context rather than pollutants. PM2.5 event and regional
analyses remain PM2.5-specific regardless of this site-level choice.

The **PM2.5 Events** section contains Single Site, Regional, and Maps views and
automatically uses PM2.5. Regional
compares existing multi-day events directly across sensors and provides
network-balanced reach summaries. Maps starts from a selected MDPE, adds two
context days on each side, and leaves the resulting date window editable. Its
spatial view uses separately calculated TCEQ and AQMesh inverse-distance-weighted
surfaces, with Combined, network-specific, disagreement, support, and bounded
animation views. PM2.5 concentration surfaces use a fixed 0–30+ µg/m³ color
ramp by default; static frames may optionally use an adaptive scale.
Unsupported areas remain blank.

The separate **Spatial explorer** creates daily-average or daily-maximum
surfaces and animations for PM2.5, PM10, NO2, O3, SO2, CO, TVOC, temperature, and relative
humidity independent of identified events. Daily station values require at
least 18 valid hourly observations. Measurement-wide daily data are prepared
offline in a compact cache and loaded only when Spatial explorer is opened.

## Event definitions

- A **short-term spike** is a maximal run of one to five consecutive hourly
  composite values strictly above 35 µg/m³.
- A **multi-day particulate event** has at least two core days. Each core day
  has at least 18 valid hourly observations, computed daily maximum greater
  than or equal to 25 µg/m³, computed daily median greater than or equal to
  15 µg/m³, and computed daily interquartile range (IQR) greater than or equal
  to 10 µg/m³. One adequately observed intervening trough day may be included.

These are exploratory screening definitions, not regulatory exceedance
determinations or evidence of a particular emissions source.

Regional surfaces are also exploratory. They are constrained by sensor
coverage and interpolation support and should not be interpreted as exposure
assignments, causal source attribution, or regulatory determinations.

## Data and provenance

### Local AQMesh portal exports

In AQMeshData, select one location, choose **UTC**, **Scaled**, and **1 hour**,
include PM2.5 in the sensor selection, then load the table and export it to Excel.
From the dashboard repository, start a local session with that workbook:

```sh
AQMESH_PORTAL_XLSX=/path/to/export.xlsx Rscript --vanilla -e 'shiny::runApp("tceq_pm25_dashboard", host = "127.0.0.1")'
```

In **Site Overview**, choose **AQMesh portal** under **Monitoring network**.
The pod is available in the regular overview, heatmap, trends, data quality,
single-site PM2.5 events and data downloads. Set `AQMESH_PORTAL_COORDINATES` to
the GPS latitude and longitude separated by a comma to add the site to regional
views in a local session. This local preparation step uses `sf`. The importer
uses `xml2` to read the hourly, single-location
export. Keep the workbook outside the repository and restart with a fresh
export to refresh the local readings.

The Fire & wind preview includes an owner-approved AQMesh portal snapshot.
To regenerate it from a new approved workbook, run:

```sh
Rscript --vanilla scripts/prepare_aqmesh_portal_snapshot.R /path/to/approved-export.xlsx \
  tceq_pm25_dashboard/aqmesh_portal_snapshot.rds 'APPROVED_LATITUDE,APPROVED_LONGITUDE'
```

The hosted app packages that snapshot when present. The snapshot contains UTC
readings, quality information, and the source hash. Its source label omits the
original workbook filename and account name. The optional approved GPS position
adds the pod to the AQMesh network in regional event alignment, participation,
and Combined and AQMesh surfaces. Hourly PM2.5 frames match in UTC. Daily
frames retain the existing coverage rules, and a network needs at least three
non-collinear sensors for a supported surface. The app loads the snapshot
alongside the public network caches, so refreshing those caches preserves the
pod. Refresh the portal snapshot separately using a new approved export.

### Fire & wind prototype

The [Fire & wind preview](https://seangyoung.github.io/dfw-pm25-dashboard/fire-wind/)
opens on the **Fire & wind** tab. The Pages workflow publishes the stable
dashboard at the root and the multi-pollutant and fire previews at their
own addresses in the same deployment.

The experimental tab compares hourly PM2.5 from a selected monitor with grouped
NASA FIRMS VIIRS S-NPP detections and routine NOAA wind reports from DFW Airport.
It uses historical data for 2023–2024 and loads a small independent snapshot
only when the tab opens. The airport wind direction is a local surface
observation. The upwind screen is a geometric comparison at detection time,
and interpretations about smoke transport require further analysis.

Rebuild the snapshot with the research project's FIRMS archive. Use a local
directory for the downloaded NOAA annual files.

```sh
Rscript --vanilla scripts/prepare_fire_context.R \
  /path/to/TX_FireHealth/raw/viirs /path/to/noaa-cache \
  tceq_pm25_dashboard/fire_context.rds
```

The script records source metadata, file hashes and grouping parameters in the
snapshot. To reproduce or extend the satellite inputs with Earth Engine, export
the same FIRMS fields and retain the sensor, product version, UTC acquisition
times, acquisition coverage, and QA rules. Review those rules before comparing
results from different satellite products.

The versioned deployment cache contains every DFW TCEQ monitoring location
with at least one supported measurement—currently 62 physical sites—and 32
public City of Dallas AQMesh locations. Each update discovers the TCEQ station
set from the official CAMS menu and parameter availability rather than relying
on a fixed list. The TCEQ PM2.5 site-hour composite prefers regulatory
parameter 88101 and uses acceptable parameter 88502 only when no finite 88101
measurement is available. Across the full station universe, TCEQ site bundles
retain PM10 (81102 with 85101 fallback), NO2 (42602), O3 (44201), SO2 (42401),
CO (42101), outdoor temperature (62101), and relative humidity (62201) where reported;
regulatory-QA records are preferred and temperature is converted from °F to
°C. PM2.5 events remain limited to sites with PM2.5, while Spatial explorer
uses all sites with the selected measurement. TCEQ 81102 PM10 is reported at
standard conditions; 85101 PM10 is reported at local conditions and is used
only as a provenance-labeled fallback. Neither is treated as method-equivalent
to the AQMesh scaled PM10 field. Clearly implausible numeric values are retained in the raw
archive but excluded from dashboard composites. Dallas calculations use the City's
scaled PM2.5, PM10, NO2, O3, SO2, CO, TVOC, temperature, and humidity fields and retain the
latest append-date revision for each pod-hour. Measurement-specific QA excludes
sentinels, negative values, incompatible gas units, non-reading gas states,
fault statuses, and clearly implausible ranges from calculations. Underlying
source records, quality flags, revision information, provenance,
and file hashes are preserved in the prepared bundles.

TVOC is available only from the non-regulatory Dallas AQMesh network. It is not
blended with TCEQ total NMOC because those source fields are not equivalent
measurements. AQMesh CO records reported in either ppm or ppb are normalized
to ppm before aggregation.

TCEQ timestamps are presented as local standard time without daylight-saving
shifts. Dallas event continuity is calculated in UTC; local heatmap display
handles repeated daylight-saving fallback hours explicitly. Dallas AQMesh data
are non-regulatory screening measurements and are not NAAQS determinations.

Sources: [TCEQ Monthly Summary Report](https://www.tceq.texas.gov/cgi-bin/compliance/monops/monthly_summary.pl)
and the [City of Dallas AQMesh ArcGIS service](https://www.arcgis.com/home/item.html?id=7f7293db60ed4beda4d64b3c848e2a5d).

## Run locally with R

From the repository root:

```r
install.packages("renv")
renv::restore()
shiny::runApp("tceq_pm25_dashboard")
```

The included cache is used automatically; the original monthly CSV collection
is not required for dashboard use.

## Refresh the source data

The reproducible acquisition and preparation scripts are included. From the
repository root, these commands refresh both sources and rebuild the combined
local cache:

```sh
Rscript --vanilla scripts/08a_acquire_tceq_dfw_pm25_monthly.R --reuse-inventory
Rscript --vanilla scripts/08c_prepare_tceq_dfw_pm25_dashboard.R
Rscript --vanilla scripts/08f_acquire_dallas_aqmesh_hourly.R
Rscript --vanilla scripts/08g_import_dallas_aqmesh_hourly.R
Rscript --vanilla scripts/08h_prepare_combined_pm25_dashboard.R
```

Parameter 88101 remains primary at each site-hour; parameter 88502 is retained
and used only as a fallback. The same acquisition script downloads TCEQ 81102,
85101, 42602, 44201, 42401, 42101, 62101, and 62201 streams across every DFW site
where TCEQ reports at least one supported measurement. Raw parameter codes,
units, POCs, report tables, QA statements,
flags, and source filenames remain available for diagnostics. The Dallas
workflow archives the original paginated ArcGIS responses and retains
superseded revisions for auditability.

## Browser compatibility

Current Chrome or Edge is recommended. The dashboard runs R in the browser
through WebAssembly and may not initialize reliably in Safari. A startup screen
remains visible while the browser downloads and initializes the R runtime; the
first load may take 30–60 seconds.

The station map uses Esri's public World Light Gray Canvas raster tiles and
displays the provider attribution. The service does not require a CARTO API
key.

## Build the browser-only site

```r
install.packages("shinylive")
```

```sh
Rscript scripts/build_shinylive.R
Rscript --vanilla -e 'httpuv::runStaticServer("_site")'
```

The generated `_site/` directory is ignored by Git. GitHub Actions rebuilds it
from the committed source and cache.

## Publish to GitHub Pages

1. Open **Settings → Pages** and choose **GitHub Actions** as the source.
2. Push a reviewed change to `main`, or open **Actions → Deploy DFW PM2.5
   dashboard to GitHub Pages** and select **Run workflow**.

Reviewed changes pushed to `main` deploy automatically. The manual control can
rebuild the current commit without another push. No repository secret is
required.

The `feature/multi-pollutant-dashboard` branch publishes a comparison build
without replacing the stable URL. Its workflow rebuilds `main` at the site root
and publishes the experimental dashboard at:

<https://seangyoung.github.io/dfw-pm25-dashboard/multi-pollutant/>

Because the experimental browser payload contains additional measurements, its
first load can take longer than the stable dashboard. Use a fresh private window
for each URL when comparing uncached load times.

## Validation

```sh
Rscript --vanilla scripts/run_tests.R
Rscript --vanilla scripts/build_shinylive.R --validate-only
```

The application validates the station bundles and their SHA-256 hashes
before creating a browser deployment.
