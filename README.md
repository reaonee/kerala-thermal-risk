# Kerala Thermal Anomaly Intelligence

An interactive R Shiny dashboard that models weekly satellite-detected thermal anomalies (fires) across Kerala's 14 districts. It breaks fire activity down into environmental, local and neighbourhood components.

**Live app:** [huggingface.co/spaces/reaone/kerala-thermal-risk](https://huggingface.co/spaces/reaone/kerala-thermal-risk)

## Overview
NASA FIRMS fire detections from 2021 onward are assigned to districts, de-duplicated and counted per week. A spatio-temporal **hhh4** model (R package `surveillance`) then splits expected fire activity into three components:

- **Endemic:** baseline risk driven by land surface temperature and vegetation (NDVI)
- **Autoregressive:** continuation of fire activity within the same district
- **Spatiotemporal:** activity associated with neighbouring districts

The dashboard plots these components against observed detections, for the whole state or any district, over a chosen time window. The data and model are refreshed weekly through GitHub Actions.

## Data
| Data | Source |
|---|---|
| Thermal anomalies | [NASA FIRMS](https://firms.modaps.eosdis.nasa.gov/), VIIRS (S-NPP) and MODIS (Terra/Aqua) |
| Land surface temperature | MODIS MOD11A2, via [ORNL DAAC](https://modis.ornl.gov/) |
| Vegetation index | MODIS MOD13Q1, via ORNL DAAC |
| District boundaries | Census of India 2011 |

## Methodology
1. Assign detections to districts with a point-in-polygon join (UTM 43N).
2. Count detections in the same 1 km grid cell on the same day once, removing MODIS/VIIRS duplicates.
3. Aggregate to weekly counts per district (ISO weeks, zero-filled).
4. Build a district adjacency matrix (queen contiguity).
5. Align temperature and NDVI covariates to the weekly series.
6. Fit the hhh4 model. Temperature and NDVI enter the endemic component; the neighbourhood component uses the adjacency matrix.

## Repository structure
```
app.R                     Shiny dashboard
hhh4_fire_model.R         Data pipeline and model fitting
kerala_fire_model.RData   Fitted model used by the app
*_history.csv             FIRMS detections, 2021–2025
firms_recent.csv          FIRMS detections, 2026 onward (updated weekly)
lst_cache.csv             Cached land surface temperature
ndvi_cache.csv            Cached NDVI
Kerala_github/            District boundary shapefile
Dockerfile                Container for deployment
.github/workflows/        Weekly update workflow
```

## Running locally
```r
install.packages(c("shiny", "surveillance", "bslib", "bsicons", "ggplot2", "dplyr", "tidyr"))
shiny::runApp()
```
Rebuilding the model also requires `sf`, `spdep`, `readr`, `lubridate` and `MODISTools`, plus a [NASA FIRMS MAP_KEY](https://firms.modaps.eosdis.nasa.gov/api/map_key/) in the `NASA_FIRMS_KEY` environment variable.

## Limitations
- The model describes past activity and does not yet produce forecasts.
- Thermal anomalies include agricultural burning and some non-vegetation heat sources.
- Analysis is at district level.
- Covariates are sampled at district centroids.
- The neighbourhood component is a statistical association, not evidence of physical fire spread.

## Future work
- One-week-ahead forecasts with validation
- Filtering out non-vegetation heat sources
- Seasonal terms and negative binomial errors
- Rainfall and area-averaged covariates

## Author
**Arun Raveendran**

## Acknowledgements
NASA FIRMS; ORNL DAAC TESViS web service; R package [`surveillance`](https://cran.r-project.org/package=surveillance).
