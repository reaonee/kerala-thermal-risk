# Kerala Thermal Anomaly Intelligence

An interactive dashboard that uses NASA satellite data to show **where and when fires and extreme heat spots occur across Kerala's 14 districts**, and **why**: whether they come from hot, dry conditions, from the same area burning again, or from fire activity in neighbouring districts.

🔗 **Live app:** https://huggingface.co/spaces/reaone/kerala-thermal-risk

Built with **R** and **Shiny**. Developed by **Arun Raveendran**.

---

## What it does, in simple words

NASA satellites pass over Kerala every day and flag any 1 km square that is unusually hot. Usually that is a fire. This project collects every detection since 2021, counts them per district per week, and uses a statistical model to split each week's activity into three parts:

| Colour | Name | Meaning |
|---|---|---|
| 🔴 Red | **Endemic** | Background risk from the environment: hot land surface and dry vegetation |
| 🔵 Blue | **Autoregressive** | Fire activity carrying on in the same district from the previous week |
| 🟠 Orange | **Spatiotemporal** | Fire activity linked to neighbouring districts |

The **white dots** are the actual weekly satellite detections.

### Example
Choose **Wayanad** and look at March. There is a large spike:
- **Red is large** → it was hot and the forest was dry.
- **Blue is large** → fires from the previous week kept recurring there.
- **Orange is small** → neighbouring districts contributed little.

So Wayanad's March fires were mostly a local, weather-driven problem.

Choose **Alappuzha** instead. It has almost no forest, so its spikes are mostly **post-harvest paddy stubble burning** in Kuttanad, not wildfires. The dashboard helps separate the two.

### A simple comparison
The model works the way disease trackers explain flu: some people catch it because it's **flu season** (red), some from **their own household** (blue), and some from **the neighbours** (orange). Here, the "cases" are fires.

---

## Features
- State-wide view, or any of the 14 districts
- Quick select for the last 3, 6 or 12 months, or all data, plus a date slider
- Time axis that adapts to the zoom level (weeks, months or quarters)
- Explanation panels for non-specialists
- **Updated automatically every week** with the latest NASA data

---

## Data sources
| Data | Source | Used for |
|---|---|---|
| Fire / thermal anomaly detections | [NASA FIRMS](https://firms.modaps.eosdis.nasa.gov/): VIIRS (S-NPP) and MODIS (Terra/Aqua) | Weekly fire counts |
| Land surface temperature | NASA MODIS **MOD11A2** (via [ORNL DAAC](https://modis.ornl.gov/)) | Heat driver |
| Vegetation index (NDVI) | NASA MODIS **MOD13Q1** (via ORNL DAAC) | Vegetation / fuel driver |
| District boundaries | Census of India 2011 district shapefile | Mapping detections to districts |

---

## How it works
1. **Districts:** Kerala's 14 districts are taken from the India district map. The map is converted to a flat projection (UTM 43N) so distances are measured in metres.
2. **Fire data:** historical detections (2021–2025) are combined with newer data downloaded from the NASA FIRMS API.
3. **Location:** each detection is assigned to the district it falls in.
4. **De-duplication:** detections in the same 1 km square on the same day are counted once, because MODIS and VIIRS often see the same fire.
5. **Weekly counts:** detections are counted per district per ISO week. Weeks with no detections count as zero.
6. **Neighbours:** a matrix records which districts share a border.
7. **Climate drivers:** land surface temperature and NDVI are downloaded for each district and lined up with the weeks.
8. **Model:** a spatio-temporal **hhh4** model from the R `surveillance` package. This kind of model comes from disease surveillance. It splits expected counts into endemic, autoregressive and neighbourhood parts, with temperature and NDVI driving the endemic part.
9. **Dashboard:** the fitted model is saved and shown in the Shiny app.

---

## Project files
| File | Purpose |
|---|---|
| `app.R` | The Shiny dashboard |
| `hhh4_fire_model.R` | Data pipeline and model fitting (run weekly) |
| `kerala_fire_model.RData` | Saved model used by the app (regenerated weekly) |
| `modis_history.csv`, `viirs_history.csv` | Historical FIRMS detections, 2021–2025 |
| `firms_recent.csv` | Detections from 2026 onward; grows every week |
| `lst_cache.csv`, `ndvi_cache.csv` | Saved temperature and vegetation data, so each run only downloads new dates |
| `Kerala_github/` | District boundary shapefile |
| `Dockerfile` | Container setup used to host the app on Hugging Face |
| `.github/workflows/deploy.yml` | Weekly automation |

---

## Automation
A GitHub Action runs **every Monday at 06:00 UTC**:
1. Downloads new fire detections and climate data from NASA.
2. Refits the model.
3. Commits the updated model and data files back to this repository.
4. *(Optional)* Pushes the app to Hugging Face, when the repository variable `DEPLOY_TO_HF` is `true`.

**Required repository secrets**
| Name | What it is |
|---|---|
| `NASA_FIRMS_KEY` | Free NASA FIRMS MAP_KEY ([request one here](https://firms.modaps.eosdis.nasa.gov/api/map_key/)) |
| `HF_TOKEN` | Hugging Face access token with *write* permission (only needed for deploying) |

**Optional repository variables**
| Name | What it does |
|---|---|
| `DEPLOY_TO_HF` | Set to `true` to push the app to Hugging Face after each run |
| `HF_SPACE` | Target Space (default `reaone/kerala-thermal-risk`) |

---

## Run it on your own computer
1. Install [R](https://cran.r-project.org) and [RStudio](https://posit.co/download/rstudio-desktop).
2. Install the packages:
   ```r
   install.packages(c("shiny", "surveillance", "bslib", "bsicons", "ggplot2", "dplyr", "tidyr"))
   ```
3. Open `app.R` in RStudio and click **Run App**.

To rebuild the model yourself, also install `sf`, `spdep`, `readr`, `lubridate` and `MODISTools`. Set the `NASA_FIRMS_KEY` environment variable, then run:
```r
source("hhh4_fire_model.R")
```

---

## Limitations
This project is a **descriptive analysis tool**, not an operational fire warning system.
- It explains **past** activity. It does not yet forecast future weeks.
- "Thermal anomalies" include agricultural burning and some non-fire heat sources, not only forest fires.
- Results are at **district level**, which is too coarse for directing firefighting on the ground.
- Temperature and vegetation are sampled at **one point per district** (the district centre), not averaged over the whole district.
- The neighbourhood (orange) part reflects a **statistical association** between neighbouring districts. It is not proof that fire physically crossed a border.
- The current week is left out until it is complete, so the latest data is usually up to the previous Sunday.

## Possible future work
- One-week-ahead risk forecasts, with measured accuracy
- Filtering out industrial and other non-vegetation heat sources
- Seasonal effects and a negative binomial model
- Rainfall as a driver, and district-averaged climate data
- Validation against Kerala Forest Department fire records

---

## Acknowledgements
Fire data from NASA's Fire Information for Resource Management System (FIRMS). MODIS land products from the ORNL DAAC TESViS web service. Modelling with the R package [`surveillance`](https://cran.r-project.org/package=surveillance) (Meyer, Held & Höhle).
