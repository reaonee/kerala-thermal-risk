# --- MASTER SCRIPT: STEP 1 (SPATIAL FOUNDATION) ---

library(sf)
library(dplyr)
library(spdep)

# 1. Set directory and load the massive India map

india_map <- st_read("Kerala_github/2011_Dist.shp")

# 2. Transform the whole map to UTM Zone 43N first (so the math is flat)
if(st_crs(india_map)$epsg != 32643) {
  india_map <- st_transform(india_map, crs = 32643)
  print("CRS successfully transformed to UTM Zone 43N.")
}

# 3. Use the scissors: Isolate ONLY the rows containing "Kerala"
kerala_only <- india_map[apply(st_drop_geometry(india_map), 1, function(x) any(grepl("Kerala", x, ignore.case = TRUE))), ]

# 4. Clean up the IDs for the hhh4 model so they count from 1 to 14
kerala_only <- kerala_only %>%
  mutate(Region_ID = row_number())

# 5. Verify the foundation visually
#plot(st_geometry(kerala_only), main = "Actual Kerala Spatial Framework (UTM 43N)")

# 6. Print the column names so we know exactly what the district column is called
print(names(kerala_only))




# --- MASTER SCRIPT: STEP 2 (IGNITION COUNTS AND SPATIAL JOIN) ---
library(readr)
library(lubridate)
library(dplyr)
library(sf)

# Only these columns are needed downstream. Keeping just these (with fixed types)
# stops bind_rows() from crashing when NASA files disagree on column types
# (e.g. 'version' is a number in the archive but text like "2.0NRT" in live data).
fire_cols <- c("latitude", "longitude", "acq_date", "satellite", "instrument", "confidence")

standardise_fires <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(tibble(latitude = numeric(), longitude = numeric(), acq_date = as.Date(character()),
                  satellite = character(), instrument = character(), confidence = character()))
  }
  for (col in fire_cols) if (!col %in% names(df)) df[[col]] <- NA
  df %>%
    transmute(
      latitude   = as.numeric(latitude),
      longitude  = as.numeric(longitude),
      acq_date   = as.Date(acq_date),
      satellite  = as.character(satellite),
      instrument = as.character(instrument),
      confidence = as.character(confidence)
    )
}

read_fire_csv <- function(path) {
  read_csv(path, col_types = cols(.default = col_character()), show_col_types = FALSE)
}

# 1. Load BOTH historical 5-year baselines (2021-2025) from the GitHub root folder
historical_fires <- bind_rows(
  standardise_fires(read_fire_csv("modis_history.csv")),
  standardise_fires(read_fire_csv("viirs_history.csv"))
)
history_end <- max(historical_fires$acq_date, na.rm = TRUE)
print(paste("Historical archive covers up to:", history_end))

# 2. Everything after the archive is stored in firms_recent.csv, which grows every week.
#    (Previously the live data was downloaded and thrown away, so 2026 stayed empty.)
recent_file <- "firms_recent.csv"
recent_fires <- if (file.exists(recent_file)) standardise_fires(read_fire_csv(recent_file)) else standardise_fires(NULL)

# 3. Fetch new data from the NASA FIRMS *area* API (the old /country/ endpoint no longer works).
#    The GitHub robot injects the API key as an environment variable.
nasa_key  <- Sys.getenv("NASA_FIRMS_KEY")
firms_box <- "74.7,8.0,77.6,12.9"   # west,south,east,north around Kerala

# Same satellites as the historical archive (S-NPP VIIRS + MODIS Terra/Aqua), so 2026 counts
# are comparable with earlier years. NRT = near real-time (recent), SP = standard processing (older).
firms_sources <- list(
  VIIRS_SNPP = c(nrt = "VIIRS_SNPP_NRT", sp = "VIIRS_SNPP_SP"),
  MODIS      = c(nrt = "MODIS_NRT",      sp = "MODIS_SP")
)

# One API request. Returns a data frame (possibly with 0 rows = no fires), or NULL if it failed.
firms_request <- function(source, start_date, days) {
  url <- sprintf("https://firms.modaps.eosdis.nasa.gov/api/area/csv/%s/%s/%s/%d/%s",
                 nasa_key, source, firms_box, days, format(start_date))
  for (attempt in 1:3) {
    res <- tryCatch(read_fire_csv(url), error = function(e) NULL)
    if (!is.null(res) && all(c("latitude", "longitude", "acq_date") %in% names(res))) {
      return(standardise_fires(res))
    }
    Sys.sleep(2 ^ attempt)
  }
  NULL
}

# Ask FIRMS which date ranges each source covers. If this fails, we simply try both NRT and SP.
firms_availability <- tryCatch({
  read_csv(sprintf("https://firms.modaps.eosdis.nasa.gov/api/data_availability/csv/%s/all", nasa_key),
           col_types = cols(.default = col_character()), show_col_types = FALSE) %>%
    transmute(data_id, min_date = as.Date(min_date), max_date = as.Date(max_date))
}, error = function(e) NULL)

sources_for_chunk <- function(sat, chunk_start, chunk_end) {
  candidates <- firms_sources[[sat]]
  if (is.null(firms_availability) || !all(candidates %in% firms_availability$data_id)) {
    return(unname(candidates))
  }
  covers <- function(id) {
    a <- firms_availability %>% filter(data_id == id)
    nrow(a) > 0 && !is.na(a$min_date[1]) && !is.na(a$max_date[1]) &&
      chunk_start >= a$min_date[1] && chunk_end <= a$max_date[1]
  }
  if (covers(candidates[["sp"]])) return(candidates[["sp"]])
  if (covers(candidates[["nrt"]])) return(candidates[["nrt"]])
  unname(candidates)  # chunk straddles both: ask both, duplicates are removed later
}

if (nasa_key == "") {
  print("WARNING: NASA_FIRMS_KEY not found. Using only the data already stored in the repository.")
} else {
  # Re-fetch the last 10 days each time, because near-real-time data can arrive late.
  # Duplicates are removed below.
  fetch_from <- if (nrow(recent_fires) > 0) max(recent_fires$acq_date, na.rm = TRUE) - 10 else history_end + 1
  fetch_from <- max(fetch_from, history_end + 1)
  fetch_to   <- Sys.Date()
  chunk_starts <- if (fetch_from <= fetch_to) seq(fetch_from, fetch_to, by = 5) else as.Date(character())

  print(paste("Fetching NASA FIRMS data from", fetch_from, "to", fetch_to,
              "in", length(chunk_starts), "chunks of 5 days..."))

  new_fires <- list()
  failed_at <- NULL
  for (i in seq_along(chunk_starts)) {
    chunk_start <- chunk_starts[i]
    days <- as.integer(min(5, as.numeric(fetch_to - chunk_start) + 1))
    chunk_end <- chunk_start + days - 1
    for (sat in names(firms_sources)) {
      for (src in sources_for_chunk(sat, chunk_start, chunk_end)) {
        res <- firms_request(src, chunk_start, days)
        if (is.null(res)) { failed_at <- chunk_start; break }
        new_fires[[length(new_fires) + 1]] <- res
      }
      if (!is.null(failed_at)) break
    }
    # Stop at the first failure so we never leave a hole in the middle of the data.
    # The next run resumes from here.
    if (!is.null(failed_at)) {
      print(paste("WARNING: FIRMS request failed for chunk starting", failed_at,
                  "- keeping data up to the day before and continuing."))
      break
    }
  }

  new_fires <- if (length(new_fires) > 0) bind_rows(new_fires) else standardise_fires(NULL)
  if (!is.null(failed_at)) new_fires <- new_fires %>% filter(acq_date < failed_at)
  print(paste("New FIRMS detections downloaded:", nrow(new_fires)))

  recent_fires <- bind_rows(recent_fires, new_fires) %>%
    filter(acq_date > history_end) %>%
    distinct() %>%
    arrange(acq_date)

  write_csv(recent_fires, recent_file)
  print(paste("firms_recent.csv now holds", nrow(recent_fires), "detections up to",
              suppressWarnings(max(recent_fires$acq_date))))
}

# 4. Stitch the historical data and the recent data together
fire_data_raw <- bind_rows(historical_fires, recent_fires) %>%
  filter(!is.na(latitude), !is.na(longitude), !is.na(acq_date)) %>%
  distinct()

# 5. Convert the raw numbers into a spatial "sf" object (WGS84 -> UTM 43N)
fires_sf <- st_as_sf(fire_data_raw, coords = c("longitude", "latitude"), crs = 4326)
fires_sf <- st_transform(fires_sf, crs = 32643)

# 6. The Spatial Join (Point-in-Polygon)
fires_in_kerala <- st_join(fires_sf, kerala_only, join = st_intersects, left = FALSE)

# 7. Print a quick summary of total fires caught inside the borders
print(paste("Total verified fires inside Kerala boundaries:", nrow(fires_in_kerala)))



# --- MASTER SCRIPT: STEP 3 (DEDUPLICATION AND MATRIX BUILDING) ---
library(tidyr)
library(lubridate)

# 1. Extract Date and Coordinates to find the duplicates
fires_clean <- fires_in_kerala %>%
  mutate(
    Date = as.Date(acq_date),
    # Extract X and Y (Easting/Northing) from the UTM geometry
    X_coord = st_coordinates(.)[,1],
    Y_coord = st_coordinates(.)[,2],
    # Round to nearest 1000 meters (1km) to catch MODIS/VIIRS overlap
    X_grid = round(X_coord, -3),
    Y_grid = round(Y_coord, -3)
  )

# 2. Delete the duplicates (Same District, Same 1km Grid, Same Day)
fires_dedup <- fires_clean %>%
  distinct(DISTRICT, Date, X_grid, Y_grid, .keep_all = TRUE)

print(paste("Fires after removing same-day satellite duplicates:", nrow(fires_dedup)))

# 3. Convert Dates to ISO Year-Week format for the hhh4 model
fires_dedup <- fires_dedup %>%
  mutate(
    Year = isoyear(Date),
    Week = isoweek(Date),
    # Create a clean label like "2021-W05"
    YearWeek = paste0(Year, "-W", sprintf("%02d", Week))
  )

# 4. Count the distinct fires per District per Week
fire_counts <- fires_dedup %>%
  st_drop_geometry() %>%
  group_by(DISTRICT, Region_ID, YearWeek) %>%
  summarise(FireCount = n(), .groups = "drop")

# 5. Build the weekly timeline from REAL calendar weeks (The Zero-Fill)
# Each week is identified by its Monday. This correctly includes ISO week 53
# (e.g. 2026-W53) and stops at the last COMPLETE week, so a half-finished
# week is never counted as a quiet week.
first_monday <- as.Date("2021-01-04")   # Monday of ISO week 2021-W01
last_monday  <- floor_date(Sys.Date(), unit = "week", week_start = 1) - 7

week_calendar <- tibble(week_start = seq(first_monday, last_monday, by = "week")) %>%
  mutate(
    Year = isoyear(week_start),
    Week = isoweek(week_start),
    YearWeek = paste0(Year, "-W", sprintf("%02d", Week))
  )

# Saved with the model so the dashboard can show real dates (months, not just years)
week_dates <- week_calendar$week_start
print(paste("Timeline:", min(week_dates), "to", max(week_dates) + 6, "-", length(week_dates), "weeks"))

all_weeks <- expand_grid(
  DISTRICT = unique(kerala_only$DISTRICT),
  week_calendar
) %>%
  left_join(st_drop_geometry(kerala_only) %>% select(DISTRICT, Region_ID), by = "DISTRICT")



# 6. Merge the actual fire counts into the blank calendar
final_matrix <- all_weeks %>%
  left_join(fire_counts %>% select(DISTRICT, YearWeek, FireCount), by = c("DISTRICT", "YearWeek")) %>%
  # Replace all the "NA" blanks with actual zeros
  mutate(FireCount = replace_na(FireCount, 0)) %>%
  arrange(Region_ID, week_start)

print("Target Matrix built. Preview of the first 15 rows:")
print(head(final_matrix, 15))


# --- MASTER SCRIPT: STEP 4 (SPATIAL ADJACENCY MATRIX) ---

# 1. Create the neighborhood list (calculating which district borders which)
# We use queen = TRUE so even touching at a single corner counts as a shared border
district_neighbors <- poly2nb(kerala_only, queen = TRUE)

# 2. Convert the neighborhood list into a binary mathematical matrix
# 1 means they share a border, 0 means they do not
adjacency_matrix <- nb2mat(district_neighbors, style = "B", zero.policy = TRUE)

# 3. Assign the exact district names to the rows and columns so the hhh4 model can read it
rownames(adjacency_matrix) <- kerala_only$DISTRICT
colnames(adjacency_matrix) <- kerala_only$DISTRICT

print("Spatial Adjacency Matrix successfully built. Here is a preview of the borders:")
print(adjacency_matrix[1:5, 1:5])


# --- MASTER SCRIPT: STEP 5 (BUILDING THE STS ENGINE) ---

library(surveillance)

# 1. Pivot the counts from a long list into a wide mathematical matrix
# Rows = Weeks, Columns = 14 Districts
fire_matrix_wide <- final_matrix %>%
  select(week_start, DISTRICT, FireCount) %>%
  pivot_wider(names_from = DISTRICT, values_from = FireCount) %>%
  arrange(week_start)

# 2. Strip the date column to create a pure numeric matrix for the algorithm
observed_counts <- as.matrix(fire_matrix_wide[, -1])

# 3. CRITICAL: Ensure the columns of the count matrix perfectly match the adjacency matrix
# If Alappuzha is column 1 in the counts, it MUST be row/col 1 in the adjacency matrix
observed_counts <- observed_counts[, rownames(adjacency_matrix)]

# 4. Compile the actual sts (Surveillance Time Series) object
fire_sts <- sts(
  observed = observed_counts,
  start = c(2021, 1), # Starts Year 2021, Week 1
  frequency = 52,     # 52 weeks in a year
  neighbourhood = adjacency_matrix
)

# 5. Visual Verification of the Engine
#plot(fire_sts, type = observed ~ time | unit,
#    ylab = "Fire Intensity (Count)",
#    main = "Kerala Spatiotemporal Fire Dynamics")

print("STS Object successfully compiled. The foundation is complete.")



# --- MASTER SCRIPT: STEP 6 (AUTOMATED ENVIRONMENTAL COVARIATES) ---

# MODISTools is installed by the GitHub workflow (no install.packages() here).
library(MODISTools)
library(sf)
library(dplyr)

# 1. Find the exact center (centroid) of every district
# We temporarily project back to WGS84 (EPSG:4326) because the NASA API requires standard Lat/Lon
districts_gps <- st_transform(kerala_only, crs = 4326)

# suppressWarnings is used here because st_centroid on curved coordinates throws a standard math warning we can ignore for this API
suppressWarnings({
  centroids <- st_centroid(districts_gps)
})

# 2. Extract the coordinates into a clean table required by the MODISTools API
api_targets <- data.frame(
  site_name = centroids$DISTRICT,
  lat = st_coordinates(centroids)[,2],
  lon = st_coordinates(centroids)[,1]
)

print("Target Coordinates successfully generated:")
print(api_targets)

# 3. Download helper with retries.
# NASA's server sometimes returns errors (e.g. 502). Previously one error crashed the whole run.
fetch_modis <- function(product, band, start_date, end_date) {
  for (attempt in 1:4) {
    res <- tryCatch(
      mt_batch_subset(
        df = api_targets,
        product = product,
        band = band,
        start = format(start_date),
        end = format(end_date),
        internal = TRUE
      ),
      error = function(e) {
        print(paste("MODIS download attempt", attempt, "failed:", conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(res) && nrow(res) > 0) return(res)
    if (attempt < 4) Sys.sleep(30 * attempt)
  }
  NULL
}

# 4. Cached update: only download dates we don't already have.
# If NASA is down, the run continues with the cached data instead of crashing.
update_modis_cache <- function(cache_file, product, band, clean_fn) {
  cache <- if (file.exists(cache_file)) {
    read_csv(cache_file, show_col_types = FALSE, col_types = cols(DISTRICT = col_character(), Date = col_date(), .default = col_double()))
  } else NULL

  start_date <- if (!is.null(cache) && nrow(cache) > 0) max(cache$Date) + 1 else as.Date("2021-01-01")
  end_date   <- Sys.Date()

  if (start_date <= end_date) {
    print(paste("Downloading", product, "from", start_date, "to", end_date, "..."))
    raw <- fetch_modis(product, band, start_date, end_date)
    if (!is.null(raw)) {
      cache <- bind_rows(cache, clean_fn(raw)) %>%
        distinct(DISTRICT, Date, .keep_all = TRUE) %>%
        arrange(DISTRICT, Date)
      write_csv(cache, cache_file)
    } else if (is.null(cache)) {
      stop(paste("Could not download", product, "and no cached copy exists. Try again later."))
    } else {
      print(paste("WARNING: NASA server unavailable. Using cached", product, "data up to", max(cache$Date)))
    }
  }
  cache
}

# 5. Land Surface Temperature (MOD11A2)
# MODIS scales temperature data by 0.02. We multiply it to get Kelvin, then subtract 273.15 to get Celsius.
print("Updating Land Surface Temperature data from the NASA ORNL server...")

lst_clean <- update_modis_cache("lst_cache.csv", "MOD11A2", "LST_Day_1km", function(raw) {
  raw %>%
    filter(value > 0) %>% # 0 is NASA's fill value for missing/cloudy pixels
    mutate(
      Date = as.Date(calendar_date),
      Temp_Celsius = (value * 0.02) - 273.15
    ) %>%
    select(site, Date, Temp_Celsius) %>%
    rename(DISTRICT = site) # Rename immediately to match our foundation
})

print("LST data ready (Celsius). Preview:")
print(head(lst_clean))




# --- MASTER SCRIPT: STEP 7 (ALIGNING LST TO THE WEEKLY ENGINE - FINAL FIX) ---
library(tidyr)
library(lubridate)

# 1. The Strict Biological Filter
# You correctly identified cloud contamination. We are terminating any reading below 15°C.
lst_weekly <- lst_clean %>%
  filter(Temp_Celsius > 15) %>%
  mutate(
    Year = isoyear(Date),
    Week = isoweek(Date),
    YearWeek = paste0(Year, "-W", sprintf("%02d", Week))
  ) %>%
  group_by(DISTRICT, YearWeek) %>%
  summarise(Mean_LST = mean(Temp_Celsius, na.rm = TRUE), .groups = "drop")

# 2. Merge this into our weekly calendar
lst_matrix_long <- all_weeks %>%
  left_join(lst_weekly, by = c("DISTRICT", "YearWeek")) %>%
  arrange(DISTRICT, week_start) %>%
  group_by(DISTRICT) %>%
  # Fill the gaps left by the NASA 8-day cycle AND our deleted cloud anomalies
  fill(Mean_LST, .direction = "downup") %>%
  ungroup()

# 3. Pivot into the wide mathematical matrix required by the hhh4 model
lst_matrix_wide <- lst_matrix_long %>%
  select(week_start, DISTRICT, Mean_LST) %>%
  pivot_wider(names_from = DISTRICT, values_from = Mean_LST) %>%
  arrange(week_start)

# 4. Strip the date column to create the pure numeric covariate matrix
lst_covariate <- as.matrix(lst_matrix_wide[, -1])

# 5. CRITICAL: Ensure the columns perfectly match the adjacency matrix
lst_covariate <- lst_covariate[, rownames(adjacency_matrix)]

print("Biologically strict LST Matrix built. The new minimum temperature is:")
print(paste(min(lst_covariate), "Celsius"))





# --- MASTER SCRIPT: STEP 8 (FITTING THE HHH4 MODEL - FIXED PARAMETER) ---
library(surveillance)
# 1. Scale the temperature matrix so the MLE optimization doesn't fail
lst_scaled <- lst_covariate / 10

# 2. Define the absolute mathematical parameters correctly
model_control_lst <- list(
  # The surveillance package strictly requires this to be called 'end', not 'endemic'
  end = list(f = ~ 1 + lst_scaled),

  ar = list(f = ~ 1),

  ne = list(f = ~ 1, weights = neighbourhood(fire_sts)),

  data = list(lst_scaled = lst_scaled)
)

print("Re-running MLE with the correctly named 'end' parameter...")

# 3. Run the forced optimization
fire_model_LST <- hhh4(fire_sts, control = model_control_lst)

# 4. Print the true statistical summary
print(summary(fire_model_LST))



# --- MASTER SCRIPT: STEP 9 (AUTOMATED VEGETATION COVARIATE - NDVI) ---

# 1. Vegetation Data (MOD13Q1), downloaded with the same cached + retry helper
print("Updating NDVI vegetation data from the NASA ORNL server...")

# 2. Clean the downloaded NDVI data
# NASA scales NDVI by 0.0001. Valid NDVI values range from -1 (water) to 1 (dense green forest).
ndvi_clean <- update_modis_cache("ndvi_cache.csv", "MOD13Q1", "250m_16_days_NDVI", function(raw) {
  raw %>%
    filter(value >= -2000, value <= 10000) %>% # Valid range; removes NASA's -3000 fill value
    mutate(
      Date = as.Date(calendar_date),
      NDVI_Actual = value * 0.0001
    ) %>%
    select(site, Date, NDVI_Actual) %>%
    rename(DISTRICT = site)
})

# 3. Convert the 16-day NASA dates into our strict Year-Week format
ndvi_weekly <- ndvi_clean %>%
  mutate(
    Year = isoyear(Date),
    Week = isoweek(Date),
    YearWeek = paste0(Year, "-W", sprintf("%02d", Week))
  ) %>%
  group_by(DISTRICT, YearWeek) %>%
  summarise(Mean_NDVI = mean(NDVI_Actual, na.rm = TRUE), .groups = "drop")

# 4. Merge this into our weekly calendar
ndvi_matrix_long <- all_weeks %>%
  left_join(ndvi_weekly, by = c("DISTRICT", "YearWeek")) %>%
  arrange(DISTRICT, week_start) %>%
  group_by(DISTRICT) %>%
  # Fill the gaps left by the 16-day interval
  fill(Mean_NDVI, .direction = "downup") %>%
  ungroup()

# 5. Pivot into the wide mathematical matrix required by the hhh4 model
ndvi_matrix_wide <- ndvi_matrix_long %>%
  select(week_start, DISTRICT, Mean_NDVI) %>%
  pivot_wider(names_from = DISTRICT, values_from = Mean_NDVI) %>%
  arrange(week_start)

# 6. Strip the date column to create the pure numeric covariate matrix
ndvi_covariate <- as.matrix(ndvi_matrix_wide[, -1])

# 7. CRITICAL: Ensure the columns perfectly match the exact order of the spatial adjacency matrix
ndvi_covariate <- ndvi_covariate[, rownames(adjacency_matrix)]

print("NDVI Covariate Matrix successfully built. Preview of the first 5 weeks:")
print(ndvi_covariate[1:5, 1:5])




# --- MASTER SCRIPT: STEP 10 (THE FINAL MULTIVARIATE HHH4 MODEL) ---

# 1. Define the absolute mathematical parameters incorporating BOTH climate drivers
model_control_final <- list(
  # The endemic baseline is now driven by Heat (lst_scaled) AND Fuel Dryness (ndvi_covariate)
  end = list(f = ~ 1 + lst_scaled + ndvi_covariate),

  # Autoregressive risk (fire persisting in the same district)
  ar = list(f = ~ 1),

  # Epidemic risk (fire spreading across the physical borders)
  ne = list(f = ~ 1, weights = neighbourhood(fire_sts)),

  # Explicitly map BOTH matrices to the algorithm's data environment
  data = list(
    lst_scaled = lst_scaled,
    ndvi_covariate = ndvi_covariate
  )
)




print("Running the Final Multivariate Maximum Likelihood Estimation...")

# 2. Run the forced optimization
fire_model_FINAL <- hhh4(fire_sts, control = model_control_final)

# Never publish a model that failed to fit; stop so the dashboard keeps the last good version.
if (!isTRUE(fire_model_FINAL$convergence)) {
  stop("The final hhh4 model did not converge. Not saving; the previous model stays live.")
}

# 3. Print the true statistical summary
print("Final Model Fitting Complete. Here is the absolute mathematical truth:")
print(summary(fire_model_FINAL))





# --- MASTER SCRIPT: STEP 11 (VISUALIZING THE PREDICTIVE ENGINE - FIXED) ---

# 1. Plot the state-wide predicted vs observed fires (letting the package do its default rendering)
#plot(fire_model_FINAL, type = "fitted", total = TRUE)

# Now we stamp the custom title on top of the finished plot
#title(main = "Kerala Forest Fires: Predicted Risk vs Actual Outbreaks")

# 2. Plot the exact risk decomposition for a specific high-risk district like Wayanad
#plot(fire_model_FINAL, type = "fitted", units = "Wayanad")

# Stamp the title for the district-specific plot
#title(main = "Wayanad: Environmental Endemic Risk vs Epidemic Spread")




# --- MASTER SCRIPT: STEP 12 (FREEZING THE BRAIN FOR THE DASHBOARD) ---

# Save only what the dashboard needs. (save.image() would also save the NASA API key
# into a public file now that the workflow provides it.)
print("Saving the model for the dashboard...")
save(
  fire_model_FINAL, fire_sts, week_dates,
  lst_scaled, ndvi_covariate, adjacency_matrix,
  file = "kerala_fire_model.RData"
)
print(paste("SUCCESS: kerala_fire_model.RData saved. Data runs through", max(week_dates) + 6))
