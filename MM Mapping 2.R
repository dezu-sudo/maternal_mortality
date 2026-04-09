library(readxl)
library(readr)
library(dplyr)
library(stringr)
library(readxl)
library(readr)
library(dplyr)
library(stringr)
library(forcats)

# ---------- 1) Births (KIDS COUNT / LDH) ----------
births_raw <- read_excel("Live births by race and ethnicity.xlsx", sheet = "Kidscount Export")



births_18_23 <- births_raw %>%
  filter(
    LocationType == "County",
    Race == "Total",
    DataFormat == "Number",
    TimeFrame >= 2018, TimeFrame <= 2023
  ) %>%
  mutate(
    parish_name = str_to_upper(str_squish(Location)),
    births = as.numeric(Data)
  ) %>%
  group_by(parish_name) %>%
  summarise(births_2018_2023 = sum(births, na.rm = TRUE), .groups = "drop")

# ---------- 2) MOD access categories ----------
mod <- read_csv("mod_access_la.csv", show_col_types = FALSE) %>%
  filter(fullname != "Louisiana") %>%
  transmute(
    parish_name = str_to_upper(str_squish(fullname)),
    access_cat = `Level of Maternity Care`,
    parish_fips = as.character(fipscode)
  )

# ---------- 3) Maternal deaths (CDC WONDER UCD) ----------
deaths_raw <- read_csv("wonder_maternal_deaths_2018_2023.csv", show_col_types = FALSE)

deaths_18_23 <- deaths_raw %>%
  filter(!is.na(County), !is.na(`County Code`)) %>%
  transmute(
    parish_fips = as.character(as.integer(`County Code`)),
    deaths_txt  = as.character(Deaths),
    deaths_num  = suppressWarnings(as.numeric(deaths_txt))
  ) %>%
  mutate(
    is_suppressed = str_detect(str_to_lower(deaths_txt), "suppress"),
    is_zero = !is_suppressed & !is.na(deaths_num) & deaths_num == 0,
    
    # Analysis categories (keep 0 distinct)
    deaths_cat_analysis = case_when(
      is_zero       ~ "0",
      is_suppressed ~ "<10 (suppressed)",
      !is.na(deaths_num) & deaths_num >= 10 & deaths_num < 20 ~ "10–19",
      !is.na(deaths_num) & deaths_num >= 20 ~ "20+",
      TRUE ~ "Missing"
    ),
    
    # Publish categories (keep 0 distinct, BUT label as non-publishable)
    # WONDER: don't publish stats representing ≤9 deaths/births. :contentReference[oaicite:2]{index=2}
    deaths_cat_publish = case_when(
      is_zero       ~ "0 (≤9; not publishable)",
      is_suppressed ~ "<10 (suppressed; not publishable)",
      !is.na(deaths_num) & deaths_num >= 10 & deaths_num < 20 ~ "10–19",
      !is.na(deaths_num) & deaths_num >= 20 ~ "20+",
      TRUE ~ "Missing"
    ),
    
    # Only compute/publish parish MMR when deaths are ≥10
    publish_ok = !is.na(deaths_num) & deaths_num >= 10
  )


# ==== FQHCs Mapping ====

# ==== Get parish boundaries and create a “fill-in” template for March of Dimes categories ====

library(sf)
library(dplyr)
library(readr)
library(stringr)
library(tigris)

options(tigris_use_cache = TRUE)

# 1) LA parishes (Census calls them "counties")
la_parishes <- tigris::counties(state = "LA", cb = TRUE, year = 2024, class = "sf") |>
  st_transform(5070) |>
  mutate(
    parish = str_to_upper(NAME),
    parish_geoid = GEOID
  )


# ==== Pull HRSA FQHC site data and convert to points ====

library(janitor)

hcsd_url <- "https://data.hrsa.gov/DataDownload/DD_Files/Health_Center_Service_Delivery_and_LookAlike_Sites.csv"

hcsd <- read_csv(hcsd_url, show_col_types = FALSE) |>
  clean_names()

hcsd_la <- hcsd |>
  filter(site_state_abbreviation == "LA") |>
  filter(health_center_type == "Federally Qualified Health Center (FQHC)") |>
  filter(!is.na(geocoding_artifact_address_primary_y_coordinate), 
         !is.na(geocoding_artifact_address_primary_x_coordinate))


if ("site_county_name" %in% names(hcsd_la)) {
  fqhc_pts <- hcsd_la |>
    mutate(
      parish = str_to_upper(str_squish(site_county_name))
    ) |>
    st_as_sf(
      coords = c(
        "geocoding_artifact_address_primary_x_coordinate",
        "geocoding_artifact_address_primary_y_coordinate"
      ),
      crs = 4326,
      remove = FALSE
    )
} else {
  fqhc_pts <- hcsd_la |>
    mutate(
      parish = NA_character_
    ) |>
    st_as_sf(
      coords = c(
        "geocoding_artifact_address_primary_x_coordinate",
        "geocoding_artifact_address_primary_y_coordinate"
      ),
      crs = 4326,
      remove = FALSE
    )
}

# =============================================================================
# Shared helpers used later in maps, boxplots, and keyed joins
# =============================================================================

access_colors <- c(
  "Access to Maternity Care" = "#2E7D32",
  "Moderate Access to Care"  = "#F9A825",
  "Low Access to Care"       = "#EF6C00",
  "Maternity Care Desert"    = "#C62828"
)

city_labels <- tibble::tibble(
  city = c("Shreveport", "Monroe", "Alexandria",
           "Lafayette", "Baton Rouge", "New Orleans", "Lake Charles"),
  lon  = c(-93.7502, -92.1193, -92.4451,
           -92.0198, -91.1403, -90.0715, -93.2174),
  lat  = c( 32.5252,  32.5093,  31.3113,
            30.2241,  30.4433,  29.9511,  30.2266)
)

city_sf <- st_as_sf(city_labels, coords = c("lon", "lat"), crs = 4326)

city_df <- city_sf |>
  st_drop_geometry() |>
  bind_cols(as.data.frame(st_coordinates(city_sf))) |>
  rename(X0 = X, Y0 = Y) |>
  mutate(
    dx = case_when(
      city == "New Orleans"  ~  0.40,
      city == "Baton Rouge"  ~ -0.25,
      city == "Lafayette"    ~  0.15,
      city == "Lake Charles" ~ -0.22,
      city == "Shreveport"   ~ -0.22,
      city == "Monroe"       ~  0.20,
      city == "Alexandria"   ~ -0.22,
      TRUE ~ 0
    ),
    dy = case_when(
      city == "New Orleans"  ~ -0.15,
      city == "Baton Rouge"  ~  0.20,
      city == "Lafayette"    ~ -0.15,
      city == "Lake Charles" ~ -0.12,
      city == "Shreveport"   ~ -0.12,
      city == "Monroe"       ~ -0.12,
      city == "Alexandria"   ~ -0.12,
      TRUE ~ 0
    ),
    X = X0 + dx,
    Y = Y0 + dy
  )

norm_parish <- function(x) {
  x |>
    str_to_upper() |>
    str_squish() |>
    str_replace_all("^SAINT\\s+", "ST ") |>
    str_replace_all("^ST\\.?\\s*", "ST ") |>
    str_replace_all("[^A-Z0-9]", "")
}


# =============================================================================
# Louisiana: Distance to Birthing Hospital (Population-Weighted, by Parish)
# =============================================================================
# FIX SUMMARY:
#   1. Download hospital Excel file explicitly before reading it
#   2. Use Census geocoder (not OSM/Nominatim) for speed + reliability
#   3. Increased K neighbors (5 → 15) to handle water-barrier routing failures
#   4. Local OSRM via Docker instead of the public demo server
#   5. tryCatch around routing calls so one failure doesn't kill the run
#   6. Added population-weighted parish rollup (was missing entirely)
#   7. Removed census_api_key() from script body (set once in .Renviron)
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(stringr)
library(tidycensus)
library(tigris)
library(readxl)
library(janitor)
library(tidygeocoder)
library(nngeo)
library(osrm)

options(tigris_use_cache = TRUE)


# -----------------------------------------------------------------------------
# 0. OSRM SETUP (run once in your terminal before this script)
# -----------------------------------------------------------------------------
# FIX 4: Do NOT use the public OSRM demo server for bulk routing. It will
# throttle/fail silently. Run a local OSRM instance via Docker:
#
#   # Download Louisiana (or US South) extract from Geofabrik:
#   wget https://download.geofabrik.de/north-america/us/louisiana-latest.osm.pbf
#
#   docker run -t -v $(pwd):/data osrm/osrm-backend osrm-extract \
#     -p /opt/car.lua /data/louisiana-latest.osm.pbf
#   docker run -t -v $(pwd):/data osrm/osrm-backend osrm-partition \
#     /data/louisiana-latest.osrm
#   docker run -t -v $(pwd):/data osrm/osrm-backend osrm-customize \
#     /data/louisiana-latest.osrm
#   docker run -t -p 5000:5000 -v $(pwd):/data osrm/osrm-backend \
#     osrm-routed --algorithm mld /data/louisiana-latest.osrm
#

# Then point osrm at localhost:
options(osrm.server = "http://localhost:5000/", osrm.profile = "car")


# -----------------------------------------------------------------------------
# 1. API KEY — set once, never hardcode in scripts
# -----------------------------------------------------------------------------
# FIX 7: Run this ONE TIME interactively, then delete it.
# It writes to ~/.Renviron so the key persists across sessions safely.
#
#   tidycensus::census_api_key("YOUR_KEY_HERE", install = TRUE)
#
# After that, just use: Sys.getenv("CENSUS_API_KEY")  ← already picked up automatically


# -----------------------------------------------------------------------------
# 2. Louisiana Parishes
# -----------------------------------------------------------------------------
la_parishes <- tigris::counties(state = "LA", cb = TRUE, year = 2024, class = "sf") |>
  st_transform(5070) |>
  mutate(
    parish       = str_to_upper(NAME),
    parish_geoid = GEOID
  )


# -----------------------------------------------------------------------------
# 3. Census Tracts + Women 19–44 Population
# -----------------------------------------------------------------------------
la_tracts <- tigris::tracts(state = "LA", cb = TRUE, year = 2024, class = "sf") |>
  st_transform(5070) |>
  select(GEOID, geometry)

vars_f_15_44 <- c(
  "B01001_030","B01001_031","B01001_032","B01001_033","B01001_034",
  "B01001_035","B01001_036","B01001_037","B01001_038","B01001_039"
)

acs_f1544 <- tidycensus::get_acs(
  geography = "tract",
  state     = "LA",
  variables = vars_f_15_44,
  year      = 2024,
  survey    = "acs5",
  geometry  = FALSE
) |>
  group_by(GEOID) |>
  summarise(f1544 = sum(estimate, na.rm = TRUE), .groups = "drop")

tract_origins <- la_tracts |>
  left_join(acs_f1544, by = "GEOID") |>
  mutate(f1544 = ifelse(is.na(f1544), 0, f1544))

# Use point-on-surface (better than centroid for irregular shapes)
orig_pts <- tract_origins |>
  mutate(geometry = st_point_on_surface(geometry)) |>
  st_transform(4326) |>
  mutate(oid = row_number())


# -----------------------------------------------------------------------------
# 4. Hospital Data — Download then Read
# -----------------------------------------------------------------------------
# FIX 1: ob_xlsx was assigned but never used; readxl can't read from a URL.
# Download first, then read the local file.

library(tidygeocoder)


ob_url   <- "https://ldh.la.gov/assets/medicaid/hss/docs/HSS_Hospital/Hospitals_OB_NICU_PICU_BURN_updated-2.13.2026.xlsx"
ob_local <- "Hospitals_OB_NICU_PICU_BURN.xlsx"

if (!file.exists(ob_local)) {
  download.file(ob_url, destfile = ob_local, mode = "wb")
}

ob <- readxl::read_xlsx(ob_local, sheet = "2-13-2026") |> 
  janitor::clean_names() |>
  # Remove footer rows — keep only rows with a real hospital name and address
  filter(
    !is.na(hospital),
    !is.na(geographical_address),
    !str_detect(hospital, "^\\*"),          # removes * Birth Ready rows
    !str_detect(hospital, "total Birthing"), # removes "45 total Birthing Units"
    !is.na(zip)                              # removes the BED TOTALS row
  ) |>
  # Remove non-birthing facilities (0 OB beds AND n/a OB level)
  filter(
    !(total_number_of_ob_labor_and_delivery_beds == 0 & 
        highest_ob_level == "n/a")
  ) |>
  # Fix parish name inconsistency
  mutate(
    parish = str_to_upper(str_squish(parish)),
    parish = case_when(
      parish == "BOSSIER CITY" ~ "BOSSIER",
      TRUE ~ parish
    )
  )

cat("Clean hospital count:", nrow(ob), "\n")
cat("Parishes represented:", n_distinct(ob$parish), "\n")


hosp_addr <- ob |>
  transmute(
    name      = hospital,
    address   = geographical_address,
    city      = city,
    state     = "LA",
    zip       = zip,
    parish    = parish,
    full_addr = paste(address, city, state, zip, sep = ", ")
  )

# Verify it looks right before geocoding
cat("Rows to geocode:", nrow(hosp_addr), "\n")
print(head(hosp_addr$full_addr, 5))

library(tidygeocoder)

hosp_geo <- tidygeocoder::geocode(
  hosp_addr,
  address = full_addr,
  method  = "census",
  lat     = lat,
  long    = lon
)

cat("Successfully geocoded:", sum(!is.na(hosp_geo$lon)), "of", nrow(hosp_geo), "\n")

# Fallback for any Census misses
hosp_failed <- hosp_geo |> filter(is.na(lon) | is.na(lat))

if (nrow(hosp_failed) > 0) {
  message(nrow(hosp_failed), " hospitals failed Census geocoding — retrying with OSM")
  hosp_retry <- hosp_failed |>
    select(-lat, -lon) |>
    tidygeocoder::geocode(
      address = full_addr,
      method  = "osm",
      lat     = lat,
      long    = lon
    )
  hosp_geo <- bind_rows(
    hosp_geo |> filter(!is.na(lon) & !is.na(lat)),
    hosp_retry
  )
}

# Louisiana bounding box safety filter
hosp_geo_clean <- hosp_geo |>
  filter(
    !is.na(lat), !is.na(lon),
    lon >= -94.04, lon <= -88.82,
    lat >= 28.92, lat <= 33.02
  )

cat("Final clean hospital count:", nrow(hosp_geo_clean), "\n")

# Show any that failed entirely
if (nrow(hosp_geo_clean) < nrow(ob)) {
  cat("\nHospitals that failed geocoding:\n")
  hosp_geo |>
    filter(is.na(lon) | is.na(lat) | lon < -94.04 | lon > -88.82) |>
    select(name, full_addr) |>
    print()
}

# North Oaks Medical Center, Hammond LA
# Verified coordinates from Google Maps
north_oaks <- hosp_geo_clean |> slice(0) |>  # empty row with same structure
  bind_rows(tibble(
    name      = "North Oaks Medical Center",
    address   = "15790 Paul Vega MD Drive",
    city      = "HAMMOND",
    state     = "LA",
    zip       = 70403,
    parish    = "TANGIPAHOA",
    full_addr = "15790 Paul Vega MD Drive, HAMMOND, LA, 70403",
    lat       = 30.5407,
    lon       = -90.4775
  ))


hosp_geo_clean <- bind_rows(hosp_geo_clean, north_oaks) |>
  mutate(
    # Fix city error on Willis-Knighton South
    city = case_when(
      str_detect(name, "Willis-Knighton South") ~ "SHREVEPORT",
      TRUE ~ city
    ),
    # Fix ST TAMMANY vs ST. TAMMANY inconsistency
    parish = case_when(
      parish == "ST TAMMANY" ~ "ST. TAMMANY",
      TRUE ~ parish
    ),
    # Clean hospital names for display
    name_clean = name |>
      str_remove_all("\\*+") |>
      str_remove("_OFFSITE_.*") |>
      str_squish()
  ) |>
  distinct(name_clean, address, city, zip, .keep_all = TRUE)

cat("Final hospital count after manual fix:", nrow(hosp_geo_clean), "\n")

# Rebuild dest_pts
dest_pts <- st_as_sf(hosp_geo_clean,
                     coords = c("lon","lat"),
                     crs = 4326,
                     remove = FALSE)

cat("dest_pts ready:", nrow(dest_pts), "hospitals\n")

# -----------------------------------------------------------------------------
# 6. Nearest-Neighbor Candidates (K = 15)
# -----------------------------------------------------------------------------
# FIX 3: K=5 is too small for Louisiana. Water barriers (Mississippi River
# oxbows, Lake Pontchartrain, Atchafalaya, bayous) mean the 5 Euclidean-
# nearest hospitals may all be unreachable by road in acceptable time.
# K=15 gives OSRM enough candidates to find the truly nearest routable one.

orig_5070 <- st_transform(orig_pts, 5070)
dest_5070 <- st_transform(dest_pts, 5070)

K <- 15
nearest_idx <- nngeo::st_nn(orig_5070, dest_5070, k = K, progress = TRUE)


# -----------------------------------------------------------------------------
# 7. Routing — with error handling
# -----------------------------------------------------------------------------
# FIX 5: Wrapped in tryCatch so a single bad tract doesn't abort the whole run.
# Returns NA for that tract; you can inspect/re-run failures separately.

get_min_minutes <- function(i) {
  if (!exists("nearest_idx")) stop("Run the nearest-neighbor block first (Section 6)")
  if (!exists("dest_pts"))    stop("Run the hospital geocoding block first (Section 5)")
  tryCatch({
    dsub <- dest_pts[nearest_idx[[i]], ]
    tab  <- osrm::osrmTable(src = orig_pts[i, ], dst = dsub)
    min(tab$durations[1, ], na.rm = TRUE)
  }, error = function(e) {
    message("Routing failed for tract ", orig_pts$GEOID[i], ": ", conditionMessage(e))
    NA_real_
  })
}

# Quick sanity check on 20 tracts before full run
message("--- Sanity check: routing 20 tracts ---")
test_min <- vapply(1:20, get_min_minutes, numeric(1))
print(summary(test_min))

# Full run — consider parallelizing with future.apply for ~1,100 tracts
message("--- Full routing run (~1,100 tracts) ---")
n_tracts    <- nrow(orig_pts)
all_minutes <- vapply(seq_len(n_tracts), get_min_minutes, numeric(1))

saveRDS(all_minutes, "all_minutes_clean.rds")

tract_results <- orig_pts |>
  st_drop_geometry() |>
  mutate(min_minutes = all_minutes)


# -----------------------------------------------------------------------------
# 8. Parish-Level Population-Weighted Rollup (was missing entirely)
# -----------------------------------------------------------------------------
# FIX 6: Spatially join tracts to parishes, then compute weighted mean
# travel time using women 19–44 population as the weight.

tract_sf <- tract_origins |>
  left_join(tract_results |> select(GEOID, min_minutes), by = "GEOID") |>
  mutate(geometry = st_point_on_surface(geometry)) |>
  st_transform(4326)

parish_join <- st_join(
  tract_sf,
  la_parishes |> st_transform(4326) |> select(parish_geoid, parish),
  join = st_within
)

parish_summary <- parish_join |>
  st_drop_geometry() |>
  group_by(parish_geoid, parish) |>
  summarise(
    avg_minutes = if (
      sum(!is.na(min_minutes) & !is.na(f1544) & f1544 > 0) == 0
    ) NA_real_ else weighted.mean(min_minutes, w = f1544, na.rm = TRUE),
    total_f1544   = sum(f1544, na.rm = TRUE),
    n_tracts      = n(),
    n_tracts_na   = sum(is.na(min_minutes)),
    .groups       = "drop"
  ) |>
  arrange(desc(avg_minutes))

write_csv(parish_summary, "mod_distance_to_birthing_hospital_by_parish.csv")
message("Done. Output written to mod_distance_to_birthing_hospital_by_parish.csv")

# Check for parishes with high NA rates (routing failures worth investigating)
parish_summary |>
  filter(n_tracts_na / n_tracts > 0.1) |>
  select(parish, n_tracts, n_tracts_na, avg_minutes) |>
  print()

# =============================================================================
# Travel Time to Nearest Birthing Hospital — Choropleth + MOD Comparison
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(ggplot2)
library(ggspatial)
library(scales)
library(forcats)

# -----------------------------------------------------------------------------
# 1. Load travel time data and join to parish geometries
# -----------------------------------------------------------------------------

travel_time <- read_csv("mod_distance_to_birthing_hospital_by_parish.csv",
                        show_col_types = FALSE) |>
  mutate(parish_geoid = as.character(parish_geoid))

# Join to spatial object (reuse la_parishes from earlier in your script)
travel_map_df <- la_parishes |>
  st_transform(4326) |>
  mutate(parish_geoid = GEOID) |>
  left_join(travel_time, by = "parish_geoid") |>
  mutate(
    # Bin into policy-relevant categories
    time_cat = case_when(
      avg_minutes <  30 ~ "< 30 min",
      avg_minutes <  60 ~ "30–59 min",
      avg_minutes <  90 ~ "60–89 min",
      avg_minutes >= 90 ~ "90+ min",
      TRUE ~ NA_character_
    ),
    time_cat = fct_relevel(time_cat, "< 30 min", "30–59 min", "60–89 min", "90+ min")
  )

# -----------------------------------------------------------------------------
# 2. Bounding box
# -----------------------------------------------------------------------------

la_bbox_t <- st_bbox(travel_map_df)

# -----------------------------------------------------------------------------
# 3. Map — continuous fill with binned legend
# -----------------------------------------------------------------------------

time_colors <- c(
  "< 30 min"  = "#2166ac",   # blue  — good access
  "30–59 min" = "#fee090",   # yellow — moderate
  "60–89 min" = "#f46d43",   # orange — poor
  "90+ min"   = "#a50026"    # red    — crisis
)

p_travel <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.55) +
  
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    height = unit(1, "cm"), width = unit(1, "cm"),
    style = north_arrow_fancy_orienteering()
  ) +
  
  geom_sf(
    data = travel_map_df,
    aes(fill = time_cat),
    color = "white", linewidth = 0.3,
    alpha = 0.82
  ) +
  
  # City labels (reuse city_df from earlier)
  geom_segment(
    data = city_df |> filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.35, color = "grey20"
  ) +
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 3.0, fontface = "bold",
    label.size = 0, label.padding = unit(0.15, "lines"),
    fill = "white", alpha = 0.8
  ) +
  
  scale_fill_manual(
    values   = time_colors,
    na.value = "grey90",
    name     = "Avg. travel time\n(women 19–44\nweighted)",
    drop     = FALSE
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_t["xmin"] - 1.0, la_bbox_t["xmax"] + 0.5),
    ylim  = c(la_bbox_t["ymin"] - 0.5, la_bbox_t["ymax"] + 0.5),
    crs   = 4326
  ) +
  
  labs(
    title    = "Travel Time to Nearest Birthing Hospital in Louisiana",
    subtitle = "Population-weighted average drive time by parish (women ages 19–44)",
    caption  = "Travel time computed via OSRM (OpenStreetMap routing) from Census tract centroids.\nWeighted by ACS 2024 women 19–44 population. Hospital locations: LDH OB facility list (Feb 2026).\nSources: LDH, HRSA, U.S. Census Bureau, OpenStreetMap contributors."
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position  = "right",
    legend.title     = element_text(size = 11, face = "bold"),
    legend.text      = element_text(size = 10),
    plot.title       = element_text(size = 16, face = "bold", margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 11, margin = margin(b = 10)),
    plot.caption     = element_text(size = 9, color = "grey30", margin = margin(t = 10)),
    plot.margin      = margin(12, 12, 12, 12),
    plot.background  = element_rect(fill = "white", color = NA)
  )

p_travel

# Save
ggsave("travel_time_to_birthing_hospital.pdf",
       p_travel, width = 11, height = 8.5, device = cairo_pdf)


# -----------------------------------------------------------------------------
# 4. Join travel time to MOD access categories for comparison
# -----------------------------------------------------------------------------

comparison_df <- travel_time |>
  left_join(
    mod |> mutate(parish_fips5 = case_when(
      nchar(parish_fips) == 5 ~ parish_fips,
      nchar(parish_fips) == 3 ~ paste0("22", str_pad(parish_fips, 3, pad = "0")),
      TRUE ~ parish_fips
    )) |>
      select(parish_fips5, access_cat),
    by = c("parish_geoid" = "parish_fips5")
  ) |>
  mutate(
    access_cat = fct_relevel(
      access_cat,
      "Access to Maternity Care",
      "Moderate Access to Care",
      "Low Access to Care",
      "Maternity Care Desert"
    )
  )

# --- Summary table by MOD category ---
cat("=== Average travel time by MOD access category ===\n")
comparison_df |>
  group_by(access_cat) |>
  summarise(
    n_parishes      = n(),
    mean_minutes    = round(mean(avg_minutes, na.rm = TRUE), 1),
    median_minutes  = round(median(avg_minutes, na.rm = TRUE), 1),
    min_minutes     = round(min(avg_minutes, na.rm = TRUE), 1),
    max_minutes     = round(max(avg_minutes, na.rm = TRUE), 1),
    .groups = "drop"
  ) |>
  print()

# --- Flag mismatches: full-access parishes with long travel times ---
cat("\n=== Full-access parishes with avg travel time > 30 min (worth reviewing) ===\n")
comparison_df |>
  filter(access_cat == "Access to Maternity Care", avg_minutes > 30) |>
  select(parish, avg_minutes, total_f1544) |>
  arrange(desc(avg_minutes)) |>
  print()

# --- Flag deserts with shorter travel times than expected ---
cat("\n=== Maternity care deserts by travel time ===\n")
comparison_df |>
  filter(access_cat == "Maternity Care Desert") |>
  select(parish, avg_minutes, total_f1544) |>
  arrange(avg_minutes) |>
  print()

# --- Boxplot: travel time distribution by MOD category ---
p_box <- ggplot(comparison_df |> filter(!is.na(access_cat)),
                aes(x = access_cat, y = avg_minutes, fill = access_cat)) +
  geom_boxplot(alpha = 0.8, outlier.shape = 21, outlier.size = 2) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.5, color = "grey30") +
  scale_fill_manual(values = access_colors, guide = "none") +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 15)) +
  labs(
    title    = "Travel Time to Nearest Birthing Hospital by MOD Access Category",
    subtitle = "Each point = one parish. Box shows median and IQR.",
    x        = NULL,
    y        = "Avg. travel time (minutes)",
    caption  = "Travel time: OSRM routing, population-weighted by women 19–44 (ACS 2024).\nAccess categories: March of Dimes PeriStats."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x   = element_text(size = 10),
    plot.caption  = element_text(size = 9, color = "grey40")
  )

p_box

ggsave("travel_time_by_MOD_category_boxplot.pdf",
       p_box, width = 10, height = 7, device = cairo_pdf)


# =============================================================================
# Add road distance (miles) to existing routing results
# =============================================================================
# OSRM returns both duration AND distance — we just need to request distance too.
# We'll re-run only the parish summary, not the full tract routing.

# -----------------------------------------------------------------------------
# 1. Update get_min_miles function to extract distance instead of duration
# -----------------------------------------------------------------------------

get_min_miles <- function(i) {
  tryCatch({
    dsub <- dest_pts[nearest_idx[[i]], ]
    tab  <- osrm::osrmTable(
      src       = orig_pts[i, ],
      dst       = dsub,
      measure   = c("duration", "distance")  # request both
    )
    # Distance comes back in meters — convert to miles
    min(tab$distances[1, ], na.rm = TRUE) / 1609.344
  }, error = function(e) {
    message("Distance failed for tract ", orig_pts$GEOID[i], ": ", conditionMessage(e))
    NA_real_
  })
}

# -----------------------------------------------------------------------------
# 2. Sanity check on 20 tracts first
# -----------------------------------------------------------------------------

message("--- Sanity check: distance for 20 tracts ---")
test_miles <- vapply(1:20, get_min_miles, numeric(1))
print(summary(test_miles))

# Quick ratio check — road miles should generally be 10-30% longer than
# straight-line. If you're seeing 2x or more, something is off.
cat("\nRatio check (road miles / straight-line approx):\n")
cat("Mean road miles (test):", round(mean(test_miles, na.rm=TRUE), 1), "\n")

# -----------------------------------------------------------------------------
# 3. Full run
# -----------------------------------------------------------------------------

message("--- Full distance run (~1,100 tracts) ---")
all_miles <- vapply(seq_len(nrow(orig_pts)), get_min_miles, numeric(1))

# Save immediately
saveRDS(all_miles, "all_miles.rds")

# -----------------------------------------------------------------------------
# 4. Parish-level rollup
# -----------------------------------------------------------------------------

tract_miles_results <- orig_pts |>
  st_drop_geometry() |>
  mutate(min_miles = all_miles)

tract_miles_sf <- tract_origins |>
  left_join(tract_miles_results |> select(GEOID, min_miles), by = "GEOID") |>
  mutate(geometry = st_point_on_surface(geometry)) |>
  st_transform(4326)

parish_miles_join <- st_join(
  tract_miles_sf,
  la_parishes |> st_transform(4326) |> select(parish_geoid, parish),
  join = st_within
)

parish_miles_summary <- parish_miles_join |>
  st_drop_geometry() |>
  group_by(parish_geoid, parish) |>
  summarise(
    avg_miles     = weighted.mean(min_miles, w = f1544, na.rm = TRUE),
    total_f1544   = sum(f1544, na.rm = TRUE),
    n_tracts      = n(),
    n_tracts_na   = sum(is.na(min_miles)),
    .groups       = "drop"
  ) |>
  arrange(desc(avg_miles))

# -----------------------------------------------------------------------------
# 5. Join minutes and miles together into one combined output
# -----------------------------------------------------------------------------

parish_combined <- parish_miles_summary |>
  left_join(
    parish_summary |> select(parish_geoid, avg_minutes),
    by = "parish_geoid"
  )|>
  mutate(
    # Implied average speed in mph — sanity check
    # Should be roughly 35-55 mph for rural LA roads
    implied_mph = round((avg_miles / avg_minutes) * 60, 1)
  ) |>
  arrange(desc(avg_miles))

print(parish_combined)

write_csv(parish_combined, "parish_road_miles_and_minutes.csv")

# -----------------------------------------------------------------------------
# 6. Implied speed sanity check
# -----------------------------------------------------------------------------

cat("\n=== Implied speed check (should be ~35-55 mph for rural LA) ===\n")
parish_combined |>
  summarise(
    min_mph    = min(implied_mph, na.rm = TRUE),
    mean_mph   = round(mean(implied_mph, na.rm = TRUE), 1),
    max_mph    = max(implied_mph, na.rm = TRUE)
  ) |>
  print()

# Flag anything implausible
parish_combined |>
  filter(implied_mph < 20 | implied_mph > 80) |>
  select(parish, avg_miles, avg_minutes, implied_mph) |>
  print()

# =============================================================================
# Individual-level threshold analysis — tract-level, women 19-44 weighted
# Replicates and improves on MOD's methodology
# =============================================================================

# We already have all_minutes at the tract level — reload if needed
# all_minutes <- readRDS("all_minutes_clean.rds")

# Rebuild tract-level results with population
tract_threshold <- tract_origins |>
  st_drop_geometry() |>
  mutate(min_minutes = all_minutes) |>
  left_join(
    st_join(
      tract_origins |>
        mutate(geometry = st_point_on_surface(geometry)) |>
        st_transform(4326),
      la_parishes |> st_transform(4326) |> select(parish_geoid, parish),
      join = st_within
    ) |> st_drop_geometry() |> select(GEOID, parish_geoid, parish),
    by = "GEOID"
  )

# -----------------------------------------------------------------------------
# State-level headline statistics
# -----------------------------------------------------------------------------
total_women <- sum(tract_threshold$f1544, na.rm = TRUE)

women_over_30min <- tract_threshold |>
  filter(min_minutes > 30) |>
  summarise(n = sum(f1544, na.rm = TRUE)) |>
  pull(n)

women_over_60min <- tract_threshold |>
  filter(min_minutes > 60) |>
  summarise(n = sum(f1544, na.rm = TRUE)) |>
  pull(n)

women_over_30mi <- tract_threshold |>
  left_join(
    orig_pts |> st_drop_geometry() |> 
      mutate(min_miles = all_miles) |>
      select(GEOID, min_miles),
    by = "GEOID"
  ) |>
  filter(min_miles > 30) |>
  summarise(n = sum(f1544, na.rm = TRUE)) |>
  pull(n)

cat("=== State-level headline statistics ===\n")
cat("Total women 19-44 in Louisiana:", scales::comma(total_women), "\n\n")

cat("Beyond 30 minutes:", scales::comma(women_over_30min), 
    paste0("(", round(women_over_30min/total_women*100, 1), "%)"), "\n")
cat("Beyond 60 minutes:", scales::comma(women_over_60min),
    paste0("(", round(women_over_60min/total_women*100, 1), "%)"), "\n")
cat("Beyond 30 miles:", scales::comma(women_over_30mi),
    paste0("(", round(women_over_30mi/total_women*100, 1), "%)"), "\n\n")

# -----------------------------------------------------------------------------
# Parish-level breakdown — % of women beyond threshold in each parish
# -----------------------------------------------------------------------------
parish_threshold <- tract_threshold |>
  left_join(
    orig_pts |> st_drop_geometry() |>
      mutate(min_miles = all_miles) |>
      select(GEOID, min_miles),
    by = "GEOID"
  ) |>
  group_by(parish_geoid, parish) |>
  summarise(
    total_f1544        = sum(f1544, na.rm = TRUE),
    women_over_30min   = sum(f1544[min_minutes > 30], na.rm = TRUE),
    women_over_60min   = sum(f1544[min_minutes > 60], na.rm = TRUE),
    women_over_30mi    = sum(f1544[min_miles > 30], na.rm = TRUE),
    pct_over_30min     = round(women_over_30min / total_f1544 * 100, 1),
    pct_over_60min     = round(women_over_60min / total_f1544 * 100, 1),
    pct_over_30mi      = round(women_over_30mi  / total_f1544 * 100, 1),
    avg_minutes        = weighted.mean(min_minutes, w = f1544, na.rm = TRUE),
    .groups            = "drop"
  ) |>
  arrange(desc(pct_over_30min))

cat("=== Parish-level % of women beyond 30 minutes ===\n")
print(parish_threshold, n = 30)

write_csv(parish_threshold, "parish_threshold_analysis.csv")

# Checkpoint
stopifnot(
  "parish_threshold must have 64 rows" = nrow(parish_threshold) == 64,
  "parish_threshold must have no NA parishes" = sum(is.na(parish_threshold$parish)) == 0
)
cat("parish_threshold checkpoint passed ✓\n")


# =============================================================================
# NPPES Bulk Download — February 2026
# Filter to Louisiana OB/GYN, CNM, CM providers
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Download
# -----------------------------------------------------------------------------

nppes_url <- "https://download.cms.gov/nppes/NPPES_Data_Dissemination_February_2026_V2.zip"
nppes_zip <- "NPPES_February_2026_V2.zip"

if (!file.exists(nppes_zip)) {
  message("Downloading NPPES bulk file (~1GB) — this will take several minutes...")
  download.file(nppes_url, destfile = nppes_zip, mode = "wb")
  message("Download complete.")
}

# -----------------------------------------------------------------------------
# 2. List contents
# -----------------------------------------------------------------------------

nppes_contents <- unzip(nppes_zip, list = TRUE)
cat("Files in zip:\n")
print(nppes_contents |> arrange(desc(Length)))

# -----------------------------------------------------------------------------
# 3. Read header file to get column names
# -----------------------------------------------------------------------------

header_file <- unzip(nppes_zip, 
                     files = "npidata_pfile_20050523-20260208_fileheader.csv",
                     exdir = tempdir())

headers <- read_csv(header_file, show_col_types = FALSE)
cat("Total columns:", ncol(headers), "\n")
cat("\nAll column names:\n")
print(names(headers))

# =============================================================================
# Chunked read of NPPES bulk file — filter to Louisiana OB/GYN, CNM, CM
# =============================================================================


target_taxonomies_v2 <- c(
  "207V00000X",  # Obstetrics & Gynecology
  "207VX0000X",  # Obstetrics only
  "176B00000X",  # Midwife
  "367A00000X"   # Advanced Practice Midwife (CNMs/CMs)
)

message("Re-filtering NPPES bulk file with corrected taxonomy codes...")

keep_cols <- list(
  "NPI"                                                                = col_character(),
  "Entity Type Code"                                                   = col_character(),
  "NPI Deactivation Date"                                              = col_character(),
  "Provider Business Practice Location Address State Name"             = col_character(),
  "Provider Business Practice Location Address Postal Code"            = col_character(),
  "Provider Business Practice Location Address City Name"              = col_character()
)
for (i in 1:15) {
  keep_cols[[paste0("Healthcare Provider Taxonomy Code_", i)]] <- col_character()
}
col_spec <- do.call(cols, keep_cols)


# Redefine the path to the already-extracted CSV
nppes_csv <- "npidata_pfile_20050523-20260208.csv"

if (!file.exists(nppes_csv)) {
  message("Extracting NPPES CSV from zip — this may take a few minutes...")
  unzip(nppes_zip, 
        files = "npidata_pfile_20050523-20260208.csv", 
        exdir = ".")
  message("Extraction complete.")
}

cat("File exists:", file.exists(nppes_csv), "\n")
cat("File size (GB):", round(file.size(nppes_csv) / 1e9, 1), "\n")



la_providers_v2 <- read_csv_chunked(
  nppes_csv,
  callback = DataFrameCallback$new(function(chunk, pos) {
    
    chunk <- chunk |>
      filter(
        `Entity Type Code` == "1",
        `Provider Business Practice Location Address State Name` == "LA",
        is.na(`NPI Deactivation Date`)
      )
    
    if (nrow(chunk) == 0) return(NULL)
    
    tax_cols <- paste0("Healthcare Provider Taxonomy Code_", 1:15)
    tax_cols_present <- intersect(tax_cols, names(chunk))
    
    chunk |>
      filter(
        rowSums(
          sapply(tax_cols_present, function(col) {
            !is.na(chunk[[col]]) & chunk[[col]] %in% target_taxonomies_v2
          })
        ) > 0
      )
  }),
  chunk_size     = 100000,
  col_types      = col_spec,
  show_col_types = FALSE
)

message("Done. Rows found: ", nrow(la_providers_v2))

# -----------------------------------------------------------------------------
# Classify by corrected taxonomy
# -----------------------------------------------------------------------------

tax_cols <- paste0("Healthcare Provider Taxonomy Code_", 1:15)

la_providers_v2_classified <- la_providers_v2 |>
  mutate(
    provider_type = {
      obgyn_match <- rowSums(
        sapply(tax_cols, function(col) !is.na(la_providers_v2[[col]]) &
                 la_providers_v2[[col]] %in% c("207V00000X", "207VX0000X"))
      ) > 0
      
      adv_midwife_match <- rowSums(
        sapply(tax_cols, function(col) !is.na(la_providers_v2[[col]]) &
                 la_providers_v2[[col]] == "367A00000X")
      ) > 0
      
      midwife_match <- rowSums(
        sapply(tax_cols, function(col) !is.na(la_providers_v2[[col]]) &
                 la_providers_v2[[col]] == "176B00000X")
      ) > 0
      
      case_when(
        obgyn_match       ~ "OB/GYN",
        adv_midwife_match ~ "Advanced Practice Midwife",
        midwife_match     ~ "Midwife",
        TRUE              ~ "Other"
      )
    },
    zip5 = str_sub(
      `Provider Business Practice Location Address Postal Code`, 1, 5
    )
  )

cat("=== Provider counts by type (corrected) ===\n")
la_providers_v2_classified |>
  count(provider_type, sort = TRUE) |>
  print()

# -----------------------------------------------------------------------------
# Parish join
# -----------------------------------------------------------------------------
# Rebuild la_zips
library(zipcodeR)

la_zips <- zip_code_db |>
  filter(state == "LA") |>
  transmute(
    zip5   = zipcode,
    parish = str_to_upper(str_remove(county, " Parish$| County$"))
  )

# Continue with parish join
providers_v2_by_parish <- la_providers_v2_classified |>
  left_join(la_zips, by = "zip5")

parish_providers_v2 <- providers_v2_by_parish |>
  filter(!is.na(parish)) |>
  mutate(
    parish = case_when(
      parish == "LA SALLE" ~ "LASALLE",
      TRUE ~ parish
    )
  ) |>
  group_by(parish) |>
  summarise(
    obgyn       = sum(provider_type == "OB/GYN"),
    adv_midwife = sum(provider_type == "Advanced Practice Midwife"),
    midwife     = sum(provider_type == "Midwife"),
    total       = n(),
    .groups     = "drop"
  ) |>
  arrange(desc(total))

cat("\n=== Parish-level counts (corrected) ===\n")
print(parish_providers_v2, n = 40)

cat("\n=== State totals (corrected) ===\n")
cat("OB/GYN:                   ", sum(parish_providers_v2$obgyn), "\n")
cat("Advanced Practice Midwife:", sum(parish_providers_v2$adv_midwife), "\n")
cat("Midwife:                  ", sum(parish_providers_v2$midwife), "\n")
cat("Total:                    ", sum(parish_providers_v2$total), "\n")



# =============================================================================
# Clinician ratio and final access classification
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Join provider counts to all 64 parishes
# -----------------------------------------------------------------------------
library(tidyr)


all_parishes_providers <- la_parishes |>
  st_drop_geometry() |>
  select(parish, parish_geoid) |>
  left_join(parish_providers_v2, by = "parish") |>
  mutate(
    obgyn       = ifelse(is.na(obgyn),       0, obgyn),
    adv_midwife = ifelse(is.na(adv_midwife), 0, adv_midwife),
    midwife     = ifelse(is.na(midwife),     0, midwife),
    total       = ifelse(is.na(total),       0, total)
  )


cat("=== Parishes with zero providers ===\n")
zero_providers <- all_parishes_providers |>
  filter(total == 0) |>
  select(parish) |>
  arrange(parish)

cat("LASALLE now has providers:", 
    all_parishes_providers |> 
      filter(parish == "LASALLE") |> 
      pull(total), "\n")

cat("Count:", nrow(zero_providers), "\n")
cat(paste(zero_providers$parish, collapse = "\n"), "\n")


# =============================================================================
# Sensitivity analysis — exclude residents/trainees and health educators
# =============================================================================

# Primary taxonomy codes to exclude
exclude_primary <- c(
  "390200000X",  # Student/trainee in organized health care program (residents/fellows)
  "174400000X"   # Health Educator
)

cat("=== Exclusion counts ===\n")
la_providers_v2_classified |>
  filter(`Healthcare Provider Taxonomy Code_1` %in% exclude_primary) |>
  count(`Healthcare Provider Taxonomy Code_1`, provider_type) |>
  print()

# How many total excluded?
n_excluded <- la_providers_v2_classified |>
  filter(`Healthcare Provider Taxonomy Code_1` %in% exclude_primary) |>
  nrow()

cat("\nTotal excluded:", n_excluded, "\n")
cat("Remaining:", nrow(la_providers_v2_classified) - n_excluded, "\n\n")

# Where are the excluded providers located?
cat("=== Excluded providers by parish ===\n")
providers_v2_by_parish |>
  filter(`Healthcare Provider Taxonomy Code_1` %in% exclude_primary) |>
  count(parish, sort = TRUE) |>
  print()

# -----------------------------------------------------------------------------
# Rebuild clean provider dataset excluding trainees/educators
# -----------------------------------------------------------------------------

la_providers_v2_clean <- la_providers_v2_classified |>
  filter(!`Healthcare Provider Taxonomy Code_1` %in% exclude_primary)

cat("\n=== Provider counts after exclusion ===\n")
la_providers_v2_clean |>
  count(provider_type, sort = TRUE) |>
  print()

# Rebuild parish counts
parish_providers_clean <- providers_v2_by_parish |>
  filter(!`Healthcare Provider Taxonomy Code_1` %in% exclude_primary) |>
  filter(!is.na(parish)) |>
  mutate(
    parish = case_when(
      parish == "LA SALLE" ~ "LASALLE",
      TRUE ~ parish
    )
  ) |>
  group_by(parish) |>
  summarise(
    obgyn       = sum(provider_type == "OB/GYN"),
    adv_midwife = sum(provider_type == "Advanced Practice Midwife"),
    midwife     = sum(provider_type == "Midwife"),
    total       = n(),
    .groups     = "drop"
  ) |>
  arrange(desc(total))






# =============================================================================
# AHRF 2024-2025 — Family Physician counts by Louisiana parish
# =============================================================================

ahrf_zip <- "AHRF_USER_TECH_2024-2025.zip"

# List contents
ahrf_files <- unzip(ahrf_zip, list = TRUE)
cat("Files in AHRF zip:\n")
print(ahrf_files |> arrange(desc(Length)))

# Extract the technical documentation files
unzip(ahrf_zip, exdir = "ahrf_docs")

cat("Extracted to ahrf_docs/\n")
list.files("ahrf_docs/Technical Documentation/")

# =============================================================================
# Step 1: Find family physician variables in AHRF documentation
# =============================================================================

library(readxl)

# Read the technical documentation — this has all variable names and definitions
ahrf_tech <- read_excel(
  "ahrf_docs/Technical Documentation/AHRF 2024-2025 Technical Documentation.xlsx",
  sheet = 1  # try sheet 1 first
)

cat("Technical doc dimensions:", nrow(ahrf_tech), "x", ncol(ahrf_tech), "\n")
cat("Column names:\n")
print(names(ahrf_tech))
cat("\nFirst few rows:\n")
print(head(ahrf_tech, 10))

# Scan for the row where variable data actually begins
cat("Scanning for header row...\n")
for (i in 1:50) {
  row <- ahrf_tech[i, ]
  if (any(!is.na(row))) {
    non_na <- row[!is.na(row)]
    if (length(non_na) > 1) {
      cat("Row", i, ":", paste(non_na, collapse = " | "), "\n")
    }
  }
}

# Search for family medicine / OB variables by keyword
cat("\n=== Searching for family medicine variables ===\n")
ahrf_tech |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "FAMILY MED|FAMILY PRAC|FM |FMPHYS"
  ))) |>
  print(n = 20)

cat("\n=== Searching for OB/GYN variables ===\n")
ahrf_tech |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "OBSTET|OB/GYN|GYNEC"
  ))) |>
  print(n = 20)

cat("\n=== Searching for physician count variables ===\n")
ahrf_tech |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "ACTIVE|PATIENT CARE|NONFED"
  ))) |>
  head(20) |>
  print()

# =============================================================================
# Find all family medicine patient care variables + county identifier
# =============================================================================

cat("=== All family medicine patient care variables ===\n")
ahrf_tech |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "FAM MED|FAMMED"
  ))) |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "PATIENT CARE|PTN CR|PC"
  ))) |>
  select(...1, ...3, ...4, ...5) |>
  print(n = 30)

cat("\n=== DO family medicine variables ===\n")
ahrf_tech |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "DO'S|DOS,"
  ))) |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "FAM|PRIM"
  ))) |>
  select(...1, ...3, ...4, ...5) |>
  print(n = 20)

cat("\n=== County/FIPS identifier variables ===\n")
ahrf_tech |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "FIPS|COUNTY CODE|STATE COUNTY"
  ))) |>
  select(...1, ...3, ...4, ...5) |>
  head(10) |>
  print()

cat("\n=== State identifier variable ===\n")
ahrf_tech |>
  filter(if_any(everything(), ~ str_detect(
    str_to_upper(as.character(.)), "STATE ABBR|STATE CODE|STATE NAME"
  ))) |>
  select(...1, ...3, ...4, ...5) |>
  head(10) |>
  print()

# =============================================================================
# AHRF 2024-2025 — Read Louisiana family physician data
# =============================================================================

# List files in the CSV zip
ahrf_csv_zip <- "AHRF_2024-2025_CSV.zip"
ahrf_csv_files <- unzip(ahrf_csv_zip, list = TRUE)
cat("Files in CSV zip:\n")
print(ahrf_csv_files)

# Extract the CSV
ahrf_csv_path <- unzip(ahrf_csv_zip, exdir = "ahrf_data")
cat("\nExtracted files:\n")
print(ahrf_csv_path)

# -----------------------------------------------------------------------------
# Targeted read — only the columns we need
# The AHRF CSV has ~7,000 columns so we select only what we need
# -----------------------------------------------------------------------------

# Variables to pull:
# Identifiers
#   fips_st_cnty        — 5-digit FIPS
#   st_name_abbrev      — state abbreviation
#   cnty_name_st_abbrev — county name + state
#
# Family medicine MDs — total patient care 2025
#   md_nf_fammed_gen_all_pc_23    — Gen FM, all patient care (includes residents)
#   md_nf_fammed_gen_pc_rsdnt_23  — Gen FM, hospital residents only
#   md_nf_fammed_subsp_all_pc_23  — FM subspecialty, all patient care
#   md_nf_fammed_subsp_pc_rsdnt_23 — FM subspecialty, residents only
#
# Family medicine DOs — total patient care 2025
#   do_nf_fammed_gen_all_pc_23    — Gen FM DOs, all patient care
#   do_nf_fammed_subsp_all_pc_23  — FM subspecialty DOs, all patient care
#
# Note: No DO resident breakdown available — DO resident counts are small

target_vars <- c(
  "fips_st_cnty",
  "st_name_abbrev",
  "cnty_name_st_abbrev",
  "md_nf_fammed_gen_all_pc_23",
  "md_nf_fammed_gen_pc_rsdnt_23",
  "md_nf_fammed_subsp_all_pc_23",
  "md_nf_fammed_subsp_pc_rsdnt_23",
  "do_nf_fammed_gen_all_pc_23",
  "do_nf_fammed_subsp_all_pc_23"
)

# Read header first to find column positions
ahrf_csv_file <- ahrf_csv_path[str_detect(ahrf_csv_path, "\\.csv$")][1]
cat("\nReading from:", ahrf_csv_file, "\n")

ahrf_headers <- read_csv(ahrf_csv_file, n_max = 0, show_col_types = FALSE)
cat("Total columns in AHRF CSV:", ncol(ahrf_headers), "\n")

# Check all target variables exist
missing_vars <- target_vars[!target_vars %in% names(ahrf_headers)]
if (length(missing_vars) > 0) {
  cat("WARNING — missing variables:\n")
  print(missing_vars)
} else {
  cat("All target variables found ✓\n")
}

# -----------------------------------------------------------------------------
# Read only Louisiana rows with target columns
# -----------------------------------------------------------------------------

ahrf_raw <- read_csv(
  ahrf_csv_file,
  col_select = all_of(target_vars),
  show_col_types = FALSE
)

# Filter to Louisiana
ahrf_la <- ahrf_raw |>
  filter(st_name_abbrev == "LA")

cat("\nLouisiana rows:", nrow(ahrf_la), "(expected 64)\n")
print(head(ahrf_la, 5))

# -----------------------------------------------------------------------------
# Compute independent family physician count
# Exclude residents for consistency with NPPES trainee exclusion
# -----------------------------------------------------------------------------

ahrf_la_clean <- ahrf_la |>
  mutate(
    across(
      starts_with("md_nf_fammed") | starts_with("do_nf_fammed"),
      ~ suppressWarnings(as.numeric(.))
    ),
    # MD Gen FM: total patient care minus residents
    md_fm_gen_independent = pmax(
      0, 
      coalesce(md_nf_fammed_gen_all_pc_23, 0) - 
        coalesce(md_nf_fammed_gen_pc_rsdnt_23, 0)
    ),
    # MD FM Subspecialty: total patient care minus residents
    md_fm_subsp_independent = pmax(
      0,
      coalesce(md_nf_fammed_subsp_all_pc_23, 0) -
        coalesce(md_nf_fammed_subsp_pc_rsdnt_23, 0)
    ),
    # DO FM: no resident breakdown — use total patient care
    # DO residents in FM at parish level are negligible
    do_fm_gen   = coalesce(do_nf_fammed_gen_all_pc_23,   0),
    do_fm_subsp = coalesce(do_nf_fammed_subsp_all_pc_23, 0),
    
    # Total independent family physicians (MDs + DOs)
    total_fp = md_fm_gen_independent + md_fm_subsp_independent +
      do_fm_gen + do_fm_subsp,
    
    # Clean parish name for joining
    parish = str_to_upper(str_remove(cnty_name_st_abbrev, ",\\s*LA$"))
  ) |>
  select(fips_st_cnty, parish, 
         md_fm_gen_independent, md_fm_subsp_independent,
         do_fm_gen, do_fm_subsp, total_fp)

cat("\n=== Louisiana family physicians (independent, 2024) ===\n")
cat("State total FPs:", sum(ahrf_la_clean$total_fp, na.rm=TRUE), "\n\n")

cat("Parishes with zero FPs:", sum(ahrf_la_clean$total_fp == 0), "\n")
cat("Parishes with at least 1 FP:", sum(ahrf_la_clean$total_fp > 0), "\n\n")

cat("Top 10 parishes by FP count:\n")
ahrf_la_clean |>
  arrange(desc(total_fp)) |>
  select(parish, md_fm_gen_independent, md_fm_subsp_independent,
         do_fm_gen, do_fm_subsp, total_fp) |>
  head(10) |>
  as.data.frame() |>
  print()

cat("\nBottom 10 (zero-provider parishes):\n")
ahrf_la_clean |>
  filter(total_fp == 0) |>
  select(parish, total_fp) |>
  arrange(parish) |>
  as.data.frame() |>
  print()

# =============================================================================
# Join AHRF family physicians to triage classification
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Parish name standardization before join
# -----------------------------------------------------------------------------

cat("=== Parish name check before join ===\n")
ahrf_la_clean |>
  filter(!parish %in% (la_parishes |> st_drop_geometry() |> pull(parish))) |>
  select(parish, total_fp) |>
  print()

# Fix any mismatches
ahrf_la_clean <- ahrf_la_clean |>
  mutate(
    parish = case_when(
      parish == "LA SALLE"    ~ "LASALLE",
      parish == "DE SOTO"     ~ "DE SOTO",
      parish == "ST TAMMANY"  ~ "ST. TAMMANY",
      parish == "ST BERNARD"  ~ "ST. BERNARD",
      parish == "ST MARY"     ~ "ST. MARY",
      parish == "ST JAMES"    ~ "ST. JAMES",
      parish == "ST HELENA"   ~ "ST. HELENA",
      parish == "ST LANDRY"   ~ "ST. LANDRY",
      parish == "ST CHARLES"  ~ "ST. CHARLES",
      parish == "ST MARTIN"   ~ "ST. MARTIN",
      TRUE ~ parish
    )
  )

# Recheck
cat("Remaining mismatches after fix:\n")
ahrf_la_clean |>
  filter(!parish %in% (la_parishes |> st_drop_geometry() |> pull(parish))) |>
  select(parish, total_fp) |>
  print()



# =============================================================================
# Uninsured rate — ACS 2024, women 19-44
# Table B27001: Health Insurance Coverage Status by Sex by Age
# =============================================================================

library(tidycensus)


uninsured_vars_19_44 <- c(
  "B27001_037",  # Female 19-25 total
  "B27001_039",  # Female 19-25 no insurance
  "B27001_040",  # Female 26-34 total
  "B27001_042",  # Female 26-34 no insurance
  "B27001_043",  # Female 35-44 total
  "B27001_045"   # Female 35-44 no insurance
)


uninsured_raw <- tidycensus::get_acs(
  geography = "county",
  state     = "LA",
  variables = uninsured_vars_19_44,
  year      = 2024,
  survey    = "acs5",
  geometry  = FALSE
)

cat("Rows returned:", nrow(uninsured_raw), "\n")
cat("Expected:", 64 * length(uninsured_vars_19_44), "\n")

# -----------------------------------------------------------------------------
# Pivot and compute parish-level uninsured rate
# -----------------------------------------------------------------------------

uninsured_parish <- uninsured_raw |>
  select(GEOID, NAME, variable, estimate) |>
  pivot_wider(names_from = variable, values_from = estimate) |>
  mutate(
    # Total women 19-44
    total_f1944     = B27001_037 + B27001_040 + B27001_043,
    # Uninsured women 19-44
    uninsured_f1944 = B27001_039 + B27001_042 + B27001_045,
    # Uninsured rate
    pct_uninsured   = round(uninsured_f1944 / total_f1944 * 100, 1),
    # MOD threshold: >= 10% uninsured
    high_uninsured  = pct_uninsured >= 10,
    parish          = str_to_upper(str_remove(NAME, " Parish, Louisiana$"))
  ) |>
  select(GEOID, parish, total_f1944, uninsured_f1944,
         pct_uninsured, high_uninsured)

cat("\n=== Louisiana uninsured rate, women 19-44 (ACS 2024) ===\n")
cat("Parishes:", nrow(uninsured_parish), "\n")
cat("State avg uninsured rate:",
    round(sum(uninsured_parish$uninsured_f1944) /
            sum(uninsured_parish$total_f1944) * 100, 1), "%\n")
cat("Parishes at or above 10% threshold:",
    sum(uninsured_parish$high_uninsured), "\n")
cat("Parishes below 10% threshold:",
    sum(!uninsured_parish$high_uninsured), "\n\n")

cat("Highest uninsured rates:\n")
uninsured_parish |>
  arrange(desc(pct_uninsured)) |>
  select(parish, uninsured_f1944, total_f1944, pct_uninsured) |>
  head(15) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nLowest uninsured rates:\n")
uninsured_parish |>
  arrange(pct_uninsured) |>
  select(parish, uninsured_f1944, total_f1944, pct_uninsured) |>
  head(10) |>
  as.data.frame() |>
  print(row.names = FALSE)

write_csv(uninsured_parish, "uninsured_rate_women_f1944_by_parish.csv")
cat("\nSaved: uninsured_rate_women_f1944_by_parish.csv\n")


# ==== Live births weighting instead of age-weighted ====

# Pull tract-level births in past 12 months (ACS 2024)
# B13016_002 = women 15-50 who had a birth in past 12 months

births_tract <- tidycensus::get_acs(
  geography = "tract",
  state     = "LA",
  variables = "B13016_002",
  year      = 2024,
  survey    = "acs5",
  geometry  = FALSE
) |>
  transmute(
    GEOID  = GEOID,
    births = estimate
  ) |>
  mutate(births = ifelse(is.na(births), 0, births))

cat("Tracts with birth data:", nrow(births_tract), "\n")
cat("Total births in ACS estimate:", sum(births_tract$births), "\n")
cat("Tracts with zero births:", sum(births_tract$births == 0), "\n")



# =============================================================================
# Step 1: Hospital count per parish from LDH list
# =============================================================================

hosp_count_parish <- hosp_geo_clean |>
  count(parish, name = "hosp_count") |>
  mutate(parish = str_to_upper(str_squish(parish)))

cat("=== Hospital count per parish ===\n")
hosp_count_parish |>
  arrange(desc(hosp_count)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Parishes WITH at least one hospital
parishes_with_hosp <- hosp_geo_clean |>
  distinct(parish) |>
  nrow()

cat("Parishes with at least one hospital:", parishes_with_hosp, "\n")
cat("Parishes with zero hospitals:", 64 - parishes_with_hosp, "\n")

# More detail — hospital count per parish
hosp_geo_clean |>
  count(parish, name = "hosp_count") |>
  arrange(desc(hosp_count))


# =============================================================================
# Rebuild analysis using live births as weight (MOD-comparable methodology)
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Join births to tract origins
# -----------------------------------------------------------------------------

tract_origins_births <- la_tracts |>
  left_join(births_tract, by = "GEOID") |>
  mutate(births = ifelse(is.na(births), 0, births))

# -----------------------------------------------------------------------------
# 2. Rebuild tract-level results with births weight
# -----------------------------------------------------------------------------

tract_threshold_births <- tract_origins_births |>
  st_drop_geometry() |>
  mutate(min_minutes = all_minutes) |>
  left_join(
    st_join(
      tract_origins_births |>
        mutate(geometry = st_point_on_surface(geometry)) |>
        st_transform(4326),
      la_parishes |> st_transform(4326) |> select(parish_geoid, parish),
      join = st_within
    ) |> st_drop_geometry() |> select(GEOID, parish_geoid, parish),
    by = "GEOID"
  ) |>
  left_join(
    orig_pts |> st_drop_geometry() |>
      mutate(min_miles = all_miles) |>
      select(GEOID, min_miles),
    by = "GEOID"
  )

# -----------------------------------------------------------------------------
# 3. State-level headline statistics — births weighted
# -----------------------------------------------------------------------------

total_births <- sum(tract_threshold_births$births, na.rm = TRUE)

births_over_30min <- tract_threshold_births |>
  filter(min_minutes > 30) |>
  summarise(n = sum(births, na.rm = TRUE)) |>
  pull(n)

births_over_60min <- tract_threshold_births |>
  filter(min_minutes > 60) |>
  summarise(n = sum(births, na.rm = TRUE)) |>
  pull(n)

births_over_30mi <- tract_threshold_births |>
  filter(min_miles > 30) |>
  summarise(n = sum(births, na.rm = TRUE)) |>
  pull(n)

cat("=== State-level statistics (births weighted) ===\n")
cat("Total births in ACS estimate:", scales::comma(total_births), "\n\n")

cat("Beyond 30 minutes:", scales::comma(births_over_30min),
    paste0("(", round(births_over_30min/total_births*100, 1), "%)"), "\n")
cat("Beyond 60 minutes:", scales::comma(births_over_60min),
    paste0("(", round(births_over_60min/total_births*100, 1), "%)"), "\n")
cat("Beyond 30 miles:", scales::comma(births_over_30mi),
    paste0("(", round(births_over_30mi/total_births*100, 1), "%)"), "\n\n")

# -----------------------------------------------------------------------------
# 4. Parish-level breakdown — births weighted
# -----------------------------------------------------------------------------

parish_threshold_births <- tract_threshold_births |>
  group_by(parish_geoid, parish) |>
  summarise(
    total_births       = sum(births, na.rm = TRUE),
    births_over_30min  = sum(births[min_minutes > 30], na.rm = TRUE),
    births_over_60min  = sum(births[min_minutes > 60], na.rm = TRUE),
    births_over_30mi   = sum(births[min_miles > 30], na.rm = TRUE),
    pct_over_30min     = round(births_over_30min / total_births * 100, 1),
    pct_over_60min     = round(births_over_60min / total_births * 100, 1),
    pct_over_30mi      = round(births_over_30mi  / total_births * 100, 1),
    avg_minutes = if (
      sum(!is.na(min_minutes) & !is.na(births) & births > 0) == 0
    ) NA_real_ else weighted.mean(min_minutes, w = births, na.rm = TRUE),
    .groups            = "drop"
  ) |>
  arrange(desc(pct_over_30min))

cat("=== Parish-level % of births beyond 30 minutes ===\n")
print(parish_threshold_births, n = 30)

write_csv(parish_threshold_births, "parish_threshold_births.csv")

# Rebuild clinician ratio using corrected v2 provider data
all_parishes_providers_v2 <- la_parishes |>
  st_drop_geometry() |>
  select(parish, parish_geoid) |>
  left_join(parish_providers_v2, by = "parish") |>
  mutate(
    obgyn       = ifelse(is.na(obgyn), 0, obgyn),
    adv_midwife = ifelse(is.na(adv_midwife), 0, adv_midwife),
    midwife     = ifelse(is.na(midwife), 0, midwife),
    total       = ifelse(is.na(total), 0, total)
  )


# Rebuild ratio for all 64 parishes
clinician_ratio_clean <- la_parishes |>
  st_drop_geometry() |>
  select(parish, parish_geoid) |>
  left_join(parish_providers_clean, by = "parish") |>
  mutate(
    obgyn       = ifelse(is.na(obgyn),       0, obgyn),
    adv_midwife = ifelse(is.na(adv_midwife), 0, adv_midwife),
    midwife     = ifelse(is.na(midwife),     0, midwife),
    total       = ifelse(is.na(total),       0, total)
  ) |>
  left_join(
    parish_threshold_births |> select(parish, total_births),
    by = "parish"
  ) |>
  mutate(
    providers_per_10k_births = round(
      ifelse(total_births > 0, total / total_births * 10000, 0), 1
    ),
    low_provider_ratio = providers_per_10k_births < 60,
    no_providers       = total == 0
  ) |>
  arrange(providers_per_10k_births)
clinician_ratio_final <- all_parishes_providers_v2 |>
  left_join(
    parish_threshold_births |> select(parish, total_births),
    by = "parish"
  ) |>
  mutate(
    providers_per_10k_births = round(
      ifelse(total_births > 0, total / total_births * 10000, 0), 1
    ),
    low_provider_ratio = providers_per_10k_births < 60,
    no_providers       = total == 0
  ) |>
  arrange(providers_per_10k_births)

cat("\n=== State summary (corrected) ===\n")
cat("Parishes with zero providers:", sum(clinician_ratio_final$no_providers), "\n")
cat("Parishes below 60/10k threshold:",
    sum(clinician_ratio_final$low_provider_ratio, na.rm = TRUE), "\n")
cat("Parishes at or above 60/10k threshold:",
    sum(!clinician_ratio_final$low_provider_ratio, na.rm = TRUE), "\n")
cat("Overall state ratio:",
    round(sum(clinician_ratio_final$total) /
            sum(clinician_ratio_final$total_births) * 10000, 1),
    "obstetric providers per 10,000 births\n")

write_csv(clinician_ratio_final, "nppes_clinician_ratio_final_by_parish.csv")

clinician_ratio_clean <- clinician_ratio_clean |>
  mutate(parish = str_to_upper(str_squish(parish)))

hosp_count_parish <- hosp_count_parish |>
  mutate(parish = str_to_upper(str_squish(parish)))

uninsured_parish <- uninsured_parish |>
  mutate(parish = str_to_upper(str_squish(parish)))

# =============================================================================
# Step 2: Assemble full three-dimension MOD-equivalent classification
# =============================================================================

mod_proper <- clinician_ratio_clean |>
  left_join(hosp_count_parish, by = "parish") |>
  mutate(hosp_count = coalesce(hosp_count, 0L)) |>
  left_join(
    uninsured_parish |> select(parish, pct_uninsured, high_uninsured),
    by = "parish"
  ) |>
  mutate(
    pct_uninsured  = coalesce(pct_uninsured, 0),
    high_uninsured = coalesce(high_uninsured, FALSE),
    
    no_hospital         = hosp_count == 0,
    few_hospitals       = hosp_count <= 1,
    adequate_hospitals  = hosp_count >= 2,
    low_clinicians      = providers_per_10k_births < 60,
    adequate_clinicians = providers_per_10k_births >= 60,
    
    is_mod_desert = no_hospital & no_providers,
    
    n_low_conditions =
      as.integer(few_hospitals) +
      as.integer(low_clinicians) +
      as.integer(high_uninsured),
    
    is_mod_full = adequate_hospitals & adequate_clinicians,
    
    mod_proper_cat = case_when(
      is_mod_desert                        ~ "Maternity Care Desert",
      is_mod_full & !high_uninsured        ~ "Access to Maternity Care",
      is_mod_full & high_uninsured         ~ "Moderate Access to Care",
      !is_mod_full & n_low_conditions >= 2 ~ "Low Access to Care",
      TRUE                                 ~ "Moderate Access to Care"
    ),
    
    mod_proper_cat = forcats::fct_relevel(
      mod_proper_cat,
      "Access to Maternity Care",
      "Moderate Access to Care",
      "Low Access to Care",
      "Maternity Care Desert"
    )
  )

cat("\n=== Three-dimension MOD-equivalent classification ===\n")
mod_proper |>
  count(mod_proper_cat) |>
  print()

cat("\n=== MOD original for comparison ===\n")
mod |> count(access_cat) |> print()

cat("\n=== Dimension breakdown ===\n")
cat("Parishes with 0 hospitals:        ", sum(mod_proper$no_hospital), "\n")
cat("Parishes with 1 hospital:         ", 
    sum(mod_proper$hosp_count == 1), "\n")
cat("Parishes with 2+ hospitals:       ", 
    sum(mod_proper$adequate_hospitals), "\n")
cat("Parishes with 0 clinicians:       ", 
    sum(mod_proper$no_providers), "\n")
cat("Parishes below 60/10k clinicians: ", 
    sum(mod_proper$low_clinicians), "\n")
cat("Parishes >= 10% uninsured:        ", 
    sum(mod_proper$high_uninsured, na.rm=TRUE), "\n\n")

cat("=== Parish-level detail ===\n")
mod_proper |>
  select(parish, hosp_count, total, providers_per_10k_births,
         pct_uninsured, mod_proper_cat) |>
  arrange(mod_proper_cat, desc(providers_per_10k_births)) |>
  as.data.frame() |>
  print(row.names = FALSE)

write_csv(
  mod_proper |>
    select(parish, parish_geoid, hosp_count, total,
           providers_per_10k_births, pct_uninsured,
           high_uninsured, no_providers, no_hospital,
           mod_proper_cat),
  "mod_proper_classification_by_parish.csv"
)

cat("\nSaved: mod_proper_classification_by_parish.csv\n")

# =============================================================================
# Double Burden Map — Desert Classification + Travel Time
# Triage framework for policy intervention
# =============================================================================

library(sf)
library(dplyr)
library(ggplot2)
library(ggspatial)
library(forcats)
library(stringr)

# -----------------------------------------------------------------------------
# 1. Build the combined triage classification
# -----------------------------------------------------------------------------

double_burden_df <- parish_threshold |>
  left_join(
    mod |> mutate(parish_fips5 = case_when(
      nchar(parish_fips) == 5 ~ parish_fips,
      nchar(parish_fips) == 3 ~ paste0("22", str_pad(parish_fips, 3, pad = "0")),
      TRUE ~ parish_fips
    )) |>
      select(parish_fips5, access_cat),
    by = c("parish_geoid" = "parish_fips5")
  ) |>
  left_join(
    mod_proper |> select(parish, no_providers, no_hospital),
    by = "parish"
  ) |>
  mutate(
    is_desert   = access_cat == "Maternity Care Desert" |
      (no_providers & no_hospital),
    is_long     = avg_minutes >= 60,
    is_moderate = avg_minutes >= 30 & avg_minutes < 60,
    triage_cat = case_when(
      is_desert  & is_long                 ~ "Crisis: Desert + 60+ min drive",
      is_desert  & is_moderate             ~ "High concern: Desert + 30-59 min drive",
      is_desert  & !is_moderate & !is_long ~ "Desert but proximate (< 30 min)",
      !is_desert & is_long                 ~ "Hidden gap: Full/partial access + 60+ min drive",
      !is_desert & is_moderate             ~ "Moderate concern: Access + 30-59 min drive",
      TRUE                                 ~ "Adequate: Access + < 30 min drive"
    ),
    triage_cat = fct_relevel(
      triage_cat,
      "Crisis: Desert + 60+ min drive",
      "High concern: Desert + 30-59 min drive",
      "Desert but proximate (< 30 min)",
      "Hidden gap: Full/partial access + 60+ min drive",
      "Moderate concern: Access + 30-59 min drive",
      "Adequate: Access + < 30 min drive"
    )
  )

# Print triage summary
cat("=== Triage category counts ===\n")
double_burden_df |>
  count(triage_cat) |>
  mutate(
    pct_parishes = round(n / 64 * 100, 1)
  ) |>
  print()

# -----------------------------------------------------------------------------
# 2. Join to spatial data
# -----------------------------------------------------------------------------

triage_map_df <- la_parishes |>
  st_transform(4326) |>
  mutate(parish_geoid = GEOID) |>
  left_join(double_burden_df, by = "parish_geoid")

# -----------------------------------------------------------------------------
# 3. Color scheme
# -----------------------------------------------------------------------------

triage_colors <- c(
  "Crisis: Desert + 60+ min drive"               = "#67000d",  # darkest red
  "High concern: Desert + 30-59 min drive"        = "#d73027",  # red
  "Desert but proximate (< 30 min)"               = "#f46d43",  # orange
  "Moderate concern: Access + 30-59 min drive"    = "#fee090",  # yellow
  "Adequate: Access + < 30 min drive"             = "#4575b4"   # blue
)

# -----------------------------------------------------------------------------
# 4. Bounding box
# -----------------------------------------------------------------------------

la_bbox_db <- st_bbox(triage_map_df)

# -----------------------------------------------------------------------------
# 5. Plot
# -----------------------------------------------------------------------------

p_double <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.50) +
  
  annotation_north_arrow(
    location    = "tl",
    which_north = "true",
    height      = unit(1, "cm"),
    width       = unit(1, "cm"),
    style       = north_arrow_fancy_orienteering()
  ) +
  
  geom_sf(
    data      = triage_map_df,
    aes(fill  = triage_cat),
    color     = "white",
    linewidth = 0.3,
    alpha     = 0.85
  ) +
  
  # FQHC sites overlaid — shows where infrastructure exists
  geom_sf(
    data  = fqhc_pts |> st_transform(4326),
    aes(shape = "FQHC site"),
    fill  = "black",
    color = "white",
    stroke = 0.6,
    size  = 1.5,
    alpha = 0.9
  ) +
  
  # City labels
  geom_segment(
    data = city_df |> filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.35, color = "grey20"
  ) +
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 3.0, fontface = "bold",
    label.size = 0,
    label.padding = unit(0.15, "lines"),
    fill = "white", alpha = 0.8
  ) +
  
  scale_fill_manual(
    values   = triage_colors,
    na.value = "grey90",
    name     = "Access triage category",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1),
      ncol = 1
    )
  ) +
  
  scale_shape_manual(
    values = c("FQHC site" = 21),
    name   = "Health centers",
    guide  = guide_legend(
      override.aes = list(
        fill   = "black",
        color  = "white",
        stroke = 0.6,
        size   = 3.5,
        alpha  = 1
      )
    )
  ) +
  
  guides(
    fill  = guide_legend(order = 1, override.aes = list(alpha = 1)),
    shape = guide_legend(order = 2)
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_db["xmin"] - 1.0, la_bbox_db["xmax"] + 0.5),
    ylim  = c(la_bbox_db["ymin"] - 0.5, la_bbox_db["ymax"] + 0.5),
    crs   = 4326
  ) +
  
  labs(
    title    = "Maternity Care Access Triage: Louisiana Parishes",
    subtitle = "Five-category triage combining our access classification (LDH/NPPES/ACS 2024-2026) and drive time",
    caption  = paste0(
      "Travel time: OSRM routing, population-weighted by women 19-44 (ACS 2024).\n",
      "Hospital list: LDH OB facility list (Feb 2026). Access classification: LDH Feb 2026 hospitals + ",
      "NPPES Feb 2026 providers + ACS 2024 uninsured (methodology adapted from MOD PeriStats framework).\n",
      "FQHC sites: HRSA Health Center Service Delivery Sites. © OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position  = "right",
    legend.title     = element_text(size = 10, face = "bold"),
    legend.text      = element_text(size = 9),
    legend.spacing.y = unit(0.2, "cm"),
    plot.title       = element_text(size = 16, face = "bold", margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 11, margin = margin(b = 10)),
    plot.caption     = element_text(size = 8, color = "grey30", margin = margin(t = 10)),
    plot.margin      = margin(12, 12, 12, 12),
    plot.background  = element_rect(fill = "white", color = NA)
  )

p_double

ggsave("maternity_access_triage_map.pdf",
       p_double, width = 13, height = 9, device = cairo_pdf)

# -----------------------------------------------------------------------------
# 6. Summary table for presentation
# -----------------------------------------------------------------------------

cat("\n=== Triage summary with population ===\n")
double_burden_df |>
  group_by(triage_cat) |>
  summarise(
    n_parishes   = n(),
    total_women  = sum(total_f1544, na.rm = TRUE),
    pct_women    = round(sum(total_f1544, na.rm = TRUE) /
                           sum(double_burden_df$total_f1544, na.rm = TRUE) * 100, 1),
    .groups      = "drop"
  ) |>
  arrange(triage_cat) |>
  print()


cat("\n=== State summary after exclusion ===\n")
cat("Total providers:", sum(clinician_ratio_clean$total), "\n")
cat("State ratio:", 
    round(sum(clinician_ratio_clean$total) /
            sum(clinician_ratio_clean$total_births) * 10000, 1),
    "per 10,000 births\n")
cat("Parishes with zero providers:", sum(clinician_ratio_clean$no_providers), "\n")
cat("Parishes below 60/10k threshold:",
    sum(clinician_ratio_clean$low_provider_ratio, na.rm=TRUE), "\n")


cat("\n=== Full clinician ratio table ===\n")
clinician_ratio_final |>
  select(parish, total, total_births,
         providers_per_10k_births, low_provider_ratio, no_providers) |>
  as.data.frame() |>
  print()


# -----------------------------------------------------------------------------
# Check Crowley Regional Medical Center / Acadia
# -----------------------------------------------------------------------------

cat("\n=== Acadia Parish hospital check ===\n")
cat("Acadia providers are in Crowley (zip 70526)\n")
cat("Crowley Regional Medical Center — verify if this should be on LDH hospital list\n")
cat("Check: is Crowley Regional on the LDH sheet under a different name?\n")

hosp_geo_clean |>
  filter(str_detect(str_to_upper(name), "CROWLEY") |
           str_detect(str_to_upper(city), "CROWLEY") |
           parish == "ACADIA") |>
  select(name, city, parish) |>
  as.data.frame() |>
  print()

write_csv(clinician_ratio_clean, 
          "nppes_clinician_ratio_clean_by_parish.csv")

cat("\nSaved: nppes_clinician_ratio_clean_by_parish.csv\n")



# -----------------------------------------------------------------------------
# Side-by-side comparison — with vs without exclusions
# -----------------------------------------------------------------------------

cat("\n=== Side-by-side: all providers vs clean (no trainees/educators) ===\n")
comparison_clean <- clinician_ratio_final |>
  select(parish, total_all = total, 
         ratio_all = providers_per_10k_births) |>
  left_join(
    clinician_ratio_clean |>
      select(parish, total_clean = total,
             ratio_clean = providers_per_10k_births,
             no_providers_clean = no_providers),
    by = "parish"
  ) |>
  mutate(
    n_excluded      = total_all - total_clean,
    ratio_change    = round(ratio_all - ratio_clean, 1)
  ) |>
  filter(n_excluded > 0) |>
  arrange(desc(n_excluded))

cat("Parishes affected by exclusions:\n")
comparison_clean |>
  select(parish, total_all, total_clean, n_excluded, 
         ratio_all, ratio_clean) |>
  as.data.frame() |>
  print()




# -----------------------------------------------------------------------------
# 5. Direct comparison — women 19-44 vs births weighting
# -----------------------------------------------------------------------------

cat("\n=== Direct comparison: women 19-44 vs births weighting ===\n")
comparison_weights <- parish_threshold |>
  select(parish, pct_over_30min_f1544 = pct_over_30min,
         avg_min_f1544 = avg_minutes) |>
  left_join(
    parish_threshold_births |>
      select(parish, pct_over_30min_births = pct_over_30min,
             avg_min_births = avg_minutes),
    by = "parish"
  ) |>
  mutate(
    diff_pct     = round(pct_over_30min_f1544 - pct_over_30min_births, 1),
    diff_minutes = round(avg_min_f1544 - avg_min_births, 1)
  ) |>
  arrange(desc(abs(diff_pct)))

cat("Parishes with biggest difference between weightings:\n")
print(comparison_weights |> head(20))

cat("\nState-level summary:\n")
cat("Women 19-44 beyond 30 min:", 
    paste0(round(women_over_30min/total_women*100, 1), "%\n"))
cat("Births beyond 30 min:     ",
    paste0(round(births_over_30min/total_births*100, 1), "%\n"))

# =============================================================================
# Double Burden Map — Births-weighted version
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Build triage classification using births weight
# -----------------------------------------------------------------------------

double_burden_births <- parish_threshold_births |>
  left_join(
    mod |> mutate(parish_fips5 = case_when(
      nchar(parish_fips) == 5 ~ parish_fips,
      nchar(parish_fips) == 3 ~ paste0("22", str_pad(parish_fips, 3, pad = "0")),
      TRUE ~ parish_fips
    )) |>
      select(parish_fips5, access_cat),
    by = c("parish_geoid" = "parish_fips5")
  ) |>
  left_join(
    mod_proper |> select(parish, no_providers, no_hospital),
    by = "parish"
  ) |>
  mutate(
    is_desert = access_cat == "Maternity Care Desert" |
      (no_providers & no_hospital),
    is_long     = avg_minutes >= 60,
    is_moderate = avg_minutes >= 30 & avg_minutes < 60,
    triage_cat = case_when(
      is_desert  & is_long                 ~ "Crisis: Desert + 60+ min drive",
      is_desert  & is_moderate             ~ "High concern: Desert + 30-59 min drive",
      is_desert  & !is_moderate & !is_long ~ "Desert but proximate (< 30 min)",
      !is_desert & is_long                 ~ "Hidden gap: Full/partial access + 60+ min drive",
      !is_desert & is_moderate             ~ "Moderate concern: Access + 30-59 min drive",
      TRUE                                 ~ "Adequate: Access + < 30 min drive"
    ),
    triage_cat = fct_relevel(
      triage_cat,
      "Crisis: Desert + 60+ min drive",
      "High concern: Desert + 30-59 min drive",
      "Desert but proximate (< 30 min)",
      "Hidden gap: Full/partial access + 60+ min drive",
      "Moderate concern: Access + 30-59 min drive",
      "Adequate: Access + < 30 min drive"
    )
  )

# Print triage summary
cat("=== Triage category counts (births weighted) ===\n")
double_burden_births |>
  group_by(triage_cat) |>
  summarise(
    n_parishes  = n(),
    total_births = sum(total_births, na.rm = TRUE),
    pct_births  = round(sum(total_births, na.rm = TRUE) /
                          sum(double_burden_births$total_births, na.rm = TRUE) * 100, 1),
    .groups     = "drop"
  ) |>
  arrange(triage_cat) |>
  print()

# -----------------------------------------------------------------------------
# 2. Compare triage classifications between weightings
# -----------------------------------------------------------------------------

cat("\n=== Parishes that changed triage category between weightings ===\n")
triage_comparison <- double_burden_df |>
  select(parish, triage_f1544 = triage_cat, avg_min_f1544 = avg_minutes) |>
  mutate(triage_f1544 = as.character(triage_f1544)) |>
  left_join(
    double_burden_births |>
      select(parish, triage_births = triage_cat, avg_min_births = avg_minutes) |>
      mutate(triage_births = as.character(triage_births)),
    by = "parish"
  ) |>
  filter(triage_f1544 != triage_births) |>
  select(parish, triage_f1544, triage_births, avg_min_f1544, avg_min_births)

print(triage_comparison)

# -----------------------------------------------------------------------------
# 3. Join to spatial data
# -----------------------------------------------------------------------------

triage_map_births <- la_parishes |>
  st_transform(4326) |>
  mutate(parish_geoid = GEOID) |>
  left_join(double_burden_births, by = "parish_geoid")

# =============================================================================
# Maternity Access Triage Map — Publication Quality
# Rivals MOD PeriStats map with current data and richer classification
# =============================================================================

library(sf)
library(dplyr)
library(ggplot2)
library(ggspatial)
library(ggrepel)
library(stringr)
library(forcats)
library(scales)

# -----------------------------------------------------------------------------
# 1. Verify all inputs are in environment
# -----------------------------------------------------------------------------

stopifnot(
  "triage_map_births missing" = exists("triage_map_births"),
  "hosp_geo_clean missing"    = exists("hosp_geo_clean"),
  "city_df missing"           = exists("city_df"),
  "dest_pts missing"          = exists("dest_pts")
)

cat("All inputs present ✓\n")

# -----------------------------------------------------------------------------
# 2. Prep hospital points
# -----------------------------------------------------------------------------

hosp_sf <- st_as_sf(
  hosp_geo_clean,
  coords = c("lon", "lat"),
  crs    = 4326,
  remove = FALSE
) |>
  st_transform(4326)

cat("Hospitals to plot:", nrow(hosp_sf), "\n")

# -----------------------------------------------------------------------------
# 3. Color palette — policy-grade, colorblind-safe, high contrast
# -----------------------------------------------------------------------------
# Logic: red spectrum = worst, purple = hidden/unexpected, 
#        yellow = caution, blue = adequate

triage_colors_v2 <- c(
  "Crisis: Desert + 60+ min drive"                  = "#67000d",  # deep red
  "High concern: Desert + 30-59 min drive"           = "#d73027",  # red
  "Desert but proximate (< 30 min)"                  = "#f46d43",  # orange
  "Moderate concern: Access + 30-59 min drive"       = "#fee090",  # yellow
  "Adequate: Access + < 30 min drive"                = "#4575b4"   # blue
)

# -----------------------------------------------------------------------------
# 4. Confirm triage_map_births has correct columns
# -----------------------------------------------------------------------------

# Fix parish column if needed
triage_map_plot <- triage_map_births |>
  mutate(
    parish_clean = coalesce(
      if ("parish.y" %in% names(triage_map_births)) parish.y else NULL,
      if ("parish.x" %in% names(triage_map_births)) parish.x else NULL,
      NAME
    )
  ) |>
  st_transform(4326)

cat("Triage categories present:\n")
print(table(triage_map_plot$triage_cat, useNA = "always"))

# -----------------------------------------------------------------------------
# 5. Bounding box
# -----------------------------------------------------------------------------

la_bbox_v2 <- st_bbox(triage_map_plot)

# -----------------------------------------------------------------------------
# 6. State outline
# -----------------------------------------------------------------------------

la_outline <- st_union(triage_map_plot)

# -----------------------------------------------------------------------------
# 7. Build map
# -----------------------------------------------------------------------------

p_triage_v2 <- ggplot() +
  
  # OSM basemap
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  # Parish triage fill
  geom_sf(
    data      = triage_map_plot,
    aes(fill  = triage_cat),
    color     = "white",
    linewidth = 0.25,
    alpha     = 0.92
  ) +
  
  # State outline — clean exterior border
  geom_sf(
    data      = la_outline,
    fill      = NA,
    color     = "grey15",
    linewidth = 0.8
  ) +
  
  # Hospital locations
  geom_sf(
    data  = hosp_sf,
    aes(shape = "Birthing hospital"),
    fill  = "white",
    color = "grey10",
    stroke = 0.9,
    size   = 2.8,
    alpha  = 0.97
  ) +
  
  # City callout lines
  geom_segment(
    data = city_df |> filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3,
    color     = "grey15"
  ) +
  
  # City labels
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size          = 2.8,
    fontface      = "bold",
    label.size    = 0,
    label.padding = unit(0.12, "lines"),
    fill          = "white",
    alpha         = 0.90
  ) +
  
  # North arrow
  annotation_north_arrow(
    location    = "tl",
    which_north = "true",
    height      = unit(0.9, "cm"),
    width       = unit(0.9, "cm"),
    style       = north_arrow_fancy_orienteering(
      fill      = c("grey30", "white"),
      line_col  = "grey20"
    )
  ) +
  
  # Scale bar
  annotation_scale(
    location   = "bl",
    width_hint = 0.2,
    text_cex   = 0.7,
    line_col   = "grey20",
    text_col   = "grey20"
  ) +
  
  # Triage fill scale
  scale_fill_manual(
    values   = triage_colors_v2,
    na.value = "grey85",
    name     = "Maternity care access\ntriage classification",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white", linewidth = 0.3),
      ncol         = 1,
      byrow        = TRUE
    )
  ) +
  
  # Hospital shape scale
  scale_shape_manual(
    values = c("Birthing hospital" = 22),
    name   = "Facility",
    guide  = guide_legend(
      override.aes = list(
        fill   = "white",
        color  = "grey10",
        stroke = 0.9,
        size   = 4.0
      )
    )
  ) +
  
  guides(
    fill  = guide_legend(order = 1),
    shape = guide_legend(order = 2)
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_v2["xmin"] - 0.3, la_bbox_v2["xmax"] + 0.2),
    ylim  = c(la_bbox_v2["ymin"] - 0.2, la_bbox_v2["ymax"] + 0.3),
    crs   = 4326  
  ) +
  
  labs(
    title    = "Maternity Care Access in Louisiana: A Triage Framework",
    subtitle = paste0(
      "Five-category classification combining MOD desert status with ",
      "drive time to nearest active birthing hospital"
    ),
    caption  = paste0(
      "Travel time: OSRM road network routing, weighted by births in past 12 months (ACS 2024 B13016).\n",
      "Hospital locations: LDH OB facility list (February 2026) — 45 active birthing hospitals.\n",
      "Provider access: NPPES February 2026 bulk file, independent obstetric clinicians only (excludes residents).\n",
      "Desert classification: March of Dimes PeriStats 2024. © OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.box        = "vertical",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.spacing.y  = unit(0.25, "cm"),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 10, color = "grey20",
                                     margin = margin(b = 10)),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10),
                                     lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_triage_v2

ggsave("maternity_access_triage_FINAL_v2.pdf",
       p_triage_v2, width = 13, height = 9, device = cairo_pdf)

ggsave("maternity_access_triage_FINAL_v2.png",
       p_triage_v2, width = 13, height = 9, dpi = 300, bg = "white")

cat("Saved v2 — PDF and PNG\n")

# -----------------------------------------------------------------------------
# 2. Join to clinician_ratio_clean and triage
# -----------------------------------------------------------------------------

combined_access <- clinician_ratio_clean |>
  left_join(
    ahrf_la_clean |> select(parish, total_fp),
    by = "parish"
  ) |>
  left_join(
    double_burden_births |>
      select(parish, triage_cat, avg_minutes, is_desert),
    by = "parish"
  ) |>
  mutate(
    # Combined obstetric + FP provider count
    total_with_fp = total + total_fp,
    
    # FP ratio per 10k births
    fp_per_10k_births = round(
      ifelse(total_births > 0, total_fp / total_births * 10000, 0), 1
    ),
    
    # Combined ratio
    combined_per_10k = round(
      ifelse(total_births > 0, total_with_fp / total_births * 10000, 0), 1
    ),
    
    # Does FP coverage push parish above 60/10k threshold?
    fp_bridges_gap = low_provider_ratio & combined_per_10k >= 60
  )

# -----------------------------------------------------------------------------
# 3. Summary by triage category
# -----------------------------------------------------------------------------

cat("\n=== FP coverage by triage category ===\n")
combined_access |>
  filter(!is.na(triage_cat)) |>
  group_by(triage_cat) |>
  summarise(
    n_parishes       = n(),
    total_ob         = sum(total),
    total_fp         = sum(total_fp),
    avg_fp_per_10k   = round(mean(fp_per_10k_births, na.rm=TRUE), 1),
    fp_bridges_gap_n = sum(fp_bridges_gap, na.rm=TRUE),
    .groups          = "drop"
  ) |>
  arrange(triage_cat) |>
  as.data.frame() |>
  print()

# -----------------------------------------------------------------------------
# 4. Crisis and high concern parishes — FP detail
# -----------------------------------------------------------------------------

cat("\n=== Crisis parishes — FP coverage ===\n")
combined_access |>
  filter(triage_cat == "Crisis: Desert + 60+ min drive") |>
  select(parish, total, total_fp, total_births,
         providers_per_10k_births, fp_per_10k_births, 
         combined_per_10k, avg_minutes) |>
  arrange(desc(avg_minutes)) |>
  as.data.frame() |>
  print()

cat("\n=== High concern parishes — FP coverage ===\n")
combined_access |>
  filter(triage_cat == "High concern: Desert + 30-59 min drive") |>
  select(parish, total, total_fp, total_births,
         providers_per_10k_births, fp_per_10k_births,
         combined_per_10k, avg_minutes) |>
  arrange(total_fp) |>
  as.data.frame() |>
  print()

# -----------------------------------------------------------------------------
# 5. Parishes where FPs bridge the gap
# -----------------------------------------------------------------------------

cat("\n=== Parishes where FP coverage bridges the 60/10k gap ===\n")
cat("(below threshold on OB/GYN alone, above when FPs included)\n")
combined_access |>
  filter(fp_bridges_gap) |>
  select(parish, total, total_fp, total_births,
         providers_per_10k_births, combined_per_10k, triage_cat) |>
  arrange(providers_per_10k_births) |>
  as.data.frame() |>
  print()

# -----------------------------------------------------------------------------
# 6. Zero-OB parishes — what FP coverage exists?
# -----------------------------------------------------------------------------

cat("\n=== Zero OB/GYN parishes — FP as only provider ===\n")
combined_access |>
  filter(no_providers) |>
  select(parish, total, total_fp, total_births,
         fp_per_10k_births, triage_cat) |>
  arrange(total_fp) |>
  as.data.frame() |>
  print()

# -----------------------------------------------------------------------------
# 7. Save
# -----------------------------------------------------------------------------

write_csv(
  combined_access |>
    select(parish, parish_geoid, obgyn, adv_midwife, midwife,
           total, total_fp, total_with_fp, total_births,
           providers_per_10k_births, fp_per_10k_births,
           combined_per_10k, low_provider_ratio, no_providers,
           fp_bridges_gap, triage_cat, avg_minutes),
  "combined_provider_access_by_parish.csv"
)

cat("\nSaved: combined_provider_access_by_parish.csv\n")

cat("=== Key policy findings from combined analysis ===\n\n")

cat("1. STRUCTURAL DESERT — no OB/GYN, no hospital, long drive:\n")
combined_access |>
  filter(no_providers, triage_cat %in% c(
    "Crisis: Desert + 60+ min drive",
    "High concern: Desert + 30-59 min drive"
  )) |>
  mutate(
    fp_safety_net = case_when(
      total_fp == 0 ~ "No safety net",
      total_fp <= 2 ~ "Minimal (1-2 FPs)",
      total_fp <= 5 ~ "Limited (3-5 FPs)",
      TRUE          ~ "Moderate (6+ FPs)"
    )
  ) |>
  count(triage_cat, fp_safety_net) |>
  arrange(triage_cat, fp_safety_net) |>
  as.data.frame() |>
  print()

cat("\n2. FP bridges gap — but delivery capacity unconfirmed:\n")
cat("40 of 42 below-threshold parishes reach 60/10k when FPs included\n")
cat("However: AHRF counts ALL patient care FPs regardless of obstetric practice\n")
cat("Louisiana FP delivery rates are not captured in any available dataset\n")
cat("FP counts should be treated as ceiling estimate, not confirmed capacity\n\n")

cat("3. Parishes where FP coverage is the ONLY safety net\n")
cat("(zero OB/GYN, zero adv midwife, zero midwife):\n")
combined_access |>
  filter(no_providers, total_fp > 0) |>
  select(parish, total_fp, total_births, 
         fp_per_10k_births, avg_minutes, triage_cat) |>
  filter(!triage_cat %in% c(
    "Adequate: Access + < 30 min drive"
  )) |>
  arrange(total_fp, desc(avg_minutes)) |>
  as.data.frame() |>
  print()


# -----------------------------------------------------------------------------
# 4. Plot
# -----------------------------------------------------------------------------

p_double_births <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.50) +
  
  annotation_north_arrow(
    location    = "tl",
    which_north = "true",
    height      = unit(1, "cm"),
    width       = unit(1, "cm"),
    style       = north_arrow_fancy_orienteering()
  ) +
  
  geom_sf(
    data      = triage_map_births,
    aes(fill  = triage_cat),
    color     = "white",
    linewidth = 0.3,
    alpha     = 0.85
  ) +
  
  geom_sf(
    data   = fqhc_pts |> st_transform(4326),
    aes(shape = "FQHC site"),
    fill   = "black",
    color  = "white",
    stroke = 0.6,
    size   = 1.5,
    alpha  = 0.9
  ) +
  
  geom_segment(
    data = city_df |> filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.35, color = "grey20"
  ) +
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 3.0, fontface = "bold",
    label.size = 0,
    label.padding = unit(0.15, "lines"),
    fill = "white", alpha = 0.8
  ) +
  
  scale_fill_manual(
    values   = triage_colors,
    na.value = "grey90",
    name     = "Access triage category",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1),
      ncol = 1
    )
  ) +
  
  scale_shape_manual(
    values = c("FQHC site" = 21),
    name   = "Health centers",
    guide  = guide_legend(
      override.aes = list(
        fill   = "black",
        color  = "white",
        stroke = 0.6,
        size   = 3.5,
        alpha  = 1
      )
    )
  ) +
  
  guides(
    fill  = guide_legend(order = 1, override.aes = list(alpha = 1)),
    shape = guide_legend(order = 2)
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_db["xmin"] - 1.0, la_bbox_db["xmax"] + 0.5),
    ylim  = c(la_bbox_db["ymin"] - 0.5, la_bbox_db["ymax"] + 0.5),
    crs   = 4326
  ) +
  
  labs(
    title    = "Maternity Care Access Triage: Louisiana Parishes",
    subtitle = "Births-weighted six-category triage combining updated parish access classification and drive time",
    caption  = paste0(
      "Travel time: OSRM routing, births-weighted using ACS 2024 tract-level births.\n",
      "Access classification: LDH February 2026 birthing hospitals + ",
      "NPPES February 2026 independent obstetric clinicians + ACS 2024 uninsured rates.\n",
      "FQHC sites: HRSA Health Center Service Delivery Sites. © OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position  = "right",
    legend.title     = element_text(size = 10, face = "bold"),
    legend.text      = element_text(size = 9),
    legend.spacing.y = unit(0.2, "cm"),
    plot.title       = element_text(size = 16, face = "bold", margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 11, margin = margin(b = 10)),
    plot.caption     = element_text(size = 8, color = "grey30", margin = margin(t = 10)),
    plot.margin      = margin(12, 12, 12, 12),
    plot.background  = element_rect(fill = "white", color = NA)
  )

p_double_births

ggsave("maternity_access_triage_map_births.pdf",
       p_double_births, width = 13, height = 9, device = cairo_pdf)


# =============================================================================
# FQHCs per triage category — infrastructure leverage analysis
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Join FQHC points to triage categories
# -----------------------------------------------------------------------------

fqhc_triage <- st_join(
  fqhc_pts |> st_transform(4326),
  triage_map_births |>
    mutate(parish_clean = coalesce(parish.y, parish.x, NAME)) |>
    select(parish = parish_clean, triage_cat, avg_minutes, total_births),
  join = st_within
) |>
  st_drop_geometry()

double_burden_births_keyed <- double_burden_births |>
  mutate(parish_key = norm_parish(parish))

fqhc_triage_keyed <- fqhc_triage |>
  mutate(parish_key = norm_parish(parish.y))

# -----------------------------------------------------------------------------
# 2. FQHCs per triage category
# -----------------------------------------------------------------------------

cat("=== FQHCs by triage category ===\n")
fqhc_per_triage <- fqhc_triage |>
  count(triage_cat, name = "fqhc_sites") |>
  left_join(
    double_burden_births |>
      group_by(triage_cat) |>
      summarise(
        n_parishes   = n(),
        total_births = sum(total_births, na.rm = TRUE),
        .groups      = "drop"
      ),
    by = "triage_cat"
  ) |>
  mutate(
    fqhc_per_parish = round(fqhc_sites / n_parishes, 1),
    fqhc_per_1000_births = round(fqhc_sites / total_births * 1000, 1)
  ) |>
  arrange(triage_cat)

print(fqhc_per_triage)

# -----------------------------------------------------------------------------
# 3. Parish-level detail for crisis and high concern categories
# -----------------------------------------------------------------------------

cat("\n=== Crisis parishes — FQHC detail ===\n")
fqhc_triage_keyed |>
  filter(triage_cat == "Crisis: Desert + 60+ min drive") |>
  count(parish_key, name = "fqhc_sites") |>
  left_join(
    double_burden_births_keyed |>
      filter(triage_cat == "Crisis: Desert + 60+ min drive") |>
      select(parish, parish_key, avg_minutes, total_births),
    by = "parish_key"
  ) |>
  arrange(desc(avg_minutes)) |>
  select(parish, fqhc_sites, avg_minutes, total_births) |>
  print()

# Check for crisis parishes with zero FQHCs
crisis_parishes <- double_burden_births |>
  mutate(parish_key = norm_parish(parish)) |>
  filter(triage_cat == "Crisis: Desert + 60+ min drive") |>
  distinct(parish, parish_key)

fqhc_crisis_count <- fqhc_triage |>
  mutate(parish_key = norm_parish(parish.y)) |>
  filter(triage_cat == "Crisis: Desert + 60+ min drive") |>
  count(parish_key, name = "fqhc_sites")

crisis_no_fqhc <- crisis_parishes |>
  left_join(fqhc_crisis_count, by = "parish_key") |>
  mutate(fqhc_sites = ifelse(is.na(fqhc_sites), 0, fqhc_sites)) |>
  filter(fqhc_sites == 0) |>
  left_join(
    double_burden_births_keyed |>
      select(parish_key, avg_minutes, total_births),
    by = "parish_key"
  ) |>
  select(parish, fqhc_sites, avg_minutes, total_births)

print(crisis_no_fqhc)

high_concern_parishes <- double_burden_births |>
  mutate(parish_key = norm_parish(parish)) |>
  filter(triage_cat == "High concern: Desert + 30-59 min drive") |>
  distinct(parish, parish_key)

fqhc_high_count <- fqhc_triage |>
  mutate(parish_key = norm_parish(parish.y)) |>
  filter(triage_cat == "High concern: Desert + 30-59 min drive") |>
  count(parish_key, name = "fqhc_sites")

high_concern_parishes |>
  left_join(fqhc_high_count, by = "parish_key") |>
  mutate(fqhc_sites = ifelse(is.na(fqhc_sites), 0, fqhc_sites)) |>
  left_join(
    double_burden_births_keyed |>
      select(parish_key, avg_minutes, total_births),
    by = "parish_key"
  ) |>
  arrange(fqhc_sites, desc(avg_minutes)) |>
  select(parish, fqhc_sites, avg_minutes, total_births) |>
  print(n = 20)

# -----------------------------------------------------------------------------
# 4. Hidden gap parishes
# -----------------------------------------------------------------------------

cat("\n=== Hidden gap parishes — FQHC detail ===\n")
hidden_parishes <- double_burden_births |>
  mutate(parish_key = norm_parish(parish)) |>
  filter(triage_cat == "Hidden gap: Full/partial access + 60+ min drive") |>
  distinct(parish, parish_key)

if (nrow(hidden_parishes) == 0) {
  cat("No Hidden gap parishes in current classification.\n")
} else {
  fqhc_hidden_count <- fqhc_triage |>
    mutate(parish_key = norm_parish(parish)) |>
    filter(triage_cat == "Hidden gap: Full/partial access + 60+ min drive") |>
    count(parish_key, name = "fqhc_sites")
  
  hidden_detail <- hidden_parishes |>
    left_join(fqhc_hidden_count, by = "parish_key") |>
    mutate(fqhc_sites = dplyr::coalesce(fqhc_sites, 0L)) |>
    left_join(
      double_burden_births |>
        mutate(parish_key = norm_parish(parish)) |>
        select(parish_key, avg_minutes, total_births, triage_cat),
      by = "parish_key"
    ) |>
    select(parish, fqhc_sites, avg_minutes, total_births, triage_cat) |>
    arrange(desc(avg_minutes)) |>
    print()
}

# -----------------------------------------------------------------------------
# 5. Summary insight
# -----------------------------------------------------------------------------

cat("\n=== Key policy insight ===\n")
crisis_fqhc <- fqhc_per_triage |>
  filter(triage_cat == "Crisis: Desert + 60+ min drive") |>
  pull(fqhc_sites)

adequate_fqhc <- fqhc_per_triage |>
  filter(triage_cat == "Adequate: Access + < 30 min drive") |>
  pull(fqhc_sites)

adequate_parishes <- fqhc_per_triage |>
  filter(triage_cat == "Adequate: Access + < 30 min drive") |>
  pull(n_parishes)

crisis_parishes_n <- fqhc_per_triage |>
  filter(triage_cat == "Crisis: Desert + 60+ min drive") |>
  pull(n_parishes)

cat("FQHCs in crisis parishes:", crisis_fqhc, 
    "across", crisis_parishes_n, "parishes\n")
cat("FQHCs in adequate parishes:", adequate_fqhc,
    "across", adequate_parishes, "parishes\n")
cat("FQHCs per parish — crisis:", round(crisis_fqhc/crisis_parishes_n, 1), "\n")
cat("FQHCs per parish — adequate:", round(adequate_fqhc/adequate_parishes, 1), "\n")


# Save clean FQHC triage summary — remove misleading per_1000_births column
fqhc_triage_summary <- fqhc_per_triage |>
  select(triage_cat, n_parishes, fqhc_sites, fqhc_per_parish) |>
  arrange(triage_cat)

write_csv(fqhc_triage_summary, "fqhc_by_triage_category.csv")

# Save parish-level detail for crisis and high concern
crisis_detail <- crisis_parishes |>
  left_join(fqhc_crisis_count, by = "parish_key") |>
  mutate(fqhc_sites = dplyr::coalesce(fqhc_sites, 0L)) |>
  left_join(
    double_burden_births |>
      mutate(parish_key = norm_parish(parish)) |>
      select(parish_key, avg_minutes, total_births, triage_cat),
    by = "parish_key"
  ) |>
  select(parish, fqhc_sites, avg_minutes, total_births, triage_cat) |>
  arrange(desc(avg_minutes))

write_csv(crisis_detail, "fqhc_crisis_parishes_detail.csv")

high_concern_detail <- high_concern_parishes |>
  left_join(fqhc_high_count, by = "parish_key") |>
  mutate(fqhc_sites = dplyr::coalesce(fqhc_sites, 0L)) |>
  left_join(
    double_burden_births |>
      mutate(parish_key = norm_parish(parish)) |>
      select(parish_key, avg_minutes, total_births, triage_cat),
    by = "parish_key"
  ) |>
  select(parish, fqhc_sites, avg_minutes, total_births, triage_cat) |>
  arrange(fqhc_sites, desc(avg_minutes))

write_csv(high_concern_detail, "fqhc_high_concern_parishes_detail.csv")

if (exists("hidden_detail")) {
  write_csv(hidden_detail, "fqhc_hidden_gap_parishes_detail.csv")
}

cat("=== Files saved ===\n")
cat("fqhc_by_triage_category.csv\n")
cat("fqhc_crisis_parishes_detail.csv\n")
cat("fqhc_high_concern_parishes_detail.csv\n")
cat("fqhc_hidden_gap_parishes_detail.csv\n")

# Print final clean summary for review
cat("\n=== Final clean summary table ===\n")
print(fqhc_triage_summary)



df <- mod_proper |>
  select(parish, parish_geoid, mod_proper_cat) |>
  mutate(parish_fips = parish_geoid) |>
  left_join(deaths_18_23, by = "parish_fips") |>
  left_join(
    births_18_23 |> rename(parish = parish_name),
    by = "parish"
  ) |>
  mutate(
    mmr_2018_2023 = ifelse(
      publish_ok & !is.na(births_2018_2023) & births_2018_2023 > 0,
      (deaths_num / births_2018_2023) * 100000,
      NA_real_
    )
  )


# ==== Join March of Dimes categories to parishes and start mapping ====

library(ggplot2)

library(forcats)
library(dplyr)

la_parishes_mod <- la_parishes |>
  left_join(
    mod_proper |>
      transmute(
        parish_geoid,
        mod_access_cat = as.character(mod_proper_cat)
      ),
    by = c("GEOID" = "parish_geoid")
  )


city_sf <- st_as_sf(city_labels, coords = c("lon","lat"), crs = 4326) %>%
  st_transform(st_crs(la_parishes_mod))


# MAP 1: FQHCs + maternity care deserts/access categories
library(sf)
library(dplyr)
library(forcats)
library(ggplot2)
library(ggrepel)

# --- Ensure factor order (you already have this) ---
la_parishes_mod <- la_parishes_mod %>%
  mutate(
    mod_access_cat = fct_relevel(
      mod_access_cat,
      "Access to Maternity Care",
      "Moderate Access to Care",
      "Low Access to Care",
      "Maternity Care Desert"
    )
  )

# --- Make CRS consistent ---
la_parishes_mod <- st_transform(la_parishes_mod, 5070)
fqhc_pts        <- st_transform(fqhc_pts, 5070)

city_sf <- st_as_sf(city_labels, coords = c("lon","lat"), crs = 4326) %>%
  st_transform(5070)


la_bbox <- st_bbox(st_transform(la_parishes_mod, 4326))


# --- Plot ---
library(ggspatial)
library(prettymapr)

ggplot() +
  
  # OSM basemap tile (drawn first, underneath everything)
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.6) +
  
  annotation_north_arrow(
    location = "tl",          # top-left; options: "tl", "tr", "bl", "br"
    which_north = "true",
    height = unit(1, "cm"),
    width  = unit(1, "cm"),
    style  = north_arrow_fancy_orienteering()  # options below
  ) +
  
  
  # Parish fills — alpha < 1 so OSM shows through subtly
  geom_sf(
    data = la_parishes_mod,
    aes(fill = mod_access_cat),
    color = "white", linewidth = 0.35,
    alpha = 0.78
  ) +
  
  # FQHC points — shape in aes() so it appears in legend
  geom_sf(
    data = fqhc_pts,
    aes(shape = "FQHC site"),
    fill = "black", color = "white",
    stroke = 0.6, size = 1.5, alpha = 0.95
  ) +
  
  # Callout lines
  geom_segment(
    data = city_df %>% filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.35, color = "grey20"
  ) +
  
  # City labels
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 3.0,
    fontface = "bold",
    label.size = 0,
    label.padding = unit(0.15, "lines"),
    fill = "white",
    alpha = 0.8
  ) +
  
  scale_fill_manual(
    values   = access_colors,
    na.value = "grey90",
    name     = "Maternity care access",
    drop     = FALSE
  ) +
  
  # FQHC legend
  scale_shape_manual(
    values = c("FQHC site" = 21),
    name   = "Health centers",
    guide  = guide_legend(
      override.aes = list(
        fill   = "black",
        color  = "white",
        stroke = 0.6,
        size   = 3.5,
        alpha  = 1
      )
    )
  ) +
  
  guides(
    fill  = guide_legend(order = 1, override.aes = list(alpha = 1)),
    shape = guide_legend(order = 2)
  ) +
  
  coord_sf(
    datum = NA,
    xlim = c(la_bbox["xmin"] - 1.0, la_bbox["xmax"] + 0.5),
    ylim = c(la_bbox["ymin"] - 0.5, la_bbox["ymax"] + 0.5),
    crs = 4326
  ) +
  
  labs(
    title    = "Maternity Care Access in Louisiana",
    subtitle = "Updated parish maternity access classification with FQHC site locations (HRSA)",
    caption  = "Access categories reflect the hospital-provider-insurance framework built from LDH Feb 2026 hospitals, NPPES Feb 2026 clinicians, and ACS 2024 uninsured rates.
    \nDots show FQHC sites (grantees only). FQHC source: HRSA HCSD; © OpenStreetMap contributors."  ) +
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.title      = element_text(size = 11, face = "bold"),
    legend.text       = element_text(size = 10),
    legend.spacing.y  = unit(0.3, "cm"),
    plot.title        = element_text(size = 16, face = "bold", margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 11, margin = margin(b = 10)),
    plot.caption      = element_text(size = 9, color = "grey30", margin = margin(t = 10)),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

# MAP 2 Maternity Care Access in LA

library(dplyr)
library(sf)
library(ggplot2)
library(ggspatial)
library(units)

full_access_level <- "Access to Maternity Care"

la_parishes_mod2 <- la_parishes_mod %>%
  mutate(
    access_highlight = if_else(mod_access_cat == full_access_level,
                               full_access_level,
                               "Other parishes"),
    access_highlight = factor(access_highlight,
                              levels = c(full_access_level, "Other parishes"))
  )

highlight_colors <- c(
  "Access to Maternity Care" = access_colors[["Access to Maternity Care"]],
  "Other parishes"           = "grey70"
)

# Fix: coerce NA in_full_access to FALSE so no points are silently dropped
fqhc_tagged <- st_join(fqhc_pts, la_parishes_mod %>% select(mod_access_cat), left = TRUE) %>%
  mutate(
    in_full_access = !is.na(mod_access_cat) & mod_access_cat == full_access_level,
    dot_alpha      = if_else(in_full_access, 0.95, 0.45)
  )

la_state_outline <- st_union(la_parishes_mod2)

# Bounding box in 4326 (same as Map 1)
la_bbox <- st_bbox(st_transform(la_parishes_mod2, 4326))

ggplot() +
  
  # OSM basemap
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.6) +
  
  annotation_north_arrow(
    location = "tl",          # top-left; options: "tl", "tr", "bl", "br"
    which_north = "true",
    height = unit(1, "cm"),
    width  = unit(1, "cm"),
    style  = north_arrow_fancy_orienteering()  # options below
  ) +
  
  # Parish fills
  geom_sf(
    data = la_parishes_mod2,
    aes(fill = access_highlight),
    color = "grey40", linewidth = 0.35,
    alpha = 0.82
  ) +
  
  # State outline
  geom_sf(
    data = la_state_outline,
    fill = NA, color = "grey20", linewidth = 0.7
  ) +
  
  # Thicker border on full-access parishes to highlight them
  geom_sf(
    data = la_parishes_mod2 %>% filter(access_highlight == full_access_level),
    fill = NA, color = "grey10", linewidth = 0.7
  ) +
  
  # FQHC points — shape in aes() for legend; alpha varies by access category
  geom_sf(
    data    = fqhc_tagged %>% arrange(in_full_access),  # draw dim points first
    aes(shape = "FQHC site", alpha = dot_alpha),
    fill    = "black", color = "white",
    stroke  = 0.6, size = 1.5
  ) +
  
  # City callout lines
  geom_segment(
    data = city_df %>% filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.35, color = "grey20"
  ) +
  
  # City labels
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 3.0, fontface = "bold",
    label.size = 0, label.padding = unit(0.15, "lines"),
    fill = "white", alpha = 0.8
  ) +
  
  scale_fill_manual(
    values   = highlight_colors,
    limits   = names(highlight_colors),
    breaks   = names(highlight_colors),
    drop     = FALSE,
    name     = "Maternity care access",
    na.value = "grey90"
  ) +
  
  scale_shape_manual(
    values = c("FQHC site" = 21),
    name   = "Health centers",
    guide  = guide_legend(
      override.aes = list(
        shape  = 21,
        fill   = "black",
        color  = "white",
        stroke = 0.6,
        size   = 3.5,
        alpha  = 1
      )
    )
  ) +
  
  # Hide the alpha scale from legend
  scale_alpha_identity(guide = "none") +
  
  guides(
    fill  = guide_legend(order = 1, override.aes = list(alpha = 1, shape = NA)),
    shape = guide_legend(order = 2)
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox["xmin"] - 1.0, la_bbox["xmax"] + 0.5),
    ylim  = c(la_bbox["ymin"] - 0.5, la_bbox["ymax"] + 0.5),
    crs   = 4326
  ) +
  
  labs(
    title    = "FQHC Sites and Full-Access Parishes in Louisiana",
    subtitle = 'Highlighted parishes are classified as "Access to Maternity Care" under the updated hospital-provider-insurance framework. Dots show FQHC sites (HRSA).',
    caption  = "Brighter dots fall within full-access parishes; dimmed dots fall outside.
    \nAccess categories reflect LDH Feb 2026 hospitals, NPPES Feb 2026 clinicians, and ACS 2024 uninsured rates. FQHC source: HRSA HCSD; © OpenStreetMap contributors.") +  
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.box        = "vertical",
    legend.title      = element_text(size = 11, face = "bold"),
    legend.text       = element_text(size = 10),
    legend.spacing.y  = unit(0.3, "cm"),
    plot.title        = element_text(size = 16, face = "bold", margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 11, margin = margin(b = 10)),
    plot.caption      = element_text(size = 9, color = "grey30", margin = margin(t = 10)),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )


# === Build LDH region ===

region_lookup <- tribble(
  ~region, ~parish,
  1, "JEFFERSON", 1, "ORLEANS", 1, "PLAQUEMINES", 1, "ST. BERNARD",
  2, "ASCENSION", 2, "EAST BATON ROUGE", 2, "EAST FELICIANA", 2, "IBERVILLE", 2, "POINTE COUPEE", 2, "WEST BATON ROUGE", 2, "WEST FELICIANA",
  3, "ASSUMPTION", 3, "LAFOURCHE", 3, "ST. CHARLES", 3, "ST. JAMES", 3, "ST. JOHN THE BAPTIST", 3, "TERREBONNE",
  4, "ACADIA", 4, "EVANGELINE", 4, "IBERIA", 4, "LAFAYETTE", 4, "ST. LANDRY", 4, "ST. MARTIN", 4, "VERMILION",
  5, "ALLEN", 5, "BEAUREGARD", 5, "CALCASIEU", 5, "CAMERON", 5, "JEFFERSON DAVIS",
  6, "AVOYELLES", 6, "CATAHOULA", 6, "CONCORDIA", 6, "GRANT", 6, "LASALLE", 6, "RAPIDES", 6, "VERNON", 6, "WINN",
  7, "BIENVILLE", 7, "BOSSIER", 7, "CADDO", 7, "CLAIBORNE", 7, "DESOTO", 7, "NATCHITOCHES", 7, "RED RIVER", 7, "SABINE", 7, "WEBSTER",
  8, "CALDWELL", 8, "EAST CARROLL", 8, "FRANKLIN", 8, "JACKSON", 8, "LINCOLN", 8, "MADISON", 8, "MOREHOUSE", 8, "OUACHITA", 8, "RICHLAND", 8, "TENSAS", 8, "UNION", 8, "WEST CARROLL",
  9, "LIVINGSTON", 9, "ST. HELENA", 9, "ST. TAMMANY", 9, "TANGIPAHOA", 9, "WASHINGTON"
)

# Fix 1: use NAME (from TIGER) not parish.x (artifact of old broken join)
la_parishes_mod_fix <- la_parishes_mod |>
  mutate(parish = str_to_upper(str_squish(NAME)))

la_parishes_mod_fix2 <- la_parishes_mod_fix %>%
  mutate(parish_key = norm_parish(parish))

region_lookup_fix <- region_lookup |>
  mutate(parish = str_to_upper(str_squish(parish)))

region_lookup_fix2 <- region_lookup_fix %>%
  mutate(parish_key = norm_parish(parish)) %>%
  add_row(
    parish     = "ST. MARY",
    parish_key = norm_parish("ST. MARY"),
    region     = 3
  )

# Fix 2: build la_regions in 4326 to match OSM tile requirement
la_regions <- la_parishes_mod_fix2 %>%
  st_transform(4326) %>%
  left_join(region_lookup_fix2 %>% select(parish_key, region), by = "parish_key") %>%
  group_by(region) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")

# QA: confirm no unmatched parishes
unmatched_check <- la_parishes_mod_fix2 %>%
  st_drop_geometry() %>%
  left_join(region_lookup_fix2 %>% select(parish_key, region), by = "parish_key") %>%
  filter(is.na(region)) %>%
  distinct(parish)

if (nrow(unmatched_check) > 0) {
  cat("WARNING: unmatched parishes:\n")
  print(unmatched_check)
} else {
  cat("Parish-region join: all matched ✓\n")
}

# CRS check
if (st_crs(fqhc_pts) != st_crs(la_regions)) {
  cat("Reprojecting fqhc_pts to match la_regions\n")
  fqhc_pts <- st_transform(fqhc_pts, st_crs(la_regions))
}

# Reproject explicitly for the region join/map block
fqhc_pts_4326 <- st_transform(fqhc_pts, 4326)

# (a) FQHC sites per region
fqhc_by_region <- st_join(fqhc_pts_4326, la_regions, join = st_within) |>
  st_drop_geometry() |>
  count(region, name = "fqhc_sites")

# (b) access category counts per region
access_by_region <- la_parishes |>
  st_drop_geometry() |>
  transmute(
    parish = str_to_upper(str_squish(NAME)),
    parish_key = norm_parish(parish)
  ) |>
  left_join(
    mod_proper |>
      transmute(
        parish,
        parish_key = norm_parish(parish),
        mod_proper_cat
      ),
    by = "parish_key"
  ) |>
  left_join(
    region_lookup_fix2 |>
      select(parish_key, region),
    by = "parish_key"
  ) |>
  group_by(region) |>
  summarise(
    n_parishes = n(),
    n_desert   = sum(mod_proper_cat == "Maternity Care Desert",    na.rm = TRUE),
    n_full     = sum(mod_proper_cat == "Access to Maternity Care", na.rm = TRUE),
    n_moderate = sum(mod_proper_cat == "Moderate Access to Care",  na.rm = TRUE),
    n_low      = sum(mod_proper_cat == "Low Access to Care",       na.rm = TRUE),
    .groups    = "drop"
  )

# (c) LDH Region Pregnancy-Associated Mortality (2017–2019 report, Table X)
mmr_region <- tibble(
  region           = 1:9,
  pamr_2017_2019   = c(100.8, 110.0, 141.6,  74.0, 92.9, 83.5, 84.3,  99.7, 128.2),
  deaths_2017_2019 = c(   34,    29,    21,    18,   12,   10,   17,    13,    28)
)

region_map_df <- la_regions |>
  left_join(fqhc_by_region,  by = "region") |>
  mutate(fqhc_sites = tidyr::replace_na(fqhc_sites, 0)) |>
  left_join(access_by_region, by = "region") |>
  left_join(mmr_region,       by = "region")

# Fix 4: use st_point_on_surface for label anchors (more reliable than centroid

region_names <- tibble::tibble(
  region = 1:9,
  region_name = c("New Orleans", "Baton Rouge", "Houma", "Lafayette",
                  "Lake Charles", "Alexandria", "Shreveport", "Monroe", "Hammond/Slidell")
)

# for coastal/irregular Louisiana regions)
region_anchor <- region_map_df %>%
  st_point_on_surface()

region_labels <- region_anchor %>%
  bind_cols(
    st_coordinates(region_anchor) %>%
      as.data.frame() %>%
      rename(label_x = X, label_y = Y)
  ) %>%
  st_drop_geometry() %>%
  left_join(region_names, by = "region") %>%
  mutate(label = paste0(
    "R", region, " — ", region_name,
    "\nFQHC: ", fqhc_sites,
    "\nDeserts: ", n_desert, "/", n_parishes,
    "\nPAMR: ", round(pamr_2017_2019, 1)
  ))


# Bounding box
la_bbox_r <- st_bbox(la_regions)

# ==== Plot ====
ggplot() +
  
  # OSM basemap
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.55) +
  
  annotation_north_arrow(
    location = "tl",          # top-left; options: "tl", "tr", "bl", "br"
    which_north = "true",
    height = unit(1, "cm"),
    width  = unit(1, "cm"),
    style  = north_arrow_fancy_orienteering()  # options below
  ) +
  
  # Region choropleth — PAMR fill
  geom_sf(
    data = region_map_df,
    aes(fill = pamr_2017_2019),
    color = "white", linewidth = 0.5,
    alpha = 0.82
  ) +
  
  # Region labels
  geom_label(
    data = region_labels,
    aes(x = label_x, y = label_y, label = label),
    size = 2.6,
    fontface = "bold",
    label.size = 0,
    label.padding = unit(0.18, "lines"),
    fill = "white",
    alpha = 0.75,
    lineheight = 0.95
  ) +
  
  scale_fill_distiller(
    palette  = "YlOrRd",
    direction = 1,
    name     = "PAMR per 100,000\nlive births\n(2017–2019)",
    labels   = scales::label_number(accuracy = 0.1)
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_r["xmin"] - 1.0, la_bbox_r["xmax"] + 0.5),
    ylim  = c(la_bbox_r["ymin"] - 0.5, la_bbox_r["ymax"] + 0.5),
    crs   = 4326
  ) +
  
  labs(
    title = "FQHC Sites, Updated Maternity Access, and PAMR by LDH Region",
    subtitle = "Region labels show FQHC site counts, updated access-category counts, and 2017–2019 PAMR.",
    caption = paste0(
      "Access categories reflect the updated parish framework built from LDH Feb 2026 hospitals, ",
      "NPPES Feb 2026 clinicians, and ACS 2024 uninsured rates.\n",
      "PAMR values are LDH regional pregnancy-associated mortality ratios for 2017–2019."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position  = "right",
    legend.title     = element_text(size = 10, face = "bold"),
    legend.text      = element_text(size = 9),
    plot.title       = element_text(size = 14, face = "bold", margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 10, margin = margin(b = 10)),
    plot.caption     = element_text(size = 8, color = "grey30", margin = margin(t = 10)),
    plot.margin      = margin(12, 12, 12, 12),
    plot.background  = element_rect(fill = "white", color = NA)
  )


# ---------- 5) Top lists (as available; suppressed counties will be excluded) ----------
top_full <- df |>
  filter(mod_proper_cat == "Access to Maternity Care") |>
  arrange(desc(mmr_2018_2023)) |>
  select(parish, mod_proper_cat, deaths_num, births_2018_2023, mmr_2018_2023)

top_desert <- df |>
  filter(mod_proper_cat == "Maternity Care Desert") |>
  arrange(desc(mmr_2018_2023)) |>
  select(parish, mod_proper_cat, deaths_num, births_2018_2023, mmr_2018_2023)

write_csv(top_full,   "top_full_access_mmr_2018_2023.csv")
write_csv(top_desert, "top_desert_mmr_2018_2023.csv")

# ---------- 6) Pooled comparison ----------
births_by_group <- mod_proper |>
  left_join(
    births_18_23 |> rename(parish = parish_name),
    by = "parish"
  ) |>
  filter(mod_proper_cat %in% c("Access to Maternity Care", "Maternity Care Desert")) |>
  group_by(mod_proper_cat) |>
  summarise(births = sum(births_2018_2023, na.rm = TRUE), .groups = "drop")

# NOTE:
# These pooled death counts are manual summary inputs.
# They are NOT derived from the parish-level WONDER file in this script,
# because parish suppression prevents exact reconstruction from current inputs.
pooled_death_inputs <- tibble::tribble(
  ~mod_proper_cat,              ~deaths,
  "Access to Maternity Care",   127,
  "Maternity Care Desert",      14
)

pooled <- births_by_group |>
  left_join(pooled_death_inputs, by = "mod_proper_cat") |>
  mutate(
    pooled_mmr = deaths / births * 100000,
    reliability_flag = if_else(deaths < 20, "Unreliable (<20 deaths)", "OK")
  )

write_csv(pooled, "pooled_full_vs_desert_mmr_2018_2023.csv")

# ---------- 7) MMR by Parish ----------
mmr_parish <- df |>
  select(parish, mod_proper_cat, births_2018_2023, deaths_num,
         deaths_cat_analysis, publish_ok, mmr_2018_2023) |>
  arrange(desc(mmr_2018_2023))

write_csv(mmr_parish, "mmr_parish_2018_2023.csv")

# =============================================================================
# Side-by-side comparison: MOD classification vs Our Triage Framework
# =============================================================================

library(patchwork)

# -----------------------------------------------------------------------------
# 1. MOD panel — original 4-category classification
# -----------------------------------------------------------------------------

mod_map_df <- la_parishes |>
  st_transform(4326) |>
  left_join(
    mod |> mutate(parish_fips5 = case_when(
      nchar(parish_fips) == 5 ~ parish_fips,
      nchar(parish_fips) == 3 ~ paste0("22", str_pad(parish_fips, 3, pad = "0")),
      TRUE ~ parish_fips
    )) |>
      select(parish_fips5, access_cat),
    by = c("GEOID" = "parish_fips5")
  ) |>
  mutate(
    mod_cat = fct_relevel(
      access_cat,
      "Access to Maternity Care",
      "Moderate Access to Care",
      "Low Access to Care",
      "Maternity Care Desert"
    )
  )

mod_colors <- c(
  "Access to Maternity Care"   = "#4575b4",  # blue — matches our adequate
  "Moderate Access to Care"    = "#fee090",  # yellow
  "Low Access to Care"         = "#d73027",  # red
  "Maternity Care Desert"      = "#67000d"   # deep red — matches our crisis
)

la_bbox_comp <- st_bbox(mod_map_df)

p_mod <- ggplot() +
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data      = mod_map_df,
    aes(fill  = mod_cat),
    color     = "white",
    linewidth = 0.25,
    alpha     = 0.92
  ) +
  
  geom_sf(
    data      = st_union(mod_map_df),
    fill      = NA,
    color     = "grey15",
    linewidth = 0.7
  ) +
  
  # Hospital locations — AHA 2022 implied by MOD
  # We show our LDH 2026 hospitals here for reference
  geom_sf(
    data   = hosp_sf,
    aes(shape = "Birthing hospital\n(LDH Feb 2026)"),
    fill   = "white",
    color  = "grey10",
    stroke = 0.9,
    size   = 2.0,
    alpha  = 0.95
  ) +
  
  scale_fill_manual(
    values   = mod_colors,
    na.value = "grey85",
    name     = "MOD classification\n(PeriStats 2024)",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"),
      ncol = 1
    )
  ) +
  
  scale_shape_manual(
    values = c("Birthing hospital\n(LDH Feb 2026)" = 22),
    name   = NULL,
    guide  = guide_legend(
      override.aes = list(
        fill = "white", color = "grey10", stroke = 0.9, size = 3.0
      )
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_comp["xmin"] - 0.3, la_bbox_comp["xmax"] + 0.2),
    ylim  = c(la_bbox_comp["ymin"] - 0.2, la_bbox_comp["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(title = "March of Dimes (2024)",
       subtitle = "4-category classification\nHospital data: AHA 2022 | Provider data: NPPES ~2022") +
  
  theme_void(base_size = 11) +
  theme(
    legend.position  = "bottom",
    legend.box       = "vertical",
    legend.title     = element_text(size = 9, face = "bold"),
    legend.text      = element_text(size = 8),
    legend.key.size  = unit(0.45, "cm"),
    plot.title       = element_text(size = 13, face = "bold", margin = margin(b=3)),
    plot.subtitle    = element_text(size = 8.5, color = "grey25", margin = margin(b=6)),
    plot.background  = element_rect(fill = "white", color = NA),
    plot.margin      = margin(8, 4, 8, 8)
  )

# -----------------------------------------------------------------------------
# 2. Our triage panel — reuse p_triage_v2 with bottom legend
# -----------------------------------------------------------------------------

p_ours <- ggplot() +
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data      = triage_map_plot,
    aes(fill  = triage_cat),
    color     = "white",
    linewidth = 0.25,
    alpha     = 0.92
  ) +
  
  geom_sf(
    data      = la_outline,
    fill      = NA,
    color     = "grey15",
    linewidth = 0.7
  ) +
  
  geom_sf(
    data   = hosp_sf,
    aes(shape = "Birthing hospital\n(LDH Feb 2026)"),
    fill   = "white",
    color  = "grey10",
    stroke = 0.9,
    size   = 2.0,
    alpha  = 0.95
  ) +
  
  scale_fill_manual(
    values   = triage_colors_v2,
    na.value = "grey85",
    name     = "Our classification\n(2026 data)",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"),
      ncol = 1
    )
  ) +
  
  scale_shape_manual(
    values = c("Birthing hospital\n(LDH Feb 2026)" = 22),
    name   = NULL,
    guide  = guide_legend(
      override.aes = list(
        fill = "white", color = "grey10", stroke = 0.9, size = 3.0
      )
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_comp["xmin"] - 0.3, la_bbox_comp["xmax"] + 0.2),
    ylim  = c(la_bbox_comp["ymin"] - 0.2, la_bbox_comp["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(title = "Updated Triage Framework (2026)",
       subtitle = "6-category classification\nHospital data: LDH Feb 2026 | Provider data: NPPES Feb 2026") +
  
  theme_void(base_size = 11) +
  theme(
    legend.position  = "bottom",
    legend.box       = "vertical",
    legend.title     = element_text(size = 9, face = "bold"),
    legend.text      = element_text(size = 8),
    legend.key.size  = unit(0.45, "cm"),
    plot.title       = element_text(size = 13, face = "bold", margin = margin(b=3)),
    plot.subtitle    = element_text(size = 8.5, color = "grey25", margin = margin(b=6)),
    plot.background  = element_rect(fill = "white", color = NA),
    plot.margin      = margin(8, 8, 8, 4)
  )

# -----------------------------------------------------------------------------
# 3. Combine with patchwork
# -----------------------------------------------------------------------------

p_comparison <- p_mod + p_ours +
  plot_annotation(
    title   = "Louisiana Maternity Care Access: MOD Classification vs Updated Triage Framework",
    caption = paste0(
      "Left: March of Dimes PeriStats 2024 classification using AHA 2022 hospital data.\n",
      "Right: Updated parish classification using LDH February 2026 birthing hospitals, ",
      "NPPES February 2026 independent clinicians, and ACS 2024 uninsured rates.\n",
      "This figure is shown for comparison only; reclassification patterns depend on the updated hospital, provider, and insurance framework.\n",
      "© OpenStreetMap contributors."
    ),
    theme = theme(
      plot.title   = element_text(size = 14, face = "bold", margin = margin(b=6)),
      plot.caption = element_text(size = 7.5, color = "grey35", 
                                  lineheight = 1.3, margin = margin(t=8)),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin  = margin(12, 12, 12, 12)
    )
  )

p_comparison

ggsave("MOD_vs_triage_comparison.pdf",
       p_comparison, width = 18, height = 10, device = cairo_pdf)

ggsave("MOD_vs_triage_comparison.png",
       p_comparison, width = 18, height = 10, dpi = 300, bg = "white")

cat("Saved: MOD_vs_triage_comparison.pdf + .png\n")

# =============================================================================
# MOD-equivalent classification using our NPPES clean provider counts
# =============================================================================

mod_equiv <- clinician_ratio_clean |>
  mutate(
    mod_equiv_cat = case_when(
      no_providers                          ~ "Maternity Care Desert",
      providers_per_10k_births < 60         ~ "Low Access to Care",
      providers_per_10k_births < 120        ~ "Moderate Access to Care",
      providers_per_10k_births >= 120       ~ "Access to Maternity Care",
      TRUE                                  ~ NA_character_
    ),
    mod_equiv_cat = fct_relevel(
      mod_equiv_cat,
      "Access to Maternity Care",
      "Moderate Access to Care",
      "Low Access to Care",
      "Maternity Care Desert"
    )
  )

cat("=== Our classification (MOD-equivalent) ===\n")
mod_equiv |>
  count(mod_equiv_cat) |>
  print()

cat("\n=== MOD original classification ===\n")
mod |>
  count(access_cat) |>
  print()

cat("\n=== Parish-level comparison ===\n")
# Save to CSV and print from there
comparison_table <- mod_equiv |>
  left_join(
    mod |>
      mutate(parish_fips5 = case_when(
        nchar(parish_fips) == 5 ~ parish_fips,
        nchar(parish_fips) == 3 ~ paste0("22", str_pad(parish_fips, 3, pad = "0")),
        TRUE ~ parish_fips
      )) |>
      select(parish_fips5, mod_cat = access_cat),
    by = c("parish_geoid" = "parish_fips5")
  ) |>
  select(parish, mod_cat, mod_equiv_cat,
         total, providers_per_10k_births) |>
  arrange(mod_equiv_cat, desc(providers_per_10k_births))

write_csv(comparison_table, "mod_vs_ours_comparison.csv")

# Print safely
cat("\n=== Parishes we classify as Desert that MOD did NOT ===\n")
comparison_table |>
  filter(mod_equiv_cat == "Maternity Care Desert",
         mod_cat != "Maternity Care Desert") |>
  select(parish, mod_cat, total, providers_per_10k_births) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Parishes MOD classified as Desert that we do NOT ===\n")
comparison_table |>
  filter(mod_cat == "Maternity Care Desert",
         mod_equiv_cat != "Maternity Care Desert") |>
  select(parish, mod_equiv_cat, total, providers_per_10k_births) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Full comparison table ===\n")
comparison_table |>
  as.data.frame() |>
  print(row.names = FALSE)


# =============================================================================
# MOD (2024) vs Our Proper Three-Dimension Classification (2026)
# Side-by-side comparison map
# =============================================================================

# Join both classifications to spatial data
map_proper_df <- la_parishes |>
  st_transform(4326) |>
  mutate(parish_key = norm_parish(NAME)) |>
  left_join(
    mod |>
      mutate(parish_fips5 = case_when(
        nchar(parish_fips) == 5 ~ parish_fips,
        nchar(parish_fips) == 3 ~ paste0("22", str_pad(parish_fips, 3, pad = "0")),
        TRUE ~ parish_fips
      )) |>
      select(parish_fips5, mod_cat = access_cat),
    by = c("GEOID" = "parish_fips5")
  ) |>
  left_join(
    mod_proper |>
      mutate(parish_key = norm_parish(parish)) |>
      select(parish_key, mod_proper_cat),
    by = "parish_key"
  ) |>
  mutate(
    mod_cat = fct_relevel(mod_cat,
                          "Access to Maternity Care", "Moderate Access to Care",
                          "Low Access to Care", "Maternity Care Desert"),
    mod_proper_cat = fct_relevel(mod_proper_cat,
                                 "Access to Maternity Care", "Moderate Access to Care",
                                 "Low Access to Care", "Maternity Care Desert")
  )

la_bbox_p    <- st_bbox(map_proper_df)
la_outline_p <- st_union(map_proper_df)

shared_colors <- c(
  "Access to Maternity Care"   = "#4575b4",
  "Moderate Access to Care"    = "#fee090",
  "Low Access to Care"         = "#d73027",
  "Maternity Care Desert"      = "#67000d"
)

shared_coord_p <- coord_sf(
  datum = NA,
  xlim  = c(la_bbox_p["xmin"] - 0.3, la_bbox_p["xmax"] + 0.2),
  ylim  = c(la_bbox_p["ymin"] - 0.2, la_bbox_p["ymax"] + 0.3),
  crs   = 4326
)

shared_theme_p <- theme_void(base_size = 11) +
  theme(
    legend.position  = "bottom",
    legend.direction = "vertical",
    legend.title     = element_text(size = 9, face = "bold"),
    legend.text      = element_text(size = 8.5),
    legend.key.size  = unit(0.5, "cm"),
    plot.title       = element_text(size = 13, face = "bold",
                                    margin = margin(b = 3)),
    plot.subtitle    = element_text(size = 8.5, color = "grey25",
                                    margin = margin(b = 6)),
    plot.background  = element_rect(fill = "white", color = NA),
    plot.margin      = margin(8, 6, 8, 6)
  )

# -----------------------------------------------------------------------------
# Left panel — MOD original
# -----------------------------------------------------------------------------

# Left panel — MOD original
p_left_proper <- ggplot() +
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  geom_sf(
    data      = map_proper_df,
    aes(fill  = mod_cat),
    color     = "white", linewidth = 0.25, alpha = 0.92
  ) +
  geom_sf(
    data = la_outline_p, fill = NA, color = "grey15", linewidth = 0.7
  ) +
  geom_sf(
    data = hosp_sf, aes(shape = "Birthing hospital"),
    fill = "white", color = "grey10",
    stroke = 0.8, size = 2.0, alpha = 0.95
  ) +
  geom_segment(
    data = city_df |> filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.5, fontface = "bold",
    label.size = 0, label.padding = unit(0.10, "lines"),
    fill = "white", alpha = 0.88
  ) +
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.8, "cm"), width = unit(0.8, "cm"),
    style  = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  scale_fill_manual(
    values = shared_colors, na.value = "grey85",
    name   = "Access category", drop = TRUE,
    guide  = guide_legend(
      override.aes = list(alpha = 1, color = "white"), ncol = 1
    )
  ) +
  scale_shape_manual(
    values = c("Birthing hospital" = 22), name = "Facility",
    guide  = guide_legend(
      override.aes = list(
        fill = "white", color = "grey10", stroke = 0.8, size = 3.0
      )
    )
  ) +
  shared_coord_p +
  labs(
    title    = "March of Dimes (2024)",
    subtitle = paste0(
      "3-dimension classification: hospitals + clinicians + insurance\n",
      "Hospital data: AHA 2022 | Provider data: NPPES ~2022 | Insurance: ACS ~2021"
    )
  ) +
  theme_void(base_size = 11) +
  theme(
    # Legend on right side of left panel
    legend.position   = "right",
    legend.direction  = "vertical",
    legend.title      = element_text(size = 9, face = "bold"),
    legend.text       = element_text(size = 8.5),
    legend.key.size   = unit(0.5, "cm"),
    plot.title        = element_text(size = 13, face = "bold",
                                     margin = margin(b = 3)),
    plot.subtitle     = element_text(size = 8.5, color = "grey25",
                                     margin = margin(b = 6)),
    plot.background   = element_rect(fill = "white", color = NA),
    plot.margin       = margin(8, 2, 8, 8)
  )

# -----------------------------------------------------------------------------
# Right panel — Our proper three-dimension classification
# -----------------------------------------------------------------------------

# Right panel — Our proper three-dimension classification
p_right_proper <- ggplot() +
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  geom_sf(
    data      = map_proper_df,
    aes(fill  = mod_proper_cat),
    color     = "white", linewidth = 0.25, alpha = 0.92
  ) +
  geom_sf(
    data = la_outline_p, fill = NA, color = "grey15", linewidth = 0.7
  ) +
  geom_sf(
    data = hosp_sf, aes(shape = "Birthing hospital"),
    fill = "white", color = "grey10",
    stroke = 0.8, size = 2.0, alpha = 0.95
  ) +
  geom_segment(
    data = city_df |> filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.5, fontface = "bold",
    label.size = 0, label.padding = unit(0.10, "lines"),
    fill = "white", alpha = 0.88
  ) +
  scale_fill_manual(
    values = shared_colors, na.value = "grey85",
    name   = "Access category", drop = TRUE,
    guide  = guide_legend(
      override.aes = list(alpha = 1, color = "white"), ncol = 1
    )
  ) +
  scale_shape_manual(
    values = c("Birthing hospital" = 22), name = "Facility",
    guide  = guide_legend(
      override.aes = list(
        fill = "white", color = "grey10", stroke = 0.8, size = 3.0
      )
    )
  ) +
  shared_coord_p +
  labs(
    title    = "Updated Analysis (2026)",
    subtitle = paste0(
      "Same 3-dimension classification: hospitals + clinicians + insurance\n",
      "Hospital data: LDH Feb 2026 | Provider data: NPPES Feb 2026 | Insurance: ACS 2024"
    )
  ) +
  theme_void(base_size = 11) +
  theme(
    # No legend on right panel — shown on left
    legend.position   = "none",
    plot.title        = element_text(size = 13, face = "bold",
                                     margin = margin(b = 3)),
    plot.subtitle     = element_text(size = 8.5, color = "grey25",
                                     margin = margin(b = 6)),
    plot.background   = element_rect(fill = "white", color = NA),
    plot.margin       = margin(8, 8, 8, 2)
  )

# -----------------------------------------------------------------------------
# Combine
# -----------------------------------------------------------------------------

# Move legend to right panel, remove from left panel
p_left_proper <- p_left_proper +
  theme(legend.position = "none")

p_right_proper <- p_right_proper +
  theme(
    legend.position  = "right",
    legend.direction = "vertical",
    legend.title     = element_text(size = 9, face = "bold"),
    legend.text      = element_text(size = 8.5),
    legend.key.size  = unit(0.5, "cm")
  )

# Rebuild and save
p_proper_v3 <- p_left_proper + p_right_proper +
  plot_layout(ncol = 2) +
  plot_annotation(
    title   = "Louisiana Maternity Care Access: March of Dimes (2024) vs Updated Analysis (2026)",
    caption = paste0(
      "Both maps use the same three dimensions: ",
      "(1) hospital count, (2) obstetric clinician ratio vs 60 per 10,000 births, ",
      "(3) uninsured rate vs 10% threshold.\n",
      "Desert = 0 hospitals AND 0 clinicians. ",
      "Full access = 2+ hospitals AND ≥60 clinicians per 10,000 births, with uninsured rate <10%. ",
      "Moderate access = either full supply with high uninsured burden, or mixed supply conditions that do not meet the low-access threshold. ",
      "Low access = not full access and at least two low-access conditions are present.\n",
      "Key differences reflect updated hospital availability, current clinician counts, and 2024 uninsured rates.\n",
      "Provider data: NPPES February 2026 bulk file, independent obstetric clinicians only (excludes residents/trainees). ",
      "Hospital data: LDH OB facility list February 2026. ",
      "Insurance: ACS 2024 5-year estimates. © OpenStreetMap contributors."
    ),
    theme = theme(
      plot.title      = element_text(size = 14, face = "bold",
                                     margin = margin(b = 6)),
      plot.caption    = element_text(size = 7.5, color = "grey35",
                                     lineheight = 1.3, margin = margin(t = 8)),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin     = margin(12, 12, 12, 12)
    )
  )

p_proper_v3

ggsave("MOD_vs_ours_proper_comparison_v3.pdf",
       p_proper_v3, width = 18, height = 11, device = cairo_pdf)

ggsave("MOD_vs_ours_proper_comparison_v3.png",
       p_proper_v3, width = 18, height = 11, dpi = 300, bg = "white")

cat("Saved: MOD_vs_ours_proper_comparison_v3.pdf + .png\n")

# =============================================================================
# Enhanced Triage Map — Five-Category + Uninsured Rate Overlay
# (Policy presentation version)
# =============================================================================

# -----------------------------------------------------------------------------
# 1. Join uninsured rate to triage map
# -----------------------------------------------------------------------------

triage_map_enhanced <- triage_map_births |>
  mutate(parish_clean = coalesce(
    if ("parish.y" %in% names(triage_map_births)) parish.y else NULL,
    if ("parish.x" %in% names(triage_map_births)) parish.x else NULL,
    NAME
  )) |>
  left_join(
    uninsured_parish |> select(parish, pct_uninsured, high_uninsured),
    by = c("parish_clean" = "parish")
  ) |>
  st_transform(4326)

cat("=== Uninsured join check ===\n")
cat("NA uninsured:", sum(is.na(triage_map_enhanced$pct_uninsured)), "\n")
cat("High uninsured parishes (>=10%):",
    sum(triage_map_enhanced$high_uninsured, na.rm=TRUE), "\n")

# -----------------------------------------------------------------------------
# 2. Create hatch pattern layer for high uninsured parishes
# -----------------------------------------------------------------------------
# We simulate hatching by overlaying a semi-transparent darker fill
# on high-uninsured parishes — true SVG hatching isn't supported in ggplot2
# The standard approach is ggpattern package

if (!requireNamespace("ggpattern", quietly = TRUE)) {
  install.packages("ggpattern")
}
library(ggpattern)

# Separate high uninsured parishes for overlay
high_uninsured_parishes <- triage_map_enhanced |>
  dplyr::filter(high_uninsured == TRUE)

cat("High uninsured parishes:", nrow(high_uninsured_parishes), "\n")

cat("\n=== High uninsured parishes by triage category ===\n")
triage_map_enhanced |>
  st_drop_geometry() |>
  dplyr::filter(high_uninsured == TRUE) |>
  select(parish_clean, triage_cat, pct_uninsured, avg_minutes) |>
  arrange(triage_cat, desc(pct_uninsured)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 3. Build enhanced map
# -----------------------------------------------------------------------------

la_bbox_enh  <- st_bbox(triage_map_enhanced)
la_outline_enh <- st_union(triage_map_enhanced)

p_enhanced <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  # Base triage fill — all 64 parishes
  geom_sf(
    data      = triage_map_enhanced,
    aes(fill  = triage_cat),
    color     = "white",
    linewidth = 0.25,
    alpha     = 0.92
  ) +
  
  # Hatch overlay — only the 17 high uninsured parishes
  geom_sf_pattern(
    data            = high_uninsured_parishes,
    pattern         = "stripe",
    pattern_angle   = 45,
    pattern_density = 0.25,
    pattern_spacing = 0.03,
    pattern_colour  = "grey15",
    pattern_alpha   = 0.55,
    fill            = NA,
    color           = NA
  ) +
  
  # State outline
  geom_sf(
    data = la_outline_enh, fill = NA,
    color = "grey15", linewidth = 0.7
  ) +
  
  # Hospital locations
  geom_sf(
    data = hosp_sf, aes(shape = "Birthing hospital"),
    fill = "white", color = "grey10",
    stroke = 0.8, size = 2.2, alpha = 0.95
  ) +
  
  # City callout lines
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  
  # City labels
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8, fontface = "bold",
    label.size = 0, label.padding = unit(0.12, "lines"),
    fill = "white", alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
    style  = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_cex = 0.7, line_col = "grey20", text_col = "grey20"
  ) +
  
  # Triage fill scale
  scale_fill_manual(
    values   = triage_colors_v2,
    na.value = "grey85",
    name     = "Access triage category",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white", linewidth = 0.3),
      ncol = 1, byrow = TRUE, order = 1
    )
  ) +
  
  # Hospital shape scale
  scale_shape_manual(
    values = c("Birthing hospital" = 22),
    name   = "Facility",
    guide  = guide_legend(
      override.aes = list(
        fill = "white", color = "grey10", stroke = 0.8, size = 3.5
      ),
      order = 3
    )
  ) +
  
  # Manual hatch legend using a dummy point layer
  geom_sf_pattern(
    data            = high_uninsured_parishes[1, ] |>
      st_set_geometry(st_sfc(st_geometrycollection(), crs = 4326)),
    aes(pattern_type = "≥10% uninsured (ACS 2024)"),
    pattern         = "stripe",
    pattern_angle   = 45,
    pattern_density = 0.25,
    pattern_spacing = 0.03,
    pattern_colour  = "grey15",
    pattern_alpha   = 0.55,
    fill            = "grey75",
    color           = "white"
  ) +
  
  scale_pattern_type_manual(
    values = c("≥10% uninsured (ACS 2024)" = "stripe"),
    name   = "Financial barrier",
    guide  = guide_legend(
      override.aes = list(
        fill            = "grey75",
        color           = "white",
        pattern         = "stripe",
        pattern_angle   = 45,
        pattern_density = 0.3,
        pattern_spacing = 0.035,
        pattern_colour  = "grey15"
      ),
      order = 2
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_enh["xmin"] - 0.3, la_bbox_enh["xmax"] + 0.2),
    ylim  = c(la_bbox_enh["ymin"] - 0.2, la_bbox_enh["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title    = "Maternity Care Access in Louisiana: Triage Framework with Financial Barrier Overlay",
    subtitle = paste0(
      "Five-category triage classification; diagonal hatching indicates ",
      "parishes where ≥10% of women 19-44 are uninsured"
    ),
    caption  = paste0(
      "Triage classification: MOD desert status (PeriStats 2024) combined with OSRM drive time",
      " to nearest active birthing hospital, weighted by ACS 2024 births.\n",
      "Financial barrier: ACS 2024 5-year estimates, women 19-44 without health insurance. ",
      "Threshold: ≥10% uninsured.\n",
      "Hospital locations: LDH OB facility list February 2026 — 45 active birthing hospitals.",
      "Provider data: NPPES February 2026, independent obstetric clinicians only.\n",
      "© OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.box        = "vertical",
    legend.title      = element_text(size = 12, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 11),
    legend.spacing.y  = unit(0.25, "cm"),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 10, color = "grey20",
                                     margin = margin(b = 10)),
    plot.caption      = element_text(size = 10, color = "grey35",
                                     margin = margin(t = 10),
                                     lineheight = 1.3,
                                     hjust = 0.5),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_enhanced

ggsave("maternity_access_triage_POLICY_enhanced_v3.pdf",
       p_enhanced, width = 14, height = 9, device = cairo_pdf)

ggsave("maternity_access_triage_POLICY_enhanced_v3.png",
       p_enhanced, width = 14, height = 9, dpi = 300, bg = "white")

cat("Saved: maternity_access_triage_POLICY_enhanced_v3.pdf + .png\n")

# =============================================================================
# Final Travel Time QC — Borderline parishes + classification context
# =============================================================================
# Flags parishes within 5 minutes of the 30- or 60-minute thresholds.
# These are classification-sensitive parishes where routing uncertainty
# could plausibly change their triage or MOD category.
#
# 5-minute buffer reflects OSRM routing uncertainty for rural LA road network.
# Parishes within this window could cross thresholds under different routing
# assumptions or with an updated hospital list.
# =============================================================================

library(dplyr)
library(readr)
library(sf)

THRESHOLD_BUFFER <- 5  # minutes — adjust if sensitivity analysis needed

# -----------------------------------------------------------------------------
# 1. Build lookup tables from existing objects
# -----------------------------------------------------------------------------

triage_lookup <- triage_map_plot |>
  st_drop_geometry() |>
  mutate(parish = coalesce(
    if ("parish_clean" %in% names(triage_map_plot |> st_drop_geometry())) 
      parish_clean else NULL,
    if ("parish.y"    %in% names(triage_map_plot |> st_drop_geometry())) 
      parish.y else NULL,
    if ("parish.x"    %in% names(triage_map_plot |> st_drop_geometry())) 
      parish.x else NULL,
    NAME
  )) |>
  select(parish, triage_cat) |>
  distinct()

mod_lookup <- mod_proper |>
  select(parish, mod_proper_cat) |>
  distinct()

cat("Triage lookup parishes:", nrow(triage_lookup), "\n")
cat("MOD lookup parishes:   ", nrow(mod_lookup), "\n")

# -----------------------------------------------------------------------------
# 2. Build QC table with flags
# -----------------------------------------------------------------------------

final_travel_qc_classified <- parish_summary |>
  mutate(
    tracts_total         = n_tracts,
    tracts_routed        = n_tracts - n_tracts_na,
    tract_route_coverage = round(100 * tracts_routed / tracts_total, 1),
    
    dist_to_30 = abs(avg_minutes - 30),
    dist_to_60 = abs(avg_minutes - 60),
    
    near_30 = dist_to_30 <= THRESHOLD_BUFFER,
    near_60 = dist_to_60 <= THRESHOLD_BUFFER,
    
    qc_flag = case_when(
      near_60 & avg_minutes >= 60 ~ "Borderline: just above 60",
      near_60 & avg_minutes <  60 ~ "Borderline: just below 60",
      near_30 & avg_minutes >= 30 ~ "Borderline: just above 30",
      near_30 & avg_minutes <  30 ~ "Borderline: just below 30",
      TRUE                        ~ "Stable"
    )
  ) |>
  left_join(triage_lookup, by = "parish") |>
  left_join(mod_lookup,    by = "parish") |>
  select(
    parish_geoid,
    parish,
    avg_minutes,
    total_f1544,
    tracts_total,
    tracts_routed,
    n_tracts_na,
    tract_route_coverage,
    triage_cat,
    mod_proper_cat,
    dist_to_30,
    dist_to_60,
    qc_flag
  ) |>
  arrange(qc_flag, dist_to_60, dist_to_30, desc(avg_minutes))

# -----------------------------------------------------------------------------
# 3. Borderline parishes
# -----------------------------------------------------------------------------

final_travel_qc_flagged <- final_travel_qc_classified |>
  dplyr::filter(qc_flag != "Stable") |>
  arrange(dist_to_60, dist_to_30, desc(avg_minutes))

# -----------------------------------------------------------------------------
# 4. Routing failure parishes
# -----------------------------------------------------------------------------

routing_failures <- final_travel_qc_classified |>
  dplyr::filter(n_tracts_na > 0) |>
  arrange(desc(n_tracts_na))

# -----------------------------------------------------------------------------
# 5. Print results
# -----------------------------------------------------------------------------

cat("\n=== Travel QC summary ===\n")
cat("Total parishes:                  ", nrow(final_travel_qc_classified), "\n")
cat("Complete routing (100% coverage):", 
    sum(final_travel_qc_classified$tract_route_coverage == 100), "\n")
cat("Partial routing failures:        ", 
    nrow(routing_failures), "\n")
cat("Borderline parishes:             ", 
    nrow(final_travel_qc_flagged), "\n\n")

cat("=== Borderline parishes (within", THRESHOLD_BUFFER, 
    "min of 30 or 60 threshold) ===\n")
final_travel_qc_flagged |>
  select(parish, avg_minutes, dist_to_30, dist_to_60,
         qc_flag, triage_cat, mod_proper_cat) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Routing failures (n_tracts_na > 0) ===\n")
if (nrow(routing_failures) == 0) {
  cat("None — all tracts routed successfully ✓\n")
} else {
  routing_failures |>
    select(parish, n_tracts_na, tract_route_coverage,
           avg_minutes, triage_cat) |>
    as.data.frame() |>
    print(row.names = FALSE)
}

cat("\n=== QC flag distribution ===\n")
final_travel_qc_classified |>
  dplyr::count(qc_flag) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 6. Classification sensitivity — what would change at borderline parishes?
# -----------------------------------------------------------------------------

cat("\n=== Sensitivity: borderline parishes near 60-min threshold ===\n")
cat("These parishes could change triage category if routing estimate shifts\n\n")
final_travel_qc_flagged |>
  dplyr::filter(dist_to_60 <= THRESHOLD_BUFFER) |>
  mutate(
    current_side = ifelse(avg_minutes >= 60, "60+ min (long)", "< 60 min (moderate)"),
    if_flipped   = ifelse(avg_minutes >= 60, "Would move DOWN a category",
                          "Would move UP a category")
  ) |>
  select(parish, avg_minutes, dist_to_60, current_side,
         if_flipped, triage_cat) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Sensitivity: borderline parishes near 30-min threshold ===\n")
final_travel_qc_flagged |>
  dplyr::filter(dist_to_30 <= THRESHOLD_BUFFER, dist_to_60 > THRESHOLD_BUFFER) |>
  mutate(
    current_side = ifelse(avg_minutes >= 30, "30+ min (moderate)", "< 30 min (adequate)"),
    if_flipped   = ifelse(avg_minutes >= 30, "Would move DOWN a category",
                          "Would move UP a category")
  ) |>
  select(parish, avg_minutes, dist_to_30, current_side,
         if_flipped, triage_cat) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 7. Save
# -----------------------------------------------------------------------------

write_csv(final_travel_qc_classified, 
          "final_travel_qc_with_classifications.csv")

write_csv(final_travel_qc_flagged,    
          "final_travel_qc_flagged_with_classifications.csv")

cat("\nSaved:\n")
cat("  final_travel_qc_with_classifications.csv\n")
cat("  final_travel_qc_flagged_with_classifications.csv\n")

# =============================================================================
# Uninsured Rate Map — Women 19-44, ACS 2024
# Standalone choropleth for policy presentation
# =============================================================================

library(sf)
library(dplyr)
library(ggplot2)
library(ggspatial)
library(scales)
library(forcats)

# Join uninsured data to spatial object
uninsured_map_df <- la_parishes |>
  st_transform(4326) |>
  left_join(
    uninsured_parish |> select(parish, pct_uninsured, high_uninsured),
    by = "parish"
  ) |>
  mutate(
    # Bin into policy-relevant categories
    uninsured_cat = case_when(
      pct_uninsured <  5  ~ "< 5%",
      pct_uninsured < 10  ~ "5–9.9%",
      pct_uninsured < 15  ~ "10–14.9%",
      pct_uninsured >= 15 ~ "15%+",
      TRUE                ~ NA_character_
    ),
    uninsured_cat = fct_relevel(
      uninsured_cat, "< 5%", "5–9.9%", "10–14.9%", "15%+"
    )
  )

la_bbox_u    <- st_bbox(uninsured_map_df)
la_outline_u <- st_union(uninsured_map_df)

# Color scheme — white to dark red, MOD threshold at 10% is the key break
uninsured_colors <- c(
  "< 5%"     = "#f7f7f7",  # near white — very low uninsured
  "5–9.9%"   = "#fddbc7",  # light pink — below MOD threshold
  "10–14.9%" = "#d73027",  # red — above MOD threshold
  "15%+"     = "#67000d"   # deep red — high financial barrier
)

p_uninsured <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data      = uninsured_map_df,
    aes(fill  = uninsured_cat),
    color     = "white",
    linewidth = 0.25,
    alpha     = 0.92
  ) +
  
  # MOD threshold line annotation — parishes above 10% get a note
  geom_sf(
    data      = uninsured_map_df |> dplyr::filter(high_uninsured == TRUE),
    fill      = NA,
    color     = "grey15",
    linewidth = 0.6,
    linetype  = "solid"
  ) +
  
  geom_sf(
    data = la_outline_u, fill = NA,
    color = "grey15", linewidth = 0.7
  ) +
  
  # City callout lines
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  
  # City labels
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8, fontface = "bold",
    label.size = 0, label.padding = unit(0.12, "lines"),
    fill = "white", alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
    style  = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_cex = 0.7, line_col = "grey20", text_col = "grey20"
  ) +
  
  scale_fill_manual(
    values   = uninsured_colors,
    na.value = "grey85",
    name     = "Women 19-44\nuninsured",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"),
      ncol = 1
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_u["xmin"] - 0.3, la_bbox_u["xmax"] + 0.2),
    ylim  = c(la_bbox_u["ymin"] - 0.2, la_bbox_u["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title    = "Health Insurance Coverage Gap: Louisiana Women Ages 19–44",
    subtitle = paste0(
      "Percent of women 19–44 without health insurance coverage by parish. ",
      "Dark border indicates parishes at or above the 10% MOD threshold."
    ),
    caption  = paste0(
      "Source: ACS 2024 5-year estimates, Table B27001. ",
      "Women ages 19–44 without health insurance coverage.\n",
      "MOD threshold: ≥10% uninsured indicates elevated financial barrier ",
      "to maternity care access (March of Dimes PeriStats methodology).\n",
      "State average: ",
      round(sum(uninsured_parish$uninsured_f1944) /
              sum(uninsured_parish$total_f1944) * 100, 1),
      "% of women 19–44 uninsured. ",
      "17 of 64 parishes meet or exceed the 10% threshold. ",
      "© OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 10, color = "grey20",
                                     margin = margin(b = 10)),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10),
                                     lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_uninsured

ggsave("uninsured_rate_women_1944.pdf",
       p_uninsured, width = 13, height = 9, device = cairo_pdf)

ggsave("uninsured_rate_women_1944.png",
       p_uninsured, width = 13, height = 9, dpi = 300, bg = "white")

cat("Saved: uninsured_rate_women_1944.pdf + .png\n")

# =============================================================================
# NPPES Provider Audit Write-Up
# Documents key methodological decisions and findings for Dee's document
# =============================================================================

cat("\n")
cat("=============================================================================\n")
cat("NPPES PROVIDER AUDIT — KEY FINDINGS FOR DEE'S DOCUMENT\n")
cat("=============================================================================\n\n")

cat("DATA SOURCE\n")
cat("-----------\n")
cat("File:    NPPES February 2026 bulk file\n")
cat("URL:     https://download.cms.gov/nppes/",
    "NPPES_Data_Dissemination_February_2026_V2.zip\n")
cat("Rows:    11.2GB CSV, 819 Louisiana obstetric providers extracted\n")
cat("Date:    February 8, 2026 file vintage\n\n")

cat("TAXONOMY CODES USED\n")
cat("-------------------\n")
cat("207V00000X  Obstetrics & Gynecology\n")
cat("207VX0000X  Obstetrics (subspecialty)\n")
cat("176B00000X  Midwife\n")
cat("367A00000X  Advanced Practice Midwife (CNMs register here)\n\n")

cat("TAXONOMY CODES EXCLUDED\n")
cat("-----------------------\n")
cat("175M00000X  Lay Midwife — excluded (variable training, not licensed",
    "in most states)\n\n")

cat("TRAINEE/EDUCATOR EXCLUSION\n")
cat("--------------------------\n")
cat("86 providers excluded based on primary taxonomy code:\n")
cat("  390200000X  Student/Trainee in Organized Health Care Program: 71\n")
cat("  174400000X  Health Educator: 15\n")
cat("Rationale: These providers are supervised, temporary, or non-clinical.\n")
cat("Consistent with MOD methodology which excludes hospital residents.\n\n")

cat("KEY FINDING: LAFOURCHE PARISH THRESHOLD CROSSING\n")
cat("-------------------------------------------------\n")
cat("Before exclusion: 114.2 providers per 10,000 births (above 60 threshold)\n")
cat("After exclusion:   53.7 providers per 10,000 births (below 60 threshold)\n")
cat("Cause: 9 OB/GYN residents at Thibodaux Regional inflated the count.\n")
cat("Implication: Lafourche crosses from adequate to low access when\n")
cat("independent providers only are counted. This finding demonstrates\n")
cat("that NPPES-based workforce counts are sensitive to resident handling\n")
cat("and that any study using raw NPPES counts without trainee exclusion\n")
cat("may overestimate provider availability in teaching hospital parishes.\n\n")

cat("CNM FINDING\n")
cat("-----------\n")
cat("Zero Certified Nurse-Midwives (CNMs) found in Louisiana NPPES data.\n")
cat("CNMs register under 367A00000X (Advanced Practice Midwife).\n")
cat("58 Advanced Practice Midwives found — these may include CNMs but\n")
cat("cannot be distinguished from other advanced practice midwives\n")
cat("without additional credentialing data.\n")
cat("Louisiana requires physician supervision for CNM practice,\n")
cat("which suppresses CNM supply relative to CNM-autonomous states.\n\n")

cat("API vs BULK FILE COMPARISON\n")
cat("---------------------------\n")
cat("NPPES API returned:  174 OB/GYNs (severely undercounted)\n")
cat("NPPES bulk file:     721 OB/GYNs (correct count)\n")
cat("Match rate:          39 of 174 API NPIs found in bulk file\n")
cat("Cause: API caps results at 200 per query and uses text matching\n")
cat("on taxonomy descriptions rather than exact code lookup.\n")
cat("Recommendation: Always use NPPES bulk file for workforce analysis.\n\n")

cat("UNMATCHED PROVIDER\n")
cat("------------------\n")
cat("NPI 1508981051 — ZIP code 76806 (Abilene, Texas)\n")
cat("Listed city: Baton Rouge, LA\n")
cat("Status: Data entry error in NPPES. Excluded from parish counts.\n\n")

cat("FINAL PROVIDER COUNTS (independent providers only)\n")
cat("---------------------------------------------------\n")
cat("OB/GYN:                   ", 
    sum(clinician_ratio_clean$obgyn), "\n")
cat("Advanced Practice Midwife:", 
    sum(clinician_ratio_clean$adv_midwife), "\n")
cat("Midwife:                  ", 
    sum(clinician_ratio_clean$midwife), "\n")
cat("Total:                    ", 
    sum(clinician_ratio_clean$total), "\n")
cat("Parishes with zero providers:", 
    sum(clinician_ratio_clean$no_providers), "of 64\n")
cat("Parishes below 60/10k threshold:", 
    sum(clinician_ratio_clean$low_provider_ratio), "of 64\n")
cat("State ratio:", 
    round(sum(clinician_ratio_clean$total) /
            sum(clinician_ratio_clean$total_births) * 10000, 1),
    "per 10,000 births\n")
cat("(Note: state ratio is skewed by urban concentration in Orleans,\n")
cat(" East Baton Rouge, Jefferson, and Caddo parishes)\n\n")

# Save audit as text file
audit_text <- capture.output({
  cat("NPPES PROVIDER AUDIT — LOUISIANA MATERNAL HEALTH ANALYSIS\n")
  cat("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")
  cat("See console output above for full details.\n")
})

writeLines(
  c(
    "NPPES PROVIDER AUDIT — LOUISIANA MATERNAL HEALTH ANALYSIS",
    paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M")),
    "",
    "DATA SOURCE",
    "-----------",
    "File:    NPPES February 2026 bulk file",
    "Rows:    819 Louisiana obstetric providers extracted",
    "Date:    February 8, 2026 file vintage",
    "",
    "TAXONOMY CODES USED",
    "-------------------",
    "207V00000X  Obstetrics & Gynecology",
    "207VX0000X  Obstetrics (subspecialty)",
    "176B00000X  Midwife",
    "367A00000X  Advanced Practice Midwife",
    "",
    "TRAINEE/EDUCATOR EXCLUSION",
    "--------------------------",
    "86 providers excluded (71 trainees + 15 health educators)",
    "Consistent with MOD methodology",
    "",
    "KEY FINDING: LAFOURCHE PARISH",
    "------------------------------",
    "Before exclusion: 114.2/10k births (above threshold)",
    "After exclusion:   53.7/10k births (below threshold)",
    "9 OB/GYN residents at Thibodaux Regional caused overcount",
    "",
    "CNM FINDING",
    "-----------",
    "Zero CNMs identifiable in Louisiana NPPES",
    "Louisiana physician supervision law suppresses CNM supply",
    "58 Advanced Practice Midwives found (may include CNMs)",
    "",
    "FINAL COUNTS (independent providers only)",
    paste("OB/GYN:                   ", sum(clinician_ratio_clean$obgyn)),
    paste("Advanced Practice Midwife:", sum(clinician_ratio_clean$adv_midwife)),
    paste("Midwife:                  ", sum(clinician_ratio_clean$midwife)),
    paste("Total:                    ", sum(clinician_ratio_clean$total)),
    paste("Zero-provider parishes:   ", 
          sum(clinician_ratio_clean$no_providers), "of 64"),
    paste("Below 60/10k threshold:   ", 
          sum(clinician_ratio_clean$low_provider_ratio), "of 64"),
    paste("State ratio:              ",
          round(sum(clinician_ratio_clean$total) /
                  sum(clinician_ratio_clean$total_births) * 10000, 1),
          "per 10,000 births")
  ),
  "nppes_provider_audit_summary.txt"
)

cat("Saved: nppes_provider_audit_summary.txt\n")


cat("=== MOD audit summary for documentation ===\n\n")

cat("CONFIRMED ACCURATE (MOD and our data agree):\n")
mod |>
  left_join(
    clinician_ratio_clean |> select(parish, total, no_providers,
                                    providers_per_10k_births),
    by = c("parish_name" = "parish")
  ) |>
  mutate(
    agreement = case_when(
      access_cat == "Maternity Care Desert" & no_providers  ~ "Both desert",
      access_cat != "Maternity Care Desert" & !no_providers ~ "Both non-desert",
      TRUE                                                   ~ "Conflict"
    )
  ) |>
  count(agreement) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Summary for methods documentation ===\n")
cat("MOD data vintage: unknown — file has no embedded metadata\n")
cat("ACTION REQUIRED: Confirm source URL before publication\n\n")
cat("Classification conflicts with Feb 2026 data:\n")
cat("  5 parishes MOD=Full Access, we find zero providers\n")
cat("  2 parishes MOD=Full Access, we find 60+ min drive\n")
cat("  3 parishes MOD=Desert, we find providers present\n")
cat("  (Iberville: above threshold; Allen, Concordia: below threshold\n")
cat("   but providers exist)\n\n")
cat("Most critical: Catahoula and Madison — MOD Full Access,\n")
cat("  we find BOTH zero providers AND 60+ min drive.\n")
cat("  These are the clearest cases of access deterioration\n")
cat("  since MOD's analysis.\n")

# =============================================================================
# Audit 2: Uninsured Rate — ACS 2024 B27001
# =============================================================================

cat("=== Uninsured Rate Audit ===\n\n")

# -----------------------------------------------------------------------------
# 1. Basic completeness
# -----------------------------------------------------------------------------
cat("--- 1. Basic completeness ---\n")
cat("Parishes:", nrow(uninsured_parish), "\n")
cat("NA pct_uninsured:", sum(is.na(uninsured_parish$pct_uninsured)), "\n")
cat("NA high_uninsured:", sum(is.na(uninsured_parish$high_uninsured)), "\n")
cat("NA total_f1944:", sum(is.na(uninsured_parish$total_f1944)), "\n")
cat("NA uninsured_f1944:", sum(is.na(uninsured_parish$uninsured_f1944)), "\n\n")

# -----------------------------------------------------------------------------
# 2. State-level cross-check against known estimates
# -----------------------------------------------------------------------------
cat("--- 2. State-level cross-check ---\n")
state_uninsured_rate <- round(
  sum(uninsured_parish$uninsured_f1944) /
    sum(uninsured_parish$total_f1944) * 100, 1
)
cat("Our state rate (women 19-44):", state_uninsured_rate, "%\n")
cat("Expected range: ~9-12% for Louisiana based on KFF/Census estimates\n")
cat("Louisiana Medicaid expansion adopted 2016 — should suppress rate\n\n")

# -----------------------------------------------------------------------------
# 3. Plausibility checks
# -----------------------------------------------------------------------------
cat("--- 3. Plausibility checks ---\n")
cat("Parishes above 10% threshold:", 
    sum(uninsured_parish$high_uninsured), "\n")
cat("Parishes below 10% threshold:", 
    sum(!uninsured_parish$high_uninsured), "\n\n")

cat("Implausibly low rates (< 2%) — check for data issues:\n")
uninsured_parish |>
  dplyr::filter(pct_uninsured < 2) |>
  select(parish, uninsured_f1944, total_f1944, pct_uninsured) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nImplausibly high rates (> 20%) — check for data issues:\n")
uninsured_parish |>
  dplyr::filter(pct_uninsured > 20) |>
  select(parish, uninsured_f1944, total_f1944, pct_uninsured) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nSmall denominator parishes (total_f1944 < 500) — high variance:\n")
uninsured_parish |>
  dplyr::filter(total_f1944 < 500) |>
  select(parish, uninsured_f1944, total_f1944, pct_uninsured) |>
  arrange(total_f1944) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 4. Variable verification
# -----------------------------------------------------------------------------
cat("\n--- 4. Variable verification ---\n")
cat("Variables used:\n")
cat("  B27001_037 — Female 19-25 total\n")
cat("  B27001_039 — Female 19-25 no insurance\n")
cat("  B27001_040 — Female 26-34 total\n")
cat("  B27001_042 — Female 26-34 no insurance\n")
cat("  B27001_043 — Female 35-44 total\n")
cat("  B27001_045 — Female 35-44 no insurance\n\n")

cat("Age group totals (state level):\n")
uninsured_raw |>
  dplyr::filter(variable %in% c(
    "B27001_037", "B27001_040", "B27001_043"
  )) |>
  group_by(variable) |>
  summarise(state_total = sum(estimate, na.rm=TRUE), .groups="drop") |>
  mutate(label = case_when(
    variable == "B27001_037" ~ "Female 19-25 total",
    variable == "B27001_040" ~ "Female 26-34 total",
    variable == "B27001_043" ~ "Female 35-44 total"
  )) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nUninsured by age group (state level):\n")
uninsured_raw |>
  dplyr::filter(variable %in% c(
    "B27001_039", "B27001_042", "B27001_045"
  )) |>
  group_by(variable) |>
  summarise(state_uninsured = sum(estimate, na.rm=TRUE), .groups="drop") |>
  mutate(label = case_when(
    variable == "B27001_039" ~ "Female 19-25 uninsured",
    variable == "B27001_042" ~ "Female 26-34 uninsured",
    variable == "B27001_045" ~ "Female 35-44 uninsured"
  )) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 5. MOD age group comparison
# -----------------------------------------------------------------------------
cat("\n--- 5. Age group note ---\n")
cat("MOD uses 'reproductive age women' — typically defined as 19-44\n")
cat("Our pull covers 19-44 — missing ages 15-18\n")
cat("ACS B27001 groups females as: under 6, 6-18, 19-25, 26-34, 35-44\n")
cat("The 6-18 group (B27001_034/036) cannot be split to isolate 15-18\n")
cat("Impact: minor — 15-18 year olds represent ~15% of the 19-44 group\n")
cat("and have lower uninsured rates due to CHIP coverage\n")
cat("Direction of bias: our rate is likely slightly HIGHER than MOD's\n")
cat("because we exclude the well-insured 15-18 cohort\n\n")

# -----------------------------------------------------------------------------
# 6. Parish name check
# -----------------------------------------------------------------------------
cat("--- 6. Parish name consistency ---\n")
cat("Parishes in uninsured_parish not in la_parishes:\n")
uninsured_parish |>
  dplyr::filter(!parish %in% 
                  (la_parishes |> st_drop_geometry() |> pull(parish))) |>
  select(parish, pct_uninsured) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes in la_parishes not in uninsured_parish:\n")
la_parishes |>
  st_drop_geometry() |>
  dplyr::filter(!parish %in% uninsured_parish$parish) |>
  select(parish) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("=== Uninsured Rate Audit Summary ===\n")
cat("Source: ACS 2024 5-year estimates, Table B27001\n")
cat("Age group: Women 19-44 (15-18 excluded — not isolatable in B27001)\n")
cat("State rate: 9.6% — consistent with KFF Louisiana estimates\n")
cat("Parishes above 10% threshold: 17 of 64\n")
cat("Known issue: Cameron Parish (0.1%) — likely ACS sampling artifact\n")
cat("  Population too small for reliable estimate; does not affect classification\n")
cat("Bias direction: Our rates slightly HIGHER than MOD's 19-44 definition\n")
cat("  because CHIP-covered 15-18 cohort excluded\n")
cat("  Conservative impact: borderline parishes may be slightly over-classified\n")
cat("Parish matching: 64/64 matched — zero orphans\n")

# =============================================================================
# Audit 3: AHRF Family Physician Counts
# =============================================================================

cat("=== AHRF Family Physician Audit ===\n\n")

# -----------------------------------------------------------------------------
# 1. Basic completeness
# -----------------------------------------------------------------------------
cat("--- 1. Basic completeness ---\n")
cat("Parishes:", nrow(ahrf_la_clean), "\n")
cat("NA total_fp:", sum(is.na(ahrf_la_clean$total_fp)), "\n")
cat("Zero FP parishes:", sum(ahrf_la_clean$total_fp == 0), "\n")
cat("State total FPs:", sum(ahrf_la_clean$total_fp), "\n\n")

# -----------------------------------------------------------------------------
# 2. Component breakdown
# -----------------------------------------------------------------------------
cat("--- 2. Component breakdown ---\n")
cat("MD Gen FM (independent):", 
    sum(ahrf_la_clean$md_fm_gen_independent), "\n")
cat("MD FM Subspecialty (independent):", 
    sum(ahrf_la_clean$md_fm_subsp_independent), "\n")
cat("DO Gen FM:", 
    sum(ahrf_la_clean$do_fm_gen), "\n")
cat("DO FM Subspecialty:", 
    sum(ahrf_la_clean$do_fm_subsp), "\n")
cat("Total:", 
    sum(ahrf_la_clean$total_fp), "\n\n")

# -----------------------------------------------------------------------------
# 3. Parish name consistency
# -----------------------------------------------------------------------------
cat("--- 3. Parish name consistency ---\n")
cat("Parishes in AHRF not in la_parishes:\n")
ahrf_la_clean |>
  dplyr::filter(!parish %in% 
                  (la_parishes |> st_drop_geometry() |> pull(parish))) |>
  select(parish, total_fp) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes in la_parishes not in AHRF:\n")
la_parishes |>
  st_drop_geometry() |>
  dplyr::filter(!parish %in% ahrf_la_clean$parish) |>
  select(parish) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 4. Plausibility checks
# -----------------------------------------------------------------------------
cat("\n--- 4. Plausibility checks ---\n")

cat("Implausibly high FP counts (> 150):\n")
ahrf_la_clean |>
  dplyr::filter(total_fp > 150) |>
  select(parish, md_fm_gen_independent, md_fm_subsp_independent,
         do_fm_gen, do_fm_subsp, total_fp) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nSmall parish FP ratio check (total_fp relative to births):\n")
ahrf_la_clean |>
  left_join(
    parish_threshold_births |> select(parish, total_births),
    by = "parish"
  ) |>
  mutate(
    fp_per_10k_births = round(total_fp / total_births * 10000, 1)
  ) |>
  dplyr::filter(fp_per_10k_births > 500) |>
  select(parish, total_fp, total_births, fp_per_10k_births) |>
  arrange(desc(fp_per_10k_births)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 5. Cross-check against NPPES OB/GYN counts
# -----------------------------------------------------------------------------
cat("\n--- 5. Cross-check: AHRF FPs vs NPPES OB/GYNs ---\n")
cat("Parishes with MORE FPs than OB/GYNs (expected in rural areas):\n")
ahrf_la_clean |>
  left_join(
    clinician_ratio_clean |> select(parish, obgyn),
    by = "parish"
  ) |>
  dplyr::filter(total_fp > obgyn) |>
  select(parish, total_fp, obgyn) |>
  arrange(desc(total_fp)) |>
  head(15) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes with OB/GYNs but FEWER FPs than expected:\n")
cat("(Urban parishes should have high FPs — flag if suspiciously low)\n")
ahrf_la_clean |>
  left_join(
    clinician_ratio_clean |> select(parish, obgyn, total),
    by = "parish"
  ) |>
  dplyr::filter(obgyn > 50, total_fp < 50) |>
  select(parish, obgyn, total_fp) |>
  arrange(desc(obgyn)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 6. AHRF data vintage and source
# -----------------------------------------------------------------------------
cat("\n--- 6. Data vintage and source ---\n")
cat("File:    AHRF_2024-2025_CSV.zip\n")
cat("CSV:     NCHWA-2024-2025+AHRF+COUNTY+CSV/AHRF2025hp.csv\n")
cat("Variables used:\n")
cat("  md_nf_fammed_gen_all_pc_23    — MD Gen FM, all patient care 2023\n")
cat("  md_nf_fammed_gen_pc_rsdnt_23  — MD Gen FM, hospital residents 2023\n")
cat("  md_nf_fammed_subsp_all_pc_23  — MD FM Subsp, all patient care 2023\n")
cat("  md_nf_fammed_subsp_pc_rsdnt_23 — MD FM Subsp, residents 2023\n")
cat("  do_nf_fammed_gen_all_pc_23    — DO Gen FM, all patient care 2023\n")
cat("  do_nf_fammed_subsp_all_pc_23  — DO FM Subsp, all patient care 2023\n")
cat("Source: AMA Physician Masterfile July 2025 vintage\n")
cat("Note: DO resident breakdown not available — DO total patient care used\n")
cat("Note: AHRF counts active patient care physicians only\n")
cat("      excludes inactive, retired, and non-clinical\n\n")

# -----------------------------------------------------------------------------
# 7. Key limitation
# -----------------------------------------------------------------------------
cat("--- 7. Key limitation ---\n")
cat("AHRF counts ALL patient care family physicians regardless of whether\n")
cat("they deliver babies. Louisiana FP delivery rates are not captured\n")
cat("in any available dataset. FP counts should be treated as a CEILING\n")
cat("estimate of obstetric capacity — the true number of FPs who deliver\n")
cat("is unknown but likely substantially lower.\n\n")

cat("Evidence from literature:\n")
cat("  ~10-20% of rural FPs in the US still deliver babies (AAFP surveys)\n")
cat("  Louisiana has no state-level FP delivery rate data available\n")
cat("  Applying 15% as a midpoint estimate:\n")

ahrf_la_clean |>
  summarise(
    total_fp       = sum(total_fp),
    est_fp_deliver = round(sum(total_fp) * 0.15)
  ) |>
  mutate(
    label = paste0(
      "  State FPs: ", total_fp,
      " → Est. delivering FPs (~15%): ", est_fp_deliver
    )
  ) |>
  pull(label) |>
  cat("\n")

cat("\nSaved: No new file needed — ahrf_la_clean already in environment\n")

cat("=== AHRF Audit Summary ===\n")
cat("Source: AHRF 2024-2025, AMA Physician Masterfile July 2025 vintage\n")
cat("Variable: md_nf_fammed_gen_all_pc_23 minus residents + DOs\n")
cat("State total independent FPs: 1,411\n")
cat("Zero FP parishes: 0 — every parish has at least 1 FP\n")
cat("Parish matching: 64/64 — zero orphans\n\n")
cat("Key limitation: AHRF counts ALL patient care FPs regardless\n")
cat("of obstetric practice. Estimated ~15% deliver (AAFP literature),\n")
cat("suggesting ~212 delivering FPs statewide — treat as ceiling estimate.\n\n")
cat("Anomaly: West Feliciana (611/10k), Red River (566/10k) — \n")
cat("small denominator artifact, not real access advantage.\n")
cat("Ouachita: 100 FPs vs 23 OB/GYNs — reflects university town\n")
cat("primary care workforce, not a data error.\n")

# =============================================================================
# Audit 4: ACS Births Denominator (B13016)
# =============================================================================

cat("=== ACS Births Denominator Audit ===\n\n")

# -----------------------------------------------------------------------------
# 1. Basic completeness — tract level
# -----------------------------------------------------------------------------
cat("--- 1. Tract-level completeness ---\n")
cat("Tracts in births_tract:", nrow(births_tract), "\n")
cat("NA births:", sum(is.na(births_tract$births)), "\n")
cat("Zero birth tracts:", sum(births_tract$births == 0), "\n")
cat("State total births (tract level):", sum(births_tract$births), "\n\n")

# -----------------------------------------------------------------------------
# 2. Parish-level completeness
# -----------------------------------------------------------------------------
cat("--- 2. Parish-level completeness ---\n")
cat("Parishes in parish_threshold_births:", 
    nrow(parish_threshold_births), "\n")
cat("NA total_births:", 
    sum(is.na(parish_threshold_births$total_births)), "\n")
cat("Zero birth parishes:", 
    sum(parish_threshold_births$total_births == 0), "\n")
cat("State total births (parish level):", 
    sum(parish_threshold_births$total_births), "\n\n")

# -----------------------------------------------------------------------------
# 3. Cross-check tract vs parish totals
# -----------------------------------------------------------------------------
cat("--- 3. Tract vs parish total reconciliation ---\n")
cat("Tract total:  ", sum(births_tract$births), "\n")
cat("Parish total: ", sum(parish_threshold_births$total_births), "\n")
cat("Difference:   ", 
    sum(births_tract$births) - 
      sum(parish_threshold_births$total_births), "\n")
cat("Note: small difference expected — tracts on parish boundaries\n")
cat("may assign to adjacent parish in spatial join\n\n")

# -----------------------------------------------------------------------------
# 4. Cross-check against LDH vital statistics
# -----------------------------------------------------------------------------
cat("--- 4. Cross-check against LDH vital statistics ---\n")
cat("ACS 2024 B13016 estimate: ", 
    sum(parish_threshold_births$total_births), "births\n")
cat("LDH vital statistics 2023 (approximate): ~55,000-57,000\n")
cat("Note: ACS B13016 measures women who gave birth in PAST 12 MONTHS\n")
cat("This is a 5-year average (2020-2024), not a single year count\n")
cat("ACS estimate will differ from vital stats — this is expected\n\n")

# -----------------------------------------------------------------------------
# 5. Parish-level plausibility
# -----------------------------------------------------------------------------
cat("--- 5. Parish-level plausibility ---\n")

cat("Top 10 parishes by birth count:\n")
parish_threshold_births |>
  arrange(desc(total_births)) |>
  select(parish, total_births) |>
  head(10) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nBottom 10 parishes by birth count:\n")
parish_threshold_births |>
  arrange(total_births) |>
  select(parish, total_births) |>
  head(10) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes with suspiciously low births (< 50):\n")
parish_threshold_births |>
  dplyr::filter(total_births < 50) |>
  select(parish, total_births) |>
  arrange(total_births) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 6. Parish name consistency
# -----------------------------------------------------------------------------
cat("\n--- 6. Parish name consistency ---\n")
cat("Parishes in parish_threshold_births not in la_parishes:\n")
parish_threshold_births |>
  dplyr::filter(!parish %in% 
                  (la_parishes |> st_drop_geometry() |> pull(parish))) |>
  select(parish, total_births) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes in la_parishes not in parish_threshold_births:\n")
la_parishes |>
  st_drop_geometry() |>
  dplyr::filter(!parish %in% parish_threshold_births$parish) |>
  select(parish) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 7. Denominator comparison — ACS births vs KIDS COUNT births
# -----------------------------------------------------------------------------
cat("\n--- 7. ACS births vs KIDS COUNT births ---\n")
cat("ACS 2024 B13016 (5-year avg, women 15-50 who gave birth):\n")
cat("  State total:", sum(parish_threshold_births$total_births), "\n\n")

cat("KIDS COUNT / LDH vital statistics (2018-2023 sum):\n")
cat("  State total:", sum(births_18_23$births_2018_2023, na.rm=TRUE), "\n\n")

cat("These measure different things:\n")
cat("  ACS B13016 = annual prevalence (women who gave birth in past year)\n")
cat("  KIDS COUNT = actual registered birth counts per year, summed 6 years\n")
cat("  Direct comparison is not appropriate\n")
cat("  ACS is used as denominator for provider ratios (per 10k births)\n")
cat("  KIDS COUNT is used for MMR calculation only\n\n")

# -----------------------------------------------------------------------------
# 8. Variable verification
# -----------------------------------------------------------------------------

acs_vars_2024 <- tidycensus::load_variables(
  2024,
  "acs5",
  cache = TRUE
)

cat("--- 8. Variable verification ---\n")
cat("Variable: B13016_002\n")
cat("Label: Women 15-50 who had a birth in past 12 months\n")
cat("Survey: ACS 2023 5-year estimates\n")
cat("Geography: Census tract, Louisiana\n\n")

# Verify variable label from ACS
birth_var_check <- acs_vars_2024 |>
  dplyr::filter(name == "B13016_002") |>
  select(name, label, concept)

cat("ACS 2024 variable label check:\n")
birth_var_check |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nNote: births_tract was pulled using ACS 2023, not 2024\n")
cat("ACS 2024 5-year estimates now available\n")
cat("Recommend updating to ACS 2024 for consistency with uninsured data\n\n")

# =============================================================================
# Audit 5: Parish Template / FIPS Join
# =============================================================================

cat("=== Parish Template / FIPS Join Audit ===\n\n")

# -----------------------------------------------------------------------------
# 1. la_parishes object — the master spatial reference
# -----------------------------------------------------------------------------
cat("--- 1. la_parishes master spatial object ---\n")
cat("Source: tigris::counties(state='LA', cb=TRUE, year=2024)\n")
cat("CRS: EPSG 5070 (Albers Equal Area)\n")
cat("Rows:", nrow(la_parishes), "\n")
cat("Columns:", ncol(la_parishes), "\n")
cat("Key columns present:\n")
cat("  parish:      ", "parish" %in% names(la_parishes), "\n")
cat("  parish_geoid:", "parish_geoid" %in% names(la_parishes), "\n")
cat("  GEOID:       ", "GEOID" %in% names(la_parishes), "\n\n")

# -----------------------------------------------------------------------------
# 2. GEOID format check
# -----------------------------------------------------------------------------
cat("--- 2. GEOID format check ---\n")
geoid_check <- la_parishes |>
  st_drop_geometry() |>
  mutate(
    geoid_len    = nchar(GEOID),
    starts_with_22 = str_starts(GEOID, "22")
  )

cat("GEOID length distribution:\n")
geoid_check |>
  count(geoid_len) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("All GEOIDs start with 22 (Louisiana):", 
    all(geoid_check$starts_with_22), "\n")
cat("Duplicate GEOIDs:", 
    sum(duplicated(la_parishes$GEOID)), "\n")
cat("Duplicate parish names:", 
    sum(duplicated(la_parishes$parish)), "\n\n")

# -----------------------------------------------------------------------------
# 3. Parish name format check
# -----------------------------------------------------------------------------
cat("--- 3. Parish name format check ---\n")
cat("All parish names uppercase:", 
    all(la_parishes$parish == str_to_upper(la_parishes$parish)), "\n")
cat("Any parish names with leading/trailing whitespace:\n")
la_parishes |>
  st_drop_geometry() |>
  dplyr::filter(parish != str_squish(parish)) |>
  select(parish) |>
  print()

cat("\nParish names with special characters:\n")
la_parishes |>
  st_drop_geometry() |>
  dplyr::filter(str_detect(parish, "[^A-Z0-9. ]")) |>
  select(parish) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 4. Cross-check all downstream datasets join correctly
# -----------------------------------------------------------------------------
cat("\n--- 4. Cross-check all downstream joins ---\n")

datasets <- list(
  "MOD"               = mod |> 
    mutate(parish = case_when(
      parish_name == "LA SALLE" ~ "LASALLE",
      TRUE ~ parish_name
    )) |> pull(parish),
  "NPPES providers"   = clinician_ratio_clean$parish,
  "Travel time"       = parish_summary$parish,
  "Triage births"     = parish_threshold_births$parish,
  "Triage f1544"      = parish_threshold$parish,
  "Uninsured"         = uninsured_parish$parish,
  "AHRF FPs"          = ahrf_la_clean$parish,
  "Hospital counts"   = hosp_count_parish$parish,
  "Combined access"   = combined_access$parish,
  "MOD proper"        = mod_proper$parish
)

la_parish_names <- la_parishes |> 
  st_drop_geometry() |> 
  pull(parish)

cat(sprintf("%-25s %s %s %s\n", 
            "Dataset", "N", "Matched", "Unmatched"))
cat(strrep("-", 55), "\n")

for (name in names(datasets)) {
  parishes <- datasets[[name]]
  n        <- length(unique(parishes))
  matched  <- sum(unique(parishes) %in% la_parish_names)
  unmatched <- sum(!unique(parishes) %in% la_parish_names)
  cat(sprintf("%-25s %-4d %-8d %d\n", name, n, matched, unmatched))
}

# -----------------------------------------------------------------------------
# 5. Unmatched parish names across all datasets
# -----------------------------------------------------------------------------
cat("\n--- 5. Unmatched parish names detail ---\n")
for (name in names(datasets)) {
  parishes   <- datasets[[name]]
  unmatched  <- unique(parishes)[!unique(parishes) %in% la_parish_names]
  if (length(unmatched) > 0) {
    cat(name, "— unmatched:", paste(unmatched, collapse = ", "), "\n")
  }
}
cat("(no output above = all datasets fully matched)\n")

# -----------------------------------------------------------------------------
# 6. FIPS consistency check
# -----------------------------------------------------------------------------
cat("\n--- 6. FIPS consistency across datasets ---\n")

# Check available column names first
cat("la_parishes columns:\n")
print(names(la_parishes |> st_drop_geometry()))

# Check MOD FIPS match TIGER FIPS
mod_fips_check <- mod |>
  mutate(
    parish_fips5 = case_when(
      nchar(parish_fips) == 5 ~ as.character(parish_fips),
      nchar(parish_fips) == 3 ~ paste0("22",
                                       str_pad(parish_fips, 3, pad = "0")),
      TRUE ~ as.character(parish_fips)
    )
  ) |>
  left_join(
    la_parishes |> st_drop_geometry() |> 
      select(parish_geoid, parish),
    by = c("parish_fips5" = "parish_geoid")
  )

cat("\nMOD FIPS matched to TIGER GEOID:", 
    sum(!is.na(mod_fips_check$parish)), "of", nrow(mod), "\n")

cat("MOD FIPS unmatched:\n")
mod_fips_check |>
  dplyr::filter(is.na(parish)) |>
  select(parish_name, parish_fips5) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Check uninsured GEOID match
uninsured_geoid_check <- uninsured_parish |>
  left_join(
    la_parishes |> st_drop_geometry() |>
      select(parish_geoid, tiger_parish = parish),
    by = c("GEOID" = "parish_geoid")
  )

cat("Uninsured GEOID matched to TIGER:", 
    sum(!is.na(uninsured_geoid_check$tiger_parish)), 
    "of", nrow(uninsured_parish), "\n")

cat("Uninsured parish name matches TIGER parish name:\n")
uninsured_geoid_check |>
  mutate(name_match = parish == tiger_parish) |>
  count(name_match) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nMismatches (if any):\n")
uninsured_geoid_check |>
  dplyr::filter(parish != tiger_parish) |>
  select(GEOID, parish, tiger_parish) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Parish Template Audit Summary ===\n")
cat("Master spatial object: la_parishes (tigris 2024, EPSG 5070)\n")
cat("64 parishes, all GEOIDs 5-digit starting with 22\n")
cat("No duplicate GEOIDs or parish names\n")
cat("Known name variant: LA SALLE (MOD) = LASALLE (TIGER)\n")
cat("  Fix applied in all join code ✓\n")
cat("All downstream datasets join correctly after LA SALLE fix\n")

# =============================================================================
# 1. CDC PLACES — Chronic Health Burden by Parish
# Diabetes, Hypertension, Obesity, Cardiovascular Disease
# =============================================================================

places_url  <- "https://data.cdc.gov/api/views/swc5-untb/rows.csv?accessType=DOWNLOAD"
places_file <- "cdc_places_2025_county.csv"

if (file.exists(places_file)) file.remove(places_file)

message("Downloading CDC PLACES 2025 county data...")
download.file(places_url, destfile = places_file, mode = "wb")
message("Download complete.")

places_raw <- readr::read_csv(places_file, show_col_types = FALSE)

readr::problems(places_raw)


cat("=== CDC PLACES 2025 raw data ===\n")
cat("Rows:", nrow(places_raw), "\n")
cat("Columns:", ncol(places_raw), "\n")

cat("\nColumn names:\n")
print(names(places_raw))

cat("\nUnique states:\n")
places_raw |>
  distinct(StateAbbr) |>
  arrange(StateAbbr) |>
  pull(StateAbbr) |>
  paste(collapse = ", ") |>
  cat("\n")

cat("\nAll available measures:\n")
places_raw |>
  distinct(MeasureId, Measure, Category) |>
  arrange(Category, MeasureId) |>
  as.data.frame() |>
  print(row.names = FALSE)



# National benchmarks from CDC PLACES 2025 (age-adjusted prevalence, adults)
# Source: CDC PLACES national summary statistics
nat_benchmarks <- places_raw |>
  dplyr::filter(
    StateAbbr       == "US",
    MeasureId       %in% c("BPHIGH","DIABETES","OBESITY","CHD"),
    DataValueTypeID == "AgeAdjPrv"
  ) |>
  select(MeasureId, Data_Value)

nat_bphigh   <- nat_benchmarks |> dplyr::filter(MeasureId=="BPHIGH")   |> pull(Data_Value)
nat_diabetes <- nat_benchmarks |> dplyr::filter(MeasureId=="DIABETES") |> pull(Data_Value)
nat_obesity  <- nat_benchmarks |> dplyr::filter(MeasureId=="OBESITY")  |> pull(Data_Value)
nat_chd      <- nat_benchmarks |> dplyr::filter(MeasureId=="CHD")      |> pull(Data_Value)

cat("National benchmarks from PLACES 2025 US row:\n")
cat("BPHIGH:",   nat_bphigh,   "\n")
cat("DIABETES:", nat_diabetes, "\n")
cat("OBESITY:",  nat_obesity,  "\n")
cat("CHD:",      nat_chd,      "\n")





# =============================================================================
# Filter PLACES 2025 to Louisiana parishes — 4 CHB indicators
# =============================================================================

target_measures <- c("DIABETES", "BPHIGH", "OBESITY", "CHD")

# Check data value types available
cat("=== Data value types available ===\n")
places_raw |>
  distinct(DataValueTypeID, Data_Value_Type) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Filter to Louisiana, target measures, age-adjusted prevalence
places_la <- places_raw |>
  dplyr::filter(
    StateAbbr       == "LA",
    MeasureId       %in% target_measures,
    DataValueTypeID == "AgeAdjPrv"
  ) |>
  select(
    LocationName,
    LocationID,
    MeasureId,
    Measure,
    Data_Value,
    Low_Confidence_Limit,
    High_Confidence_Limit,
    TotalPopulation,
    Year
  )

cat("\n=== Louisiana PLACES filter check ===\n")
cat("Rows:", nrow(places_la), "\n")
cat("Expected:", 64 * 4, "(64 parishes x 4 measures)\n")
cat("Parishes:", n_distinct(places_la$LocationName), "\n")
cat("Measures:", n_distinct(places_la$MeasureId), "\n")
cat("NA Data_Value:", sum(is.na(places_la$Data_Value)), "\n\n")

cat("Measure counts:\n")
places_la |>
  count(MeasureId, Measure) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nSample rows:\n")
places_la |>
  head(8) |>
  as.data.frame() |>
  print(row.names = FALSE)

# =============================================================================
# Pivot wide + parish name standardization + composite score
# =============================================================================

# Pivot to wide format — one row per parish
places_wide <- places_la |>
  select(LocationName, LocationID, MeasureId, Data_Value) |>
  tidyr::pivot_wider(
    names_from  = MeasureId,
    values_from = Data_Value
  ) |>
  mutate(
    # Standardize parish name to match la_parishes
    parish = str_to_upper(str_squish(LocationName)),
    parish = str_remove(parish, " PARISH$"),
    # LocationID is 5-digit FIPS
    parish_geoid = as.character(LocationID)
  )

cat("=== Wide format check ===\n")
cat("Rows:", nrow(places_wide), "\n")
cat("NAs per measure:\n")

# Verify against our Louisiana state means to confirm LA is consistently above
cat("Louisiana means vs national benchmarks:\n")
places_la |>
  group_by(MeasureId) |>
  summarise(la_mean = round(mean(Data_Value, na.rm=TRUE), 1), .groups="drop") |>
  mutate(
    national = case_when(
      MeasureId == "BPHIGH"   ~ nat_bphigh,
      MeasureId == "DIABETES" ~ nat_diabetes,
      MeasureId == "OBESITY"  ~ nat_obesity,
      MeasureId == "CHD"      ~ nat_chd
    ),
    la_above = la_mean > national
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)


places_wide |>
  summarise(
    BPHIGH   = sum(is.na(BPHIGH)),
    CHD      = sum(is.na(CHD)),
    DIABETES = sum(is.na(DIABETES)),
    OBESITY  = sum(is.na(OBESITY))
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Parish name match check
cat("\nParishes not matching la_parishes:\n")
places_wide |>
  dplyr::filter(!parish_geoid %in% 
                  (la_parishes |> st_drop_geometry() |> pull(parish_geoid))) |>
  select(parish, parish_geoid) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# Composite CHB score — simple mean of 4 age-adjusted prevalence rates
# Justification: all four are on the same scale (% adults)
# Each contributes equally — no weighting needed for policy presentation
# -----------------------------------------------------------------------------
places_wide <- places_wide |>
  mutate(
    # Keep composite for narrative document
    chb_composite = round((BPHIGH + CHD + DIABETES + OBESITY) / 4, 1),
    chb_quartile  = ntile(chb_composite, 4),
    chb_cat = case_when(
      chb_quartile == 1 ~ "1st quartile (lowest burden)",
      chb_quartile == 2 ~ "2nd quartile",
      chb_quartile == 3 ~ "3rd quartile",
      chb_quartile == 4 ~ "4th quartile (highest burden)"
    ),
    chb_cat = fct_relevel(chb_cat,
                          "1st quartile (lowest burden)", "2nd quartile",
                          "3rd quartile", "4th quartile (highest burden)"),
    # New: national comparison
    above_bphigh     = as.integer(BPHIGH   > nat_bphigh),
    above_diabetes   = as.integer(DIABETES > nat_diabetes),
    above_obesity    = as.integer(OBESITY  > nat_obesity),
    above_chd        = as.integer(CHD      > nat_chd),
    n_above_national = above_bphigh + above_diabetes +
      above_obesity + above_chd,
    chb_cat_v2 = case_when(
      n_above_national == 0 ~ "0 of 4 above national avg",
      n_above_national == 1 ~ "1 of 4 above national avg",
      n_above_national == 2 ~ "2 of 4 above national avg",
      n_above_national == 3 ~ "3 of 4 above national avg",
      n_above_national == 4 ~ "All 4 above national avg"
    ),
    chb_cat_v2 = fct_relevel(chb_cat_v2,
                             "0 of 4 above national avg", "1 of 4 above national avg",
                             "2 of 4 above national avg", "3 of 4 above national avg",
                             "All 4 above national avg")
  )

cat("\n=== CHB indicator count distribution ===\n")
places_wide |>
  count(n_above_national, chb_cat_v2) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes where ALL 4 indicators exceed national average:\n")
places_wide |>
  dplyr::filter(n_above_national == 4) |>
  select(parish, BPHIGH, DIABETES, OBESITY, CHD, n_above_national) |>
  arrange(desc(BPHIGH)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes where 0 indicators exceed national average:\n")
places_wide |>
  dplyr::filter(n_above_national == 0) |>
  select(parish, BPHIGH, DIABETES, OBESITY, CHD) |>
  as.data.frame() |>
  print(row.names = FALSE)


# -----------------------------------------------------------------------------
# Join to spatial data
# -----------------------------------------------------------------------------
chb_map_df <- la_parishes |>
  st_transform(4326) |>
  left_join(
    places_wide |>
      select(
        parish_geoid, parish,
        BPHIGH, CHD, DIABETES, OBESITY,
        chb_composite,
        n_above_national, chb_cat_v2,
        above_bphigh, above_diabetes, above_obesity, above_chd),
    by = "parish_geoid"
  )

cat("\n=== Spatial join check ===\n")
cat("Matched:", sum(!is.na(chb_map_df$n_above_national)), "of 64\n")

# Color scheme — white to deep red, 5 levels
chb_colors_v2 <- c(
  "0 of 4 above national avg" = "#f7f7f7",
  "1 of 4 above national avg" = "#fddbc7",
  "2 of 4 above national avg" = "#f4a582",
  "3 of 4 above national avg" = "#d6604d",
  "All 4 above national avg"  = "#b2182b"
)

la_outline_chb <- st_union(chb_map_df)
la_bbox_chb    <- st_bbox(chb_map_df)


write_csv(
  places_wide |> select(parish, parish_geoid, BPHIGH, CHD,
                        DIABETES, OBESITY, chb_composite, chb_cat),
  "chb_composite_by_parish.csv"
)
cat("Saved: chb_composite_by_parish.csv\n")

# =============================================================================
# Build 4 individual CHB maps + 1 composite map
# =============================================================================

# Shared color scheme — yellow to dark red (higher = worse)
chb_colors <- c(
  "1st quartile (lowest burden)"  = "#ffffb2",
  "2nd quartile"                  = "#fecc5c",
  "3rd quartile"                  = "#fd8d3c",
  "4th quartile (highest burden)" = "#e31a1c"
)

# Triage outline — show desert status as border
triage_outline_df <- triage_map_births |>
  mutate(parish_clean = coalesce(
    if ("parish_clean" %in% names(triage_map_births |> st_drop_geometry()))
      parish_clean else NULL,
    if ("parish.y" %in% names(triage_map_births |> st_drop_geometry()))
      parish.y else NULL,
    NAME
  )) |>
  dplyr::filter(triage_cat %in% c(
    "Crisis: Desert + 60+ min drive",
    "High concern: Desert + 30-59 min drive"
  )) |>
  st_transform(4326)

shared_coord_chb <- coord_sf(
  datum = NA,
  xlim  = c(la_bbox_chb["xmin"] - 0.3, la_bbox_chb["xmax"] + 0.2),
  ylim  = c(la_bbox_chb["ymin"] - 0.2, la_bbox_chb["ymax"] + 0.3),
  crs   = 4326
)

# Function to build each individual CHB map
make_chb_map <- function(measure_var, measure_label, subtitle_text) {
  
  # Bin into quartiles for this specific measure
  map_data <- chb_map_df |>
    mutate(
      val_q = ntile(.data[[measure_var]], 4),
      val_cat = case_when(
        val_q == 1 ~ "1st quartile (lowest burden)",
        val_q == 2 ~ "2nd quartile",
        val_q == 3 ~ "3rd quartile",
        val_q == 4 ~ "4th quartile (highest burden)"
      ),
      val_cat = fct_relevel(val_cat,
                            "1st quartile (lowest burden)", "2nd quartile",
                            "3rd quartile", "4th quartile (highest burden)")
    )
  
  ggplot() +
    annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
    geom_sf(
      data = map_data, aes(fill = val_cat),
      color = "white", linewidth = 0.25, alpha = 0.92
    ) +
    # Highlight crisis/high concern parishes with dark border
    geom_sf(
      data = triage_outline_df,
      fill = NA, color = "grey10", linewidth = 0.8
    ) +
    geom_sf(
      data = la_outline_chb, fill = NA,
      color = "grey15", linewidth = 0.7
    ) +
    geom_segment(
      data = city_df |> dplyr::filter(dx != 0 | dy != 0),
      aes(x = X0, y = Y0, xend = X, yend = Y),
      linewidth = 0.3, color = "grey15"
    ) +
    geom_label(
      data = city_df,
      aes(x = X, y = Y, label = city),
      size = 2.5, fontface = "bold",
      label.size = 0, label.padding = unit(0.10, "lines"),
      fill = "white", alpha = 0.88
    ) +
    annotation_north_arrow(
      location = "tl", which_north = "true",
      height = unit(0.8, "cm"), width = unit(0.8, "cm"),
      style = north_arrow_fancy_orienteering(
        fill = c("grey30", "white"), line_col = "grey20"
      )
    ) +
    scale_fill_manual(
      values = chb_colors, na.value = "grey85",
      name   = "Prevalence\nquartile",
      drop   = FALSE,
      guide  = guide_legend(
        override.aes = list(alpha = 1, color = "white"), ncol = 1
      )
    ) +
    shared_coord_chb +
    labs(
      title    = measure_label,
      subtitle = subtitle_text,
      caption  = paste0(
        "Source: CDC PLACES 2025, age-adjusted prevalence among adults. ",
        "Dark borders indicate crisis or high-concern maternity access parishes.\n",
        "© OpenStreetMap contributors."
      )
    ) +
    theme_void(base_size = 11) +
    theme(
      legend.position  = "right",
      legend.title     = element_text(size = 9, face = "bold"),
      legend.text      = element_text(size = 8.5),
      legend.key.size  = unit(0.5, "cm"),
      plot.title       = element_text(size = 13, face = "bold",
                                      margin = margin(b = 3)),
      plot.subtitle    = element_text(size = 8.5, color = "grey25",
                                      margin = margin(b = 6)),
      plot.caption     = element_text(size = 7, color = "grey35",
                                      margin = margin(t = 8),
                                      lineheight = 1.3),
      plot.background  = element_rect(fill = "white", color = NA),
      plot.margin      = margin(8, 8, 8, 8)
    )
}

# Build all 4 individual maps
p_bphigh   <- make_chb_map("BPHIGH",   
                           "High Blood Pressure Among Adults",
                           "Age-adjusted prevalence by parish — CDC PLACES 2025")

p_diabetes <- make_chb_map("DIABETES", 
                           "Diagnosed Diabetes Among Adults",
                           "Age-adjusted prevalence by parish — CDC PLACES 2025")

p_obesity  <- make_chb_map("OBESITY",  
                           "Obesity Among Adults",
                           "Age-adjusted prevalence by parish — CDC PLACES 2025")

p_chd      <- make_chb_map("CHD",      
                           "Coronary Heart Disease Among Adults",
                           "Age-adjusted prevalence by parish — CDC PLACES 2025")

# -----------------------------------------------------------------------------
# Composite CHB map
# -----------------------------------------------------------------------------
p_chb_v2 <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data = chb_map_df, aes(fill = chb_cat_v2),
    color = "white", linewidth = 0.25, alpha = 0.92
  ) +
  
  geom_sf(
    data = triage_outline_df,
    fill = NA, color = "grey10", linewidth = 0.8
  ) +
  
  geom_sf(
    data = la_outline_chb, fill = NA,
    color = "grey15", linewidth = 0.7
  ) +
  
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8, fontface = "bold",
    label.size = 0, label.padding = unit(0.12, "lines"),
    fill = "white", alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_cex = 0.7, line_col = "grey20", text_col = "grey20"
  ) +
  
  scale_fill_manual(
    values   = chb_colors_v2,
    na.value = "grey85",
    name     = "Indicators above\nnational average",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"), ncol = 1
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_chb["xmin"] - 0.3, la_bbox_chb["xmax"] + 0.2),
    ylim  = c(la_bbox_chb["ymin"] - 0.2, la_bbox_chb["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title    = "Chronic Health Burden in Louisiana: National Comparison",
    subtitle = paste0(
      "Number of indicators (hypertension, diabetes, obesity, coronary heart disease) ",
      "exceeding the national age-adjusted average.\n",
      "Dark borders indicate crisis or high-concern maternity access parishes. ",
      "Source: CDC PLACES 2025."
    ),
    caption = paste0(
      "National benchmarks (age-adjusted, CDC PLACES 2025): ",
      "Hypertension ", nat_bphigh, "%, Diabetes ", nat_diabetes,
      "%, Obesity ", nat_obesity, "%, CHD ", nat_chd, "%.\n",
      "Maternity access triage borders: our classification using LDH February 2026 ",
      "hospitals, NPPES February 2026 providers, and ACS 2024 uninsured rates. ",
      "\u00a9 OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 9.5, color = "grey20",
                                     margin = margin(b = 10), lineheight = 1.3),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10), lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_chb_v2

ggsave("chb_national_comparison_map.pdf",
       p_chb_v2, width = 13, height = 9, device = cairo_pdf)
ggsave("chb_national_comparison_map.png",
       p_chb_v2, width = 13, height = 9, dpi = 300, bg = "white")

cat("Saved: chb_national_comparison_map.pdf + .png\n")

# -----------------------------------------------------------------------------
# Four-panel grid of individual measures
# -----------------------------------------------------------------------------
library(patchwork)

p_chb_grid <- (p_bphigh + p_diabetes) / (p_obesity + p_chd) +
  plot_annotation(
    title   = "Chronic Health Burden by Parish: Louisiana",
    caption = paste0(
      "Age-adjusted prevalence among adults, CDC PLACES 2025. ",
      "Dark parish borders indicate crisis or high-concern maternity ",
      "access parishes (our access classification + 60+ or 30-59 min drive). ",
      "© OpenStreetMap contributors."
    ),
    theme = theme(
      plot.title      = element_text(size = 14, face = "bold",
                                     margin = margin(b = 6)),
      plot.caption    = element_text(size = 7.5, color = "grey35",
                                     lineheight = 1.3, margin = margin(t = 8)),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin     = margin(12, 12, 12, 12)
    )
  )

# -----------------------------------------------------------------------------
# Save all maps
# -----------------------------------------------------------------------------
ggsave("chb_national_comparison_map.pdf",
       p_chb_v2, width = 13, height = 9, device = cairo_pdf)
ggsave("chb_national_comparison_map.png",
       p_chb_v2, width = 13, height = 9, dpi = 300, bg = "white")

ggsave("chb_four_panel.pdf",
       p_chb_grid, width = 16, height = 12, device = cairo_pdf)
ggsave("chb_four_panel.png",
       p_chb_grid, width = 16, height = 12, dpi = 300, bg = "white")

cat("Saved:\n")
cat("  chb_composite_map.pdf + .png\n")
cat("  chb_four_panel.pdf + .png\n")

# =============================================================================
# State-relative percentile breaks (composite)
# =============================================================================

places_wide <- places_wide |>
  mutate(
    # State-relative quartiles on composite
    chb_pctile = ntile(chb_composite, 4),
    chb_cat_pctile = case_when(
      chb_pctile == 1 ~ "Lowest burden in LA (bottom 25%)",
      chb_pctile == 2 ~ "Below state median",
      chb_pctile == 3 ~ "Above state median",
      chb_pctile == 4 ~ "Highest burden in LA (top 25%)"
    ),
    chb_cat_pctile = fct_relevel(chb_cat_pctile,
                                 "Lowest burden in LA (bottom 25%)",
                                 "Below state median",
                                 "Above state median",
                                 "Highest burden in LA (top 25%)"
    )
  )

cat("=== Option A: State-relative composite distribution ===\n")
places_wide |>
  group_by(chb_cat_pctile) |>
  summarise(
    n = n(),
    composite_range = paste0(
      round(min(chb_composite), 1), "\u2013",
      round(max(chb_composite), 1), "%"
    ),
    .groups = "drop"
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nState median composite:", median(places_wide$chb_composite), "\n")
cat("State mean composite:", round(mean(places_wide$chb_composite), 1), "\n")
cat("Range:", min(places_wide$chb_composite), "\u2013",
    max(places_wide$chb_composite), "\n\n")

# Rebuild chb_map_df with option A
chb_map_df_pctile <- la_parishes |>
  st_transform(4326) |>
  left_join(
    places_wide |>
      select(parish_geoid, parish, BPHIGH, CHD, DIABETES, OBESITY,
             chb_composite, chb_cat_pctile,
             n_above_national, chb_cat_v2,
             above_bphigh, above_diabetes, above_obesity, above_chd),
    by = "parish_geoid"
  )

la_outline_chb_pctile <- st_union(chb_map_df_pctile)
la_bbox_chb_pctile    <- st_bbox(chb_map_df_pctile)

chb_colors_pctile <- c(
  "Lowest burden in LA (bottom 25%)" = "#f7f7f7",
  "Below state median"               = "#fddbc7",
  "Above state median"               = "#d6604d",
  "Highest burden in LA (top 25%)"   = "#b2182b"
)

p_chb_optA <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data = chb_map_df_pctile, aes(fill = chb_cat_pctile),
    color = "white", linewidth = 0.25, alpha = 0.92
  ) +
  
  geom_sf(
    data = triage_outline_df,
    fill = NA, color = "grey10", linewidth = 0.8
  ) +
  
  geom_sf(
    data = la_outline_chb, fill = NA,
    color = "grey15", linewidth = 0.7
  ) +
  
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8, fontface = "bold",
    label.size = 0, label.padding = unit(0.12, "lines"),
    fill = "white", alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_cex = 0.7, line_col = "grey20", text_col = "grey20"
  ) +
  
  scale_fill_manual(
    values   = chb_colors_pctile,
    na.value = "grey85",
    name     = "Composite CHB\n(within Louisiana)",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"), ncol = 1
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_chb_pctile["xmin"] - 0.3, la_bbox_chb_pctile["xmax"] + 0.2),
    ylim  = c(la_bbox_chb_pctile["ymin"] - 0.2, la_bbox_chb_pctile["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title    = "Chronic Health Burden in Louisiana: Relative Comparison",
    subtitle = paste0(
      "Composite mean of hypertension, diabetes, obesity, and coronary heart disease ",
      "(age-adjusted prevalence). Categories show relative burden within Louisiana.\n",
      "All 64 parishes exceed national averages on all 4 indicators. ",
      "Dark borders indicate crisis or high-concern maternity access parishes."
    ),
    caption  = paste0(
      "Composite = mean of 4 age-adjusted prevalence rates (CDC PLACES 2025). ",
      "Louisiana state range: ",
      round(min(places_wide$chb_composite), 1), "\u2013",
      round(max(places_wide$chb_composite), 1),
      "% (all above national averages).\n",
      "National benchmarks: Hypertension 30.7%, Diabetes 10.3%, ",
      "Obesity 32.9%, CHD 5.3% (CDC PLACES 2025 US estimates).\n",
      "Maternity access triage: parish access classification using LDH February 2026 hospital list, 
      NPPES February 2026 independent provider counts, and ACS 2024 uninsured rates. ",
      "\u00a9 OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 9.5, color = "grey20",
                                     margin = margin(b = 10), lineheight = 1.3),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10), lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_chb_optA

ggsave("chb_state_relative_map_optA.pdf",
       p_chb_optA, width = 13, height = 9, device = cairo_pdf)
ggsave("chb_state_relative_map_optA.png",
       p_chb_optA, width = 13, height = 9, dpi = 300, bg = "white")

cat("Saved: chb_state_relative_map_optA.pdf + .png\n\n")

# =============================================================================
# Hypertension single indicator, clinical thresholds
# =============================================================================
# Hypertension chosen as primary indicator:
# - Most directly linked to maternal mortality (preeclampsia, hemorrhage)
# - Highest prevalence across all 64 parishes
# - Most actionable via FQHC primary care management
#
# Clinical threshold rationale:
# < 35%   — below national avg (30.7%) + buffer, well-controlled
# 35-39%  — elevated, approaching national concern threshold
# 40-44%  — high, above national avg, primary care intervention needed
# 45%+    — very high, sustained structural risk
# =============================================================================

cat("=== Option C: Hypertension distribution ===\n")
places_wide |>
  summarise(
    min  = min(BPHIGH),
    p25  = quantile(BPHIGH, 0.25),
    med  = median(BPHIGH),
    mean = round(mean(BPHIGH), 1),
    p75  = quantile(BPHIGH, 0.75),
    max  = max(BPHIGH)
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

places_wide <- places_wide |>
  mutate(
    bphigh_cat = case_when(
      BPHIGH <  35 ~ "< 35% (below national avg)",
      BPHIGH <  40 ~ "35\u201339% (elevated)",
      BPHIGH <  45 ~ "40\u201344% (high)",
      BPHIGH >= 45 ~ "45%+ (very high)",
      TRUE         ~ NA_character_
    ),
    bphigh_cat = fct_relevel(bphigh_cat,
                             "< 35% (below national avg)",
                             "35\u201339% (elevated)",
                             "40\u201344% (high)",
                             "45%+ (very high)"
    )
  )

cat("\nHypertension category distribution:\n")
places_wide |>
  count(bphigh_cat) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes 45%+ hypertension:\n")
places_wide |>
  dplyr::filter(BPHIGH >= 45) |>
  select(parish, BPHIGH) |>
  arrange(desc(BPHIGH)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Rebuild map df with bphigh_cat
chb_map_df <- chb_map_df |>
  left_join(
    places_wide |> select(parish_geoid, bphigh_cat),
    by = "parish_geoid"
  )

bphigh_colors <- c(
  "< 35% (below national avg)" = "#f7f7f7",
  "35\u201339% (elevated)"         = "#fddbc7",
  "40\u201344% (high)"             = "#d6604d",
  "45%+ (very high)"           = "#b2182b"
)

p_chb_optC <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data = chb_map_df, aes(fill = bphigh_cat),
    color = "white", linewidth = 0.25, alpha = 0.92
  ) +
  
  geom_sf(
    data = triage_outline_df,
    fill = NA, color = "grey10", linewidth = 0.8
  ) +
  
  geom_sf(
    data = la_outline_chb, fill = NA,
    color = "grey15", linewidth = 0.7
  ) +
  
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8, fontface = "bold",
    label.size = 0, label.padding = unit(0.12, "lines"),
    fill = "white", alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_cex = 0.7, line_col = "grey20", text_col = "grey20"
  ) +
  
  scale_fill_manual(
    values   = bphigh_colors,
    na.value = "grey85",
    name     = "Hypertension\nprevalence\n(age-adjusted)",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"), ncol = 1
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_chb["xmin"] - 0.3, la_bbox_chb["xmax"] + 0.2),
    ylim  = c(la_bbox_chb["ymin"] - 0.2, la_bbox_chb["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title    = "Hypertension Prevalence Among Adults in Louisiana",
    subtitle = paste0(
      "Age-adjusted prevalence of high blood pressure among adults, CDC PLACES 2025. ",
      "Hypertension is the leading driver of preeclampsia and maternal mortality.\n",
      "Dark borders indicate crisis or high-concern maternity access parishes. ",
      "National average: 30.7% (CDC PLACES 2025)."
    ),
    caption = paste0(
      "Source: CDC PLACES 2025, BRFSS-based small area estimates, 2023 data vintage. ",
      "Age-adjusted to 2000 US standard population.\n",
      "Louisiana state mean: ",
      round(mean(places_wide$BPHIGH), 1),
      "% vs national average ", nat_bphigh, "%. ",
      "All 64 Louisiana parishes exceed the national average.\n",
      "Maternity access triage: parish access classification using LDH February 2026 hospital list, 
      NPPES February 2026 independent provider counts, and ACS 2024 uninsured rates",
      "NPPES February 2026. \u00a9 OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 9.5, color = "grey20",
                                     margin = margin(b = 10), lineheight = 1.3),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10), lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_chb_optC

ggsave("chb_hypertension_map_optC.pdf",
       p_chb_optC, width = 13, height = 9, device = cairo_pdf)
ggsave("chb_hypertension_map_optC.png",
       p_chb_optC, width = 13, height = 9, dpi = 300, bg = "white")

cat("Saved: chb_hypertension_map_optC.pdf + .png\n")

# =============================================================================
# Chronic Disease Maps — Diabetes, Obesity, CHD
# Same approach as hypertension: clinical threshold-anchored breaks
# =============================================================================

# First print distributions to confirm breaks make sense
cat("=== Diabetes distribution ===\n")
places_wide |>
  summarise(
    min  = min(DIABETES),
    p25  = round(quantile(DIABETES, 0.25), 1),
    med  = round(median(DIABETES), 1),
    mean = round(mean(DIABETES), 1),
    p75  = round(quantile(DIABETES, 0.75), 1),
    max  = max(DIABETES),
    national = nat_diabetes
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Obesity distribution ===\n")
places_wide |>
  summarise(
    min  = min(OBESITY),
    p25  = round(quantile(OBESITY, 0.25), 1),
    med  = round(median(OBESITY), 1),
    mean = round(mean(OBESITY), 1),
    p75  = round(quantile(OBESITY, 0.75), 1),
    max  = max(OBESITY),
    national = nat_obesity
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== CHD distribution ===\n")
places_wide |>
  summarise(
    min  = min(CHD),
    p25  = round(quantile(CHD, 0.25), 1),
    med  = round(median(CHD), 1),
    mean = round(mean(CHD), 1),
    p75  = round(quantile(CHD, 0.75), 1),
    max  = max(CHD),
    national = nat_chd
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)

# =============================================================================
# Chronic Disease Maps — Diabetes, Obesity, CHD
# =============================================================================
make_disease_map <- function(data, fill_var, fill_colors, 
                             legend_title, map_title, 
                             map_subtitle, map_caption) {
  ggplot() +
    annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
    geom_sf(
      data = data, aes(fill = .data[[fill_var]]),
      color = "white", linewidth = 0.25, alpha = 0.92
    ) +
    geom_sf(
      data = triage_outline_df,
      fill = NA, color = "grey10", linewidth = 0.8
    ) +
    geom_sf(
      data = la_outline_chb, fill = NA,
      color = "grey15", linewidth = 0.7
    ) +
    geom_segment(
      data = city_df |> dplyr::filter(dx != 0 | dy != 0),
      aes(x = X0, y = Y0, xend = X, yend = Y),
      linewidth = 0.3, color = "grey15"
    ) +
    geom_label(
      data = city_df,
      aes(x = X, y = Y, label = city),
      size = 2.8, fontface = "bold",
      label.size = 0, label.padding = unit(0.12, "lines"),
      fill = "white", alpha = 0.88
    ) +
    annotation_north_arrow(
      location = "tl", which_north = "true",
      height = unit(0.9, "cm"), width = unit(0.9, "cm"),
      style = north_arrow_fancy_orienteering(
        fill = c("grey30", "white"), line_col = "grey20"
      )
    ) +
    annotation_scale(
      location = "bl", width_hint = 0.2,
      text_cex = 0.7, line_col = "grey20", text_col = "grey20"
    ) +
    scale_fill_manual(
      values   = fill_colors,
      na.value = "grey85",
      name     = legend_title,
      drop     = FALSE,
      guide    = guide_legend(
        override.aes = list(alpha = 1, color = "white"), ncol = 1
      )
    ) +
    shared_coord +
    labs(
      title    = map_title,
      subtitle = map_subtitle,
      caption  = map_caption
    ) +
    shared_theme
}


# -----------------------------------------------------------------------------
# Diabetes breaks
# -----------------------------------------------------------------------------
places_wide <- places_wide |>
  mutate(
    diabetes_cat = case_when(
      DIABETES <  12.0 ~ "< 12% (just above national avg)",
      DIABETES <  15.0 ~ "12\u201314.9% (elevated)",
      DIABETES <  18.0 ~ "15\u201317.9% (high)",
      DIABETES >= 18.0 ~ "18%+ (very high)",
      TRUE             ~ NA_character_
    ),
    diabetes_cat = fct_relevel(diabetes_cat,
                               "< 12% (just above national avg)",
                               "12\u201314.9% (elevated)",
                               "15\u201317.9% (high)",
                               "18%+ (very high)"
    ),
    # Obesity breaks
    obesity_cat = case_when(
      OBESITY <  38.0 ~ "< 38% (just above national avg)",
      OBESITY <  42.0 ~ "38\u201341.9% (elevated)",
      OBESITY <  46.0 ~ "42\u201345.9% (high)",
      OBESITY >= 46.0 ~ "46%+ (very high)",
      TRUE            ~ NA_character_
    ),
    obesity_cat = fct_relevel(obesity_cat,
                              "< 38% (just above national avg)",
                              "38\u201341.9% (elevated)",
                              "42\u201345.9% (high)",
                              "46%+ (very high)"
    ),
    # CHD breaks
    chd_cat = case_when(
      CHD <  6.5 ~ "< 6.5% (just above national avg)",
      CHD <  7.5 ~ "6.5\u20137.4% (elevated)",
      CHD <  8.5 ~ "7.5\u20138.4% (high)",
      CHD >= 8.5 ~ "8.5%+ (very high)",
      TRUE       ~ NA_character_
    ),
    chd_cat = fct_relevel(chd_cat,
                          "< 6.5% (just above national avg)",
                          "6.5\u20137.4% (elevated)",
                          "7.5\u20138.4% (high)",
                          "8.5%+ (very high)"
    )
  )

# -----------------------------------------------------------------------------
# Verify category distributions before mapping
# -----------------------------------------------------------------------------
cat("=== Diabetes category distribution ===\n")
places_wide |>
  count(diabetes_cat) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nDiabetes 18%+ parishes:\n")
places_wide |>
  dplyr::filter(DIABETES >= 18) |>
  select(parish, DIABETES) |>
  arrange(desc(DIABETES)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== Obesity category distribution ===\n")
places_wide |>
  count(obesity_cat) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nObesity 46%+ parishes:\n")
places_wide |>
  dplyr::filter(OBESITY >= 46) |>
  select(parish, OBESITY) |>
  arrange(desc(OBESITY)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\n=== CHD category distribution ===\n")
places_wide |>
  count(chd_cat) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nCHD 8.5%+ parishes:\n")
places_wide |>
  dplyr::filter(CHD >= 8.5) |>
  select(parish, CHD) |>
  arrange(desc(CHD)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# Rebuild chb_map_df with all new categories
# -----------------------------------------------------------------------------
chb_map_df <- la_parishes |>
  st_transform(4326) |>
  left_join(
    places_wide |>
      select(parish_geoid, parish,
             BPHIGH, CHD, DIABETES, OBESITY,
             chb_composite, chb_cat_pctile, bphigh_cat,
             diabetes_cat, obesity_cat, chd_cat),
    by = "parish_geoid"
  )

cat("\n=== Spatial join check ===\n")
cat("Matched:", sum(!is.na(chb_map_df$diabetes_cat)), "of 64\n")

# -----------------------------------------------------------------------------
# Shared map components
# -----------------------------------------------------------------------------
shared_colors <- c(
  "first"  = "#f7f7f7",
  "second" = "#fddbc7",
  "third"  = "#d6604d",
  "fourth" = "#b2182b"
)

shared_coord <- coord_sf(
  datum = NA,
  xlim  = c(la_bbox_chb["xmin"] - 0.3, la_bbox_chb["xmax"] + 0.2),
  ylim  = c(la_bbox_chb["ymin"] - 0.2, la_bbox_chb["ymax"] + 0.3),
  crs   = 4326
)

shared_theme <- theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 9.5, color = "grey20",
                                     margin = margin(b = 10), lineheight = 1.3),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10), lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )


# -----------------------------------------------------------------------------
# Map: Diabetes
# -----------------------------------------------------------------------------
diabetes_colors <- c(
  "< 12% (just above national avg)" = "#f7f7f7",
  "12\u201314.9% (elevated)"            = "#fddbc7",
  "15\u201317.9% (high)"                = "#d6604d",
  "18%+ (very high)"                = "#b2182b"
)

p_diabetes_v2 <- make_disease_map(
  data         = chb_map_df,
  fill_var     = "diabetes_cat",
  fill_colors  = diabetes_colors,
  legend_title = "Diabetes\nprevalence\n(age-adjusted)",
  map_title    = "Diagnosed Diabetes Prevalence Among Adults in Louisiana",
  map_subtitle = paste0(
    "Age-adjusted prevalence of diagnosed diabetes among adults, CDC PLACES 2025. ",
    "Diabetes is a leading risk factor for gestational diabetes and preeclampsia.\n",
    "Dark borders indicate crisis or high-concern maternity access parishes. ",
    "National average: ", nat_diabetes, "% (CDC PLACES 2025)."
  ),
  map_caption  = paste0(
    "Source: CDC PLACES 2025, BRFSS-based self-reported diagnosis, 2023 data vintage. ",
    "Excludes gestational diabetes. Age-adjusted to 2000 US standard population.\n",
    "Louisiana state mean: ", round(mean(places_wide$DIABETES), 1),
    "% vs national average ", nat_diabetes, "%. ",
    "All 64 Louisiana parishes exceed the national average.\n",
    "Note: Self-reported diagnosis undercounts true prevalence in low-access parishes.\n",
    "Parish access classification: LDH February 2026 hospitals, NPPES February 2026 ",
    "providers, ACS 2024 uninsured rates. \u00a9 OpenStreetMap contributors."
  )
)

p_diabetes_v2

ggsave("chb_diabetes_map.pdf",
       p_diabetes_v2, width = 13, height = 9, device = cairo_pdf)
ggsave("chb_diabetes_map.png",
       p_diabetes_v2, width = 13, height = 9, dpi = 300, bg = "white")
cat("Saved: chb_diabetes_map.pdf + .png\n")

# -----------------------------------------------------------------------------
# Map: Obesity
# -----------------------------------------------------------------------------
obesity_colors <- c(
  "< 38% (just above national avg)" = "#f7f7f7",
  "38\u201341.9% (elevated)"            = "#fddbc7",
  "42\u201345.9% (high)"                = "#d6604d",
  "46%+ (very high)"                = "#b2182b"
)

p_obesity_v2 <- make_disease_map(
  data         = chb_map_df,
  fill_var     = "obesity_cat",
  fill_colors  = obesity_colors,
  legend_title = "Obesity\nprevalence\n(age-adjusted)",
  map_title    = "Obesity Prevalence Among Adults in Louisiana",
  map_subtitle = paste0(
    "Age-adjusted prevalence of obesity (BMI \u226530) among adults, CDC PLACES 2025. ",
    "Obesity increases risk of gestational diabetes, hypertensive disorders, ",
    "and cesarean delivery.\n",
    "Dark borders indicate crisis or high-concern maternity access parishes. ",
    "National average: ", nat_obesity, "% (CDC PLACES 2025)."
  ),
  map_caption  = paste0(
    "Source: CDC PLACES 2025, computed from self-reported height and weight (BMI \u226530), ",
    "2023 data vintage.\n",
    "Note: Self-reported height/weight data underestimates true obesity prevalence.\n",
    "Louisiana state mean: ", round(mean(places_wide$OBESITY), 1),
    "% vs national average ", nat_obesity, "%. ",
    "All 64 Louisiana parishes exceed the national average.\n",
    "Parish access classification: LDH February 2026 hospitals, NPPES February 2026 ",
    "providers, ACS 2024 uninsured rates. \u00a9 OpenStreetMap contributors."
  )
)

p_obesity_v2

ggsave("chb_obesity_map.pdf",
       p_obesity_v2, width = 13, height = 9, device = cairo_pdf)
ggsave("chb_obesity_map.png",
       p_obesity_v2, width = 13, height = 9, dpi = 300, bg = "white")
cat("Saved: chb_obesity_map.pdf + .png\n")

# -----------------------------------------------------------------------------
# Map: CHD
# -----------------------------------------------------------------------------
chd_colors <- c(
  "< 6.5% (just above national avg)" = "#f7f7f7",
  "6.5\u20137.4% (elevated)"             = "#fddbc7",
  "7.5\u20138.4% (high)"                 = "#d6604d",
  "8.5%+ (very high)"                = "#b2182b"
)

p_chd_v2 <- make_disease_map(
  data         = chb_map_df,
  fill_var     = "chd_cat",
  fill_colors  = chd_colors,
  legend_title = "CHD\nprevalence\n(age-adjusted)",
  map_title    = "Coronary Heart Disease Prevalence Among Adults in Louisiana",
  map_subtitle = paste0(
    "Age-adjusted prevalence of coronary heart disease (angina or CHD) among adults, ",
    "CDC PLACES 2025.\n",
    "Dark borders indicate crisis or high-concern maternity access parishes. ",
    "National average: ", nat_chd, "% (CDC PLACES 2025)."
  ),
  map_caption  = paste0(
    "Source: CDC PLACES 2025, BRFSS-based self-reported diagnosis, 2023 data vintage.\n",
    "Age-adjusted to 2000 US standard population. ",
    "Louisiana state mean: ", round(mean(places_wide$CHD), 1),
    "% vs national average ", nat_chd, "%. ",
    "All 64 Louisiana parishes exceed the national average.\n",
    "Note: Self-reported diagnosis undercounts true prevalence in low-access parishes.\n",
    "Parish access classification: LDH February 2026 hospitals, NPPES February 2026 ",
    "providers, ACS 2024 uninsured rates. \u00a9 OpenStreetMap contributors."
  )
)

p_chd_v2

ggsave("chb_chd_map.pdf",
       p_chd_v2, width = 13, height = 9, device = cairo_pdf)
ggsave("chb_chd_map.png",
       p_chd_v2, width = 13, height = 9, dpi = 300, bg = "white")
cat("Saved: chb_chd_map.pdf + .png\n")

# =============================================================================
# Updated four-panel grid — all four diseases, consistent methodology
# =============================================================================
library(patchwork)

# Strip subtitles and captions from individual panels for grid use
strip_for_grid <- function(p, new_title) {
  p + labs(title = new_title, subtitle = NULL, caption = NULL)
}

p_chb_grid_v2 <- (
  strip_for_grid(p_chb_optC,      "Hypertension") +
    strip_for_grid(p_diabetes_v2,   "Diagnosed Diabetes")
) / (
  strip_for_grid(p_obesity_v2,    "Obesity") +
    strip_for_grid(p_chd_v2,        "Coronary Heart Disease")
) +
  plot_annotation(
    title    = "Chronic Health Burden by Parish: Louisiana",
    subtitle = paste0(
      "Age-adjusted prevalence among all adults 18+. ",
      "All 64 Louisiana parishes exceed national averages on all 4 indicators.\n",
      "Dark parish borders: crisis or high-concern maternity access parishes. ",
      "Source: CDC PLACES 2025."
    ),
    caption  = paste0(
      "BRFSS-based small area estimates, 2023 data vintage. ",
      "Age-adjusted to 2000 US standard population. ",
      "Estimates reflect all adults 18+ (not specific to women of childbearing age). ",
      "Self-reported measures underestimate true prevalence in low-access parishes.\n",
      "National averages: Hypertension ", nat_bphigh, "%, Diabetes ", nat_diabetes,
      "%, Obesity ", nat_obesity, "%, CHD ", nat_chd, "%. ",
      "Maternity access triage: parish access classification using LDH February 2026 hospital list, 
      NPPES February 2026 independent provider counts, and ACS 2024 uninsured rates. ",
      "\u00a9 OpenStreetMap contributors."
    ),
    theme = theme(
      plot.title      = element_text(size = 16, face = "bold",
                                     margin = margin(b = 4)),
      plot.subtitle   = element_text(size = 10, color = "grey20",
                                     lineheight = 1.3, margin = margin(b = 8)),
      plot.caption    = element_text(size = 8, color = "grey35",
                                     lineheight = 1.3, margin = margin(t = 8)),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin     = margin(12, 12, 12, 12)
    )
  )

ggsave("chb_four_panel_v2.pdf",
       p_chb_grid_v2, width = 16, height = 12, device = cairo_pdf)
ggsave("chb_four_panel_v2.png",
       p_chb_grid_v2, width = 16, height = 12, dpi = 300, bg = "white")
cat("Saved: chb_four_panel_v2.pdf + .png\n")


# =============================================================================
# 2. Preterm Birth by Parish — KIDS COUNT / LDH
# =============================================================================

preterm_raw <- read_csv(
  "preterm_births_la.csv",
  show_col_types = FALSE
)

cat("=== Structure ===\n")
cat("Rows:", nrow(preterm_raw), "\n")
cat("Columns:", ncol(preterm_raw), "\n")

cat("\nColumn names:\n")
print(names(preterm_raw))

cat("\nFirst 10 rows:\n")
head(preterm_raw, 10) |> as.data.frame() |> print(row.names = FALSE)

cat("\nUnique LocationType values:\n")
preterm_raw |> distinct(LocationType) |> print(row.names = FALSE)

cat("\nUnique DataFormat values:\n")
preterm_raw |> distinct(DataFormat) |> print(row.names = FALSE)

cat("\nUnique TimeFrame values:\n")
preterm_raw |> distinct(TimeFrame) |> arrange(TimeFrame) |> print(row.names = FALSE)

cat("\nUnique Race values:\n")
if ("Race" %in% names(preterm_raw)) {
  preterm_raw |> distinct(Race) |> print(row.names = FALSE)
} else {
  cat("No Race column present\n")
}

cat("\nUnique Indicator/Measure values:\n")
for (col in c("Indicator", "Measure", "Short_Question_Text")) {
  if (col %in% names(preterm_raw)) {
    cat(col, ":\n")
    preterm_raw |> distinct(.data[[col]]) |> print(row.names = FALSE)
  }
}

# =============================================================================
# Process preterm birth data — parish level, 2018-2023 average
# =============================================================================

cat("=== Full year range ===\n")
preterm_raw |> 
  distinct(TimeFrame) |> 
  arrange(TimeFrame) |> 
  pull(TimeFrame) |> 
  print()

# Filter to county level, 2018-2023, percent format
preterm_parish <- preterm_raw |>
  dplyr::filter(
    LocationType == "County",
    TimeFrame    >= 2018,
    TimeFrame    <= 2023,
    DataFormat   == "Percent"
  ) |>
  mutate(
    parish_name = str_to_upper(str_squish(Location)),
    preterm_pct = as.numeric(Data) * 100  # convert from proportion to percent
  ) |>
  group_by(parish_name) |>
  summarise(
    preterm_pct_avg  = round(mean(preterm_pct, na.rm = TRUE), 1),
    preterm_pct_min  = round(min(preterm_pct,  na.rm = TRUE), 1),
    preterm_pct_max  = round(max(preterm_pct,  na.rm = TRUE), 1),
    n_years          = n(),
    .groups          = "drop"
  ) |>
  arrange(desc(preterm_pct_avg))

cat("\n=== Preterm birth processing check ===\n")
cat("Parishes:", nrow(preterm_parish), "\n")
cat("Expected: 64\n")
cat("Years included: 2018-2023\n")
cat("Metric: mean of annual preterm birth rates (% of births < 37 weeks)\n\n")

cat("Years per parish (should all be 6):\n")
preterm_parish |> count(n_years) |> print(row.names = FALSE)

cat("\nNA preterm_pct_avg:", sum(is.na(preterm_parish$preterm_pct_avg)), "\n\n")

cat("Top 10 highest preterm rates:\n")
preterm_parish |>
  head(10) |>
  select(parish_name, preterm_pct_avg, preterm_pct_min, 
         preterm_pct_max, n_years) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nBottom 10 lowest preterm rates:\n")
preterm_parish |>
  arrange(preterm_pct_avg) |>
  head(10) |>
  select(parish_name, preterm_pct_avg, preterm_pct_min,
         preterm_pct_max, n_years) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nState average preterm rate:\n")
cat(round(mean(preterm_parish$preterm_pct_avg, na.rm=TRUE), 1), "%\n")
cat("National benchmark: ~10.5% (March of Dimes 2023)\n")

# -----------------------------------------------------------------------------
# Parish name standardization
# -----------------------------------------------------------------------------
cat("\n=== Parish name check ===\n")
preterm_parish |>
  dplyr::filter(!parish_name %in% 
                  (la_parishes |> st_drop_geometry() |> pull(parish))) |>
  select(parish_name, preterm_pct_avg) |>
  as.data.frame() |>
  print(row.names = FALSE)

# Fix any mismatches
preterm_parish <- preterm_parish |>
  mutate(
    parish = case_when(
      parish_name == "LA SALLE"              ~ "LASALLE",
      parish_name == "ST. BERNARD PARISH"    ~ "ST. BERNARD",
      TRUE                                   ~ parish_name
    )
  )

cat("\nAfter fix — unmatched parishes:\n")
preterm_parish |>
  dplyr::filter(!parish %in% 
                  (la_parishes |> st_drop_geometry() |> pull(parish))) |>
  select(parish, preterm_pct_avg) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# Join to spatial data
# -----------------------------------------------------------------------------
preterm_map_df <- la_parishes |>
  st_transform(4326) |>
  left_join(
    preterm_parish |>
      select(parish, preterm_pct_avg, preterm_pct_min, preterm_pct_max, n_years),
    by = "parish"
  ) |>
  mutate(
    preterm_cat = case_when(
      preterm_pct_avg <  10.5 ~ "At or below national benchmark (< 10.5%)",
      preterm_pct_avg <  12.0 ~ "Near SHIP target (10.5–11.9%)",
      preterm_pct_avg <  15.0 ~ "Above SHIP target (12.0–14.9%)",
      preterm_pct_avg >= 15.0 ~ "High burden (15%+)",
      TRUE                    ~ NA_character_
    ),
    preterm_cat = fct_relevel(
      preterm_cat,
      "At or below national benchmark (< 10.5%)",
      "Near SHIP target (10.5–11.9%)",
      "Above SHIP target (12.0–14.9%)",
      "High burden (15%+)"
    )
  )

cat("=== Preterm birth category distribution ===\n")
preterm_map_df |>
  st_drop_geometry() |>
  count(preterm_cat, .drop = FALSE) |>
  mutate(pct = round(n / sum(n) * 100, 1)) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nParishes at or below national benchmark:\n")
preterm_map_df |>
  st_drop_geometry() |>
  dplyr::filter(preterm_cat == "At or below national benchmark (< 10.5%)") |>
  select(parish, preterm_pct_avg) |>
  as.data.frame() |>
  print(row.names = FALSE)

cat("\nHigh burden parishes (15%+):\n")
preterm_map_df |>
  st_drop_geometry() |>
  dplyr::filter(preterm_cat == "High burden (15%+)") |>
  select(parish, preterm_pct_avg) |>
  arrange(desc(preterm_pct_avg)) |>
  as.data.frame() |>
  print(row.names = FALSE)

# =============================================================================
# Build preterm birth map
# =============================================================================

la_bbox_pt    <- st_bbox(preterm_map_df)
la_outline_pt <- st_union(preterm_map_df)

preterm_colors_v2 <- c(
  "At or below national benchmark (< 10.5%)" = "#2166ac",  # blue — meets benchmark
  "Near SHIP target (10.5\u201311.9%)"           = "#92c5de",  # light blue — near goal
  "Above SHIP target (12.0\u201314.9%)"          = "#f4a582",  # orange — needs work
  "High burden (15%+)"                       = "#b2182b"   # dark red — crisis
)

p_preterm_v2 <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data = preterm_map_df, aes(fill = preterm_cat),
    color = "white", linewidth = 0.25, alpha = 0.92
  ) +
  
  geom_sf(
    data = triage_outline_df,
    fill = NA, color = "grey10", linewidth = 0.8
  ) +
  
  geom_sf(
    data = la_outline_pt, fill = NA,
    color = "grey15", linewidth = 0.7
  ) +
  
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8, fontface = "bold",
    label.size = 0, label.padding = unit(0.12, "lines"),
    fill = "white", alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_cex = 0.7, line_col = "grey20", text_col = "grey20"
  ) +
  
  scale_fill_manual(
    values   = preterm_colors_v2,
    na.value = "grey85",
    name     = "Preterm birth\nrate category",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"), ncol = 1
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_pt["xmin"] - 0.3, la_bbox_pt["xmax"] + 0.2),
    ylim  = c(la_bbox_pt["ymin"] - 0.2, la_bbox_pt["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title    = "Preterm Birth Rate in Louisiana by Parish",
    subtitle = paste0(
      "Mean % of births before 37 weeks gestation, 2018\u20132023. ",
      "Categories anchored to national benchmark and Louisiana SHIP 2028 target.\n",
      "Dark borders indicate crisis or high-concern maternity access parishes."
    ),
    caption  = paste0(
      "Source: KIDS COUNT Data Center / Annie E. Casey Foundation, ",
      "Louisiana preterm births 2018\u20132023. Six-year parish means shown.\n",
      "National benchmark: <10.5% (March of Dimes 2023). ",
      "Louisiana SHIP 2024\u20132028 target: <12.0%.\n",
      "Maternity access triage: parish access classification using LDH February 2026 hospital list, 
      NPPES February 2026 independent provider counts, and ACS 2024 uninsured rates. ",
      "\u00a9 OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 9.5, color = "grey20",
                                     margin = margin(b = 10), lineheight = 1.3),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10), lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_preterm_v2

ggsave("preterm_birth_rate_map_v2.pdf",
       p_preterm_v2, width = 13, height = 9, device = cairo_pdf)
ggsave("preterm_birth_rate_map_v2.png",
       p_preterm_v2, width = 13, height = 9, dpi = 300, bg = "white")

cat("Saved: preterm_birth_rate_map_v2.pdf + .png\n")

# =============================================================================
# Key policy finding — preterm rates in crisis vs adequate parishes
# =============================================================================

cat("\n=== Preterm rate by triage group ===\n")
preterm_map_df |>
  st_drop_geometry() |>
  left_join(
    double_burden_births |> select(parish, triage_cat),
    by = "parish"
  ) |>
  mutate(
    triage_group = case_when(
      triage_cat %in% c("Crisis: Desert + 60+ min drive",
                        "High concern: Desert + 30-59 min drive") ~
        "Crisis/High concern",
      triage_cat == "Adequate: Access + < 30 min drive" ~
        "Adequate",
      TRUE ~ "Other"
    )
  ) |>
  dplyr::filter(triage_group %in% c("Crisis/High concern", "Adequate")) |>
  group_by(triage_group) |>
  summarise(
    n_parishes        = n(),
    mean_preterm_pct  = round(mean(preterm_pct_avg, na.rm=TRUE), 1),
    max_preterm_pct   = round(max(preterm_pct_avg,  na.rm=TRUE), 1),
    .groups           = "drop"
  ) |>
  as.data.frame() |>
  print(row.names = FALSE)
  


# =============================================================================
# Per-Region Discussion Question Answer Sheet — REBUILT
# Computes actual region/system crosswalk from current birthing hospital list
# =============================================================================

library(dplyr)
library(stringr)
library(readr)
library(tibble)

# -----------------------------------------------------------------------------
# 0. Region lookup
# -----------------------------------------------------------------------------

region_lookup <- tibble::tribble(
  ~parish,                 ~region,
  "JEFFERSON",                   1, "ORLEANS",                     1,
  "PLAQUEMINES",                 1, "ST. BERNARD",                 1,
  "ASCENSION",                   2, "EAST BATON ROUGE",            2,
  "EAST FELICIANA",              2, "IBERVILLE",                   2,
  "POINTE COUPEE",               2, "WEST BATON ROUGE",            2,
  "WEST FELICIANA",              2,
  "ASSUMPTION",                  3, "LAFOURCHE",                   3,
  "ST. CHARLES",                 3, "ST. JAMES",                   3,
  "ST. JOHN THE BAPTIST",        3, "TERREBONNE",                  3,
  "ST. MARY",                    3,
  "ACADIA",                      4, "EVANGELINE",                  4,
  "IBERIA",                      4, "LAFAYETTE",                   4,
  "ST. LANDRY",                  4, "ST. MARTIN",                  4,
  "VERMILION",                   4,
  "ALLEN",                       5, "BEAUREGARD",                  5,
  "CALCASIEU",                   5, "CAMERON",                     5,
  "JEFFERSON DAVIS",             5,
  "AVOYELLES",                   6, "CATAHOULA",                   6,
  "CONCORDIA",                   6, "GRANT",                       6,
  "LASALLE",                     6, "RAPIDES",                     6,
  "VERNON",                      6, "WINN",                        6,
  "BIENVILLE",                   7, "BOSSIER",                     7,
  "CADDO",                       7, "CLAIBORNE",                   7,
  "DE SOTO",                     7, "NATCHITOCHES",                7,
  "RED RIVER",                   7, "SABINE",                      7,
  "WEBSTER",                     7,
  "CALDWELL",                    8, "EAST CARROLL",                8,
  "FRANKLIN",                    8, "JACKSON",                     8,
  "LINCOLN",                     8, "MADISON",                     8,
  "MOREHOUSE",                   8, "OUACHITA",                    8,
  "RICHLAND",                    8, "TENSAS",                      8,
  "UNION",                       8, "WEST CARROLL",                8,
  "LIVINGSTON",                  9, "ST. HELENA",                  9,
  "ST. TAMMANY",                 9, "TANGIPAHOA",                  9,
  "WASHINGTON",                  9
)

region_names_lookup <- tibble(
  region = 1:9,
  region_name = c(
    "New Orleans", "Baton Rouge", "Houma/Thibodaux",
    "Lafayette", "Lake Charles", "Alexandria",
    "Shreveport", "Monroe", "Hammond/Slidell"
  )
)

# -----------------------------------------------------------------------------
# 1. Region-level parish summary from current analysis
# -----------------------------------------------------------------------------
# Notes:
# - Keep `total` and `providers_per_10k_births` under their original names
# - Use parish_summary for avg_minutes + total_f1544
# - Use weighted regional mean for drive time
# -----------------------------------------------------------------------------

region_summary <- mod_proper |>
  mutate(parish = str_to_upper(str_squish(parish))) |>
  select(parish, parish_geoid, mod_proper_cat,
         hosp_count, pct_uninsured, no_providers) |>
  left_join(region_lookup, by = "parish") |>       # ← THIS WAS MISSING
  left_join(
    parish_summary |>
      mutate(parish = str_to_upper(str_squish(parish))) |>
      select(parish, avg_minutes, total_f1544, n_tracts, n_tracts_na) |>
      distinct(parish, .keep_all = TRUE),
    by = "parish"
  ) |>
  left_join(
    double_burden_births |>
      mutate(parish = str_to_upper(str_squish(parish))) |>
      select(parish, triage_cat) |>
      distinct(parish, .keep_all = TRUE),
    by = "parish"
  ) |>
  left_join(
    clinician_ratio_clean |>
      mutate(parish = str_to_upper(str_squish(parish))) |>
      select(parish, total, providers_per_10k_births) |>
      distinct(parish, .keep_all = TRUE),
    by = "parish"
  )

cat("region_summary rows:", nrow(region_summary), "\n")
cat("Unique parishes:", n_distinct(region_summary$parish), "\n")
cat("NA region:", sum(is.na(region_summary$region)), "\n\n")

stopifnot(nrow(region_summary) == 64)
stopifnot(n_distinct(region_summary$parish) == 64)

cat("Parishes with no region assigned:\n")
region_summary |>
  filter(is.na(region)) |>
  select(parish) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 2. Region-level counts using OUR classification + MOD comparison
# -----------------------------------------------------------------------------

region_counts <- region_summary |>
  group_by(region) |>
  summarise(
    n_parishes    = n(),
    n_desert      = sum(mod_proper_cat == "Maternity Care Desert",    na.rm = TRUE),
    n_full        = sum(mod_proper_cat == "Access to Maternity Care", na.rm = TRUE),
    n_moderate    = sum(mod_proper_cat == "Moderate Access to Care",  na.rm = TRUE),
    n_low         = sum(mod_proper_cat == "Low Access to Care",       na.rm = TRUE),
    n_hospitals   = sum(hosp_count,                                   na.rm = TRUE),
    total_ob_providers = sum(total,                                   na.rm = TRUE),
    avg_drive_min = round(
      weighted.mean(avg_minutes, total_f1544, na.rm = TRUE), 1
    ),
    .groups = "drop"
  )

region_counts_mod <- mod_proper |>
  mutate(parish = str_to_upper(str_squish(parish))) |>
  left_join(
    mod |> mutate(
      parish = str_to_upper(str_squish(parish_name))
    ) |> select(parish, access_cat),
    by = "parish"
  ) |>
  left_join(region_lookup, by = "parish") |>
  group_by(region) |>
  summarise(
    n_desert_mod   = sum(access_cat == "Maternity Care Desert",    na.rm = TRUE),
    n_full_mod     = sum(access_cat == "Access to Maternity Care", na.rm = TRUE),
    n_moderate_mod = sum(access_cat == "Moderate Access to Care",  na.rm = TRUE),
    n_low_mod      = sum(access_cat == "Low Access to Care",       na.rm = TRUE),
    .groups = "drop"
  )

region_counts_full <- region_counts |>
  left_join(region_counts_mod, by = "region")

cat("=== Region-level summary (our classification vs MOD) ===\n")
region_counts_full |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 3. VERIFIED hospital-to-system crosswalk workflow
# -----------------------------------------------------------------------------

clean_hospital_name <- function(x) {
  x |>
    str_to_upper() |>
    str_replace_all("\\*+", "") |>
    str_replace_all("[‐-–—]", "-") |>
    str_replace_all("_OFFSITE_", " / ") |>
    str_replace_all("\\s+", " ") |>
    str_squish()
}

hospital_system_base <- hosp_geo_clean |>
  transmute(
    hospital_name_raw   = name,
    hospital_name_clean = clean_hospital_name(name),
    parish              = str_to_upper(str_squish(parish))
  ) |>
  distinct() |>
  left_join(region_lookup, by = "parish") |>
  arrange(region, parish, hospital_name_clean)

# One-time review file
if (!file.exists("hospital_system_crosswalk_review.csv")) {
  hospital_system_base |>
    mutate(
      system_verified     = NA_character_,
      verification_source = NA_character_,
      note                = NA_character_
    ) |>
    write_csv("hospital_system_crosswalk_review.csv")
  
  stop(
    "Saved: hospital_system_crosswalk_review.csv\n",
    "Fill in system_verified + verification_source, then rerun."
  )
}

hospital_system_review <- read_csv(
  "hospital_system_crosswalk_review.csv",
  show_col_types = FALSE
) |>
  mutate(
    hospital_name_clean = clean_hospital_name(hospital_name_clean),
    parish              = str_to_upper(str_squish(parish)),
    system_verified     = str_squish(system_verified),
    verification_source = str_squish(verification_source),
    note                = str_squish(note)
  ) |>
  select(
    hospital_name_clean, parish,
    system_verified, verification_source, note
  )

hospital_system_verified <- hospital_system_base |>
  left_join(
    hospital_system_review,
    by = c("hospital_name_clean", "parish")
  )

cat("Hospitals in current base:", nrow(hospital_system_base), "\n")
cat("Hospitals in verified crosswalk:", nrow(hospital_system_verified), "\n")
cat("Missing verified system labels:",
    sum(is.na(hospital_system_verified$system_verified) |
          hospital_system_verified$system_verified == ""), "\n")

stopifnot(nrow(hospital_system_verified) == nrow(hospital_system_base))

cat("Hospitals in verified crosswalk:", nrow(hospital_system_verified), "\n")
cat("Missing verified system labels:",
    sum(is.na(hospital_system_verified$system_verified) |
          hospital_system_verified$system_verified == ""), "\n")

unverified_hospitals <- hospital_system_verified |>
  filter(is.na(system_verified) | system_verified == "")

if (nrow(unverified_hospitals) > 0) {
  cat("\nUnverified hospitals still needing review:\n")
  print(unverified_hospitals, n = Inf)
}

region_system_detail <- hospital_system_verified |>
  filter(!is.na(region), !is.na(system_verified), system_verified != "") |>
  group_by(region, system_verified) |>
  summarise(
    n_hospitals = n(),
    n_parishes  = n_distinct(parish),
    parishes    = paste(sort(unique(parish)), collapse = ", "),
    hospitals   = paste(sort(unique(stringr::str_to_title(hospital_name_clean))), collapse = "; "),
    sources     = paste(sort(unique(verification_source)), collapse = "; "),
    .groups = "drop"
  ) |>
  arrange(region, desc(n_parishes), desc(n_hospitals), system_verified)

write_csv(region_system_detail, "dee_region_health_systems_verified.csv")
cat("Saved: dee_region_health_systems_verified.csv\n")

# -----------------------------------------------------------------------------
# 4. Print full answer sheet
# -----------------------------------------------------------------------------

cat("\n")
cat("=============================================================================\n")
cat("DEE'S DISCUSSION QUESTION ANSWER SHEET — 9 OPH REGIONS\n")
cat("Sources: Our updated analysis (Feb 2026 data) vs MOD PeriStats 2024\n")
cat("=============================================================================\n\n")

for (r in 1:9) {
  rname <- region_names_lookup$region_name[r]
  rcounts <- region_counts_full |>
    filter(region == r)
  
  rparishes <- region_summary |>
    filter(region == r) |>
    arrange(mod_proper_cat, parish)
  
  rsystems <- region_system_detail |>
    filter(region == r)
  
  cat("─────────────────────────────────────────────────────────────────────────\n")
  cat("REGION", r, "—", rname, "\n")
  cat("─────────────────────────────────────────────────────────────────────────\n")
  
  cat("Parishes:", paste(sort(rparishes$parish), collapse = ", "), "\n\n")
  
  cat("Q1: Which parishes share major health systems?\n")
  
  shared_systems <- rsystems |>
    filter(n_parishes >= 2)
  
  anchor_systems <- rsystems |>
    filter(n_parishes == 1)
  
  if (nrow(rsystems) == 0) {
    cat("    No verified birthing hospital systems identified in current facility list.\n\n")
  } else {
    if (nrow(shared_systems) > 0) {
      cat("    Shared systems across parishes:\n")
      shared_systems |>
        mutate(
          line = paste0("    • ", system_verified, ": shared across ", parishes)
        ) |>
        pull(line) |>
        cat(sep = "\n")
      cat("\n")
    }
    
    if (nrow(anchor_systems) > 0) {
      cat("    Systems/hospital anchors present in only one parish:\n")
      anchor_systems |>
        mutate(
          line = paste0("    • ", system_verified, ": ", parishes)
        ) |>
        pull(line) |>
        cat(sep = "\n")
      cat("\n")
    }
    
    cat("\n")
  }
  
  cat("Q2: How many maternity care deserts? (Our analysis)\n")
  cat("    ", rcounts$n_desert, "of", rcounts$n_parishes, "parishes\n")
  cat("    (MOD 2024:", rcounts$n_desert_mod, ")\n\n")
  
  cat("Q3: How many full access parishes? (Our analysis)\n")
  cat("    ", rcounts$n_full, "of", rcounts$n_parishes, "parishes\n")
  cat("    (MOD 2024:", rcounts$n_full_mod, ")\n\n")
  
  cat("Q4: How many low access parishes? (Our analysis)\n")
  cat("    ", rcounts$n_low, "of", rcounts$n_parishes, "parishes\n")
  cat("    (MOD 2024:", rcounts$n_low_mod, ")\n\n")
  
  cat("Additional data for discussion:\n")
  cat("    Hospitals in region:          ", rcounts$n_hospitals, "\n")
  cat("    NPPES obstetric clinicians:   ", rcounts$total_ob_providers, "\n")
  cat("    Weighted avg drive time:      ", rcounts$avg_drive_min, "min\n\n")
  
  cat("Parish detail:\n")
  rparishes |>
    select(parish, mod_proper_cat, hosp_count, total,
           providers_per_10k_births, avg_minutes, triage_cat) |>
    rename(
      access        = mod_proper_cat,
      hospitals     = hosp_count,
      ob_providers  = total,
      ratio_10k     = providers_per_10k_births,
      avg_min       = avg_minutes,
      triage        = triage_cat
    ) |>
    as.data.frame() |>
    print(row.names = FALSE)
  
  cat("\n")
}

# -----------------------------------------------------------------------------
# 5. Save flat file for Dee
# -----------------------------------------------------------------------------

write_csv(
  region_summary |>
    left_join(region_names_lookup, by = "region") |>
    select(
      region, region_name, parish, mod_proper_cat,
      hosp_count, total, providers_per_10k_births,
      avg_minutes, triage_cat
    ) |>
    arrange(region, parish),
  "dee_region_answer_sheet.csv"
)

cat("Saved: dee_region_answer_sheet.csv\n")

cat("\nNOTE FOR DEE'S DOCUMENT:\n")
cat("Concordia (R6) and LaSalle (R6) are classified as Crisis by the triage\n")
cat("framework — both MOD deserts with 91 and 70 min drives respectively.\n")
cat("Catahoula and Madison are classified as Crisis via the zero-provider\n")
cat("override despite MOD's outdated full-access designation.\n")
cat("Iberville (R2) is Moderate concern at 53 min — not functionally a desert.\n")


# ==== Policy Brief Additions ====

policy_table <- combined_access |>
  left_join(
    mod_proper |> select(parish, hosp_count, pct_uninsured),
    by = "parish"
  ) |>
  transmute(
    parish,
    hosp_count,
    provider_count = total,
    providers_per_10k_births,
    pct_uninsured,
    avg_minutes,
    triage_cat
  ) |>
  arrange(triage_cat, desc(avg_minutes))

write_csv(policy_table, "policy_table.csv")


double_burden_births |>
  group_by(triage_cat) |>
  summarise(
    n_parishes   = n(),
    total_births = sum(total_births, na.rm = TRUE),
    pct_births   = round(sum(total_births, na.rm = TRUE) /
                           sum(double_burden_births$total_births, na.rm = TRUE) * 100, 1),
    .groups = "drop"
  ) |>
  arrange(triage_cat)

read_csv("mod_proper_classification_by_parish.csv") |>
  filter(mod_proper_cat == "Maternity Care Desert") |>
  left_join(
    mod |> mutate(parish = str_to_upper(str_squish(parish_name))) |>
      select(parish, mod_cat = access_cat),
    by = "parish"
  ) |>
  filter(mod_cat != "Maternity Care Desert") |>
  select(parish, mod_cat, mod_proper_cat)




# ==== Rquested Additions ====

# Parishes that have hospitals in our LDH 2026 list
ldh_parishes <- hosp_geo_clean |>
  distinct(parish) |>
  mutate(has_hosp_2026 = TRUE)

# Parishes that MOD classified as having at least one hospital
# (i.e., NOT a desert AND not zero-hospital in their data)
mod_with_hosp <- mod |>
  filter(access_cat != "Maternity Care Desert") |>
  mutate(
    parish_fips5 = case_when(
      nchar(parish_fips) == 5 ~ parish_fips,
      nchar(parish_fips) == 3 ~ paste0("22", str_pad(parish_fips, 3, pad = "0")),
      TRUE ~ parish_fips
    )
  ) |>
  left_join(
    la_parishes |> st_drop_geometry() |> select(parish, parish_geoid),
    by = c("parish_fips5" = "parish_geoid")
  ) |>
  filter(!is.na(parish)) |>
  distinct(parish) |>
  mutate(mod_nondesert = TRUE)

# Parishes MOD called non-desert that we now have zero hospitals in
cat("=== Parishes MOD classified as non-desert ===\n")
cat("where our LDH 2026 data shows zero hospitals:\n\n")

mod_with_hosp |>
  left_join(ldh_parishes, by = "parish") |>
  filter(is.na(has_hosp_2026)) |>
  left_join(
    mod_proper |> select(parish, hosp_count, mod_proper_cat),
    by = "parish"
  ) |>
  left_join(
    double_burden_births |> select(parish, triage_cat, avg_minutes),
    by = "parish"
  ) |>
  arrange(desc(avg_minutes)) |>
  as.data.frame() |>
  print(row.names = FALSE)



# Verify Category 1 — were these in MOD's hospital count?
mod |>
  filter(parish_name %in% c("CATAHOULA", "MADISON", 
                            "POINTE COUPEE", "WEST FELICIANA", 
                            "GRANT")) |>
  select(parish_name, access_cat)


mod |>
  filter(parish_name == "ST. JOHN THE BAPTIST") |>
  select(parish_name, access_cat)

# =============================================================================
# FQHC Access Gap Map — Policy version
# Binary: crisis/high concern vs everything else
# =============================================================================

triage_map_fqhc <- triage_map_births |>
  mutate(
    parish_clean = coalesce(
      if ("parish.y" %in% names(triage_map_births)) parish.y else NULL,
      if ("parish.x" %in% names(triage_map_births)) parish.x else NULL,
      NAME
    ),
    access_group = case_when(
      triage_cat == "Crisis: Desert + 60+ min drive"         ~ "Crisis",
      triage_cat == "High concern: Desert + 30-59 min drive" ~ "High concern",
      triage_cat == "Desert but proximate (< 30 min)"        ~ "Desert (proximate)",
      triage_cat == "Moderate concern: Access + 30-59 min drive" ~ "Moderate concern",
      TRUE                                                    ~ "Adequate"
    ),
    access_group = fct_relevel(access_group,
                               "Crisis", "High concern", "Desert (proximate)",
                               "Moderate concern", "Adequate"
    )
  ) |>
  st_transform(4326)

access_group_colors <- c(
  "Crisis"             = "#67000d",
  "High concern"       = "#d73027",
  "Desert (proximate)" = "#f46d43",
  "Moderate concern"   = "#fee090",
  "Adequate"           = "#f7f7f7"
)

la_outline_fqhc <- st_union(triage_map_fqhc)
la_bbox_fqhc    <- st_bbox(triage_map_fqhc)

p_fqhc_policy <- ggplot() +
  
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  
  geom_sf(
    data      = triage_map_fqhc,
    aes(fill  = access_group),
    color     = "white",
    linewidth = 0.25,
    alpha     = 0.92
  ) +
  
  geom_sf(
    data = la_outline_fqhc, fill = NA,
    color = "grey15", linewidth = 0.7
  ) +
  
  # FQHC dots — bright color against the red/grey background
  geom_sf(
    data  = fqhc_pts |> st_transform(4326),
    aes(shape = "FQHC site"),
    fill  = "#1a9850",   # green — visible against both red and grey
    color = "white",
    stroke = 0.7,
    size   = 2.2,
    alpha  = 0.95
  ) +
  
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3, color = "grey15"
  ) +
  
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8, fontface = "bold",
    label.size = 0, label.padding = unit(0.12, "lines"),
    fill = "white", alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(0.9, "cm"), width = unit(0.9, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"), line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_cex = 0.7, line_col = "grey20", text_col = "grey20"
  ) +
  
  scale_fill_manual(
    values   = access_group_colors,
    na.value = "grey85",
    name     = "Maternity access\ntriage category",
    drop     = FALSE,
    guide    = guide_legend(
      override.aes = list(alpha = 1, color = "white"), ncol = 1
    )
  ) +
  
  scale_shape_manual(
    values = c("FQHC site" = 21),
    name   = "Infrastructure",
    guide  = guide_legend(
      override.aes = list(
        fill   = "#1a9850",
        color  = "white",
        stroke = 0.7,
        size   = 3.5,
        alpha  = 1
      )
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_fqhc["xmin"] - 0.3, la_bbox_fqhc["xmax"] + 0.2),
    ylim  = c(la_bbox_fqhc["ymin"] - 0.2, la_bbox_fqhc["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title    = "FQHC Sites and Maternity Care Access in Louisiana",
    subtitle = paste0(
      "Green dots show Federally Qualified Health Center sites (HRSA). ",
      "Shading reflects maternity care access triage classification.\n",
      "Crisis and high-concern parishes have the fewest FQHCs ",
      "relative to need."
    ),
    caption  = paste0(
      "FQHC sites: HRSA Health Center Service Delivery Sites, March 2026. ",
      "Grantee sites only.\n",
      "Maternity access triage: five-category classification combining MOD desert ",
      "designation with OSRM drive time to LDH February 2026\n ",
      "active birthing hospitals, weighted by ACS 2024 births.\n",
      "Provider data: NPPES February 2026.\n",
      "\u00a9 OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position   = "right",
    legend.box        = "vertical",
    legend.title      = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text       = element_text(size = 9),
    legend.spacing.y  = unit(0.25, "cm"),
    legend.key.size   = unit(0.55, "cm"),
    plot.title        = element_text(size = 15, face = "bold",
                                     margin = margin(b = 4)),
    plot.subtitle     = element_text(size = 9.5, color = "grey20",
                                     margin = margin(b = 10), lineheight = 1.3),
    plot.caption      = element_text(size = 7.5, color = "grey35",
                                     margin = margin(t = 10), lineheight = 1.3),
    plot.margin       = margin(12, 12, 12, 12),
    plot.background   = element_rect(fill = "white", color = NA)
  )

p_fqhc_policy

ggsave("fqhc_access_gap_map.pdf",
       p_fqhc_policy, width = 13, height = 9, device = cairo_pdf)
ggsave("fqhc_access_gap_map.png",
       p_fqhc_policy, width = 13, height = 9, dpi = 300, bg = "white")

cat("Saved: fqhc_access_gap_map.pdf + .png\n")

read_csv("fqhc_by_triage_category.csv") |>
  filter(triage_cat %in% c(
    "Crisis: Desert + 60+ min drive",
    "Adequate: Access + < 30 min drive"
  )) |>
  select(triage_cat, n_parishes, fqhc_sites, fqhc_per_parish)


# =============================================================================
# NEW DEVELOPMENT: LCHE TRIAGE FRAMEWORK (PURE CURRENT-DATA VERSION)
# -----------------------------------------------------------------------------
# This is a NEW product and does NOT replace:
#   1) MOD comparison products
#   2) mod_proper updated classification
#   3) existing hybrid policy triage
#
# It creates a separate LCHE triage using ONLY current-data inputs:
#   - LDH Feb 2026 birthing hospitals
#   - NPPES Feb 2026 independent obstetric clinicians
#   - ACS 2024 uninsured rates
#   - OSRM births-weighted drive time
#   - FQHC presence
#   - FP bridge capacity
# =============================================================================

library(sf)
library(dplyr)
library(ggplot2)
library(ggspatial)
library(forcats)
library(readr)
library(stringr)
library(scales)

# -----------------------------------------------------------------------------
# 0. Safety checks
# -----------------------------------------------------------------------------
stopifnot(
  "combined_access missing" = exists("combined_access"),
  "mod_proper missing"      = exists("mod_proper"),
  "la_parishes missing"     = exists("la_parishes"),
  "fqhc_pts missing"        = exists("fqhc_pts"),
  "hosp_geo_clean missing"  = exists("hosp_geo_clean")
)

if (!exists("norm_parish")) {
  norm_parish <- function(x) {
    x |>
      str_to_upper() |>
      str_squish() |>
      str_replace_all("^SAINT\\s+", "ST ") |>
      str_replace_all("^ST\\.?\\s*", "ST ") |>
      str_replace_all("[^A-Z0-9]", "")
  }
}

# -----------------------------------------------------------------------------
# 1. Thresholds
# -----------------------------------------------------------------------------
LCHE_PROVIDER_LOW       <- 60    # same clinician threshold used elsewhere
LCHE_PROVIDER_VERY_LOW  <- 30    # severe workforce shortfall
LCHE_UNINSURED_HIGH     <- 10    # same uninsured cutpoint used in mod_proper
LCHE_DRIVE_MODERATE     <- 30
LCHE_DRIVE_LONG         <- 60

triage_levels <- c(
  "LCHE Crisis: structural desert + 60+ min",
  "LCHE High concern: structural desert + 30-59 min",
  "LCHE High concern: long drive + strained access",
  "LCHE Elevated need: structural desert but proximate",
  "LCHE Elevated need: long drive despite local supply",
  "LCHE Elevated need: compounded strain",
  "LCHE Watch: emerging strain",
  "LCHE Stable"
)

# -----------------------------------------------------------------------------
# 2. Parish-level FQHC count (current sites)
# -----------------------------------------------------------------------------
fqhc_by_parish_lche <- st_join(
  fqhc_pts |> st_transform(4326),
  la_parishes |>
    st_transform(4326) |>
    transmute(
      parish = str_to_upper(str_squish(NAME)),
      parish_key = norm_parish(NAME)
    ),
  join = st_within
) |>
  st_drop_geometry() |>
  count(parish_key, name = "fqhc_sites")

# -----------------------------------------------------------------------------
# 3. Build pure LCHE parish triage table
# -----------------------------------------------------------------------------
lche_triage_table <- combined_access |>
  mutate(parish_key = norm_parish(parish)) |>
  left_join(
    mod_proper |>
      mutate(parish_key = norm_parish(parish)) |>
      select(
        parish_key,
        hosp_count,
        pct_uninsured,
        mod_proper_cat
      ),
    by = "parish_key"
  ) |>
  left_join(
    fqhc_by_parish_lche,
    by = "parish_key"
  ) |>
  mutate(
    fqhc_sites      = coalesce(fqhc_sites, 0L),
    hosp_count      = coalesce(hosp_count, 0L),
    pct_uninsured   = coalesce(pct_uninsured, 0),
    
    # Core dimensions
    no_hospital     = hosp_count == 0,
    zero_ob         = total == 0,
    structural_desert = no_hospital & zero_ob,
    low_supply      = providers_per_10k_births < LCHE_PROVIDER_LOW,
    very_low_supply = providers_per_10k_births < LCHE_PROVIDER_VERY_LOW,
    high_uninsured  = pct_uninsured >= LCHE_UNINSURED_HIGH,
    long_drive      = avg_minutes >= LCHE_DRIVE_LONG,
    moderate_drive  = avg_minutes >= LCHE_DRIVE_MODERATE &
      avg_minutes <  LCHE_DRIVE_LONG,
    
    # Safety-net context
    fqhc_present    = fqhc_sites > 0,
    fp_present      = total_fp > 0,
    fp_bridge       = providers_per_10k_births < LCHE_PROVIDER_LOW &
      combined_per_10k >= LCHE_PROVIDER_LOW,
    
    # Transparent component scoring (for ranking and QC, not the only rule)
    supply_points = case_when(
      structural_desert              ~ 4L,
      no_hospital & very_low_supply  ~ 3L,
      no_hospital | zero_ob |
        very_low_supply              ~ 2L,
      low_supply                     ~ 1L,
      TRUE                           ~ 0L
    ),
    drive_points = case_when(
      long_drive     ~ 3L,
      moderate_drive ~ 2L,
      TRUE           ~ 0L
    ),
    insurance_points = if_else(high_uninsured, 1L, 0L),
    buffer_points = case_when(
      fqhc_present & fp_bridge ~ -2L,
      fqhc_present | fp_bridge ~ -1L,
      TRUE                     ~ 0L
    ),
    lche_score_raw = supply_points + drive_points + insurance_points + buffer_points,
    lche_score     = pmax(lche_score_raw, 0L),
    
    buffer_context = case_when(
      fqhc_present & fp_bridge ~ "FQHC + FP bridge",
      fqhc_present             ~ "FQHC present",
      fp_bridge                ~ "FP bridge to 60/10k",
      fp_present               ~ "FP present",
      TRUE                     ~ "No documented buffer"
    ),
    
    # Final LCHE triage — PURE current-data logic
    lche_triage = case_when(
      structural_desert & long_drive ~
        "LCHE Crisis: structural desert + 60+ min",
      structural_desert & moderate_drive ~
        "LCHE High concern: structural desert + 30-59 min",
      structural_desert ~
        "LCHE Elevated need: structural desert but proximate",
      
      !structural_desert & long_drive &
        (no_hospital | low_supply | high_uninsured) ~
        "LCHE High concern: long drive + strained access",
      
      !structural_desert & long_drive ~
        "LCHE Elevated need: long drive despite local supply",
      
      lche_score >= 4 ~
        "LCHE Elevated need: compounded strain",
      
      lche_score >= 2 ~
        "LCHE Watch: emerging strain",
      
      TRUE ~
        "LCHE Stable"
    ),
    lche_triage = factor(
      lche_triage,
      levels = triage_levels
    )
  ) |>
  arrange(lche_triage, desc(lche_score), desc(avg_minutes), desc(total_births))

# -----------------------------------------------------------------------------
# 4. Summary table
# -----------------------------------------------------------------------------
lche_triage_summary <- lche_triage_table |>
  group_by(lche_triage, .drop = FALSE) |>
  summarise(
    n_parishes        = n(),
    births_sum        = sum(total_births, na.rm = TRUE),
    pct_births        = round(
      100 * births_sum / sum(lche_triage_table$total_births, na.rm = TRUE), 1
    ),
    avg_drive_minutes = round(
      weighted.mean(avg_minutes, w = total_births, na.rm = TRUE), 1
    ),
    avg_uninsured     = round(
      weighted.mean(pct_uninsured, w = total_births, na.rm = TRUE), 1
    ),
    fqhc_sites        = sum(fqhc_sites, na.rm = TRUE),
    fp_total          = sum(total_fp, na.rm = TRUE),
    .groups           = "drop"
  ) |>
  rename(total_births = births_sum) |>
  arrange(lche_triage)

cat("\n=== LCHE pure triage summary ===\n")
print(lche_triage_summary)

# -----------------------------------------------------------------------------
# 5. Priority table for policy brief / review
# -----------------------------------------------------------------------------
lche_priority_parishes <- lche_triage_table |>
  transmute(
    parish,
    lche_triage,
    lche_score,
    hosp_count,
    ob_provider_count      = total,
    fp_count               = total_fp,
    fqhc_sites,
    providers_per_10k_births,
    combined_per_10k,
    pct_uninsured,
    avg_minutes,
    total_births,
    buffer_context,
    mod_proper_cat
  ) |>
  arrange(lche_triage, desc(lche_score), desc(avg_minutes), desc(total_births))

cat("\n=== Highest-priority LCHE parishes ===\n")
lche_priority_parishes |>
  filter(as.character(lche_triage) != "LCHE Stable") |>
  head(20) |>
  as.data.frame() |>
  print(row.names = FALSE)

# -----------------------------------------------------------------------------
# 6. Spatial join for map
# -----------------------------------------------------------------------------
lche_map_df <- la_parishes |>
  st_transform(4326) |>
  mutate(parish_geoid = GEOID) |>
  left_join(
    lche_triage_table |>
      select(
        parish_geoid, parish, lche_triage, lche_score,
        hosp_count, total, total_fp, fqhc_sites,
        providers_per_10k_births, combined_per_10k,
        pct_uninsured, avg_minutes, total_births,
        buffer_context
      ),
    by = "parish_geoid"
  )

# Hospital points (rebuild here so this block is self-contained)
hosp_sf_lche <- st_as_sf(
  hosp_geo_clean,
  coords = c("lon", "lat"),
  crs    = 4326,
  remove = FALSE
) |>
  st_transform(4326)

la_bbox_lche    <- st_bbox(lche_map_df)
la_outline_lche <- st_union(lche_map_df)

lche_colors <- c(
  "LCHE Crisis: structural desert + 60+ min"             = "#67000d",
  "LCHE High concern: structural desert + 30-59 min"     = "#b2182b",
  "LCHE High concern: long drive + strained access"      = "#d73027",
  "LCHE Elevated need: structural desert but proximate"  = "#f46d43",
  "LCHE Elevated need: long drive despite local supply"  = "#fc8d59",
  "LCHE Elevated need: compounded strain"                = "#fdbb84",
  "LCHE Watch: emerging strain"                          = "#fee08b",
  "LCHE Stable"                                          = "#4575b4"
)

# -----------------------------------------------------------------------------
# 7. Map
# -----------------------------------------------------------------------------
legend_df <- tibble::tibble(
  lche_triage = factor(triage_levels, levels = triage_levels),
  x = seq_along(triage_levels),
  y = seq_along(triage_levels)
)

p_lche_triage <- ggplot() +
  geom_tile(
    data = legend_df,
    aes(x = x, y = y, fill = lche_triage),
    alpha = 0
  ) +
  annotation_map_tile(type = "osm", zoom = 7, alpha = 0.35) +
  geom_sf(
    data      = lche_map_df,
    aes(fill  = lche_triage),
    color     = "white",
    linewidth = 0.25,
    alpha     = 0.92
  ) +
  
  geom_sf(
    data = la_outline_lche,
    fill = NA,
    color = "grey15",
    linewidth = 0.7
  ) +
  
  geom_sf(
    data   = hosp_sf_lche,
    aes(shape = "Birthing hospital"),
    fill   = "white",
    color  = "grey10",
    stroke = 0.8,
    size   = 2.0,
    alpha  = 0.95
  ) +
  
  geom_segment(
    data = city_df |> dplyr::filter(dx != 0 | dy != 0),
    aes(x = X0, y = Y0, xend = X, yend = Y),
    linewidth = 0.3,
    color = "grey15"
  ) +
  
  geom_label(
    data = city_df,
    aes(x = X, y = Y, label = city),
    size = 2.8,
    fontface = "bold",
    label.size = 0,
    label.padding = unit(0.12, "lines"),
    fill = "white",
    alpha = 0.88
  ) +
  
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    height = unit(0.9, "cm"),
    width  = unit(0.9, "cm"),
    style  = north_arrow_fancy_orienteering(
      fill = c("grey30", "white"),
      line_col = "grey20"
    )
  ) +
  
  annotation_scale(
    location = "bl",
    width_hint = 0.2,
    text_cex = 0.7,
    line_col = "grey20",
    text_col = "grey20"
  ) +
  
  scale_fill_manual(
    values       = lche_colors,
    limits       = triage_levels,
    breaks       = triage_levels,
    drop         = FALSE,
    na.translate = FALSE,
    na.value     = "grey85",
    name         = "LCHE pure triage",
    guide        = guide_legend(
      override.aes = list(alpha = 1, color = "white", linewidth = 0.3),
      ncol = 1,
      byrow = TRUE
    )
  ) +
  
  scale_shape_manual(
    values = c("Birthing hospital" = 22),
    name   = "Facility",
    guide  = guide_legend(
      override.aes = list(
        fill   = "white",
        color  = "grey10",
        stroke = 0.8,
        size   = 3.5
      )
    )
  ) +
  
  coord_sf(
    datum = NA,
    xlim  = c(la_bbox_lche["xmin"] - 0.3, la_bbox_lche["xmax"] + 0.2),
    ylim  = c(la_bbox_lche["ymin"] - 0.2, la_bbox_lche["ymax"] + 0.3),
    crs   = 4326
  ) +
  
  labs(
    title = "Louisiana Maternity Access: LCHE Pure Triage Framework",
    subtitle = paste0(
      "Current-data triage using hospitals, clinicians, uninsured burden, drive time, ",
      "and safety-net context; no March of Dimes categories used in the rule itself"
    ),
    caption = paste0(
      "Rule inputs: LDH February 2026 birthing hospitals, NPPES February 2026 independent obstetric clinicians, ",
      "ACS 2024 uninsured rates, \nOSRM births-weighted drive time, FQHC presence, and FP bridge capacity.",
      "© OpenStreetMap contributors."
    )
  ) +
  
  theme_void(base_size = 12) +
  theme(
    legend.position  = "right",
    legend.title     = element_text(size = 10, face = "bold", lineheight = 1.2),
    legend.text      = element_text(size = 9),
    legend.key.size  = unit(0.55, "cm"),
    plot.title       = element_text(size = 15, face = "bold", margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 10, color = "grey20", margin = margin(b = 10)),
    plot.caption     = element_text(size = 7.5, color = "grey35", margin = margin(t = 10), lineheight = 1.3),
    plot.margin      = margin(12, 12, 12, 12),
    plot.background  = element_rect(fill = "white", color = NA)
  )

p_lche_triage

# -----------------------------------------------------------------------------
# 8. Save
# -----------------------------------------------------------------------------
write_csv(lche_triage_table,     "lche_pure_triage_by_parish.csv")
write_csv(lche_triage_summary,   "lche_pure_triage_summary.csv")
write_csv(lche_priority_parishes,"lche_pure_triage_priority_parishes.csv")

ggsave(
  "lche_pure_triage_map.pdf",
  p_lche_triage,
  width  = 14,
  height = 9,
  device = cairo_pdf
)

ggsave(
  "lche_pure_triage_map.png",
  p_lche_triage,
  width  = 14,
  height = 9,
  dpi    = 300,
  bg     = "white"
)

cat("\nSaved:\n")
cat("  lche_pure_triage_by_parish.csv\n")
cat("  lche_pure_triage_summary.csv\n")
cat("  lche_pure_triage_priority_parishes.csv\n")
cat("  lche_pure_triage_map.pdf\n")
cat("  lche_pure_triage_map.png\n")