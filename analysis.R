# analysis.R - Run this ONCE to process your data
library(dplyr)
library(sf)

# 1. Define Nairobi bounding box
NAIROBI_BBOX <- list(
  lat_min = -1.45,
  lat_max = -1.15, 
  lon_min = 36.70,
  lon_max = 37.00
)

# 2. Load and filter your building data
cat("Loading building data...\n")
buildings <- read.csv("data/183_buildings.csv")

# 3. Filter to Nairobi only
nairobi_buildings <- buildings %>%
  filter(
    between(latitude, NAIROBI_BBOX$lat_min, NAIROBI_BBOX$lat_max),
    between(longitude, NAIROBI_BBOX$lon_min, NAIROBI_BBOX$lon_max)
  )

cat("Original:", nrow(buildings), "buildings\n")
cat("Nairobi:", nrow(nairobi_buildings), "buildings\n")

# 4. Calculate solar potential (5.2 kWh/m²/day average for Nairobi)
nairobi_buildings <- nairobi_buildings %>%
  mutate(
    annual_solar_kwh = 5.2 * area_in_meters * 0.18 * 365,  # 18% efficiency
    area_category = case_when(
      area_in_meters < 50 ~ "Small (<50m²)",
      area_in_meters < 100 ~ "Medium (50-100m²)",
      area_in_meters < 200 ~ "Large (100-200m²)",
      area_in_meters < 500 ~ "Very Large (200-500m²)",
      TRUE ~ "Commercial (>500m²)"
    )
  )

# 5. Create summary statistics
summary_stats <- list(
  total_buildings = nrow(nairobi_buildings),
  total_area = sum(nairobi_buildings$area_in_meters),
  avg_area = mean(nairobi_buildings$area_in_meters),
  avg_confidence = mean(nairobi_buildings$confidence),
  total_solar_potential = sum(nairobi_buildings$annual_solar_kwh)
)

# 6. Create area distribution
area_distribution <- nairobi_buildings %>%
  group_by(area_category) %>%
  summarise(
    count = n(),
    total_area = sum(area_in_meters),
    avg_solar = mean(annual_solar_kwh),
    .groups = 'drop'
  )

# 7. Create sample for map (limit to 1000 points for performance)
if (nrow(nairobi_buildings) > 1000) {
  map_data <- nairobi_buildings %>%
    sample_n(1000) %>%
    select(latitude, longitude, area_in_meters, confidence, annual_solar_kwh)
} else {
  map_data <- nairobi_buildings %>%
    select(latitude, longitude, area_in_meters, confidence, annual_solar_kwh)
}

# 8. Save processed data
saveRDS(nairobi_buildings, "data/processed/nairobi_buildings.rds")
saveRDS(summary_stats, "data/processed/summary_stats.rds")
saveRDS(area_distribution, "data/processed/area_distribution.rds")
saveRDS(map_data, "data/processed/map_data.rds")

# 9. Create a lightweight CSV for the app
light_data <- nairobi_buildings %>%
  select(latitude, longitude, area_in_meters, confidence, annual_solar_kwh, area_category) %>%
  sample_n(min(1000, nrow(nairobi_buildings)))  # Limit to 1000 rows

write.csv(light_data, "data/processed/light_buildings.csv", row.names = FALSE)

cat("Analysis complete! Processed data saved to data/processed/\n")
cat("Total Nairobi buildings:", nrow(nairobi_buildings), "\n")
cat("Sample size for app:", nrow(light_data), "\n")