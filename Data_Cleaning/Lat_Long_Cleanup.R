
library(dplyr)
library(stringr)
####cleanign up lat longs in All Accessions database
# 1. Load the CSV as character strings so no formatting or leading zeros are lost
df <- read_csv("C:/Users/branwhee/Downloads/All Accessions(Accessions).csv")

# 2. Helper function to parse a single coordinate string into decimal degrees
parse_coord <- function(val, is_lon = FALSE) {
  val <- str_trim(val)
  
  # Return NA if empty or if it contains a text note (3+ consecutive letters)
  if (is.na(val) || val == "" || str_detect(val, "[A-Za-z]{3,}")) {
    return(NA_real_)
  }
  
  # Strip trailing asterisks and extra whitespace
  val_clean <- str_remove_all(val, "\\*") %>% str_trim()
  
  # Check for Degrees + Decimal Minutes format (e.g., "39 30.779" or "074 17.227")
  if (str_detect(val_clean, "^[+-]?\\d+\\s+\\d+(?:\\.\\d+)?$")) {
    parts <- str_split(val_clean, "\\s+", simplify = TRUE)
    deg <- as.numeric(parts[1])
    mins <- as.numeric(parts[2])
    num <- abs(deg) + (mins / 60)
    if (deg < 0) num <- -num
  } else {
    # Extract standard decimal number
    num_str <- str_extract(val_clean, "[+-]?\\d+(?:\\.\\d+)?")
    if (is.na(num_str)) return(NA_real_)
    num <- as.numeric(num_str)
  }
  
  # Apply hemisphere signs
  if (str_detect(val_clean, "[Ss]")) {
    num <- -abs(num)
  } else if (str_detect(val_clean, "[Nn]")) {
    num <- abs(num)
  }
  
  # For longitude: enforce negative sign for Western Hemisphere ('W' or positive numbers in North America)
  if (is_lon) {
    if (str_detect(val_clean, "[Ww]") || num > 0) {
      num <- -abs(num)
    }
  }
  
  return(num)
}

# 3. Split combined cells and apply the parser across all rows
df_cleaned <- df %>%
  rowwise() %>%
  mutate(
    # Detect if both Lat and Long are combined in the Lat column (separated by comma or tab)
    has_combined = !is.na(Lat) & is.na(Long) & str_detect(Lat, ",|\t"),
    
    raw_lat = if (has_combined) {
      str_trim(str_split(Lat, ",|\t", simplify = TRUE)[1])
    } else {
      Lat
    },
    
    raw_lon = if (has_combined) {
      parts <- str_split(Lat, ",|\t", simplify = TRUE)
      if (ncol(parts) >= 2) str_trim(parts[2]) else NA_character_
    } else {
      Long
    },
    
    # Convert to clean numeric decimal degrees
    clean_lat = parse_coord(raw_lat, is_lon = FALSE),
    clean_lon = parse_coord(raw_lon, is_lon = TRUE)
  ) %>%
  ungroup() %>%
  # Remove temporary helper columns
  select(-has_combined, -raw_lat, -raw_lon)

# 4. Verify the fixes on previously problematic rows
df_cleaned %>%
  filter(!is.na(clean_lat) | !is.na(clean_lon)) %>%
  select(ID, Taxon, 'Accession #', Lat, Long, clean_lat, clean_lon) %>%
  print(n = 30)

# 5. Check if any row had text in Lat/Long that could not be converted (expected: only the 2 Geum radiatum note rows)
unparsed <- df_cleaned %>%
  filter((!is.na(Lat) | !is.na(Long)) & (is.na(clean_lat) | is.na(clean_lon))) %>%
  select(ID, Taxon, 'Accession #', Lat, Long)

print(unparsed)

write.csv(df_cleaned, "cleaned_seed_collections.csv", row.names = FALSE, na = "")

setwd("C:/Users/branwhee/Github/NCBG/Data_Cleaning")

library(dplyr)
library(ggplot2)
library(sf)
library(maps)

# 1. Load the cleaned CSV and filter to rows with valid coordinates
df_clean <- df_cleaned %>% drop_na(clean_lon, clean_lat)

# 2. Convert the data frame into an sf spatial object (WGS84 / EPSG:4326)
points_sf <- st_as_sf(
  df_clean,
  coords = c("clean_lon", "clean_lat"),
  crs = 4326,
  remove = FALSE
)

# 3. Get US state boundaries as an sf object
states_sf <- st_as_sf(maps::map("state", plot = FALSE, fill = TRUE)) %>%
  st_transform(crs = 4326)
nc_counties_sf <- st_as_sf(maps::map("county", "north carolina", plot = FALSE, fill = TRUE)) %>%
  st_transform(crs = 4326)


bbox <- st_bbox(points_sf)
xlim <- c(bbox["xmin"] - 1, bbox["xmax"] + 1)
ylim <- c(bbox["ymin"] - 1, bbox["ymax"] + 1)


map_plot <- ggplot() +
  geom_sf(data = states_sf, fill = "#F4F4F4", color = "#888888", linewidth = 0.4) +
  geom_sf(data = nc_counties_sf, fill = NA, color = "#CCCCCC", linewidth = 0.2) +
  geom_sf(
    data = points_sf,
    color = "#1B7A68",
    fill = "#1B7A68",
    alpha = 0.75,
    size = 2.2,
    shape = 21,
    stroke = 0.3
  ) +
  # Zoom to the bounding box of your collections
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
  labs(
    title = "NCBG Rare Seed Collection Locations",
    subtitle = paste0("n = ", nrow(points_sf), " georeferenced accessions"),
    x = "Longitude",
    y = "Latitude"
  ) +
  theme(
    panel.background = element_rect(fill = "#EBF3FA"), # Subtle water background
    panel.grid.major = element_line(color = "#DCE6F0", linewidth = 0.3),
    plot.title = element_text(face = "bold", size = 13)
  )

# Display the map
print(map_plot)

# Save high-resolution image
ggsave("ncbg_seed_collections_map.png", plot = map_plot, width = 9, height = 6.5, dpi = 300)
