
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
