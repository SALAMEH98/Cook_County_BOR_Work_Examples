library("tidyverse")
library("sf")

### PART 1 ###

# Load the data from the CSV file

Raw_Data <- read.csv("Assessor_-_Assessed_Values_20251029.csv")

# Apply the custom format to the "pin" column with single leading zero check
Raw_Data$pin <- sapply(Raw_Data$pin, function(num) {
  # Convert the number to a string without scientific notation
  num_str <- format(num, scientific = FALSE, trim = TRUE)
  
  # Ensure no extra characters are present (just in case)
  num_str <- gsub("\\D", "", num_str)
  
  # If the number is less than 14 digits, add one leading zero
  if (nchar(num_str) < 14) {
    num_str <- paste0("0", num_str)
  }
  
  # Add the custom format (00-00-000-000-0000)
  formatted_num <- paste0(
    substr(num_str, 1, 2),
    "-",
    substr(num_str, 3, 4),
    "-",
    substr(num_str, 5, 7),
    "-",
    substr(num_str, 8, 10),
    "-",
    substr(num_str, 11, 14)
  )
  
  return(formatted_num)
})

# Clean and categorize the data
Clean_One <- Raw_Data %>%
  mutate(
    # Categorize properties into major classes based on the class code
    major_class = case_when(
      str_starts(class, "1") ~ "1",
      str_starts(class, "2") ~ "2",
      str_starts(class, "3") ~ "3",
      str_starts(class, "4") ~ "4",
      str_starts(class, "5") ~ case_when(
        str_detect(
          class,
          "00|01|16|17|22|23|26|27|28|29|30|31|32|33|35|90|91|92|97|99"
        ) ~ "5A",
        str_detect(class, "50|80|81|83|87|89|93") ~ "5B",
        TRUE ~ "Unknown"
      ),
      str_starts(class, "6") ~ case_when(
        str_detect(class, "51|63|70|71|73|77|79|81") ~ "6B",
        str_detect(class, "37|38|54|55|66|68|69") ~ "C",
        TRUE ~ "Unknown"
      ),
      str_starts(class, "7") ~ case_when(
        str_detect(
          class,
          "00|01|16|17|22|23|26|27|28|29|30|31|32|33|35|90|91|92|97|99"
        ) ~ "7A",
        str_detect(
          class,
          "42|43|45|46|47|48|52|53|56|57|58|60|61|62|64|65|67|72|74|98"
        ) ~ "7B",
        TRUE ~ "Unknown"
      ),
      str_starts(class, "8") ~ "8",
      str_starts(class, "9") ~ "9",
      TRUE ~ "Unknown"
    ),
    # Map major classes to broader assessment types
    assessment_type = case_when(
      major_class == "1" ~ "VACANT LAND (1)",
      major_class == "2" ~ "RESIDENTIAL (2)",
      major_class == "3" ~ "MULTI-FAMILY (3)",
      major_class == "4" ~ "Not-For-Profit (4)",
      major_class == "5A" ~ "COMMERCIAL (5A)",
      major_class == "5B" ~ "INDUSTRIAL (5B)",
      major_class == "6B" ~ "INDUSTRIAL INCENTIVE (6B)",
      major_class == "7A" ~ "COMMERCIAL INCENTIVE (7A)",
      major_class == "7B" ~ "COMMERCIAL INCENTIVE (7B)",
      major_class == "8" ~ "COMMERCIAL/INDUSTRIAL INCENTIVE (8)",
      major_class == "9" ~ "MULTI-FAMILY INCENTIVE (9)",
      major_class == "C" ~ "COMMERCIAL/INDUSTRIAL REMEDIATION (C)",
      TRUE ~ "Unknown"
    )
  )

Clean_Two <- Clean_One %>%
  select(-row_id,
         -neighborhood_code,
         -mailed_hie,
         -certified_hie,
         -board_hie)

# Extract unique PINs for the years 2021 and 2024

Data_2021 <- Clean_Two %>%
  filter(tax_year == 2021)

Data_2024 <- Clean_Two %>%
  filter(tax_year == 2024)

# Keep only 2024 rows whose pin exists in 2021

df24_keep <- Data_2024 %>% semi_join(Data_2021, by = "pin")

# Keep only 2021 rows whose pin exists in 2024

df21_keep <- Data_2021 %>% semi_join(Data_2024, by = "pin")

# Merge only PINs that appear in both years

Clean_Three <- bind_rows(df21_keep, df24_keep)

library(readr)
library(stringr)

# Coerce to numeric safely: strip commas/$ and parse

num_cols <- c(
  "board_tot",
  "certified_tot",
  "mailed_tot",
  "board_bldg",
  "certified_bldg",
  "mailed_bldg",
  "board_land",
  "certified_land",
  "mailed_land"
)

Clean_Three_cont <- Clean_Three %>%
  mutate(across(
    all_of(num_cols),
    ~ readr::parse_number(as.character(.x),
                          locale = readr::locale(grouping_mark = ","))
  ))

# 1) Build a per-PIN attribute table (prefer 2024 values; fallback to 2021)
attrs_per_pin <- Clean_Three_cont %>%
  arrange(desc(tax_year)) %>%      # puts 2024 ahead of 2021
  group_by(pin) %>%
  summarise(
    Class            = dplyr::first(class),
    Parcel_Type      = dplyr::first(assessment_type),
    Township_Number  = dplyr::first(township_code),
    Township_Name    = dplyr::first(township_name),
    # optional: diagnostics to see if attributes change across years
    class_conflict       = dplyr::n_distinct(class) > 1,
    parcel_type_conflict = dplyr::n_distinct(assessment_type) > 1,
    township_conflict    = dplyr::n_distinct(township_name) > 1,
    .groups = "drop"
  )

# 2) Do your wide pivot with ONLY pin as the id (so you keep one row per pin)
Clean_Four_test <- Clean_Three_cont %>%
  rename(
    BOR_Total = board_tot,
    Cert_Total = certified_tot,
    Mail_Total = mailed_tot,
    BOR_Building = board_bldg,
    Cert_Building = certified_bldg,
    Mail_Building = mailed_bldg,
    BOR_Land = board_land,
    Cert_Land = certified_land,
    Mail_Land = mailed_land
  ) %>%
  pivot_wider(
    id_cols = pin,
    # <- keep this as pin ONLY
    names_from = tax_year,
    values_from = c(
      BOR_Total,
      BOR_Building,
      BOR_Land,
      Cert_Total,
      Cert_Building,
      Cert_Land,
      Mail_Total,
      Mail_Building,
      Mail_Land
    ),
    names_sep = "_",
    values_fill = 0,
    values_fn = list(
      BOR_Total = sum,
      BOR_Building = sum,
      BOR_Land = sum,
      Cert_Total = sum,
      Cert_Building = sum,
      Cert_Land = sum,
      Mail_Total = sum,
      Mail_Building = sum,
      Mail_Land = sum
    )
  ) %>%
  # 3) Attach the canonical attributes (1 row per pin)
  left_join(attrs_per_pin, by = "pin")


Clean_Four <- Clean_Four_test %>%
  mutate(
    # Percent difference between 2021 BOR and 2024 Cert
    Percent_Diff_BOR_Total_2021_2024 = (Cert_Total_2024 - BOR_Total_2021) /
      (BOR_Total_2021) * 100,
    Percent_Diff_BOR_Building_2021_2024 = (Cert_Building_2024 - BOR_Building_2021) /
      (BOR_Building_2021) * 100,
    Percent_Diff_BOR_Land_2021_2024 = (Cert_Land_2024 - BOR_Land_2021) /
      (BOR_Land_2021) * 100,
    
    # Percent difference between 2024 Mail and 2024 Cert
    Percent_Diff_Mail_Total_2024 = (Cert_Total_2024 - Mail_Total_2024) /
      (Mail_Total_2024) * 100,
    Percent_Diff_Mail_Building_2024 = (Cert_Building_2024 - Mail_Building_2024) /
      (Mail_Building_2024) * 100,
    Percent_Diff_Mail_Land_2024 = (Cert_Land_2024 - Mail_Land_2024) /
      (Mail_Land_2024) * 100
  )

# Summarize the data by assessment type and tax year
Summary_Class <- Clean_Four %>%
  group_by(Parcel_Type) %>%
  summarise(
    BOR_Total_21  = sum(BOR_Total_2021, na.rm = TRUE),
    BOR_Total_24  = sum(BOR_Total_2024, na.rm = TRUE),
    Cert_Total_21 = sum(Cert_Total_2021, na.rm = TRUE),
    Cert_Total_24 = sum(Cert_Total_2024, na.rm = TRUE),
    Mail_Total_21 = sum(Mail_Total_2021,  na.rm = TRUE),
    Mail_Total_24 = sum(Mail_Total_2024,  na.rm = TRUE),
    BOR_Land_21  = sum(BOR_Land_2021, na.rm = TRUE),
    BOR_Land_24  = sum(BOR_Land_2024, na.rm = TRUE),
    Cert_Land_21 = sum(Cert_Land_2021, na.rm = TRUE),
    Cert_Land_24 = sum(Cert_Land_2024, na.rm = TRUE),
    Mail_Land_21 = sum(Mail_Land_2021,  na.rm = TRUE),
    Mail_Land_24 = sum(Mail_Land_2024,  na.rm = TRUE),
    BOR_Building_21  = sum(BOR_Building_2021, na.rm = TRUE),
    BOR_Building_24  = sum(BOR_Building_2024, na.rm = TRUE),
    Cert_Building_21 = sum(Cert_Building_2021, na.rm = TRUE),
    Cert_Building_24 = sum(Cert_Building_2024, na.rm = TRUE),
    Mail_Building_21 = sum(Mail_Building_2021,  na.rm = TRUE),
    Mail_Building_24 = sum(Mail_Building_2024,  na.rm = TRUE),
  ) %>%
  ungroup()

# Pivot the summarized data to a wider format for comparison
Wider_Class <- Summary_Class %>%
  mutate(
    # Percent difference between variables
    Percent_Diff_Total_2021_2024 = (Cert_Total_24 - BOR_Total_21) /
      (BOR_Total_21) * 100,
    Percent_Diff_Building_2021_2024 = (Cert_Building_24 - BOR_Building_21) /
      (BOR_Building_21) * 100,
    Percent_Diff_Land_2021_2024 = (Cert_Land_24 - BOR_Land_21) /
      (BOR_Land_21) * 100,
    Percent_Diff_Mail_Total_2024 = (Cert_Total_24 - Mail_Total_24) /
      (Mail_Total_24) * 100,
    Percent_Diff_Mail_Building_2024 = (Cert_Building_24 - Mail_Building_24) /
      (Mail_Building_24) * 100,
    Percent_Diff_Mail_Land_2024 = (Cert_Land_24 - Mail_Land_24) /
      (Mail_Land_24) * 100
  )

# Summarize the data by township and tax year
Summary_Township <- Clean_Four %>%
  group_by(Township_Name) %>%
  summarise(
    BOR_Total_21  = sum(BOR_Total_2021, na.rm = TRUE),
    BOR_Total_24  = sum(BOR_Total_2024, na.rm = TRUE),
    Cert_Total_21 = sum(Cert_Total_2021, na.rm = TRUE),
    Cert_Total_24 = sum(Cert_Total_2024, na.rm = TRUE),
    Mail_Total_21 = sum(Mail_Total_2021,  na.rm = TRUE),
    Mail_Total_24 = sum(Mail_Total_2024,  na.rm = TRUE),
    BOR_Land_21  = sum(BOR_Land_2021, na.rm = TRUE),
    BOR_Land_24  = sum(BOR_Land_2024, na.rm = TRUE),
    Cert_Land_21 = sum(Cert_Land_2021, na.rm = TRUE),
    Cert_Land_24 = sum(Cert_Land_2024, na.rm = TRUE),
    Mail_Land_21 = sum(Mail_Land_2021,  na.rm = TRUE),
    Mail_Land_24 = sum(Mail_Land_2024,  na.rm = TRUE),
    BOR_Building_21  = sum(BOR_Building_2021, na.rm = TRUE),
    BOR_Building_24  = sum(BOR_Building_2024, na.rm = TRUE),
    Cert_Building_21 = sum(Cert_Building_2021, na.rm = TRUE),
    Cert_Building_24 = sum(Cert_Building_2024, na.rm = TRUE),
    Mail_Building_21 = sum(Mail_Building_2021,  na.rm = TRUE),
    Mail_Building_24 = sum(Mail_Building_2024,  na.rm = TRUE),
  ) %>%
  ungroup()

# Pivot the summarized data to a wider format for comparison
Wider_Township <- Summary_Township %>%
  mutate(
    # Percent difference between variables
    Percent_Diff_Total_2021_2024 = (Cert_Total_24 - BOR_Total_21) /
      (BOR_Total_21) * 100,
    Percent_Diff_Building_2021_2024 = (Cert_Building_24 - BOR_Building_21) /
      (BOR_Building_21) * 100,
    Percent_Diff_Land_2021_2024 = (Cert_Land_24 - BOR_Land_21) /
      (BOR_Land_21) * 100,
    Percent_Diff_Mail_Total_2024 = (Cert_Total_24 - Mail_Total_24) /
      (Mail_Total_24) * 100,
    Percent_Diff_Mail_Building_2024 = (Cert_Building_24 - Mail_Building_24) /
      (Mail_Building_24) * 100,
    Percent_Diff_Mail_Land_2024 = (Cert_Land_24 - Mail_Land_24) /
      (Mail_Land_24) * 100
  )

# Summarize the data by township and assessment type
Summary_Full <- Clean_Four %>%
  group_by(Township_Name, Parcel_Type) %>%
  summarise(
    BOR_Total_21      = sum(BOR_Total_2021,      na.rm = TRUE),
    BOR_Total_24      = sum(BOR_Total_2024,      na.rm = TRUE),
    Cert_Total_21     = sum(Cert_Total_2021,     na.rm = TRUE),
    Cert_Total_24     = sum(Cert_Total_2024,     na.rm = TRUE),
    Mail_Total_21     = sum(Mail_Total_2021,     na.rm = TRUE),
    Mail_Total_24     = sum(Mail_Total_2024,     na.rm = TRUE),
    BOR_Land_21       = sum(BOR_Land_2021,       na.rm = TRUE),
    BOR_Land_24       = sum(BOR_Land_2024,       na.rm = TRUE),
    Cert_Land_21      = sum(Cert_Land_2021,      na.rm = TRUE),
    Cert_Land_24      = sum(Cert_Land_2024,      na.rm = TRUE),
    Mail_Land_21      = sum(Mail_Land_2021,      na.rm = TRUE),
    Mail_Land_24      = sum(Mail_Land_2024,      na.rm = TRUE),
    BOR_Building_21   = sum(BOR_Building_2021,   na.rm = TRUE),
    BOR_Building_24   = sum(BOR_Building_2024,   na.rm = TRUE),
    Cert_Building_21  = sum(Cert_Building_2021,  na.rm = TRUE),
    Cert_Building_24  = sum(Cert_Building_2024,  na.rm = TRUE),
    Mail_Building_21  = sum(Mail_Building_2021,  na.rm = TRUE),
    Mail_Building_24  = sum(Mail_Building_2024,  na.rm = TRUE),
    .groups = "drop"   # <- removes the message
  )

# Pivot the summarized data by township to a wider format for comparison
Wider_Summary_Full <- Summary_Full %>%
  mutate(
    # Percent difference between variables
    Percent_Diff_Total_2021_2024 = (Cert_Total_24 - BOR_Total_21) /
      (BOR_Total_21) * 100,
    Percent_Diff_Building_2021_2024 = (Cert_Building_24 - BOR_Building_21) /
      (BOR_Building_21) * 100,
    Percent_Diff_Land_2021_2024 = (Cert_Land_24 - BOR_Land_21) /
      (BOR_Land_21) * 100,
    Percent_Diff_Mail_Total_2024 = (Cert_Total_24 - Mail_Total_24) /
      (Mail_Total_24) * 100,
    Percent_Diff_Mail_Building_2024 = (Cert_Building_24 - Mail_Building_24) /
      (Mail_Building_24) * 100,
    Percent_Diff_Mail_Land_2024 = (Cert_Land_24 - Mail_Land_24) /
      (Mail_Land_24) * 100
  )


### PART 2 ###

neighborhoods <- read.csv("Neighborhood_Boundaries.csv")

# Ensure the geometry column is recognized as an sf object
# Assuming the geometry column is named 'multipolygon' and is in WKT format

neighborhoods_sf <- st_as_sf(neighborhoods, wkt = "multipolygon")

neighborhoods_sf <- neighborhoods_sf %>%
  rename(Township_Name = township_name)

# Check and set the CRS if missing
if (is.na(st_crs(neighborhoods_sf))) {
  # Set a default CRS (e.g., WGS84)
  st_crs(neighborhoods_sf) <- 4326
}

# Combine multipolygons by township_code and retain township name
combined_neighborhoods <- neighborhoods_sf %>%
  group_by(township_code) %>%
  summarize(
    Township_Name = first(Township_Name),
    geometry = st_union(multipolygon),
    .groups = "drop"
  )

# Ensure the combined result is an sf object
combined_neighborhoods_sf <- st_as_sf(combined_neighborhoods)

# Check for validity of geometries
validity <- st_is_valid(combined_neighborhoods_sf)
print(table(validity))

# Repair invalid geometries if any
if (any(!validity)) {
  combined_neighborhoods_sf <-
    st_make_valid(combined_neighborhoods_sf)
}

# Print the resulting sf object
print(combined_neighborhoods_sf)

Merged_Full <- combined_neighborhoods_sf %>%
  left_join(Wider_Summary_Full, by = "Township_Name")

# Save as Shapefile

st_write(Merged_Full, "21_Neighborhood_Data.geojson", driver = "GeoJSON")

### PART 3 ###

write.csv(Wider_Class, "21_AV_Class.csv", row.names = FALSE)

write.csv(Wider_Township, "21_AV_Township.csv", row.names = FALSE)

write.csv(Wider_Summary_Full, "21_AV_Full.csv", row.names = FALSE)

### END ##