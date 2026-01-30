# ============================================================
# Assessor Historical Total Assessed Values Percent Change (2009–2024)
# Goal:
#   1) Load raw assessor history
#   2) Standardize PINs to "##-##-###-###-####"
#   3) Create year-pair datasets (09_10 ... 23_24) keeping only PINs present in BOTH years
#   4) Coerce totals to numeric safely (handles "$", commas, text)
#   5) Pivot each year-pair wide so each PIN has: BOR_Total_YYYY + Cert_Total_YYYY columns
#   6) Summarize by Parcel Type + Township and compute percent-diff metrics
#   7) Export per-year CSVs, plus merged “all years” percent-diff tables
# ============================================================

suppressPackageStartupMessages({
  library(tidyverse)  # dplyr, tidyr, purrr, stringr, readr, ggplot2, etc.
  library(sf)         
  library(glue)       # used later to build dynamic code strings inside the loop
})

# -----------------------------
# PART 1 — Load + PIN formatting + core classification fields
# -----------------------------

# Read the raw assessor history file.
# Expect columns such as: pin, class, tax_year, board_tot, certified_tot, township_name, etc.
Raw_Data <- read.csv("Assessor_Historical_Values.csv")

# Standardize PIN format to "##-##-###-###-####".
# Why: PINs sometimes import as numeric (dropping leading zeros) or as scientific notation.
# This forces a consistent join key across years and across datasets.
Raw_Data$pin <- sapply(Raw_Data$pin, function(num) {
  # Convert to plain string (avoid scientific notation like 1.23e+13)
  num_str <- format(num, scientific = FALSE, trim = TRUE)
  
  # Remove anything not a digit (guardrails in case commas/spaces sneak in)
  num_str <- gsub("\\D", "", num_str)
  
  # If the PIN lost a leading zero, pad it once to reach the expected 14 digits.
  # (Cook County PINs are typically 14 digits before hyphens)
  if (nchar(num_str) < 14) {
    num_str <- paste0("0", num_str)
  }
  
  # Apply hyphen formatting: 00-00-000-000-0000
  paste0(
    substr(num_str, 1, 2),  "-",
    substr(num_str, 3, 4),  "-",
    substr(num_str, 5, 7),  "-",
    substr(num_str, 8, 10), "-",
    substr(num_str, 11, 14)
  )
})

# Clean + categorize:
# - major_class compresses the full class code into major buckets used for reporting
# - assessment_type maps the major_class into human-readable categories
Clean_One <- Raw_Data %>%
  mutate(
    # Major class logic:
    #   - 1,2,3,4,8,9 map directly
    #   - 5 and 7 split into A/B based on specific class code patterns
    #   - 6 splits into incentive vs remediation-like group "C" depending on patterns
    major_class = case_when(
      str_starts(class, "1") ~ "1",
      str_starts(class, "2") ~ "2",
      str_starts(class, "3") ~ "3",
      str_starts(class, "4") ~ "4",
      
      str_starts(class, "5") ~ case_when(
        str_detect(class, "00|01|16|17|22|23|26|27|28|29|30|31|32|33|35|90|91|92|97|99") ~ "5A",
        str_detect(class, "50|80|81|83|87|89|93") ~ "5B",
        TRUE ~ "Unknown"
      ),
      
      str_starts(class, "6") ~ case_when(
        str_detect(class, "51|63|70|71|73|77|79|81") ~ "6B",
        str_detect(class, "37|38|54|55|66|68|69") ~ "C",
        TRUE ~ "Unknown"
      ),
      
      str_starts(class, "7") ~ case_when(
        str_detect(class, "00|01|16|17|22|23|26|27|28|29|30|31|32|33|35|90|91|92|97|99") ~ "7A",
        str_detect(class, "42|43|45|46|47|48|52|53|56|57|58|60|61|62|64|65|67|72|74|98") ~ "7B",
        TRUE ~ "Unknown"
      ),
      
      str_starts(class, "8") ~ "8",
      str_starts(class, "9") ~ "9",
      TRUE ~ "Unknown"
    ),
    
    # Translate major_class into a reporting label that reads clean in outputs.
    assessment_type = case_when(
      major_class == "1"  ~ "VACANT LAND (1)",
      major_class == "2"  ~ "RESIDENTIAL (2)",
      major_class == "3"  ~ "MULTI-FAMILY (3)",
      major_class == "4"  ~ "Not-For-Profit (4)",
      major_class == "5A" ~ "COMMERCIAL (5A)",
      major_class == "5B" ~ "INDUSTRIAL (5B)",
      major_class == "6B" ~ "INDUSTRIAL INCENTIVE (6B)",
      major_class == "7A" ~ "COMMERCIAL INCENTIVE (7A)",
      major_class == "7B" ~ "COMMERCIAL INCENTIVE (7B)",
      major_class == "8"  ~ "COMMERCIAL/INDUSTRIAL INCENTIVE (8)",
      major_class == "9"  ~ "MULTI-FAMILY INCENTIVE (9)",
      major_class == "C"  ~ "COMMERCIAL/INDUSTRIAL REMEDIATION (C)",
      TRUE ~ "Unknown"
    )
  )

# Drop columns you don't need for the longitudinal rollups + remove excluded classes.
# Note: you’re filtering class codes like EX/RR/OA* which typically represent non-standard or exempt records.
Clean_Two <- Clean_One %>%
  select(
    -row_id,
    -neighborhood_code,
    -mailed_hie, -certified_hie, -board_hie,
    -mailed_tot, -mailed_bldg, -mailed_land,
    -certified_bldg, -certified_land,
    -board_bldg, -board_land,
    -township_code
  ) %>%
  filter(!class %in% c("EX", "RR", "OA1", "OA2", "OA3"))

# -----------------------------
# PART 2 — Build consecutive year-pair datasets (Clean_09_10 ... Clean_23_24)
# -----------------------------

# This function:
#   - builds consecutive year pairs (2009-2010 ... 2023-2024)
#   - for each pair, keeps only PINs present in BOTH years (semi_join)
#   - binds the two year subsets together into one long table
#   - writes each result to the global environment as Clean_YY_YY (optional but convenient)
make_year_pairs <- function(Clean_Two, start_year = 2009, end_year = 2024) {
  
  # Create consecutive pairs: (2009,2010), (2010,2011), ...
  year_pairs <- map2(
    start_year:(end_year - 1),
    (start_year + 1):end_year,
    ~ c(.x, .y)
  )
  
  # Process each pair into a named object
  result_list <- map(year_pairs, function(yrs) {
    y1 <- yrs[1]
    y2 <- yrs[2]
    
    # Split data by year
    data_y1 <- Clean_Two %>% filter(tax_year == y1)
    data_y2 <- Clean_Two %>% filter(tax_year == y2)
    
    # Keep only overlapping PINs so comparisons are apples-to-apples.
    # This prevents percent-change math from being distorted by adds/drops.
    df_y1_keep <- data_y1 %>% semi_join(data_y2, by = "pin")
    df_y2_keep <- data_y2 %>% semi_join(data_y1, by = "pin")
    
    # Stack both years back together
    merged <- bind_rows(df_y1_keep, df_y2_keep)
    
    # Name like "Clean_09_10"
    pair_name <- paste0("Clean_", substr(y1, 3, 4), "_", substr(y2, 3, 4))
    
    list(name = pair_name, data = merged)
  })
  
  # Convert to named list: $Clean_09_10, $Clean_10_11, ...
  result_named <- set_names(map(result_list, "data"), map_chr(result_list, "name"))
  
  # Optionally assign each element as a standalone object in the global environment
  # so later code can refer to Clean_09_10 directly.
  list2env(result_named, envir = .GlobalEnv)
  
  result_named
}

Cleaned_Pairs <- make_year_pairs(Clean_Two)

# -----------------------------
# PART 2B — Numeric coercion (per pair) for board_tot / certified_tot
# -----------------------------

# Some exports store totals as "$1,234" or "1,234" or even text.
# We use parse_number to strip out currency symbols/commas safely.
num_cols <- c("board_tot", "certified_tot")

Clean_09_10 <- Clean_09_10 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_10_11 <- Clean_10_11 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_11_12 <- Clean_11_12 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_12_13 <- Clean_12_13 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_13_14 <- Clean_13_14 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_14_15 <- Clean_14_15 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_15_16 <- Clean_15_16 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_16_17 <- Clean_16_17 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_17_18 <- Clean_17_18 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_18_19 <- Clean_18_19 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_19_20 <- Clean_19_20 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_20_21 <- Clean_20_21 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_21_22 <- Clean_21_22 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_22_23 <- Clean_22_23 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

Clean_23_24 <- Clean_23_24 %>%
  mutate(across(all_of(num_cols), ~ readr::parse_number(as.character(.x),
                                                        locale = readr::locale(grouping_mark = ",")
  )))

# -----------------------------
# PART 2C — Robust numeric parser for any leftovers
# -----------------------------

# This is a “last line of defense” parser:
# - strips everything except digits, minus, and decimal
# - converts to numeric

to_num <- function(x) {
  x_chr <- as.character(x)
  x_chr <- gsub("[^0-9.\\-]", "", x_chr)  # keep digits, dot, minus
  suppressWarnings(as.numeric(x_chr))
}

# -----------------------------
# PART 2D — One “worked example” for 09_10, then automate 10_11…23_24
# -----------------------------

# For each year pair we need stable “PIN-level attributes” to attach after pivoting wide.
# Why: once you pivot, you keep 1 row per PIN, so you want a single Class/Type/Township.
# If a PIN changes class or township between years, we flag conflicts for QC.
attrs_per_pin <- Clean_09_10 %>%
  arrange(desc(tax_year)) %>%     # prefer the most recent record when choosing "first()"
  group_by(pin) %>%
  summarise(
    Class                = dplyr::first(class),
    Parcel_Type          = dplyr::first(assessment_type),
    Township_Name        = dplyr::first(township_name),
    class_conflict       = dplyr::n_distinct(class) > 1,
    parcel_type_conflict = dplyr::n_distinct(assessment_type) > 1,
    township_conflict    = dplyr::n_distinct(township_name) > 1,
    .groups = "drop"
  )

# Pivot 09_10 wide:
# - create BOR_Total_2009 / BOR_Total_2010 and Cert_Total_2009 / Cert_Total_2010 columns
# - if duplicates exist for a PIN-year (rare but possible), values_fn = sum collapses them
# - fill missing with 0 to avoid NA propagation in group totals
Clean_09_10 <- Clean_09_10 %>%
  mutate(
    tax_year       = suppressWarnings(as.integer(tax_year)),
    board_tot      = to_num(board_tot),
    certified_tot  = to_num(certified_tot)
  ) %>%
  rename(BOR_Total = board_tot, Cert_Total = certified_tot) %>%
  pivot_wider(
    id_cols = pin,
    names_from = tax_year,
    values_from = c(BOR_Total, Cert_Total),
    names_sep = "_",
    values_fill = list(BOR_Total = 0, Cert_Total = 0),
    values_fn = list(BOR_Total = sum, Cert_Total = sum)
  ) %>%
  left_join(attrs_per_pin, by = "pin")

# -----------------------------
# PART 2E — Summaries and percent-change metrics for 09_10
# -----------------------------

# Class-level totals:
# These are total dollars of BOR and Cert for each class bucket, aggregated across all PINs.
Summary_Class_09 <- Clean_09_10 %>%
  group_by(Parcel_Type) %>%
  summarise(
    BOR_Total_09  = sum(BOR_Total_2009, na.rm = TRUE),
    BOR_Total_10  = sum(BOR_Total_2010, na.rm = TRUE),
    Cert_Total_09 = sum(Cert_Total_2009, na.rm = TRUE),
    Cert_Total_10 = sum(Cert_Total_2010, na.rm = TRUE),
    .groups = "drop"
  )

# Percent metrics:
# - Percent_Diff_Total compares *Cert end-year* to *BOR start-year*
#   (captures full-cycle movement across the annual roll)
# - Percent_Diff_Appeal compares *BOR end-year* to *BOR start-year*
#   (captures movement on the BOR side, relative to start baseline)
#
# Important: dividing by pmax(BOR_Total_09, 0) avoids negative/zero denominators.
Wider_Class_09 <- Summary_Class_09 %>%
  mutate(
    Percent_Diff_Total_2009_2010  = (Cert_Total_10 - BOR_Total_09) / pmax(BOR_Total_09, 0) * 100,
    Percent_Diff_Appeal_2009_2010 = (BOR_Total_10  - BOR_Total_09) / pmax(BOR_Total_09, 0) * 100
  )

# Township-level totals + percent metrics (same structure as class rollup)
Summary_Township_09 <- Clean_09_10 %>%
  group_by(Township_Name) %>%
  summarise(
    BOR_Total_09  = sum(BOR_Total_2009, na.rm = TRUE),
    BOR_Total_10  = sum(BOR_Total_2010, na.rm = TRUE),
    Cert_Total_09 = sum(Cert_Total_2009, na.rm = TRUE),
    Cert_Total_10 = sum(Cert_Total_2010, na.rm = TRUE),
    .groups = "drop"
  )

Wider_Township_09 <- Summary_Township_09 %>%
  mutate(
    Percent_Diff_Total_2009_2010  = (Cert_Total_10 - BOR_Total_09) / pmax(BOR_Total_09, 0) * 100,
    Percent_Diff_Appeal_2009_2010 = (BOR_Total_10  - BOR_Total_09) / pmax(BOR_Total_09, 0) * 100
  )

# -----------------------------
# PART 2F — Automate the same transformation for 10_11 … 23_24
# -----------------------------

# We loop over the start-year “short” values: 10, 11, ..., 23
# For each loop:
#   - build the object name: Clean_10_11, Clean_11_12, ...
#   - compute attrs_per_pin_* (QC flags)
#   - pivot wide into BOR_Total_YYYY / Cert_Total_YYYY
#   - build Summary_Class_* and Wider_Class_*
#   - build Summary_Township_* and Wider_Township_*
#
# NOTE: This uses eval(parse()) to generate code strings.
# 
# Comments clarify what each piece is doing.
year_pairs <- 10:23

for (start_year in year_pairs) {
  
  # Compute basic year identifiers for naming
  end_year    <- start_year + 1
  start_short <- sprintf("%02d", start_year %% 100)   # "10"
  end_short   <- sprintf("%02d", end_year %% 100)     # "11"
  start_full  <- 2000 + start_year                    # 2010
  end_full    <- 2000 + end_year                      # 2011
  
  # Object names that will be created/overwritten each iteration
  df_name       <- paste0("Clean_", start_short, "_", end_short)
  attr_name     <- paste0("attrs_per_pin_", start_short)
  summary_class <- paste0("Summary_Class_", start_short)
  wider_class   <- paste0("Wider_Class_", start_short)
  summary_town  <- paste0("Summary_Township_", start_short)
  wider_town    <- paste0("Wider_Township_", start_short)
  
  # Build + run the dynamic code chunk for this year pair
  eval(parse(text = glue::glue('
    # ----- PIN attributes (QC) for {df_name} -----
    {attr_name} <- {df_name} %>%
      arrange(desc(tax_year)) %>%
      group_by(pin) %>%
      summarise(
        Class                = dplyr::first(class),
        Parcel_Type          = dplyr::first(assessment_type),
        Township_Name        = dplyr::first(township_name),
        class_conflict       = dplyr::n_distinct(class) > 1,
        parcel_type_conflict = dplyr::n_distinct(assessment_type) > 1,
        township_conflict    = dplyr::n_distinct(township_name) > 1,
        .groups = "drop"
      )

    # ----- Pivot {df_name} wide (one row per PIN) -----
    {df_name} <- {df_name} %>%
      mutate(
        tax_year      = suppressWarnings(as.integer(tax_year)),
        board_tot     = to_num(board_tot),
        certified_tot = to_num(certified_tot)
      ) %>%
      rename(BOR_Total = board_tot, Cert_Total = certified_tot) %>%
      pivot_wider(
        id_cols = pin,
        names_from = tax_year,
        values_from = c(BOR_Total, Cert_Total),
        names_sep = "_",
        values_fill = list(BOR_Total = 0, Cert_Total = 0),
        values_fn = list(BOR_Total = sum, Cert_Total = sum)
      ) %>%
      left_join({attr_name}, by = "pin")

    # ----- CLASS totals for {start_full}-{end_full} -----
    {summary_class} <- {df_name} %>%
      group_by(Parcel_Type) %>%
      summarise(
        BOR_Total_{start_short}  = sum(.data[[paste0("BOR_Total_",  {start_full})]],  na.rm = TRUE),
        BOR_Total_{end_short}    = sum(.data[[paste0("BOR_Total_",  {end_full})]],    na.rm = TRUE),
        Cert_Total_{start_short} = sum(.data[[paste0("Cert_Total_", {start_full})]],  na.rm = TRUE),
        Cert_Total_{end_short}   = sum(.data[[paste0("Cert_Total_", {end_full})]],    na.rm = TRUE),
        .groups = "drop"
      )

    # Percent changes (CLASS)
    {wider_class} <- {summary_class} %>%
      mutate(
        Percent_Diff_Total_{start_full}_{end_full}  =
          ( .data[[paste0("Cert_Total_{end_short}")]] - .data[[paste0("BOR_Total_{start_short}")]] ) /
          pmax(.data[[paste0("BOR_Total_{start_short}")]], 0) * 100,
        Percent_Diff_Appeal_{start_full}_{end_full} =
          ( .data[[paste0("BOR_Total_{end_short}")]]  - .data[[paste0("BOR_Total_{start_short}")]] ) /
          pmax(.data[[paste0("BOR_Total_{start_short}")]], 0) * 100
      )

    # ----- TOWNSHIP totals for {start_full}-{end_full} -----
    {summary_town} <- {df_name} %>%
      group_by(Township_Name) %>%
      summarise(
        BOR_Total_{start_short}  = sum(.data[[paste0("BOR_Total_",  {start_full})]],  na.rm = TRUE),
        BOR_Total_{end_short}    = sum(.data[[paste0("BOR_Total_",  {end_full})]],    na.rm = TRUE),
        Cert_Total_{start_short} = sum(.data[[paste0("Cert_Total_", {start_full})]],  na.rm = TRUE),
        Cert_Total_{end_short}   = sum(.data[[paste0("Cert_Total_", {end_full})]],    na.rm = TRUE),
        .groups = "drop"
      )

    # Percent changes (TOWNSHIP)
    {wider_town} <- {summary_town} %>%
      mutate(
        Percent_Diff_Total_{start_full}_{end_full}  =
          ( .data[[paste0("Cert_Total_{end_short}")]] - .data[[paste0("BOR_Total_{start_short}")]] ) /
          pmax(.data[[paste0("BOR_Total_{start_short}")]], 0) * 100,
        Percent_Diff_Appeal_{start_full}_{end_full} =
          ( .data[[paste0("BOR_Total_{end_short}")]]  - .data[[paste0("BOR_Total_{start_short}")]] ) /
          pmax(.data[[paste0("BOR_Total_{start_short}")]], 0) * 100
      )
  ')))
}

# -----------------------------
# PART 3 — Export each year’s Wider_* summary tables
# -----------------------------

# Loop through 09..23 and export:
# - Wider_Class_YY  -> "YY_AV_Class.csv"
# - Wider_Township_YY -> "YY_AV_Township.csv"
#
# This produces one file per year-pair start (09 means 2009–2010 metrics, etc.).
for (year in 9:23) {
  yr <- sprintf("%02d", year)
  
  class_obj    <- paste0("Wider_Class_", yr)
  township_obj <- paste0("Wider_Township_", yr)
  
  if (exists(class_obj)) {
    write.csv(get(class_obj), paste0(yr, "_AV_Class.csv"), row.names = FALSE)
  }
  
  if (exists(township_obj)) {
    write.csv(get(township_obj), paste0(yr, "_AV_Township.csv"), row.names = FALSE)
  }
}

# -----------------------------
# PART 4 — Merge all Wider_* outputs across years (keep only percent-diff columns)
# -----------------------------

# Helper:
# - builds object names like "Wider_Class_09", "Wider_Class_10", ...
# - keeps only the ones that exist
# - returns them as a list you can purrr::map / reduce over
collect_existing <- function(prefix, years_chr) {
  nms <- paste0(prefix, years_chr)
  nms <- nms[vapply(nms, exists, logical(1))]
  if (length(nms) == 0) return(list())
  mget(nms, inherits = TRUE)
}

yrs_chr <- sprintf("%02d", 9:23)

# ----- Merge CLASS percent-change columns -----
wider_class_list <- collect_existing("Wider_Class_", yrs_chr)

# Keep only:
#   Parcel_Type + Percent_Diff_Total_YYYY_YYYY + Percent_Diff_Appeal_YYYY_YYYY
# This makes one “wide” table with all year-pair metrics as separate columns.
wider_class_trimmed <- purrr::map(
  wider_class_list,
  ~ .x %>% dplyr::select(
    Parcel_Type,
    dplyr::matches("^Percent_Diff_(Total|Appeal)_\\d{4}_\\d{4}$")
  )
)

Merged_Wider_Class_09_23 <- purrr::reduce(
  wider_class_trimmed,
  ~ dplyr::full_join(.x, .y, by = "Parcel_Type")
) %>%
  dplyr::arrange(Parcel_Type)

# ----- Merge TOWNSHIP percent-change columns -----
wider_town_list <- collect_existing("Wider_Township_", yrs_chr)

wider_town_trimmed <- purrr::map(
  wider_town_list,
  ~ .x %>% dplyr::select(
    Township_Name,
    dplyr::matches("^Percent_Diff_(Total|Appeal)_\\d{4}_\\d{4}$")
  )
)

Merged_Wider_Township_09_23 <- purrr::reduce(
  wider_town_trimmed,
  ~ dplyr::full_join(.x, .y, by = "Township_Name")
) %>%
  dplyr::arrange(Township_Name)

# Final merged exports (all years in one table)
write.csv(Merged_Wider_Class_09_23,    "Merged_Wider_Class_09_23.csv",    row.names = FALSE)
write.csv(Merged_Wider_Township_09_23, "Merged_Wider_Township_09_23.csv", row.names = FALSE)

# -----------------------------
# PART X — Global totals & percent changes per Clean_* pair (all parcels)
# -----------------------------

# This section produces:
# - Pair_Totals_AllYears: BOR and Cert totals for each consecutive year pair (overall, not grouped)
# - Pair_Percent_Change_AllYears: just the percent-change columns per pair (easy to chart)
pairs_tbl <- tibble(y1 = 2009:2023, y2 = 2010:2024)

compute_pair_totals <- function(df, y1, y2) {
  # Column names expected after pivot_wider:
  b1 <- paste0("BOR_Total_",  y1)
  b2 <- paste0("BOR_Total_",  y2)
  c1 <- paste0("Cert_Total_", y1)
  c2 <- paste0("Cert_Total_", y2)
  
  needed <- c(b1, b2, c1, c2)
  if (!all(needed %in% names(df))) return(NULL)
  
  tibble(
    Year_Pair        = sprintf("%d-%d", y1, y2),
    Year_Start       = y1,
    Year_End         = y2,
    BOR_Total_Start  = sum(df[[b1]], na.rm = TRUE),
    BOR_Total_End    = sum(df[[b2]], na.rm = TRUE),
    Cert_Total_Start = sum(df[[c1]], na.rm = TRUE),
    Cert_Total_End   = sum(df[[c2]], na.rm = TRUE)
  )
}

# For each pair:
# - locate the matching Clean_YY_YY object
# - compute totals if it exists
pair_totals_list <- pmap(pairs_tbl, function(y1, y2) {
  nm <- sprintf("Clean_%02d_%02d", y1 %% 100, y2 %% 100)  # "Clean_09_10"
  if (!exists(nm)) return(NULL)
  df <- get(nm, inherits = TRUE)
  compute_pair_totals(df, y1, y2)
})

Pair_Totals_AllYears <- bind_rows(compact(pair_totals_list)) %>%
  mutate(
    # Same two percent-change concepts, but now for the entire county dataset (not grouped)
    Percent_Diff_Total  = (Cert_Total_End - BOR_Total_Start) / pmax(BOR_Total_Start, 0) * 100,
    Percent_Diff_Appeal = (BOR_Total_End  - BOR_Total_Start) / pmax(BOR_Total_Start, 0) * 100
  )

Pair_Percent_Change_AllYears <- Pair_Totals_AllYears %>%
  select(Year_Pair, Percent_Diff_Total, Percent_Diff_Appeal) %>%
  arrange(Year_Pair)

write.csv(Pair_Totals_AllYears, "Pair_Totals_AllYears.csv", row.names = FALSE)
write.csv(Pair_Percent_Change_AllYears, "Pair_Percent_Change_AllYears.csv", row.names = FALSE)

# -----------------------------
# END
# -----------------------------