# Script to merge EM-DAT and World Bank GDP datasets
# This completes Step 1: Complete data merging between EM-DAT and World Bank datasets

library(tidyverse)
library(readxl)
library(readr)

cat("=== Starting Data Merging Process ===\n\n")

# ============================================================================
# Step 1: Load Disaster Data (EM-DAT)
# ============================================================================
cat("Step 1: Loading EM-DAT disaster data...\n")
disaster_file <- "emdat_disasters_2000_2024.xlsx"

if(!file.exists(disaster_file)) {
  stop("Error: Disaster data file not found: ", disaster_file)
}

disaster_raw <- read_excel(disaster_file)
cat("  ✓ Loaded", nrow(disaster_raw), "rows\n")
cat("  ✓ Columns:", ncol(disaster_raw), "\n\n")

# ============================================================================
# Step 2: Load GDP Data (World Bank)
# ============================================================================
cat("Step 2: Loading World Bank GDP data...\n")
gdp_file <- "wdi_gdp_per_capita.csv"

if(!file.exists(gdp_file)) {
  stop("Error: GDP data file not found: ", gdp_file)
}

gdp_raw <- read_csv(gdp_file, skip = 4, show_col_types = FALSE)
cat("  ✓ Loaded", nrow(gdp_raw), "rows\n\n")

# Load country metadata
metadata_country_file <- "API_NY.GDP.PCAP.CD_DS2_en_csv_v2_242568/Metadata_Country_API_NY.GDP.PCAP.CD_DS2_en_csv_v2_242568.csv"

if(file.exists(metadata_country_file)) {
  country_metadata <- read_csv(metadata_country_file, show_col_types = FALSE)
  cat("  ✓ Loaded country metadata for", nrow(country_metadata), "countries\n\n")
} else {
  cat("  ⚠ Warning: Country metadata file not found. Continuing without metadata.\n\n")
  country_metadata <- NULL
}

# ============================================================================
# Step 3: Identify EM-DAT Column Names
# ============================================================================
cat("Step 3: Identifying EM-DAT column structure...\n")

# Helper function to find columns
find_col <- function(data, patterns) {
  for(pattern in patterns) {
    matches <- names(data)[grepl(pattern, names(data), ignore.case = TRUE)]
    if(length(matches) > 0) return(matches[1])
  }
  return(NA)
}

country_col <- find_col(disaster_raw, c("^Country$", "Country Name", "CountryName", "Country.*Name"))
iso_col <- find_col(disaster_raw, c("^ISO$", "ISO Code", "ISOCode", "ISO3", "ISO.*Code"))
year_col <- find_col(disaster_raw, c("^Year$", "Start Year", "StartYear", "Year Start", "Year.*Start"))
type_col <- find_col(disaster_raw, c("Disaster Type", "DisasterType", "Disaster Subtype", "DisasterSubtype", "Disaster Group", "DisasterGroup"))
affected_col <- find_col(disaster_raw, c("Total Affected", "TotalAffected", "No Affected", "NoAffected", "Total.*Affected", "Affected"))
damage_col <- find_col(disaster_raw, c("Total Damage", "TotalDamage", "Total.*Damage.*US", "Economic Damage", "Damage.*US"))

cat("  Identified columns:\n")
cat("    Country:", ifelse(is.na(country_col), "NOT FOUND", country_col), "\n")
cat("    ISO:", ifelse(is.na(iso_col), "NOT FOUND", iso_col), "\n")
cat("    Year:", ifelse(is.na(year_col), "NOT FOUND", year_col), "\n")
cat("    Disaster Type:", ifelse(is.na(type_col), "NOT FOUND", type_col), "\n")
cat("    People Affected:", ifelse(is.na(affected_col), "NOT FOUND", affected_col), "\n")
cat("    Damage:", ifelse(is.na(damage_col), "NOT FOUND", damage_col), "\n\n")

# ============================================================================
# Step 4: Clean Disaster Data
# ============================================================================
cat("Step 4: Cleaning disaster data...\n")

# Build selection and rename mapping
cols_to_select <- c()
rename_map <- c()

if(!is.na(country_col)) {
  cols_to_select <- c(cols_to_select, country_col)
  rename_map <- c(rename_map, "Country" = country_col)
}
if(!is.na(iso_col)) {
  cols_to_select <- c(cols_to_select, iso_col)
  rename_map <- c(rename_map, "ISO" = iso_col)
}
if(!is.na(year_col)) {
  cols_to_select <- c(cols_to_select, year_col)
  rename_map <- c(rename_map, "Year" = year_col)
}
if(!is.na(type_col)) {
  cols_to_select <- c(cols_to_select, type_col)
  rename_map <- c(rename_map, "Disaster_Type" = type_col)
}
if(!is.na(affected_col)) {
  cols_to_select <- c(cols_to_select, affected_col)
  rename_map <- c(rename_map, "People_Affected" = affected_col)
}
if(!is.na(damage_col)) {
  cols_to_select <- c(cols_to_select, damage_col)
  rename_map <- c(rename_map, "Damage_USD" = damage_col)
}

if(length(cols_to_select) == 0) {
  stop("Error: Could not identify required columns in EM-DAT data. Please check column names manually.")
}

disaster_clean <- disaster_raw %>%
  select(all_of(cols_to_select)) %>%
  rename(!!!rename_map) %>%
  mutate(
    Year = as.numeric(Year),
    People_Affected = as.numeric(gsub(",", "", as.character(People_Affected))),
    Damage_USD = if("Damage_USD" %in% names(.)) {
      # Handle damage in '000 US$ format
      damage_str <- gsub(",", "", gsub("'000", "", as.character(Damage_USD)))
      as.numeric(damage_str) * 1000
    } else NA_real_,
    ISO = if("ISO" %in% names(.)) toupper(strtrim(ISO, 3)) else NA_character_,
    Disaster_Type = if("Disaster_Type" %in% names(.)) str_trim(as.character(Disaster_Type)) else NA_character_
  ) %>%
  filter(Year >= 2000, Year <= 2024, !is.na(Year)) %>%
  filter(!is.na(People_Affected), People_Affected > 0) %>%
  filter(!grepl("aggregate|region|Region|world|World", Country, ignore.case = TRUE))

cat("  ✓ Cleaned disaster data:", nrow(disaster_clean), "events\n")
cat("  ✓ Unique countries:", n_distinct(disaster_clean$ISO, na.rm = TRUE), "\n")
cat("  ✓ Year range:", min(disaster_clean$Year, na.rm = TRUE), "-", max(disaster_clean$Year, na.rm = TRUE), "\n\n")

# ============================================================================
# Step 5: Reshape GDP Data to Long Format
# ============================================================================
cat("Step 5: Reshaping GDP data to long format...\n")

year_cols <- as.character(2000:2024)

gdp_long <- gdp_raw %>%
  select(`Country Name`, `Country Code`, all_of(year_cols)) %>%
  pivot_longer(
    cols = all_of(year_cols),
    names_to = "Year",
    values_to = "GDP_Per_Capita"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    GDP_Per_Capita = as.numeric(GDP_Per_Capita),
    Country_Code = `Country Code`
  ) %>%
  filter(!is.na(GDP_Per_Capita), Year >= 2000, Year <= 2024, GDP_Per_Capita > 0) %>%
  filter(!grepl("aggregate|region|Region|world|World|income|Income", `Country Name`, ignore.case = TRUE)) %>%
  select(Country_Code, Country_Name = `Country Name`, Year, GDP_Per_Capita)

cat("  ✓ Reshaped GDP data:", nrow(gdp_long), "country-year observations\n")
cat("  ✓ Unique countries:", n_distinct(gdp_long$Country_Code), "\n\n")

# ============================================================================
# Step 6: Merge GDP with Country Metadata
# ============================================================================
cat("Step 6: Merging GDP data with country metadata...\n")

if(!is.null(country_metadata)) {
  gdp_with_metadata <- gdp_long %>%
    left_join(
      country_metadata %>%
        select(Country_Code = `Country Code`,
               Region,
               IncomeGroup,
               Country_Name_Meta = TableName),
      by = "Country_Code"
    ) %>%
    filter(!is.na(Region))  # Remove aggregates
  
  cat("  ✓ Merged with metadata\n")
  cat("  ✓ Rows with region:", sum(!is.na(gdp_with_metadata$Region)), "\n")
  cat("  ✓ Rows with income group:", sum(!is.na(gdp_with_metadata$IncomeGroup)), "\n\n")
} else {
  gdp_with_metadata <- gdp_long
  cat("  ⚠ Continuing without metadata\n\n")
}

# ============================================================================
# Step 7: Merge Disaster Data with GDP Data
# ============================================================================
cat("Step 7: Merging disaster data with GDP data...\n")

# Strategy 1: Merge by ISO/Country Code and Year
final_data <- disaster_clean %>%
  left_join(
    gdp_with_metadata,
    by = c("ISO" = "Country_Code", "Year" = "Year")
  )

# Check match rate
matched <- sum(!is.na(final_data$GDP_Per_Capita))
total <- nrow(final_data)
match_rate <- round(100 * matched / total, 1)

cat("  Initial merge results:\n")
cat("    Total disaster events:", total, "\n")
cat("    Successfully matched:", matched, "\n")
cat("    Match rate:", match_rate, "%\n")

# Strategy 2: If match rate is low, try country name matching
if(match_rate < 80 && "Country" %in% names(final_data)) {
  cat("\n  Attempting country name matching for unmatched cases...\n")
  
  unmatched <- final_data %>%
    filter(is.na(GDP_Per_Capita)) %>%
    select(-GDP_Per_Capita, -Country_Name, -Region, -IncomeGroup, -Country_Name_Meta)
  
  if(nrow(unmatched) > 0) {
    # Try matching by country name (case-insensitive, partial match)
    unmatched_matched <- unmatched %>%
      mutate(Country_Lower = tolower(Country)) %>%
      left_join(
        gdp_with_metadata %>%
          mutate(Country_Name_Lower = tolower(Country_Name)),
        by = "Year"
      ) %>%
      filter(Country_Lower == Country_Name_Lower | 
             grepl(Country_Lower, Country_Name_Lower, fixed = TRUE) |
             grepl(Country_Name_Lower, Country_Lower, fixed = TRUE)) %>%
      select(-Country_Lower, -Country_Name_Lower) %>%
      group_by(across(c(-GDP_Per_Capita, -Country_Name, -Region, -IncomeGroup, -Country_Name_Meta))) %>%
      slice(1) %>%
      ungroup()
    
    # Combine matched and newly matched
    matched_data <- final_data %>%
      filter(!is.na(GDP_Per_Capita))
    
    final_data <- bind_rows(matched_data, unmatched_matched)
    
    matched_after <- sum(!is.na(final_data$GDP_Per_Capita))
    cat("    Matched after name matching:", matched_after, "\n")
    cat("    Improved match rate:", round(100 * matched_after / total, 1), "%\n")
  }
}

# ============================================================================
# Step 8: Create Final Analytical Dataset
# ============================================================================
cat("\nStep 8: Creating final analytical dataset...\n")

analytical_data <- final_data %>%
  filter(
    !is.na(People_Affected),
    !is.na(GDP_Per_Capita),
    People_Affected > 0,
    GDP_Per_Capita > 0,
    !is.na(Disaster_Type)
  ) %>%
  mutate(
    People_Affected_Log = log(People_Affected + 1),
    GDP_Per_Capita_Log = log(GDP_Per_Capita),
    Damage_USD_Log = if("Damage_USD" %in% names(.) && !all(is.na(Damage_USD))) {
      ifelse(!is.na(Damage_USD) & Damage_USD > 0, log(Damage_USD + 1), NA)
    } else NA_real_,
    Disaster_Type = as.factor(Disaster_Type),
    IncomeGroup = if("IncomeGroup" %in% names(.)) as.factor(IncomeGroup) else factor(NA),
    Region = if("Region" %in% names(.)) as.factor(Region) else factor(NA)
  ) %>%
  filter(
    is.finite(People_Affected_Log),
    is.finite(GDP_Per_Capita_Log)
  )

cat("  ✓ Final analytical dataset created\n")
cat("    Total observations:", nrow(analytical_data), "\n")
cat("    Unique countries:", n_distinct(analytical_data$ISO, na.rm = TRUE), "\n")
cat("    Unique disaster types:", n_distinct(analytical_data$Disaster_Type), "\n")
cat("    Year range:", min(analytical_data$Year, na.rm = TRUE), "-", max(analytical_data$Year, na.rm = TRUE), "\n\n")

# ============================================================================
# Step 9: Save Merged Dataset
# ============================================================================
cat("Step 9: Saving merged dataset...\n")

# Save as CSV
write_csv(analytical_data, "merged_disaster_gdp_data.csv")
cat("  ✓ Saved as CSV: merged_disaster_gdp_data.csv\n")

# Save as RDS (preserves data types)
saveRDS(analytical_data, "merged_disaster_gdp_data.rds")
cat("  ✓ Saved as RDS: merged_disaster_gdp_data.rds\n\n")

# ============================================================================
# Summary
# ============================================================================
cat("=== MERGING COMPLETE ===\n\n")
cat("Summary:\n")
cat("  Original disaster events:", nrow(disaster_raw), "\n")
cat("  After cleaning:", nrow(disaster_clean), "\n")
cat("  Final merged dataset:", nrow(analytical_data), "\n")
cat("  Match rate:", round(100 * nrow(analytical_data) / nrow(disaster_clean), 1), "%\n\n")

cat("Files created:\n")
cat("  - merged_disaster_gdp_data.csv\n")
cat("  - merged_disaster_gdp_data.rds\n\n")

cat("✓ Step 1 COMPLETE: Data merging between EM-DAT and World Bank datasets\n")

