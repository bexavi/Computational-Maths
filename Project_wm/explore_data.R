# Quick script to explore EM-DAT data structure
# Run this first to identify column names before running the full analysis

library(readxl)
library(tidyverse)

# Load EM-DAT data
disaster_file <- "emdat_disasters_2000_2024.xlsx"

if(file.exists(disaster_file)) {
  cat("Loading EM-DAT data...\n")
  disaster_data <- read_excel(disaster_file, n_max = 100)
  
  cat("\n=== Column Names ===\n")
  print(names(disaster_data))
  
  cat("\n=== First Few Rows ===\n")
  print(head(disaster_data, 3))
  
  cat("\n=== Data Summary ===\n")
  cat("Total rows in file:", nrow(read_excel(disaster_file)), "\n")
  cat("Columns:", ncol(disaster_data), "\n")
  
  cat("\n=== Column Types ===\n")
  print(sapply(disaster_data, class))
  
  # Try to identify key columns
  cat("\n=== Potential Key Columns ===\n")
  cat("Country columns:\n")
  print(names(disaster_data)[grepl("country|Country|ISO|iso", names(disaster_data), ignore.case = TRUE)])
  
  cat("\nYear columns:\n")
  print(names(disaster_data)[grepl("year|Year", names(disaster_data), ignore.case = TRUE)])
  
  cat("\nDisaster type columns:\n")
  print(names(disaster_data)[grepl("type|Type|disaster|Disaster|subtype|Subtype", names(disaster_data), ignore.case = TRUE)])
  
  cat("\nAffected columns:\n")
  print(names(disaster_data)[grepl("affected|Affected|total.*affected", names(disaster_data), ignore.case = TRUE)])
  
  cat("\nDamage columns:\n")
  print(names(disaster_data)[grepl("damage|Damage|total.*damage|economic", names(disaster_data), ignore.case = TRUE)])
  
} else {
  cat("Error: File not found:", disaster_file, "\n")
}

