# ==============================================================================
# PIPELINE STAGE 1: DATA INGESTION & ENVIRONMENT SETUP
# Author: Alex Maharjan
# ==============================================================================

# 1. Load Required Packages
library(data.table)
library(tidyverse)
library(fs)
library(stringr)

# Define Base Paths
project_root <- "C:/Users/aiden/Documents/Data Science Project"
setwd(project_root)

raw_data_path <- file.path(project_root, "Raw Data")

message(">>> Starting Data Ingestion Pipeline...")

# ------------------------------------------------------------------------------
# Helper Function: Batch Reader for Nested School Datasets
# ------------------------------------------------------------------------------
read_school_batch <- function(file_paths) {
  lapply(file_paths, function(path) {
    # Extract academic session (e.g., 2021-2022) from path string
    session_year <- str_extract(path, "\\d{4}-\\d{4}")
    
    dt <- fread(
      file = path, 
      colClasses = "character", 
      fill = TRUE, 
      showProgress = FALSE
    )
    dt[, academic_year := session_year]
    return(dt)
  }) %>% rbindlist(use.names = TRUE, fill = TRUE)
}

# ------------------------------------------------------------------------------
# 2. Ingest Spatial Postcode Data
# ------------------------------------------------------------------------------
message("Loading Postcode Mapping Matrix...")
postcode_lookup <- fread(
  file = file.path(raw_data_path, "postcode_lookup.csv"),
  colClasses = "character",
  showProgress = TRUE
)

# ------------------------------------------------------------------------------
# 3. Ingest Land Registry Property Sales (2021-2025)
# ------------------------------------------------------------------------------
message("Loading Housing Transaction Records...")
housing_path_list <- list.files(
  path = file.path(raw_data_path, "Housing"),
  pattern = "\\.csv$",
  full.names = TRUE
)

housing_raw <- rbindlist(
  lapply(housing_path_list, fread, colClasses = "character", showProgress = FALSE),
  use.names = TRUE,
  fill = TRUE
)

# ------------------------------------------------------------------------------
# 4. Ingest Norfolk & Suffolk Crime Statistics (2023-2026)
# ------------------------------------------------------------------------------
message("Loading Police Incident Logs...")
crime_path_list <- list.files(
  path = file.path(raw_data_path, "CrimeDataset"),
  pattern = ".*-(norfolk|suffolk)-street\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

crime_raw <- rbindlist(
  lapply(crime_path_list, fread, colClasses = "character", showProgress = FALSE),
  use.names = TRUE,
  fill = TRUE
)

# ------------------------------------------------------------------------------
# 5. Ingest Broadband Speed Metrics
# ------------------------------------------------------------------------------
message("Loading Broadband Performance Metrics...")
broadband_speed <- fread(
  file = file.path(raw_data_path, "BroadBandSpeed", "broadband_speed.csv"),
  colClasses = "character",
  showProgress = FALSE
)

# ------------------------------------------------------------------------------
# 6. Ingest DfE School Directory & Key Stage 4 Performance Metrics
# ------------------------------------------------------------------------------
message("Loading School Directory Data...")
school_directory_files <- list.files(
  path = file.path(raw_data_path, "school"),
  pattern = ".*_school_information\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
schools_info_raw <- read_school_batch(school_directory_files)

message("Loading School KS4 Performance Records...")
school_ks4_files <- list.files(
  path = file.path(raw_data_path, "school"),
  pattern = ".*_ks4final\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)
schools_ks4_raw <- read_school_batch(school_ks4_files)

# ------------------------------------------------------------------------------
# Execution Summary Report
# ------------------------------------------------------------------------------
cat("\n", rep("-", 60), "\n", sep = "")
cat(" DATA INGESTION VERIFICATION COMPLETE\n")
cat(rep("-", 60), "\n", sep = "")
cat(sprintf("%-25s : %d rows\n", "Postcode Lookup", nrow(postcode_lookup)))
cat(sprintf("%-25s : %d rows\n", "Housing Transactions", nrow(housing_raw)))
cat(sprintf("%-25s : %d rows\n", "Crime Dataset", nrow(crime_raw)))
cat(sprintf("%-25s : %d rows\n", "Broadband Speed", nrow(broadband_speed)))
cat(sprintf("%-25s : %d rows\n", "School Directory", nrow(schools_info_raw)))
cat(sprintf("%-25s : %d rows\n", "School KS4 Performance", nrow(schools_ks4_raw)))
cat(rep("-", 60), "\n", sep = "")