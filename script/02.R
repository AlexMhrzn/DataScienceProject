getwd()
# ==============================================================================
# PIPELINE STAGE 2: DATA CLEANING, NORMALIZATION, AND SQLite STORAGE
# Author: Alex Maharjan
# File: task2_data_cleaning.R
# ==============================================================================

library(data.table)
library(DBI)
library(RSQLite)

# ------------------------------------------------------------------------------
# 1. Helper Functions & Initial Verification
# ------------------------------------------------------------------------------
format_postcode <- function(pc_vec) {
  if (is.null(pc_vec)) return(NA_character_)
  toupper(gsub("[^A-Za-z0-9]", "", as.character(pc_vec)))
}

cat(">>> Initializing Data Standardisation & Database Construction...\n")

# Verify prerequisites exist in the working environment
required_data_objects <- c(
  "postcode_lookup", "housing_raw", "broadband_speed", 
  "crime_raw", "schools_info_raw", "schools_ks4_raw"
)

missing_entities <- required_data_objects[!sapply(required_data_objects, exists)]

if (length(missing_entities) > 0) {
  stop(sprintf(
    "Missing dependency objects in memory:\n - %s\nPlease execute Task 1 beforehand.",
    paste(missing_entities, collapse = "\n - ")
  ))
}

# Define target spatial boundaries
target_districts <- c(
  "Norwich", "Broadland", "South Norfolk", "Great Yarmouth", 
  "King's Lynn and West Norfolk", "Breckland",
  "Ipswich", "East Suffolk", "Babergh", "Mid Suffolk", "West Suffolk"
)

# Ensure source inputs are data.tables
setDT(postcode_lookup)
setDT(housing_raw)
setDT(broadband_speed)
setDT(crime_raw)
setDT(schools_info_raw)
setDT(schools_ks4_raw)

# ------------------------------------------------------------------------------
# 2. Process Spatial Postcode Table
# ------------------------------------------------------------------------------
cat("Processing Postcode Directory...\n")

pc_col <- if ("pcds" %in% names(postcode_lookup)) "pcds" else "pcd"
lsoa_col <- grep("lsoa21cd|lsoa11cd|lsoa_code", names(postcode_lookup), ignore.case = TRUE, value = TRUE)[1]
msoa_col <- grep("msoa21cd|msoa11cd|msoa_code", names(postcode_lookup), ignore.case = TRUE, value = TRUE)[1]
dist_cd_col <- grep("ladcd|district_code", names(postcode_lookup), ignore.case = TRUE, value = TRUE)[1]
dist_nm_col <- grep("ladnm|district_name", names(postcode_lookup), ignore.case = TRUE, value = TRUE)[1]

postcode_clean <- data.table(
  pcd_clean     = format_postcode(postcode_lookup[[pc_col]]),
  postcode_raw  = postcode_lookup[[pc_col]],
  district_code = postcode_lookup[[dist_cd_col]],
  district_name = postcode_lookup[[dist_nm_col]],
  lsoa_code     = postcode_lookup[[lsoa_col]],
  msoa_code     = postcode_lookup[[msoa_col]]
)

# Remove invalid keys and deduplicate
postcode_clean <- postcode_clean[!is.na(pcd_clean) & pcd_clean != ""]
postcode_clean <- unique(postcode_clean, by = "pcd_clean")

# Filter target geographic regions
postcode_target <- postcode_clean[district_name %in% target_districts]

# ------------------------------------------------------------------------------
# 3. Towns Reference Entity Construction
# ------------------------------------------------------------------------------
cat("Constructing Towns Reference Model...\n")

towns_df <- data.table(
  town_id   = 1:8,
  town_name = c("Norwich", "King's Lynn", "Great Yarmouth", "Thetford", 
                "Ipswich", "Bury St Edmunds", "Lowestoft", "Haverhill"),
  county    = c("Norfolk", "Norfolk", "Norfolk", "Norfolk", 
                "Suffolk", "Suffolk", "Suffolk", "Suffolk")
)

# ------------------------------------------------------------------------------
# 4. Process Property Sales Transactions
# ------------------------------------------------------------------------------
cat("Standardising Housing Market Data...\n")

h_names <- names(housing_raw)
p_col <- if ("price" %in% tolower(h_names)) h_names[tolower(h_names) == "price"] else "V2"
d_col <- if ("date" %in% tolower(h_names)) h_names[tolower(h_names) == "date"] else "V3"
pc_col_h <- if ("postcode" %in% tolower(h_names)) h_names[tolower(h_names) == "postcode"] else "V4"
t_col <- if ("property_type" %in% tolower(h_names)) h_names[tolower(h_names) == "property_type"] else "V5"

housing_clean <- data.table(
  price         = as.numeric(housing_raw[[p_col]]),
  date          = as.Date(housing_raw[[d_col]]),
  postcode      = housing_raw[[pc_col_h]],
  property_type = housing_raw[[t_col]],
  pcd_clean     = format_postcode(housing_raw[[pc_col_h]])
)

# Filter criteria: price threshold and spatial inner join
housing_clean <- housing_clean[!is.na(price) & price >= 10000]
housing_clean <- merge(
  housing_clean, 
  unique(postcode_target[, .(pcd_clean, district_name)], by = "pcd_clean"), 
  by = "pcd_clean", 
  all.x = FALSE
)

# ------------------------------------------------------------------------------
# 5. Process Infrastructure Broadband Metrics
# ------------------------------------------------------------------------------
cat("Standardising Telecommunications Data...\n")

b_names <- names(broadband_speed)
bb_pc  <- grep("postcode|pcd", b_names, ignore.case = TRUE, value = TRUE)[1]
bb_avg <- grep("average download|avg_download", b_names, ignore.case = TRUE, value = TRUE)[1]
bb_max <- grep("maximum download|max_download", b_names, ignore.case = TRUE, value = TRUE)[1]

broadband_clean <- data.table(
  pcd_clean          = format_postcode(broadband_speed[[bb_pc]]),
  avg_download_speed = as.numeric(broadband_speed[[bb_avg]]),
  max_download_speed = as.numeric(broadband_speed[[bb_max]])
)

broadband_clean <- broadband_clean[!is.na(avg_download_speed)]
broadband_clean <- merge(
  broadband_clean, 
  unique(postcode_target[, .(pcd_clean, district_name)], by = "pcd_clean"), 
  by = "pcd_clean", 
  all.x = FALSE
)

# ------------------------------------------------------------------------------
# 6. Process Crime Incidents
# ------------------------------------------------------------------------------
cat("Standardising Law Enforcement Records...\n")

lsoa_district_map <- unique(
  postcode_target[!is.na(lsoa_code) & lsoa_code != "", .(lsoa_code, district_name)], 
  by = "lsoa_code"
)

c_names <- names(crime_raw)
c_id   <- grep("crime id|crime_id", c_names, ignore.case = TRUE, value = TRUE)[1]
c_mth  <- grep("month", c_names, ignore.case = TRUE, value = TRUE)[1]
c_lsoa <- grep("lsoa code|lsoa_code", c_names, ignore.case = TRUE, value = TRUE)[1]
c_type <- grep("crime type|crime_type", c_names, ignore.case = TRUE, value = TRUE)[1]

crime_clean <- data.table(
  crime_id   = crime_raw[[c_id]],
  month      = crime_raw[[c_mth]],
  lsoa_code  = crime_raw[[c_lsoa]],
  crime_type = crime_raw[[c_type]]
)

crime_clean <- crime_clean[!is.na(crime_id) & crime_id != ""]
crime_clean <- merge(crime_clean, lsoa_district_map, by = "lsoa_code", all.x = FALSE)
crime_clean <- unique(crime_clean, by = "crime_id")

# ------------------------------------------------------------------------------
# 7. Process Education Records & Attainment Data
# ------------------------------------------------------------------------------
cat("Standardising Educational Records...\n")

s_names <- names(schools_info_raw)
s_urn <- grep("urn", s_names, ignore.case = TRUE, value = TRUE)[1]
s_sch <- grep("schname|school_name", s_names, ignore.case = TRUE, value = TRUE)[1]
s_pcd <- grep("postcode|pcd", s_names, ignore.case = TRUE, value = TRUE)[1]
s_ofs <- grep("ofstedrating|ofsted_rating", s_names, ignore.case = TRUE, value = TRUE)[1]

schools_info_clean <- data.table(
  urn           = schools_info_raw[[s_urn]],
  school_name   = schools_info_raw[[s_sch]],
  postcode      = schools_info_raw[[s_pcd]],
  ofsted_rating = as.numeric(schools_info_raw[[s_ofs]]),
  academic_year = schools_info_raw[["academic_year"]],
  pcd_clean     = format_postcode(schools_info_raw[[s_pcd]])
)

schools_info_clean <- schools_info_clean[!is.na(pcd_clean) & pcd_clean != ""]
schools_info_clean <- unique(schools_info_clean, by = c("urn", "academic_year"))

k_names <- names(schools_ks4_raw)
k_urn  <- grep("urn", k_names, ignore.case = TRUE, value = TRUE)[1]
k_att8 <- grep("att8scr|attainment8", k_names, ignore.case = TRUE, value = TRUE)[1]

schools_ks4_clean <- data.table(
  urn           = schools_ks4_raw[[k_urn]],
  attainment8   = as.numeric(schools_ks4_raw[[k_att8]]),
  academic_year = schools_ks4_raw[["academic_year"]]
)

schools_ks4_clean <- schools_ks4_clean[!is.na(attainment8)]
schools_ks4_clean <- unique(schools_ks4_clean, by = c("urn", "academic_year"))

# Combine directory and performance tables
schools_clean <- merge(
  schools_info_clean, 
  schools_ks4_clean, 
  by = c("urn", "academic_year")
)
schools_clean <- merge(
  schools_clean, 
  unique(postcode_target[, .(pcd_clean, district_name)], by = "pcd_clean"), 
  by = "pcd_clean"
)
schools_clean <- unique(schools_clean, by = c("urn", "academic_year"))

# ------------------------------------------------------------------------------
# 8. Database Serialization & Indexing
# ------------------------------------------------------------------------------
database_name <- "property_investment.db"
cat(sprintf("Writing structured tables to SQLite database: '%s'...\n", database_name))

db_connection <- dbConnect(RSQLite::SQLite(), database_name)

# Export cleaned data frames to relational tables
dbWriteTable(db_connection, "Towns", towns_df, overwrite = TRUE)
dbWriteTable(db_connection, "PostcodeLookup", postcode_target, overwrite = TRUE)
dbWriteTable(db_connection, "Housing", housing_clean, overwrite = TRUE)
dbWriteTable(db_connection, "Crime", crime_clean, overwrite = TRUE)
dbWriteTable(db_connection, "Broadband", broadband_clean, overwrite = TRUE)
dbWriteTable(db_connection, "Schools", schools_clean, overwrite = TRUE)

# Build search indexes on primary foreign key columns
dbExecute(db_connection, "CREATE INDEX IF NOT EXISTS idx_housing_pcd ON Housing(pcd_clean)")
dbExecute(db_connection, "CREATE INDEX IF NOT EXISTS idx_housing_district ON Housing(district_name)")
dbExecute(db_connection, "CREATE INDEX IF NOT EXISTS idx_crime_lsoa ON Crime(lsoa_code)")
dbExecute(db_connection, "CREATE INDEX IF NOT EXISTS idx_crime_district ON Crime(district_name)")
dbExecute(db_connection, "CREATE INDEX IF NOT EXISTS idx_schools_pcd ON Schools(pcd_clean)")
dbExecute(db_connection, "CREATE INDEX IF NOT EXISTS idx_broadband_pcd ON Broadband(pcd_clean)")

# Output verification details
cat("\n", rep("=", 75), "\n", sep = "")
cat(" PIPELINE STAGE 2 EXECUTED SUCCESSFULLY\n")
cat(rep("=", 75), "\n", sep = "")
cat("Target Database Entities:\n")
print(dbListTables(db_connection))

cat("\nEntity Record Count Summary:\n")
cat(sprintf("%-20s : %d\n", "Towns",          dbGetQuery(db_connection, "SELECT COUNT(*) FROM Towns")[[1]]))
cat(sprintf("%-20s : %d\n", "PostcodeLookup", dbGetQuery(db_connection, "SELECT COUNT(*) FROM PostcodeLookup")[[1]]))
cat(sprintf("%-20s : %d\n", "Housing",        dbGetQuery(db_connection, "SELECT COUNT(*) FROM Housing")[[1]]))
cat(sprintf("%-20s : %d\n", "Crime",          dbGetQuery(db_connection, "SELECT COUNT(*) FROM Crime")[[1]]))
cat(sprintf("%-20s : %d\n", "Broadband",      dbGetQuery(db_connection, "SELECT COUNT(*) FROM Broadband")[[1]]))
cat(sprintf("%-20s : %d\n", "Schools",        dbGetQuery(db_connection, "SELECT COUNT(*) FROM Schools")[[1]]))
cat(rep("=", 75), "\n", sep = "")

dbDisconnect(db_connection)