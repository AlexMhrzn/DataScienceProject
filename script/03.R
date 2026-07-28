# ==============================================================================
# PIPELINE STAGE 3: EXPLORATORY DATA ANALYSIS & STATISTICAL MODELING
# Author: Alex Maharjan
# File: task3_eda_modeling.R
# ==============================================================================

library(data.table)
library(DBI)
library(RSQLite)
library(ggplot2)
library(fmsb)       # For Radar Chart
library(scales)     # For plot axis formatting

# Define Base Paths
project_root <- "C:/Users/aiden/Documents/Data Science Project"
setwd(project_root)

# Ensure plot output directory exists
output_dir <- file.path(project_root, "plots")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

message(">>> Initializing Stage 3: EDA, Statistical Modeling, and Recommendation Pipeline...")

db_file <- file.path(project_root, "property_investment.db")

if (!file.exists(db_file)) {
  stop("Error: 'property_investment.db' not found. Run task2_data_cleaning.R first!")
}

# Ingest SQLite Database Tables
db_conn <- dbConnect(RSQLite::SQLite(), db_file)

housing_df <- setDT(dbReadTable(db_conn, "Housing"))
crime_df   <- setDT(dbReadTable(db_conn, "Crime"))
bb_df      <- setDT(dbReadTable(db_conn, "Broadband"))
schools_df <- setDT(dbReadTable(db_conn, "Schools"))
lookup_df  <- setDT(dbReadTable(db_conn, "PostcodeLookup"))

dbDisconnect(db_conn)

# Standardize column names
setnames(housing_df, tolower(names(housing_df)))
setnames(crime_df, tolower(names(crime_df)))
setnames(bb_df, tolower(names(bb_df)))
setnames(schools_df, tolower(names(schools_df)))
setnames(lookup_df, tolower(names(lookup_df)))

# County Mapping Lookup Table
county_map <- data.table(
  district_name = c("Norwich", "Broadland", "South Norfolk", "Great Yarmouth", 
                    "King's Lynn and West Norfolk", "Breckland",
                    "Ipswich", "East Suffolk", "Babergh", "Mid Suffolk", "West Suffolk"),
  county = c("Norfolk", "Norfolk", "Norfolk", "Norfolk", 
             "Norfolk", "Norfolk",
             "Suffolk", "Suffolk", "Suffolk", "Suffolk", "Suffolk")
)

# Enrich base datasets with County variable
housing_df <- merge(housing_df, county_map, by = "district_name", all.x = TRUE)
bb_df      <- merge(bb_df, county_map, by = "district_name", all.x = TRUE)
schools_df <- merge(schools_df, county_map, by = "district_name", all.x = TRUE)

if (!"district_name" %in% names(crime_df)) {
  lsoa_district_map <- unique(
    lookup_df[!is.na(lsoa_code) & lsoa_code != "", .(lsoa_code, district_name)],
    by = "lsoa_code"
  )
  crime_df <- merge(crime_df, lsoa_district_map, by = "lsoa_code", all.x = TRUE)
}
crime_df <- merge(crime_df, county_map, by = "district_name", all.x = TRUE)


# ==============================================================================
# 1. HOUSE PRICES VISUALIZATIONS
# ==============================================================================
message(">>> Generating House Price Visualizations...")

housing_df[, year := format(as.Date(date), "%Y")]
housing_2025 <- housing_df[year == "2025" & !is.na(county)]

# Boxplot: Norfolk
p1_a_norfolk <- ggplot(housing_2025[county == "Norfolk"], aes(x = district_name, y = price / 1000, fill = district_name)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 1, show.legend = FALSE) +
  scale_fill_brewer(palette = "Blues") +
  scale_y_log10(labels = label_dollar(prefix = "£", suffix = "k")) +
  theme_minimal() +
  labs(
    title = "House Price Distribution by District - Norfolk (2025)",
    x = "District",
    y = "Price (£ Thousands - Log Scale)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "01_house_price_norfolk_2025_boxplot.png"), plot = p1_a_norfolk, width = 8, height = 5, dpi = 300)

# Boxplot: Suffolk
p1_a_suffolk <- ggplot(housing_2025[county == "Suffolk"], aes(x = district_name, y = price / 1000, fill = district_name)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 1, show.legend = FALSE) +
  scale_fill_brewer(palette = "Oranges") +
  scale_y_log10(labels = label_dollar(prefix = "£", suffix = "k")) +
  theme_minimal() +
  labs(
    title = "House Price Distribution by District - Suffolk (2025)",
    x = "District",
    y = "Price (£ Thousands - Log Scale)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "01_house_price_suffolk_2025_boxplot.png"), plot = p1_a_suffolk, width = 8, height = 5, dpi = 300)

# Bar Charts: Mean Price by District
housing_bar_dist <- housing_2025[, .(mean_price = mean(price, na.rm = TRUE)), by = .(county, district_name)]

p1_b_norfolk <- ggplot(housing_bar_dist[county == "Norfolk"], aes(x = district_name, y = mean_price / 1000, fill = district_name)) +
  geom_col(show.legend = FALSE) +
  scale_fill_brewer(palette = "Blues") +
  geom_text(aes(label = paste0("£", round(mean_price / 1000, 1), "k")), vjust = -0.5, size = 3.5, fontface = "bold") +
  theme_minimal() +
  labs(
    title = "Average House Price by District - Norfolk (2025)",
    x = "District",
    y = "Mean Price (£ Thousands)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "02_house_price_norfolk_2025_barchart.png"), plot = p1_b_norfolk, width = 8, height = 5, dpi = 300)

p1_b_suffolk <- ggplot(housing_bar_dist[county == "Suffolk"], aes(x = district_name, y = mean_price / 1000, fill = district_name)) +
  geom_col(show.legend = FALSE) +
  scale_fill_brewer(palette = "Oranges") +
  geom_text(aes(label = paste0("£", round(mean_price / 1000, 1), "k")), vjust = -0.5, size = 3.5, fontface = "bold") +
  theme_minimal() +
  labs(
    title = "Average House Price by District - Suffolk (2025)",
    x = "District",
    y = "Mean Price (£ Thousands)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "02_house_price_suffolk_2025_barchart.png"), plot = p1_b_suffolk, width = 8, height = 5, dpi = 300)

# Longitudinal Trends
housing_trend_county <- housing_df[year %in% c("2021", "2022", "2023", "2024", "2025") & !is.na(county),
                                   .(mean_price = mean(price, na.rm = TRUE)), by = .(county, year)]

p1_c <- ggplot(housing_trend_county, aes(x = year, y = mean_price / 1000, color = county, group = county)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  theme_minimal() +
  labs(
    title = "Mean House Price Trends (2021 - 2025)",
    x = "Year",
    y = "Mean Price (£ Thousands)",
    color = "County"
  ) +
  scale_color_manual(values = c("Norfolk" = "#2B5C8F", "Suffolk" = "#D97724"))

ggsave(file.path(output_dir, "03_house_price_county_trends.png"), plot = p1_c, width = 8, height = 5, dpi = 300)


# ==============================================================================
# 2. BROADBAND SPEED VISUALIZATIONS
# ==============================================================================
message(">>> Generating Broadband Visualizations...")

p2_a_norfolk <- ggplot(bb_df[county == "Norfolk" & !is.na(district_name)], aes(x = district_name, y = avg_download_speed, fill = district_name)) +
  geom_boxplot(alpha = 0.7, show.legend = FALSE) +
  scale_fill_brewer(palette = "YlGnBu") +
  theme_minimal() +
  labs(
    title = "Average Download Speed by District - Norfolk",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "04_broadband_speed_norfolk_boxplot.png"), plot = p2_a_norfolk, width = 8, height = 5, dpi = 300)

p2_a_suffolk <- ggplot(bb_df[county == "Suffolk" & !is.na(district_name)], aes(x = district_name, y = avg_download_speed, fill = district_name)) +
  geom_boxplot(alpha = 0.7, show.legend = FALSE) +
  scale_fill_brewer(palette = "YlOrRd") +
  theme_minimal() +
  labs(
    title = "Average Download Speed by District - Suffolk",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "04_broadband_speed_suffolk_boxplot.png"), plot = p2_a_suffolk, width = 8, height = 5, dpi = 300)

# Melt broadband metrics for comparative plot
bb_summary <- bb_df[!is.na(district_name), .(
  Avg_Speed = mean(avg_download_speed, na.rm = TRUE),
  Max_Speed = mean(max_download_speed, na.rm = TRUE)
), by = district_name]

bb_summary_long <- melt(
  bb_summary, 
  id.vars = "district_name", 
  variable.name = "Speed_Type", 
  value.name = "Speed_Value"
)

p2_b <- ggplot(bb_summary_long, aes(x = district_name, y = Speed_Value, fill = Speed_Type)) +
  geom_col(position = "stack") +
  theme_minimal() +
  labs(
    title = "Average and Maximum Download Speeds by District",
    x = "District / Town",
    y = "Speed (Mbit/s)",
    fill = "Metric"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_fill_manual(values = c("Avg_Speed" = "#2A9D8F", "Max_Speed" = "#E76F51"))

ggsave(file.path(output_dir, "05_broadband_avg_vs_max.png"), plot = p2_b, width = 9, height = 5, dpi = 300)


# ==============================================================================
# 3. CRIME VISUALIZATIONS (BURGLARY & PUBLIC ORDER)
# ==============================================================================
message(">>> Generating Crime Visualizations (Burglary & Public Order)...")

# Burglary Analysis
burglary_2024 <- crime_df[crime_type == "Burglary" & substr(month, 1, 4) == "2024" & !is.na(district_name)]
burglary_lsoa_counts <- burglary_2024[, .(n = .N), by = .(lsoa_code, district_name, county)]

p3_a <- ggplot(burglary_lsoa_counts, aes(x = district_name, y = n, fill = county)) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(
    title = "Burglary Incident Distribution by LSOA (2024)",
    x = "District / Town",
    y = "Incidents per LSOA",
    fill = "County"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_fill_manual(values = c("Norfolk" = "#2B5C8F", "Suffolk" = "#D97724"))

ggsave(file.path(output_dir, "06_burglary_crime_boxplot.png"), plot = p3_a, width = 9, height = 5, dpi = 300)

# Radar Chart for Burglary (June 2024)
burglary_june2024 <- crime_df[
  crime_type == "Burglary" & month == "2024-06" & !is.na(district_name),
  .(count = .N), 
  by = district_name
]
burglary_june2024[, rate_per_10k := (count / 60000) * 10000]

radar_df <- as.data.frame(t(burglary_june2024[, .(rate_per_10k)]))
colnames(radar_df) <- burglary_june2024$district_name

max_val <- max(radar_df) + 1
min_val <- 0
radar_prepared <- rbind(rep(max_val, ncol(radar_df)), rep(min_val, ncol(radar_df)), radar_df)

png(file.path(output_dir, "07_burglary_crime_radar.png"), width = 800, height = 600, res = 100)
radarchart(
  radar_prepared,
  axistype = 1,
  pcol = "#2B5C8F",
  pfcol = rgb(0.17, 0.36, 0.56, 0.4),
  plwd = 2,
  cglcol = "grey",
  cglty = 1,
  axislabcol = "grey",
  caxislabels = seq(0, round(max_val), length.out = 5),
  title = "Burglary Rate per 10,000 Population (June 2024)"
)
dev.off()

# Public Order Trend Line
public_order_crimes <- crime_df[
  crime_type %in% c("Public order", "Public order offences") & !is.na(county),
  .(offence_count = .N),
  by = .(county, month)
]

p3_c <- ggplot(public_order_crimes, aes(x = month, y = offence_count, color = county, group = county)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.5) +
  theme_minimal() +
  labs(
    title = "Monthly Public Order Offence Trends",
    x = "Month",
    y = "Incident Count",
    color = "County"
  ) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, size = 7)) +
  scale_color_manual(values = c("Norfolk" = "#2B5C8F", "Suffolk" = "#D97724"))

ggsave(file.path(output_dir, "08_public_order_crime_trends.png"), plot = p3_c, width = 10, height = 5, dpi = 300)


# ==============================================================================
# 4. SCHOOLS VISUALIZATIONS
# ==============================================================================
message(">>> Generating School Performance Visualizations...")

schools_2024_2025 <- schools_df[academic_year %in% c("2024-2025", "2024-25") & !is.na(county)]

p4_a_norfolk <- ggplot(schools_2024_2025[county == "Norfolk"], aes(x = district_name, y = attainment8, fill = district_name)) +
  geom_boxplot(alpha = 0.7, show.legend = FALSE) +
  scale_fill_brewer(palette = "Purples") +
  theme_minimal() +
  labs(
    title = "Attainment 8 Score Distribution by District - Norfolk (2024-2025)",
    x = "District",
    y = "Attainment 8 Score"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "09_schools_attainment8_norfolk_2024_2025_boxplot.png"), plot = p4_a_norfolk, width = 8, height = 5, dpi = 300)

p4_a_suffolk <- ggplot(schools_2024_2025[county == "Suffolk"], aes(x = district_name, y = attainment8, fill = district_name)) +
  geom_boxplot(alpha = 0.7, show.legend = FALSE) +
  scale_fill_brewer(palette = "PuRd") +
  theme_minimal() +
  labs(
    title = "Attainment 8 Score Distribution by District - Suffolk (2024-2025)",
    x = "District",
    y = "Attainment 8 Score"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "09_schools_attainment8_suffolk_2024_2025_boxplot.png"), plot = p4_a_suffolk, width = 8, height = 5, dpi = 300)

school_trends_dist <- schools_df[
  !is.na(county) & !is.na(district_name) & !is.na(academic_year),
  .(mean_attainment = mean(attainment8, na.rm = TRUE)),
  by = .(county, district_name, academic_year)
]

p4_b_norfolk <- ggplot(school_trends_dist[county == "Norfolk"], aes(x = academic_year, y = mean_attainment, color = district_name, group = district_name)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_color_brewer(palette = "Dark2") +
  theme_minimal() +
  labs(
    title = "Average Attainment 8 Score Trends by District - Norfolk (2021-22 to 2024-25)",
    x = "Academic Year",
    y = "Mean Attainment 8 Score",
    color = "District"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "10_schools_attainment8_norfolk_trends.png"), plot = p4_b_norfolk, width = 8, height = 5, dpi = 300)

p4_b_suffolk <- ggplot(school_trends_dist[county == "Suffolk"], aes(x = academic_year, y = mean_attainment, color = district_name, group = district_name)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_color_brewer(palette = "Set2") +
  theme_minimal() +
  labs(
    title = "Average Attainment 8 Score Trends by District - Suffolk (2021-22 to 2024-25)",
    x = "Academic Year",
    y = "Mean Attainment 8 Score",
    color = "District"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(output_dir, "10_schools_attainment8_suffolk_trends.png"), plot = p4_b_suffolk, width = 8, height = 5, dpi = 300)


# ==============================================================================
# 5. STATISTICAL ANALYSIS & REGRESSION MODELS
# ==============================================================================
cat("\n==============================================================================\n")
cat("STATISTICAL INVESTIGATION & LINEAR REGRESSION MODELS\n")
cat("==============================================================================\n")

# LSOA Aggregations
lsoa_housing <- merge(housing_df[!is.na(pcd_clean)], lookup_df[, .(pcd_clean, lsoa_code)], by = "pcd_clean")
lsoa_housing <- lsoa_housing[!is.na(lsoa_code), .(avg_price = mean(price, na.rm = TRUE)), by = lsoa_code]

lsoa_bb <- merge(bb_df[!is.na(pcd_clean)], lookup_df[, .(pcd_clean, lsoa_code)], by = "pcd_clean")
lsoa_bb <- lsoa_bb[!is.na(lsoa_code), .(avg_speed = mean(avg_download_speed, na.rm = TRUE)), by = lsoa_code]

# LSOA crime aggregation for Public Order Offences
lsoa_crime <- crime_df[crime_type %in% c("Public order", "Public order offences") & !is.na(lsoa_code),
                       .(po_offence_count = .N), by = lsoa_code]
lsoa_crime[, public_order_rate := (po_offence_count / 1500) * 1000]

lsoa_schools <- merge(schools_df[!is.na(pcd_clean)], lookup_df[, .(pcd_clean, lsoa_code)], by = "pcd_clean")
lsoa_schools <- lsoa_schools[!is.na(lsoa_code), .(avg_attainment = mean(attainment8, na.rm = TRUE)), by = lsoa_code]

# Merge into unified regression matrix
regression_data <- merge(lsoa_housing, lsoa_bb, by = "lsoa_code")
regression_data <- merge(regression_data, lsoa_crime, by = "lsoa_code")
regression_data <- merge(regression_data, lsoa_schools, by = "lsoa_code", all.x = TRUE)

generate_vs_scatter <- function(data, x_var, y_var, title_text, x_title, y_title, filename) {
  formula_str <- as.formula(paste(y_var, "~", x_var))
  model <- lm(formula_str, data = data)
  cat(sprintf("\n=== %s ===\n", title_text))
  print(summary(model))
  
  p <- ggplot(data, aes_string(x = x_var, y = y_var)) +
    geom_point(color = "#4A6FA5", alpha = 0.5, size = 2) +
    geom_smooth(method = "lm", color = "#B83232", fill = "#CCCCCC", alpha = 0.4, linewidth = 1.2) +
    theme_minimal() +
    labs(
      title = title_text,
      x = x_title,
      y = y_title
    ) +
    theme(
      plot.title = element_text(size = 14, face = "plain", hjust = 0),
      axis.title = element_text(size = 11),
      axis.text = element_text(size = 10),
      panel.grid.major = element_line(color = "#E8E8E8"),
      panel.grid.minor = element_blank()
    )
  
  ggsave(filename, plot = p, width = 8, height = 5.5, dpi = 300)
  return(model)
}

# Generate Scatter Plots & Fit Models
m1 <- generate_vs_scatter(
  regression_data, "avg_speed", "avg_price",
  "Scatter Plot: House Price vs. Broadband Speed",
  "Average Download Speed (Mbit/s)", "Average House Price (£)",
  file.path(output_dir, "task3_model_1_scatter.png")
)

m2 <- generate_vs_scatter(
  regression_data, "public_order_rate", "avg_price",
  "Scatter Plot: House Price vs. Public Order Offense Rate",
  "Public Order Offense Rate (per 10,000)", "Average House Price (£)",
  file.path(output_dir, "task3_model_2_scatter.png")
)

m3 <- generate_vs_scatter(
  regression_data[!is.na(avg_attainment)], "avg_price", "avg_attainment",
  "Scatter Plot: Attainment Score vs. House Price",
  "Average House Price (£)", "Average Attainment 8 Score",
  file.path(output_dir, "task3_model_3_scatter.png")
)

m4 <- generate_vs_scatter(
  regression_data[!is.na(avg_attainment)], "public_order_rate", "avg_attainment",
  "Scatter Plot: Attainment Score vs. Public Order Offense Rate",
  "Public Order Offense Rate (per 10,000)", "Average Attainment 8 Score",
  file.path(output_dir, "task3_model_4_scatter.png")
)

m5 <- generate_vs_scatter(
  regression_data, "public_order_rate", "avg_speed",
  "Scatter Plot: Broadband Speed vs. Public Order Offense Rate",
  "Public Order Offense Rate (per 10,000)", "Average Download Speed (Mbit/s)",
  file.path(output_dir, "task3_model_5_scatter.png")
)

m6 <- generate_vs_scatter(
  regression_data[!is.na(avg_attainment)], "avg_attainment", "avg_speed",
  "Scatter Plot: Broadband Speed vs. Attainment Score",
  "Average Attainment 8 Score", "Average Download Speed (Mbit/s)",
  file.path(output_dir, "task3_model_6_scatter.png")
)


# ==============================================================================
# 6. OVERALL RECOMMENDATION SCORE & RANKING
# ==============================================================================
cat("\n==============================================================================\n")
cat("COMPUTING INVESTMENT RECOMMENDATION SCORES (0-10 RANGE)\n")
cat("==============================================================================\n")

min_max_norm <- function(x) {
  if (max(x, na.rm = TRUE) == min(x, na.rm = TRUE)) return(rep(5, length(x)))
  return((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)) * 10)
}

agg_housing_dist <- housing_df[, .(avg_price = mean(price, na.rm = TRUE)), by = district_name]
agg_bb_dist      <- bb_df[, .(avg_speed = mean(avg_download_speed, na.rm = TRUE)), by = district_name]
agg_total_crime  <- crime_df[, .(total_crime = .N), by = district_name]
agg_schools_dist <- schools_df[, .(avg_attainment = mean(attainment8, na.rm = TRUE)), by = district_name]

scoring_df <- merge(agg_housing_dist, agg_bb_dist, by = "district_name")
scoring_df <- merge(scoring_df, agg_total_crime, by = "district_name")
scoring_df <- merge(scoring_df, agg_schools_dist, by = "district_name")
scoring_df <- merge(scoring_df, county_map, by = "district_name", all.x = TRUE)

scoring_df[, `:=`(
  score_price     = 10 - min_max_norm(avg_price),
  score_broadband = min_max_norm(avg_speed),
  score_crime     = 10 - min_max_norm(total_crime),
  score_schools   = min_max_norm(avg_attainment)
)]
scoring_df[, overall_score := (score_price + score_broadband + score_crime + score_schools) / 4]
setorder(scoring_df, -overall_score)

cat("\nFull District Ranking Table:\n")
print(scoring_df[, .(district_name, county, score_price, score_broadband, score_crime, score_schools, overall_score)])

p_top3 <- ggplot(scoring_df, aes(x = reorder(district_name, overall_score), y = overall_score, fill = county)) +
  geom_col() +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Property Investment Recommendation Score by District",
    x = "District / Town",
    y = "Overall Score (0 - 10)",
    fill = "County"
  ) +
  scale_fill_manual(values = c("Norfolk" = "#2B5C8F", "Suffolk" = "#D97724"))

ggsave(file.path(output_dir, "11_overall_investment_ranking.png"), plot = p_top3, width = 8, height = 5, dpi = 300)

cat("\nTask 3 Execution Complete! All updated plots saved to 'plots/' directory.\n")