# ==============================================================================
# TASK 5: TOWN SCORING SYSTEM, REPORT TABLES & VISUALIZATION CHARTS
# Author: Alex Maharjan
# File: task5_scoring_tables_and_plots.R
# ==============================================================================

library(tidyverse)
library(DBI)
library(RSQLite)
library(gridExtra)
library(grid)

cat("==============================================================================\n")
cat("Starting Task 5: Score Calculations, Table Rendering & Graph Generation...\n")
cat("==============================================================================\n")

# Setup export directory for plots/tables
export_plot_dir <- "plots"
if (!dir.exists(export_plot_dir)) {
  dir.create(export_plot_dir, recursive = TRUE)
}

# ------------------------------------------------------------------------------
# 1. FETCH CLEAN DATA FROM SQLITE DATABASE
# ------------------------------------------------------------------------------
db_filename <- "property_investment.db"

if (!file.exists(db_filename)) {
  stop("Error: 'property_investment.db' not found. Please run Task 2 script first!")
}

db_conn <- dbConnect(RSQLite::SQLite(), db_filename)

towns_df      <- dbReadTable(db_conn, "Towns")
postcode_df   <- dbReadTable(db_conn, "PostcodeLookup")
housing_df    <- dbReadTable(db_conn, "Housing")
broadband_df  <- dbReadTable(db_conn, "Broadband")
crime_df      <- dbReadTable(db_conn, "Crime")
schools_df    <- dbReadTable(db_conn, "Schools")

dbDisconnect(db_conn)

# Standardize header casing across data frames
colnames(housing_df)   <- tolower(colnames(housing_df))
colnames(crime_df)     <- tolower(colnames(crime_df))
colnames(broadband_df) <- tolower(colnames(broadband_df))
colnames(schools_df)   <- tolower(colnames(schools_df))
colnames(postcode_df)  <- tolower(colnames(postcode_df))

# ------------------------------------------------------------------------------
# 2. HELPER FUNCTION TO DRAW & SAVE STYLED PLOT TABLES
# ------------------------------------------------------------------------------
render_and_save_table <- function(df_data, filename, title_text) {
  # Custom slate navy theme for high-contrast report tables
  custom_theme <- ttheme_default(
    core = list(
      bg_params = list(fill = c("#ffffff", "#f8fafc")),
      fg_params = list(fontface = 1, fontsize = 10, col = "#1e293b")
    ),
    colhead = list(
      bg_params = list(fill = "#1e293b"),
      fg_params = list(col = "white", fontface = "bold", fontsize = 11)
    )
  )
  
  # Build graphical table
  table_grob <- tableGrob(df_data, rows = NULL, theme = custom_theme)
  
  # Title grob
  title_grob <- textGrob(title_text, gp = gpar(fontsize = 14, fontface = "bold", col = "#1e293b"))
  
  # Combine title and table
  combined_plot <- gTree(children = gList(
    arrangeGrob(table_grob, top = title_grob)
  ))
  
  # Render in Plots Pane
  grid.newpage()
  grid.draw(combined_plot)
  
  # Save PNG image file inside export_plot_dir
  file_out <- file.path(export_plot_dir, filename)
  ggsave(file_out, plot = combined_plot, width = 7, height = 4.5, dpi = 300)
  cat(paste0(" ✔ Saved table image: ", file_out, "\n"))
}

# Map Postcodes/Districts to Towns
postcode_town_map <- postcode_df %>%
  filter(!is.na(district_name)) %>%
  mutate(town_name = case_when(
    str_detect(district_name, "(?i)Norwich") ~ "Norwich",
    str_detect(district_name, "(?i)King's Lynn") ~ "King's Lynn",
    str_detect(district_name, "(?i)Yarmouth") ~ "Great Yarmouth",
    str_detect(district_name, "(?i)Breckland") ~ "Thetford",
    str_detect(district_name, "(?i)Ipswich") ~ "Ipswich",
    str_detect(district_name, "(?i)West Suffolk") ~ "Bury St Edmunds",
    str_detect(district_name, "(?i)East Suffolk") ~ "Lowestoft",
    str_detect(district_name, "(?i)Babergh|Mid Suffolk") ~ "Haverhill",
    TRUE ~ district_name
  ))

# Merge town details
town_base <- towns_df %>% select(town_id, town_name, county)

# Color Palette for County Categorization
county_colors <- c("Norfolk" = "#1A365D", "Suffolk" = "#C05621")

# ------------------------------------------------------------------------------
# 3. SCORE 1: HOUSE PRICES SCORE (Lower Price = Higher Score)
# ------------------------------------------------------------------------------
cat("\nCalculating House Price Scores...\n")

town_house_summary <- housing_df %>%
  inner_join(postcode_town_map %>% select(pcd_clean, town_name), by = "pcd_clean") %>%
  group_by(town_name) %>%
  summarise(n_sales = n(), median_price = median(as.numeric(price), na.rm = TRUE), .groups = "drop") %>%
  inner_join(town_base, by = "town_name")

min_p <- min(town_house_summary$median_price, na.rm = TRUE)
max_p <- max(town_house_summary$median_price, na.rm = TRUE)

town_house_score <- town_house_summary %>%
  mutate(
    # Inverted min-max formula (lower price -> higher score 0 to 10)
    house_score = round(10 * (1 - (median_price - min_p) / (max_p - min_p)), 2)
  ) %>%
  arrange(desc(house_score))

# Table 1: Top Towns by House Prices
table_house_price <- town_house_score %>%
  mutate(
    Rank = row_number(),
    Town = toupper(town_name),
    Region = toupper(county),
    `Avg Price (£)` = paste0("£", format(round(median_price), big.mark = ",")),
    Score = sprintf("%.2f", house_score)
  ) %>%
  select(Rank, Town, Region, `Avg Price (£)`, Score)

render_and_save_table(table_house_price, "Top_Towns_House_Prices_Score.png", "Top Towns by House Prices Score")

# ------------------------------------------------------------------------------
# 4. SCORE 2: INTERNET SPEED SCORE (Higher Speed = Higher Score)
# ------------------------------------------------------------------------------
cat("\nCalculating Broadband Speed Scores...\n")

town_bb_summary <- broadband_df %>%
  inner_join(postcode_town_map %>% select(pcd_clean, town_name), by = "pcd_clean") %>%
  group_by(town_name) %>%
  summarise(avg_speed = mean(as.numeric(avg_download_speed), na.rm = TRUE), .groups = "drop") %>%
  inner_join(town_base, by = "town_name")

min_s <- min(town_bb_summary$avg_speed, na.rm = TRUE)
max_s <- max(town_bb_summary$avg_speed, na.rm = TRUE)

town_bb_score <- town_bb_summary %>%
  mutate(
    # Direct min-max formula (higher speed -> higher score 0 to 10)
    internet_score = round(10 * (avg_speed - min_s) / (max_s - min_s), 2)
  ) %>%
  arrange(desc(internet_score))

# Table 2: Top Towns by Internet Speed
table_internet_speed <- town_bb_score %>%
  mutate(
    Rank = row_number(),
    Town = toupper(town_name),
    Region = toupper(county),
    `Avg Speed (Mbps)` = sprintf("%.1f", avg_speed),
    Score = sprintf("%.2f", internet_score)
  ) %>%
  select(Rank, Town, Region, `Avg Speed (Mbps)`, Score)

render_and_save_table(table_internet_speed, "Top_Towns_Internet_Speed_Score.png", "Top Towns by Internet Speed Score")

# ------------------------------------------------------------------------------
# 5. SCORE 3: CRIME RATE SCORE (Lower Crime = Higher Score)
# ------------------------------------------------------------------------------
cat("\nCalculating Crime Rate Scores...\n")

lsoa_town_map <- postcode_town_map %>%
  filter(!is.na(lsoa_code) & lsoa_code != "") %>%
  distinct(lsoa_code, .keep_all = TRUE) %>%
  select(lsoa_code, town_name)

town_crime_summary <- crime_df %>%
  inner_join(lsoa_town_map, by = "lsoa_code") %>%
  group_by(town_name) %>%
  summarise(crime_count = n(), .groups = "drop") %>%
  inner_join(town_base, by = "town_name")

min_c <- min(town_crime_summary$crime_count, na.rm = TRUE)
max_c <- max(town_crime_summary$crime_count, na.rm = TRUE)

town_crime_score <- town_crime_summary %>%
  mutate(
    # Inverted min-max formula (lower crime -> higher score 0 to 10)
    crime_score = round(10 * (1 - (crime_count - min_c) / (max_c - min_c)), 2)
  ) %>%
  arrange(desc(crime_score))

# Table 3: Top Towns by Crime Score
table_crime <- town_crime_score %>%
  mutate(
    Rank = row_number(),
    Town = toupper(town_name),
    Region = toupper(county),
    `Total Crimes` = format(crime_count, big.mark = ","),
    Score = sprintf("%.2f", crime_score)
  ) %>%
  select(Rank, Town, Region, `Total Crimes`, Score)

render_and_save_table(table_crime, "Top_Towns_Crime_Score.png", "Top Towns by Crime Score")

# ------------------------------------------------------------------------------
# 6. SCORE 4: SCHOOL PERFORMANCE SCORE (Higher Attainment = Higher Score)
# ------------------------------------------------------------------------------
cat("\nCalculating School Performance Scores...\n")

town_school_summary <- schools_df %>%
  inner_join(postcode_town_map %>% select(pcd_clean, town_name), by = "pcd_clean") %>%
  group_by(town_name) %>%
  summarise(
    avg_attainment8 = mean(as.numeric(attainment8), na.rm = TRUE),
    avg_ofsted = mean(as.numeric(ofsted_rating), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  inner_join(town_base, by = "town_name")

min_sch <- min(town_school_summary$avg_attainment8, na.rm = TRUE)
max_sch <- max(town_school_summary$avg_attainment8, na.rm = TRUE)

town_school_score <- town_school_summary %>%
  mutate(
    # Direct min-max formula (higher attainment -> higher score 0 to 10)
    school_score = round(10 * (avg_attainment8 - min_sch) / (max_sch - min_sch), 2)
  ) %>%
  arrange(desc(school_score))

# Table 4: Top Towns by School Performance
table_school <- town_school_score %>%
  mutate(
    Rank = row_number(),
    Town = toupper(town_name),
    Region = toupper(county),
    `Avg Attainment 8` = sprintf("%.1f", avg_attainment8),
    Score = sprintf("%.2f", school_score)
  ) %>%
  select(Rank, Town, Region, `Avg Attainment 8`, Score)

render_and_save_table(table_school, "Top_Towns_School_Score.png", "Top Towns by School Performance Score")

# ------------------------------------------------------------------------------
# 7. SCORE 5: OVERALL SCORE CALCULATION & RANKING
# ------------------------------------------------------------------------------
cat("\nCalculating Combined Overall Scores...\n")

# Combine all 4 individual score metrics
overall_scores_df <- town_base %>%
  left_join(town_house_score %>% select(town_name, house_score), by = "town_name") %>%
  left_join(town_bb_score %>% select(town_name, internet_score), by = "town_name") %>%
  left_join(town_crime_score %>% select(town_name, crime_score), by = "town_name") %>%
  left_join(town_school_score %>% select(town_name, school_score), by = "town_name") %>%
  # Replace any NAs with default average score of 5.00
  mutate(across(c(house_score, internet_score, crime_score, school_score), ~ ifelse(is.na(.), 5.00, .))) %>%
  mutate(
    # Equal weighted average (25% each)
    overall_score = round((house_score + internet_score + crime_score + school_score) / 4, 2)
  ) %>%
  arrange(desc(overall_score))

# Table 5: Overall Score Calculation (Detailed Breakdown)
table_overall_calc <- overall_scores_df %>%
  mutate(
    Town = toupper(town_name),
    Region = toupper(county),
    House = sprintf("%.2f", house_score),
    Internet = sprintf("%.2f", internet_score),
    Crime = sprintf("%.2f", crime_score),
    School = sprintf("%.2f", school_score),
    `Overall Score` = sprintf("%.2f", overall_score)
  ) %>%
  select(Town, Region, House, Internet, Crime, School, `Overall Score`)

render_and_save_table(table_overall_calc, "Overall_Score_Calculation.png", "Overall Score Calculation Breakdown")

# Table 6: Overall Score Final Ranking
table_overall_ranking <- overall_scores_df %>%
  mutate(
    Rank = row_number(),
    Town = toupper(town_name),
    Region = toupper(county),
    `Overall Score` = sprintf("%.2f", overall_score)
  ) %>%
  select(Rank, Town, Region, `Overall Score`)

render_and_save_table(table_overall_ranking, "Overall_Score_Ranking.png", "Overall Score Ranking")

# ------------------------------------------------------------------------------
# 8. GENERATE DATA VISUALIZATION CHARTS (GGPLOT2)
# ------------------------------------------------------------------------------
cat("\n>>> Generating Visualization Charts for Investment Report...\n")

# Chart 1: Overall Town Investment Recommendation Bar Chart
p_overall <- ggplot(overall_scores_df, aes(x = reorder(town_name, overall_score), y = overall_score, fill = county)) +
  geom_col(alpha = 0.9, width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = county_colors) +
  theme_minimal() +
  labs(
    title = "Overall Property Investment Recommendation Index",
    subtitle = "Equal Weighted: Affordability, Connectivity, Safety & Education",
    x = "Town / District",
    y = "Overall Score (0-10)",
    fill = "County"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = "#1e293b"),
    panel.grid.minor = element_blank()
  )

ggsave(file.path(export_plot_dir, "task5_overall_investment_ranking.png"), plot = p_overall, width = 9, height = 6, dpi = 300)
cat(" ✔ Saved chart: task5_overall_investment_ranking.png\n")

# Chart 2: Multi-Metric Comparison Facet Plot across Towns
facet_data <- overall_scores_df %>%
  select(town_name, county, 
         `Safety (Crime)` = crime_score, 
         `Affordability` = house_score, 
         `Connectivity` = internet_score, 
         `Education` = school_score) %>%
  pivot_longer(cols = c(`Safety (Crime)`, `Affordability`, `Connectivity`, `Education`), 
               names_to = "Metric", values_to = "Score")

p_facet <- ggplot(facet_data, aes(x = reorder(town_name, Score), y = Score, fill = county)) +
  geom_col(alpha = 0.9, show.legend = TRUE) +
  coord_flip() +
  facet_wrap(~Metric, ncol = 2, scales = "free_x") +
  scale_fill_manual(values = county_colors) +
  theme_minimal() +
  labs(
    title = "Town Decision Matrix across Key Investment Pillars",
    subtitle = "Individual Pillar Scores (Higher = More Favorable)",
    x = "Town / District",
    y = "Score (0-10)",
    fill = "County"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = "#1e293b"),
    strip.text = element_text(face = "bold", size = 10),
    axis.text.y = element_text(size = 8)
  )

ggsave(file.path(export_plot_dir, "task5_pillar_breakdown_facet.png"), plot = p_facet, width = 11, height = 8, dpi = 300)
cat(" ✔ Saved chart: task5_pillar_breakdown_facet.png\n")

cat("\n==============================================================================\n")
cat("TASK 5 EXECUTION COMPLETE!\n")
cat("All table graphics rendered in Plots pane and saved alongside ggplot charts in:\n")
cat(" -> ", normalizePath(export_plot_dir), "\n")
cat("==============================================================================\n")