# R/q2_aircraft_age.R
# Q2: Are crashes of older aircraft more deadly, and does era explain the pattern?
# Owner: Sydney

library(tidyverse)
library(broom)

theme_set(theme_minimal(base_size = 11))

# Ensure output directory exists
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)

# 1. Load shared master dataset (do not overwrite master.rds)
# Supports either master.rds (Working Guide) or crashes_clean.csv
if (file.exists("data/master.rds")) {
  master <- read_rds("data/master.rds")
} else {
  master <- read_csv("crashes_clean.csv", show_col_types = FALSE) %>%
    mutate(
      severity_ok     = valid_survival,
      flight_type_grp = flight_category,
      yom_clean       = if_else(yom >= 1900 & yom <= year, yom, NA_real_),
      aircraft_age    = if_else((year - yom_clean) <= 80, year - yom_clean, NA_real_),
      era             = factor(era, levels = c("1918-1949", "1950-1979", "1980-2009", "2010-2026"))
    )
}

# ==============================================================================
# C. Question-specific preparation
# ==============================================================================

# Base sample: rows with valid occupant counts (n = 23,970)
q2_all <- master %>%
  filter(severity_ok)

cat("Rows with valid occupant counts (q2_all):", nrow(q2_all), "\n")
cat("Rows with valid occupants & clean age (0-80):", sum(!is.na(q2_all$aircraft_age)), "\n")

# Step 1: Coverage check by era (including pre-1950)
q2_coverage <- q2_all %>%
  group_by(era) %>%
  summarise(
    n_valid       = n(),
    n_age_known   = sum(!is.na(aircraft_age)),
    pct_age_known = round(mean(!is.na(aircraft_age)) * 100),
    .groups = "drop"
  )
print(q2_coverage)
write_csv(q2_coverage, "output/tables/q2_coverage_by_era.csv")

# Check pre-1950 age concentration (why pre-1950 is excluded from main models)
q2_pre1950_check <- q2_all %>%
  filter(year < 1950, !is.na(aircraft_age)) %>%
  summarise(
    n_pre1950  = n(),
    n_under5   = sum(aircraft_age <= 5),
    pct_under5 = round(mean(aircraft_age <= 5) * 100)
  )
print(q2_pre1950_check)

# Main analysis sample: 1950 onward with non-missing aircraft_age (n = 15,628)
q2 <- q2_all %>%
  filter(!is.na(aircraft_age), year >= 1950) %>%
  mutate(
    age_bin = cut(
      aircraft_age,
      breaks = c(-1, 5, 10, 20, 30, 80),
      labels = c("0-5", "6-10", "11-20", "21-30", "31+")
    ),
    era = droplevels(era)
  )

cat("Main Q2 analysis sample (1950+, n):", nrow(q2), "\n")

# ==============================================================================
# D. Step-by-step procedure
# ==============================================================================

# Step 2: Distribution of aircraft age (Slide 3)
q2_age_summary <- q2 %>%
  summarise(
    n      = n(),
    median = median(aircraft_age),
    q25    = quantile(aircraft_age, 0.25),
    q75    = quantile(aircraft_age, 0.75),
    mean   = round(mean(aircraft_age), 1),
    min    = min(aircraft_age),
    max    = max(aircraft_age)
  )
print(q2_age_summary)

p_hist <- ggplot(q2, aes(x = aircraft_age)) +
  geom_histogram(binwidth = 2, fill = "#3B8BC2", colour = "white", linewidth = 0.25) +
  geom_vline(xintercept = median(q2$aircraft_age), linetype = "dashed",
             colour = "#152D3D", linewidth = 0.9) +
  annotate(
    "text",
    x = median(q2$aircraft_age) + 2,
    y = 1180,
    label = paste0("Median = ", median(q2$aircraft_age), " yrs"),
    hjust = 0, colour = "#152D3D", fontface = "bold", size = 3.5
  ) +
  labs(
    title = "Distribution of aircraft age at crash (1950-2026)",
    x = "Aircraft age at crash (years)",
    y = "Crashes (n = 15,628)"
  )
ggsave("output/figures/q2_age_histogram.png", p_hist, width = 7, height = 4.5, dpi = 300)

# Step 3: Raw relationship by age_bin (Slide 4)
q2_raw_tbl <- q2 %>%
  group_by(age_bin) %>%
  summarise(
    n                 = n(),
    pct_all_killed    = mean(all_killed) * 100,
    mean_share_killed = mean(fatality_prop),
    .groups = "drop"
  )
print(q2_raw_tbl)
write_csv(q2_raw_tbl, "output/tables/q2_raw_severity_by_age.csv")

p_bar <- ggplot(q2_raw_tbl, aes(x = age_bin, y = pct_all_killed)) +
  geom_col(fill = "#152D3D", width = 0.58) +
  geom_text(
    aes(label = paste0(round(pct_all_killed), "%\n(n=", scales::comma(n), ")")),
    vjust = -0.35, size = 3.2, colour = "#1
    
    