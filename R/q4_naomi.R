# q4_naomi.R
# Q4: Where do recorded crashes occur, and how does severity differ by
#     region and terrain?
#
# Link to the main question ("Have plane crashes become more survivable over
# time, and what explains the change?"): Q4 tests whether a shift in WHERE
# crashes happen (more near airports, fewer in mountains) helps explain the
# change in survivability.
#
# Input:  data/clean/crashes_clean.rds (built by R/01_clean.R, never edited here)
# Output: figures in output/figures/q4_*.png, tables in output/tables/q4_*.csv
#
# Wording rule for the report: the data contains only crashes, never the number
# of flights. Everything below describes severity GIVEN that a crash happened.
# Say "associated with" / "consistent with", never "safer", "riskier" or "caused".

# Run once if needed:
# install.packages(c("tidyverse", "here", "broom", "maps"))

library(tidyverse)
library(here)
library(broom)   # tidy model output (odds ratios with confidence intervals)

theme_set(theme_minimal(base_size = 11))   # same plot style as the other scripts

dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)

# Small helper so every figure is saved the same way
save_fig <- function(name, plot, width = 7, height = 4.5) {
  ggsave(here("output", "figures", paste0("q4_", name, ".png")),
         plot, width = width, height = height, dpi = 300, bg = "transparent")
}

# =============================================================================
# 1. Read the data and build the Q4 variables (in our own copy only)
# =============================================================================
crashes <- read_rds(here("data", "clean", "crashes_clean.rds"))

# Shared variables (all_killed, fatality_prop, era, crash_site_clean) come
# from R/01_clean.R. Only the Q4-specific region decision is made here.

# Region "World": reading the narratives shows these are crashes over open
# ocean or international waters (Pacific Ocean, North Sea, Gulf of Mexico, ...).
# 571 of 579 have crash_site = water, and none have coordinates.
# Decision: keep them as their own labelled group, "Open ocean (World)",
# instead of hiding them inside "Other".
crashes |>
  filter(region == "World") |>
  slice_sample(n = 10) |>
  select(crash_location, crash_site, circumstances)

q4_all <- crashes |>
  mutate(
    site = crash_site_clean,   # short name for the plots below
    # Region: start from the shared region_grp, but pull "World" back out
    region_q4 = if_else(region %in% "World", "Open ocean (World)", region_grp)
  )


# Two working data frames:
#   q4_map: every crash with coordinates (severity not needed for the map)
#   q4:     every crash usable for severity (valid_survival == TRUE)
q4_map <- q4_all |> filter(!is.na(latitude), !is.na(longitude))
q4     <- q4_all |> filter(valid_survival)

c(all = nrow(q4_all), with_coordinates = nrow(q4_map), severity = nrow(q4))

# Regions with fewer than 50 severity rows are too small to compare.
# After pulling out "World", "Other" holds Antarctica, Russia & CIS and Middle
# East. Only Antarctica has usable severity rows (30), so "Other" drops out
# here. Mention this in a footnote in the report.
small_regions <- q4 |> count(region_q4) |> filter(n < 50) |> pull(region_q4)
q4 |> filter(region_q4 %in% small_regions) |> count(region)

q4_region <- q4 |> filter(!is.na(region_q4), !region_q4 %in% small_regions)

# =============================================================================
# 2. Coordinate coverage: is the map representative?
# =============================================================================
# If coordinates are missing more often in some eras or regions, the map
# under-shows those crashes.
coverage_era <- q4_all |>
  group_by(era) |>
  summarise(n = n(), pct_with_coords = round(mean(!is.na(latitude)) * 100))

coverage_region <- q4_all |>
  group_by(region_q4) |>
  summarise(n = n(), pct_with_coords = round(mean(!is.na(latitude)) * 100)) |>
  arrange(pct_with_coords)

coverage_era
coverage_region
write_csv(coverage_era,    here("output", "tables", "q4_coverage_era.csv"))
write_csv(coverage_region, here("output", "tables", "q4_coverage_region.csv"))

# =============================================================================
# 3. Where are recorded crashes? (Figure type: map / 2-D binned heatmap)
# =============================================================================
# Each 2 x 2 degree cell is coloured by the number of crashes in it.
# The log scale stops the US from washing out every other area.
# Coordinates are approximate (geocoded from place names): world scale only.
world <- map_data("world")

p_map <- ggplot() +
  geom_polygon(data = world, aes(long, lat, group = group),
               fill = "grey92", colour = "grey75", linewidth = 0.1) +
  geom_bin2d(data = q4_map, aes(longitude, latitude), binwidth = c(2, 2)) +
  scale_fill_viridis_c(trans = "log10", name = "Crashes\n(log scale)") +
  coord_quickmap(ylim = c(-58, 85)) +
  labs(x = NULL, y = NULL,
       title = "Recorded crash locations, 1918-2026",
       subtitle = paste0("Crashes with coordinates, n = ",
                         format(nrow(q4_map), big.mark = ","),
                         "; 2 x 2 degree cells")) +
  theme(panel.grid = element_blank(), axis.text = element_blank())
p_map
save_fig("map_locations", p_map, width = 8, height = 4.5)

# Numbers behind the map. Counts reflect how much flying happened and how
# complete the records are, not how risky a country is.
top_countries <- q4_all |>
  filter(!is.na(country), country != "World") |>
  count(country, sort = TRUE) |>
  mutate(pct_of_all = round(n / nrow(q4_all) * 100)) |>
  slice_head(n = 10)
top_countries
write_csv(top_countries, here("output", "tables", "q4_top10_countries.csv"))

# =============================================================================
# 4. Severity by terrain -- the main association, examined from several angles
# =============================================================================

# 4a. Summary table
terrain_tbl <- q4 |>
  filter(!is.na(site)) |>
  group_by(site) |>
  summarise(n = n(),
            pct_no_survivors  = round(mean(all_killed) * 100),
            mean_share_killed = round(mean(fatality_prop), 2))
terrain_tbl
write_csv(terrain_tbl, here("output", "tables", "q4_terrain_summary.csv"))

# 4b. Angle 1 (bar chart): % of crashes with no survivors, by terrain
p_terrain <- terrain_tbl |>
  ggplot(aes(reorder(site, pct_no_survivors), pct_no_survivors)) +
  geom_col(fill = "#3b6e8f") +
  geom_text(aes(label = paste0(pct_no_survivors, "%  (n=",
                               scales::comma(n), ")")),
            hjust = -0.05, size = 3) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Crash site", y = "% of crashes with no survivors",
       title = "Crashes with no survivors, by terrain")
p_terrain
save_fig("terrain_bar", p_terrain)

# 4c. Angle 2 (100% stacked bar): the full outcome mix, not just one number
p_terrain_mix <- q4 |>
  filter(!is.na(site)) |>
  mutate(outcome = factor(outcome,
                          levels = c("No fatalities", "Some survivors",
                                     "No survivors"))) |>
  ggplot(aes(x = site, fill = outcome)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("No fatalities"  = "#9cc3d5",
                               "Some survivors" = "#f2c14e",
                               "No survivors"   = "#b23a48")) +
  labs(x = "Crash site", y = "Share of crashes", fill = "Outcome",
       title = "Crash outcome by terrain")
p_terrain_mix
save_fig("terrain_stacked", p_terrain_mix)

# 4d. Angle 3 (faceted histogram): the share killed is mostly 0 or 1,
#     so a mean hides the shape. One panel per terrain.
p_terrain_hist <- q4 |>
  filter(!is.na(site)) |>
  ggplot(aes(fatality_prop)) +
  geom_histogram(binwidth = 0.1, boundary = 0, fill = "#3b6e8f") +
  facet_wrap(~ site, scales = "free_y") +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "Share of occupants killed", y = "Crashes",
       title = "Distribution of the share of occupants killed, by terrain")
p_terrain_hist
save_fig("terrain_histogram", p_terrain_hist)

# 4e. Chi-square test. With ~23,000 rows almost any difference is
#     "significant", so report the percentages and Cramer's V (effect size,
#     0 = no association, 1 = perfect) next to the p-value.
cramers_v <- function(tab) {
  chi <- suppressWarnings(chisq.test(tab, correct = FALSE))
  as.numeric(sqrt(chi$statistic / (sum(tab) * (min(dim(tab)) - 1))))
}

tab_site <- table(q4$site, q4$all_killed)
chisq.test(tab_site)
cramers_v(tab_site)

# =============================================================================
# 5. Severity by region
# =============================================================================
region_tbl <- q4_region |>
  group_by(region_q4) |>
  summarise(n = n(),
            pct_no_survivors  = round(mean(all_killed) * 100),
            mean_share_killed = round(mean(fatality_prop), 2))
region_tbl
write_csv(region_tbl, here("output", "tables", "q4_region_summary.csv"))

# Bar chart in the same design as the terrain chart, so they can be compared.
# "Open ocean (World)" is shown in a different colour because it is really a
# terrain group rather than a continent.
p_region <- region_tbl |>
  mutate(is_ocean = region_q4 == "Open ocean (World)") |>
  ggplot(aes(reorder(region_q4, pct_no_survivors), pct_no_survivors,
             fill = is_ocean)) +
  geom_col() +
  geom_text(aes(label = paste0(pct_no_survivors, "%  (n=",
                               scales::comma(n), ")")),
            hjust = -0.05, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c(`FALSE` = "#3b6e8f", `TRUE` = "grey60"),
                    guide = "none") +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Region", y = "% of crashes with no survivors",
       title = "Crashes with no survivors, by region",
       caption = "Antarctica (30 crashes) left out; Russia & CIS and Middle East have no usable rows.")
p_region
save_fig("region_bar", p_region)

# Chi-square for region, excluding the ocean group so this is continents only
q4_cont <- q4_region |> filter(region_q4 != "Open ocean (World)")
tab_region <- table(q4_cont$region_q4, q4_cont$all_killed)
chisq.test(tab_region)
cramers_v(tab_region)   # compare with the terrain value above

# =============================================================================
# 6. Terrain and region together (Figure type: heatmap / tile chart)
# =============================================================================
# Does the terrain ranking hold inside every region? If the colour changes
# mostly from row to row (terrain) and little from column to column (region),
# terrain matters more than continent. n is printed so small cells are visible;
# cells with fewer than 20 crashes are left blank.
p_heat <- q4_cont |>
  filter(!is.na(site)) |>
  group_by(region_q4, site) |>
  summarise(pct = mean(all_killed) * 100, n = n(), .groups = "drop") |>
  filter(n >= 20) |>
  ggplot(aes(region_q4, site, fill = pct)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = paste0(round(pct), "%\nn=", n)), size = 2.6) +
  scale_fill_gradient(low = "#f7f4ee", high = "#b23a48", limits = c(0, 100),
                      name = "% no\nsurvivors") +
  labs(x = "Region", y = "Crash site",
       title = "Crashes with no survivors, by terrain and region",
       caption = "Cells with fewer than 20 crashes left blank.") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        panel.grid = element_blank())
p_heat
save_fig("terrain_region_heatmap", p_heat, width = 8, height = 4.5)

# =============================================================================
# 7. Logistic model: terrain and region together, with era and flight type
#    held constant (same model style as Q1 and Q2, so odds ratios compare)
# =============================================================================
# Reference levels (agreed for the group): Near airport, North America, 1918-1949.
q4_model <- q4_cont |>
  filter(!is.na(site), !is.na(flight_category)) |>
  mutate(site      = relevel(factor(site), ref = "Near airport"),
         region_q4 = relevel(factor(region_q4), ref = "North America"),
         flight_category = relevel(factor(flight_category),
                                   ref = "Scheduled passenger"))

m4 <- glm(all_killed ~ site + region_q4 + era + flight_category,
          data = q4_model, family = binomial)

nobs(m4)   # rows used; report this number

or_tbl <- tidy(m4, exponentiate = TRUE, conf.int = TRUE) |>
  filter(term != "(Intercept)") |>
  mutate(across(c(estimate, conf.low, conf.high), ~ round(.x, 2)),
         p.value = signif(p.value, 2))
or_tbl
write_csv(or_tbl, here("output", "tables", "q4_model_odds_ratios.csv"))

# Which block of variables adds most to the model? (likelihood-ratio test:
# a bigger LRT value means removing that variable makes the fit worse)
drop1(m4, test = "Chisq")

# Figure type: dot-and-whisker plot of the odds ratios for terrain and region.
# OR = 2 means twice the odds that nobody survived, compared with the reference.
p_or <- or_tbl |>
  filter(str_detect(term, "^site|^region_q4")) |>
  mutate(group = if_else(str_detect(term, "^site"),
                         "Terrain (vs. near airport)",
                         "Region (vs. North America)"),
         label = str_remove(term, "^site|^region_q4")) |>
  ggplot(aes(estimate, reorder(label, estimate))) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.2, orientation = "y") +
  geom_point(size = 2, colour = "#b23a48") +
  scale_x_log10() +
  facet_wrap(~ group, ncol = 1, scales = "free_y") +
  labs(x = "Odds ratio for no survivors (log scale, 95% CI)", y = NULL,
       title = "Terrain and region, with era and flight type held constant")
p_or
save_fig("model_odds_ratios", p_or, width = 7, height = 5)

# =============================================================================
# 8. Link to the main question: did the terrain mix change over time,
#    and did severity change within each terrain?
# =============================================================================
q4_t <- q4 |> filter(!is.na(site), decade >= 1920, decade <= 2010)

# 8a. Crash-site mix by decade (100% stacked bar)
p_mix <- ggplot(q4_t, aes(factor(decade), fill = site)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Set2") +
  labs(x = "Decade", y = "Share of crashes", fill = "Crash site",
       title = "Where crashes happened, by decade")
p_mix
save_fig("site_mix_by_decade", p_mix)

# 8b. % no survivors within each terrain, by decade (line chart).
#     Points with fewer than 30 crashes are dropped. If the mix in 8a changes
#     while these lines stay flat, the overall change comes from WHERE crashes
#     happen, not from crashes in the same terrain becoming more survivable.
site_trend <- q4_t |>
  group_by(decade, site) |>
  summarise(pct = mean(all_killed) * 100, n = n(), .groups = "drop") |>
  filter(n >= 30)

p_trend <- ggplot(site_trend, aes(decade, pct, colour = site)) +
  geom_line() +
  geom_point() +
  scale_colour_brewer(palette = "Set2") +
  scale_x_continuous(breaks = seq(1920, 2010, 10)) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Decade", y = "% of crashes with no survivors", colour = "Crash site",
       title = "Crashes with no survivors within each terrain, by decade",
       caption = "Points based on fewer than 30 crashes left out.")
p_trend
save_fig("site_trend_by_decade", p_trend)

# 8c. Hold the terrain mix fixed. Recompute each decade's % no survivors as if
#     every decade had the 1950s terrain mix (a weighted average, not a model).
#     If the adjusted line falls less than the actual line, part of the drop
#     comes from the shift in where crashes happen.
mix_1950 <- q4_t |>
  filter(decade == 1950) |>
  count(site) |>
  mutate(w = n / sum(n)) |>
  select(site, w)

adjusted <- q4_t |>
  filter(decade >= 1950) |>
  group_by(decade, site) |>
  summarise(rate = mean(all_killed), .groups = "drop") |>
  inner_join(mix_1950, by = "site") |>
  group_by(decade) |>
  summarise(pct = sum(rate * w) * 100) |>
  mutate(series = "1950s terrain mix held fixed")

actual <- q4_t |>
  filter(decade >= 1950) |>
  group_by(decade) |>
  summarise(pct = mean(all_killed) * 100) |>
  mutate(series = "Actual")

mix_compare <- bind_rows(actual, adjusted) |> mutate(pct = round(pct))
mix_compare |> pivot_wider(names_from = series, values_from = pct)
write_csv(mix_compare, here("output", "tables", "q4_mix_adjusted.csv"))

p_adjusted <- ggplot(mix_compare, aes(decade, pct, linetype = series)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(1950, 2010, 10)) +
  labs(x = "Decade", y = "% of crashes with no survivors", linetype = NULL,
       title = "Actual vs. terrain-mix-adjusted share of crashes with no survivors") +
  theme(legend.position = "bottom")
p_adjusted
save_fig("mix_adjusted", p_adjusted)