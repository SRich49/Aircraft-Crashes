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
# install.packages(c("tidyverse", "here", "broom", "maps", "showtext"))

library(tidyverse)
library(here)
library(broom)   # tidy model output (odds ratios with confidence intervals)

# -----------------------------------------------------------------------------
# Slide style: colours and font of the group's slide template
# -----------------------------------------------------------------------------
navy  <- "#13394F"   # titles and text
blue  <- "#3992C8"
teal  <- "#5C8988"
light <- "#C8EAFF"
grid  <- "#A9CDE6"

# Lexend Deca, the template's body font, downloaded from Google Fonts.
# If showtext is not installed or there is no internet, R's default font is used.
slide_font <- "sans"
if (requireNamespace("showtext", quietly = TRUE)) {
  font_ok <- tryCatch({ sysfonts::font_add_google("Lexend Deca", "Lexend Deca"); TRUE },
                      error = function(e) FALSE)
  if (font_ok) {
    showtext::showtext_auto()
    showtext::showtext_opts(dpi = 300)   # same resolution as ggsave below
    slide_font <- "Lexend Deca"
  }
}

# One theme for every figure: navy text, light blue grid lines, transparent
# background so the figures sit directly on the slide background.
theme_set(
  theme_minimal(base_size = 10, base_family = slide_font) +
    theme(text              = element_text(colour = navy),
          axis.text         = element_text(colour = navy),
          plot.title        = element_text(size = 11, hjust = 0.5),
          plot.title.position = "plot",
          panel.grid.major  = element_line(colour = grid, linewidth = 0.3),
          panel.grid.minor  = element_blank(),
          legend.position   = "bottom",
          plot.background   = element_rect(fill = "transparent", colour = NA),
          panel.background  = element_rect(fill = "transparent", colour = NA),
          legend.background = element_rect(fill = "transparent", colour = NA))
)
label_size <- 10 / .pt   # data labels in 10 pt, like the slides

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
world <- map_data("world") |> filter(region != "Antarctica")

p_map <- ggplot() +
  geom_polygon(data = world, aes(long, lat, group = group),
               fill = "#F4FBFF", colour = "#9CC3DD", linewidth = 0.15) +
  geom_bin2d(data = q4_map, aes(longitude, latitude), binwidth = c(2, 2)) +
  scale_fill_gradientn(colours = c("#9FD0EE", blue, navy), trans = "log10",
                       breaks = c(1, 10, 100), name = "Crashes\nper cell") +
  coord_quickmap(ylim = c(-56, 80), expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_void(base_size = 10, base_family = slide_font) +
  theme(text = element_text(colour = navy),
        legend.position = c(0.07, 0.3),
        plot.background = element_rect(fill = "transparent", colour = NA))
p_map
save_fig("map_locations", p_map, width = 8, height = 3.9)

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
# Helper for the slide-style horizontal bar charts (terrain and region):
# category labels include n, values printed at the end of each bar.
pct_bar <- function(df, label_col, fill, y_title) {
  df |>
    mutate(lab = paste0(.data[[label_col]], " (n=", scales::comma(n), ")")) |>
    ggplot(aes(pct_no_survivors, reorder(lab, pct_no_survivors))) +
    geom_col(fill = fill, width = 0.69) +
    geom_text(aes(label = paste0(pct_no_survivors, "%")), hjust = -0.25,
              size = label_size, colour = navy, family = slide_font) +
    scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                       labels = function(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(x = "% of crashes with no survivors", y = y_title,
         title = "% of crashes with no survivors") +
    theme(panel.grid.major.y = element_blank())
}

p_terrain <- pct_bar(terrain_tbl, "site", blue, "Crash site")
p_terrain
save_fig("terrain_bar", p_terrain, width = 6, height = 3.75)

# 4c. Angle 2 (100% stacked bar): the full outcome mix, not just one number
p_terrain_mix <- q4 |>
  filter(!is.na(site)) |>
  mutate(outcome = factor(outcome,
                          levels = c("No fatalities", "Some survivors",
                                     "No survivors"))) |>
  ggplot(aes(x = site, fill = outcome)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("No fatalities"  = teal,
                               "Some survivors" = blue,
                               "No survivors"   = navy)) +
  labs(x = "Crash site", y = "Share of crashes", fill = "Outcome",
       title = "Crash outcome by terrain")
p_terrain_mix
save_fig("terrain_stacked", p_terrain_mix)

# 4d. Angle 3 (faceted histogram): the share killed is mostly 0 or 1,
#     so a mean hides the shape. One panel per terrain.
p_terrain_hist <- q4 |>
  filter(!is.na(site)) |>
  ggplot(aes(fatality_prop)) +
  geom_histogram(binwidth = 0.1, boundary = 0, fill = blue) +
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
# "Open ocean (World)" is really a terrain group rather than a continent.
# Antarctica (30 crashes) is left out; Russia & CIS and Middle East have no
# usable rows. Put this in a footnote on the slide / in the report.
p_region <- pct_bar(region_tbl, "region_q4", teal, "Region")
p_region
save_fig("region_bar", p_region, width = 6, height = 3.75)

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
  geom_text(aes(label = paste0(round(pct), "%\nn=", n),
                colour = pct >= 55), size = 2.6, family = slide_font, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = navy)) +
  scale_fill_gradient(low = "#E8F5FF", high = navy, limits = c(0, 100),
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
  geom_point(size = 2, colour = navy) +
  scale_x_log10() +
  facet_wrap(~ group, ncol = 1, scales = "free_y") +
  labs(x = "Odds ratio for no survivors (log scale, 95% CI)", y = NULL,
       title = "Terrain and region, with era and flight type held constant")
p_or
save_fig("model_odds_ratios_ci", p_or, width = 7, height = 5)   # for the report

# Slide version: terrain odds ratios as bars (as on the model slide)
p_or_bar <- or_tbl |>
  filter(str_detect(term, "^site")) |>
  mutate(label = str_remove(term, "^site")) |>
  ggplot(aes(estimate, reorder(label, estimate))) +
  geom_col(fill = navy, width = 0.69) +
  geom_text(aes(label = paste0(format(round(estimate, 1), nsmall = 1), "x")),
            hjust = -0.25, size = label_size, colour = navy, family = slide_font) +
  scale_x_continuous(limits = c(0, 10), breaks = seq(0, 10, 2),
                     labels = function(x) paste0(x, "x"),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Odds ratio (1x = same odds as near airport)", y = "Crash site",
       title = "Odds of no survivors vs. near airport") +
  theme(panel.grid.major.y = element_blank())
p_or_bar
save_fig("model_odds_ratios", p_or_bar, width = 5.9, height = 3.75)

# =============================================================================
# 8. Link to the main question: did the terrain mix change over time,
#    and did severity change within each terrain?
# =============================================================================
q4_t <- q4 |> filter(!is.na(site), decade >= 1920, decade <= 2010)

# 8a. Crash-site mix by decade (100% stacked bar)
#     Three groups, as on the slide: near airport, mountains, everything else.
p_mix <- q4_t |>
  mutate(site3 = case_when(site == "Near airport" ~ "Near airport",
                           site == "Mountains"    ~ "Mountains",
                           TRUE                   ~ "Other terrain"),
         site3 = factor(site3, levels = c("Mountains", "Other terrain", "Near airport"))) |>
  ggplot(aes(factor(decade), fill = site3)) +
  geom_bar(position = "fill", width = 0.77) +
  scale_x_discrete(labels = function(x) paste0(x, "s")) +
  scale_y_continuous(labels = scales::percent, breaks = seq(0, 1, 0.1),
                     expand = expansion(mult = c(0, 0.01))) +
  scale_fill_manual(values = c("Near airport" = blue, "Other terrain" = light,
                               "Mountains" = navy),
                    breaks = c("Near airport", "Other terrain", "Mountains")) +
  labs(x = "Decade", y = "Share of crashes", fill = NULL,
       title = "Where crashes happened") +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 8))
p_mix
save_fig("site_mix_by_decade", p_mix, width = 4.65, height = 3.6)

# Share of each crash site by decade (numbers behind p_mix; used on the slides)
site_mix_tbl <- q4_t |>
  count(decade, site) |>
  group_by(decade) |>
  mutate(pct = round(n / sum(n) * 100)) |>
  ungroup()
site_mix_tbl |> filter(site == "Near airport")   # 30% in the 1940s, 58% in the 2010s
write_csv(site_mix_tbl, here("output", "tables", "q4_site_mix_by_decade.csv"))

# 8b. % no survivors within each terrain, by decade (line chart).
#     Points with fewer than 30 crashes are dropped. If the mix in 8a changes
#     while these lines stay flat, the overall change comes from WHERE crashes
#     happen, not from crashes in the same terrain becoming more survivable.
site_trend <- q4_t |>
  group_by(decade, site) |>
  summarise(pct = mean(all_killed) * 100, n = n(), .groups = "drop") |>
  filter(n >= 30)
write_csv(site_trend, here("output", "tables", "q4_site_trend_by_decade.csv"))

p_trend <- ggplot(site_trend, aes(decade, pct, colour = site)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values = c("Near airport" = blue, "Plain/valley" = "#A5A284",
                                 "Water" = teal, "Desert" = "#D6B25E",
                                 "City" = "#B23A48", "Mountains" = navy)) +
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

p_adjusted <- mix_compare |>
  mutate(series = factor(series, levels = c("Actual", "1950s terrain mix held fixed"))) |>
  ggplot(aes(decade, pct, colour = series)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("Actual" = navy, "1950s terrain mix held fixed" = blue)) +
  scale_x_continuous(breaks = seq(1950, 2010, 10), labels = function(x) paste0(x, "s")) +
  scale_y_continuous(limits = c(35, 60), breaks = seq(35, 60, 5),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Decade", y = "% of crashes with no survivors", colour = NULL,
       title = "% of crashes with no survivors") +
  theme(axis.text.x = element_text(size = 8)) +
  guides(colour = guide_legend(ncol = 1))
p_adjusted
save_fig("mix_adjusted", p_adjusted, width = 4.5, height = 3.6)