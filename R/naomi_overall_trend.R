# naomi_overall_trend.R
# Main question: Have plane crashes become more survivable over time?
# Overall trend figure for the start of the results (not part of any one
# sub-question): share of crashes with no survivors, by decade.
#
# Input:  data/clean/crashes_clean.rds (built by R/01_clean.R; run that first)
# Output: output/figures/overall_trend.png, output/tables/overall_trend.csv
#
# Wording: the data contains only crashes, never the number of flights, so this
# shows how survivable a crash was once it happened, not how safe flying is.

library(tidyverse)
library(here)

theme_set(theme_minimal(base_size = 11))   # same plot style as the other scripts

dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("output", "tables"),  recursive = TRUE, showWarnings = FALSE)

crashes <- read_rds(here("data", "clean", "crashes_clean.rds"))

# Decades 1920s-2010s only: the 1910s (1918-1919) and 2020s (2020-2026)
# are incomplete decades with few usable crashes.
overall <- crashes |>
  filter(valid_survival, decade >= 1920, decade <= 2010) |>
  group_by(decade) |>
  summarise(n = n(),
            pct_no_survivors = round(mean(all_killed) * 100))

overall                 # 52% in the 1940s and 1980s, 39% in the 2010s
sum(overall$n)          # crashes used; report this number
write_csv(overall, here("output", "tables", "overall_trend.csv"))

p_overall <- ggplot(overall, aes(decade, pct_no_survivors)) +
  geom_line() +
  geom_point() +
  geom_text(aes(label = paste0(pct_no_survivors, "%")), vjust = -1, size = 3) +
  scale_x_continuous(breaks = seq(1920, 2010, 10),
                     labels = paste0(seq(1920, 2010, 10), "s")) +
  scale_y_continuous(limits = c(30, 60)) +
  labs(x = "Decade", y = "% of crashes with no survivors",
       title = "Share of crashes with no survivors, by decade",
       caption = paste0("Crashes with usable occupant counts, n = ",
                        scales::comma(sum(overall$n)), "."))
p_overall

ggsave(here("output", "figures", "overall_trend.png"), p_overall,
       width = 7, height = 4.5, dpi = 300, bg = "transparent")