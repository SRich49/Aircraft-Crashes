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

# Run once if needed:
# install.packages(c("tidyverse", "here", "showtext"))

library(tidyverse)
library(here)

# -----------------------------------------------------------------------------
# Slide style: same colours, font and theme as q4_naomi.R
# -----------------------------------------------------------------------------
navy <- "#13394F"
grid <- "#A9CDE6"

slide_font <- "sans"
if (requireNamespace("showtext", quietly = TRUE)) {
  font_ok <- tryCatch({ sysfonts::font_add_google("Lexend Deca", "Lexend Deca"); TRUE },
                      error = function(e) FALSE)
  if (font_ok) {
    showtext::showtext_auto()
    showtext::showtext_opts(dpi = 300)
    slide_font <- "Lexend Deca"
  }
}

theme_set(
  theme_minimal(base_size = 10, base_family = slide_font) +
    theme(text              = element_text(colour = navy),
          axis.text         = element_text(colour = navy),
          plot.title        = element_text(size = 11, hjust = 0.5),
          plot.title.position = "plot",
          panel.grid.major  = element_line(colour = grid, linewidth = 0.3),
          panel.grid.minor  = element_blank(),
          plot.background   = element_rect(fill = "transparent", colour = NA),
          panel.background  = element_rect(fill = "transparent", colour = NA),
          legend.background = element_rect(fill = "transparent", colour = NA))
)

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
  geom_line(colour = navy, linewidth = 1) +
  geom_point(colour = navy, size = 2) +
  geom_text(aes(label = paste0(pct_no_survivors, "%")), vjust = -1.2,
            size = 10 / .pt, colour = navy, family = slide_font) +
  scale_x_continuous(breaks = seq(1920, 2010, 10),
                     labels = paste0(seq(1920, 2010, 10), "s")) +
  scale_y_continuous(limits = c(30, 60), breaks = seq(30, 60, 10),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Decade", y = "% of crashes with no survivors",
       title = "% of crashes with no survivors, by decade") +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 8))
p_overall

# Crashes used (for the slide note / report): sum(overall$n)
ggsave(here("output", "figures", "overall_trend.png"), p_overall,
       width = 6.2, height = 3.8, dpi = 300, bg = "transparent")