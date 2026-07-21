library(theme61)
library(ggplot2)
library(dplyr)
library(zoo)
assignInNamespace("check_spelling", function(x) NULL, "theme61")
setwd("C:/Users/MatthewMaltman/Documents/IncomeAveragingDatalab")
src <- c("e61", "ABS")

dist_tf <- read.csv("distribution.csv") |>
  filter(variable == "TI_nothing") |>
  mutate(percentile = income_tile / 10) |>
  arrange(income_tile) |>
  mutate(
    p10_smooth = rollmean(p10 * 100, k = 10, fill = NA, align = "center"),
    p50_smooth = rollmean(p50 * 100, k = 10, fill = NA, align = "center"),
    p90_smooth = rollmean(p90 * 100, k = 10, fill = NA, align = "center")
  ) |>
  filter(!is.na(p50_smooth), percentile > 5)

p1 <- ggplot(dist_tf, aes(x = percentile)) +
  geom_ribbon(aes(ymin = p10_smooth, ymax = p90_smooth),
              fill = e61_tealdark, alpha = 0.35) +
  geom_line(aes(y = p50_smooth), linewidth = 0.5) +
  labs_e61(
    subtitle = "A. Distribution of effective tax rates",
    y = "Effective tax rate", x = "Income percentile",
    sources = src
  ) +
  theme_e61()

p2 <- ggplot(dist_tf, aes(x = percentile, y = p90_smooth - p10_smooth)) +
  geom_line(linewidth = 0.5) +
  labs_e61(
    subtitle = "B. Dispersion of effective tax rates",
    y = "p90 - p10 (ppt)", x = "Income percentile",
    sources = src
  ) +
  theme_e61() + scale_y_continuous_e61(limits = c(0, 10, 2.5))

save_e61("dist_fig1_combined", p1, p2,
         format = c("svg", "pdf"), chart_type = "wide", spell_check = FALSE)
cat("Done.\n")
