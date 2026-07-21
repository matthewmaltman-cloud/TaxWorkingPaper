library(theme61)
library(ggplot2)
library(dplyr)
library(zoo)
assignInNamespace("check_spelling", function(x) NULL, "theme61")
setwd("C:/Users/MatthewMaltman/Documents/IncomeAveragingDatalab")
src <- c("e61", "ABS")
pal5 <- palette_e61(5)

decomp <- read.csv("Decomp.csv") |>
  mutate(percentile = income_tile / 10) |>
  group_by(dimension) |>
  arrange(percentile) |>
  mutate(pct_smooth = rollmean(pct_of_variance, k = 10, fill = NA, align = "center")) |>
  ungroup() |>
  filter(!is.na(pct_smooth))

decomp <- decomp |>
  mutate(
    dimension = recode(dimension,
                       "Dim1" = "Income Volatility\n & Timing",
                       "Dim2" = "Medicare Levy",
                       "Dim4" = "Tax Offsets and Other",
                       "Dim5" = "Select Deductions",
                       "Dim6" = "Capital Gains Treatment"
    )
  )

decomp$dimension <- factor(
  decomp$dimension,
  levels = c(
    "Income Volatility\n & Timing",
    "Tax Offsets and Other",
    "Medicare Levy",
    "Capital Gains Treatment",
    "Select Deductions"
  )
)

dim_colours <- setNames(pal5, levels(decomp$dimension))

label_positions <- tibble::tibble(
  dimension = levels(decomp$dimension),
  lbl_x = c(20, 85, 30, 80, 70),
  lbl_y = c(80, 15, 25, 75, 60)
)

p_decomp <- ggplot(decomp, aes(x = percentile, y = pct_smooth, fill = dimension)) +
  geom_area(position = "stack", alpha = 1) +
  add_baseline() +
  scale_fill_manual(values = dim_colours, guide = "none") +
  geom_text(
    data = label_positions,
    aes(x = lbl_x, y = lbl_y, label = dimension),
    colour = "white",
    fontface = "plain",
    size = 2
  ) +
  coord_cartesian(ylim = c(-20, 120)) +
  labs_e61(
    subtitle = "By income percentile, 2012-2022",
    y = "% of variance", x = "Income percentile",
    sources = src
  ) +
  theme_e61()

save_e61("decomp_stacked", plot = p_decomp, format = c("svg", "pdf"), spell_check = FALSE, chart_type = "wide")
cat("Done.\n")
