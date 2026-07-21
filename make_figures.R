# ============================================================
# Tax Working Paper - Figure production from cleared July pull
#   Data: 2021097_O_218_CLEARED/.../For Clearance
#   Four income definitions shown as separate series.
# ============================================================

library(theme61)
library(ggplot2)
library(dplyr)
library(tidyr)
library(zoo)

assignInNamespace("check_spelling", function(x) NULL, "theme61")

base_dir <- "C:/Users/MatthewMaltman/Documents/TaxWorkingPaper"
clr <- file.path(base_dir,
  "2021097_O_218_CLEARED/2021097_O_218_CLEARED/For Clearance")
fig_dir <- file.path(base_dir, "figures")
prev    <- file.path(base_dir, "fig_preview")   # png previews for review
dir.create(prev, showWarnings = FALSE)
setwd(fig_dir)

src <- c("e61", "ABS")

# --- Definition mapping (folder + display label + order) ---
defs <- tibble::tibble(
  folder = c("CPIincome", "NominalIncome", "AveragedIncome", "Lifecycle"),
  label  = c("Real (CPI)", "Nominal", "Avg. income growth", "Lifecycle")
)
def_levels <- defs$label
pal4 <- palette_e61(4)
names(pal4) <- def_levels

read_def <- function(fname) {
  purrr_ok <- requireNamespace("purrr", quietly = TRUE)
  out <- lapply(seq_len(nrow(defs)), function(i) {
    d <- read.csv(file.path(clr, defs$folder[i], fname))
    d$def <- defs$label[i]
    d
  })
  dplyr::bind_rows(out) |>
    mutate(def = factor(def, levels = def_levels))
}

# helper: save pdf+svg to figures and a png preview for review
save_both <- function(name, plot, chart_type = NULL, w = 8, h = 5) {
  args <- list(name, plot = plot, format = c("svg", "pdf"), spell_check = FALSE)
  if (!is.null(chart_type)) args$chart_type <- chart_type
  do.call(save_e61, args)
  ggsave(file.path(prev, paste0(name, ".png")), plot, width = w, height = h, dpi = 130)
}

# ============================================================
# A. AVERAGING FIGURES - four definitions as series
# ============================================================

# ---- Income: change in ATR by percentile ----
inc <- read_def("IncomeIncomeAveraging.csv") |>
  group_by(def) |>
  arrange(income_tile, .by_group = TRUE) |>
  mutate(
    percentile      = income_tile / 10,
    mean_diff_s     = rollmean(mean_diff,          k = 10, fill = NA, align = "center"),
    mean_tax_s      = rollmean(mean_tax_reduction, k = 10, fill = NA, align = "center"),
    better_off_s    = rollmean(better_off,         k = 10, fill = NA, align = "center"),
    total_reduction = mean_tax_reduction * N
  ) |>
  ungroup()

p_inc_pct <- ggplot(inc, aes(percentile, mean_diff_s * 100, colour = def)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  scale_colour_manual(values = pal4) +
  labs_e61(
    title = "Change in long-run tax rate from income averaging",
    subtitle = "By income percentile, 2012-2022",
    y = "ppt.", x = "Income percentile", colour = "",
    sources = src) +
  theme_e61(legend = "bottom")
save_both("avg_income_pct_4def", p_inc_pct)

# ---- Income: $ tax reduction by percentile ----
p_inc_dollar <- ggplot(inc, aes(percentile, mean_tax_s, colour = def)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  scale_colour_manual(values = pal4) +
  labs_e61(
    title = "Annual tax reduction from income averaging",
    subtitle = "By income percentile, 2012-2022",
    y = "$", x = "Income percentile", colour = "",
    sources = src) +
  theme_e61(legend = "bottom")
save_both("avg_income_dollar_4def", p_inc_dollar)

# ---- Income: share better off by percentile ----
p_inc_bo <- ggplot(inc, aes(percentile, better_off_s * 100, colour = def)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  scale_colour_manual(values = pal4) +
  labs_e61(
    title = "Share better off under income averaging",
    subtitle = "By income percentile, 2012-2022",
    y = "%", x = "Income percentile", colour = "",
    sources = src) +
  theme_e61(legend = "bottom")
save_both("avg_income_betteroff_4def", p_inc_bo)

# ---- Age: change in ATR by age, facet by sex ----
age <- read_def("AgeIncomeAveraging.csv") |>
  arrange(def, SEX, AGE_FY_START)

p_age_pct <- ggplot(age, aes(AGE_FY_START, mean_diff * 100, colour = def)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  facet_wrap(~SEX) +
  scale_colour_manual(values = pal4) +
  labs_e61(
    title = "Change in long-run tax rate from income averaging",
    subtitle = "By age and sex, 2012-2022",
    y = "ppt.", x = "Age in 2022", colour = "",
    sources = src) +
  theme_e61(legend = "bottom")
save_both("avg_age_pct_4def", p_age_pct, w = 9)

p_age_dollar <- ggplot(age, aes(AGE_FY_START, mean_tax_reduction, colour = def)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  facet_wrap(~SEX) +
  scale_colour_manual(values = pal4) +
  labs_e61(
    title = "Annual tax reduction from income averaging",
    subtitle = "By age and sex, 2012-2022",
    y = "$", x = "Age in 2022", colour = "",
    sources = src) +
  theme_e61(legend = "bottom")
save_both("avg_age_dollar_4def", p_age_dollar, w = 9)

cat("A. Averaging four-series charts done\n")

# ============================================================
# C. ATR vs ACTUAL benchmark (Restrictions sample, non-extensive)
# ============================================================

atr_levels <- c("Actual", "Real (CPI)", "Nominal", "Avg. income growth", "Lifecycle")
atr_map <- c(
  atr_actual           = "Actual",
  atr_smooth_cpi        = "Real (CPI)",
  atr_smooth_nom        = "Nominal",
  atr_smooth            = "Avg. income growth",
  atr_smooth_lifecycle  = "Lifecycle"
)
pal_atr <- c("Actual" = "black", palette_e61(4))
names(pal_atr) <- atr_levels

# ---- By income percentile ----
pdec <- read.csv(file.path(clr, "Other", "PercentileDecompRestrictions.csv")) |>
  filter(variable %in% names(atr_map)) |>
  mutate(series = factor(atr_map[variable], levels = atr_levels)) |>
  group_by(series) |>
  arrange(pctile, .by_group = TRUE) |>
  mutate(mean_s = rollmean(mean, k = 10, fill = NA, align = "center")) |>
  ungroup()

p_atr_pct <- ggplot(pdec, aes(pctile / 10, mean_s * 100, colour = series)) +
  geom_line(aes(linewidth = series == "Actual")) +
  scale_linewidth_manual(values = c(`TRUE` = 1.1, `FALSE` = 0.7), guide = "none") +
  scale_colour_manual(values = pal_atr) +
  labs_e61(
    title = "Ten-year average tax rate: actual vs averaged benchmarks",
    subtitle = "By income percentile, 2012-2022",
    y = "ATR (%)", x = "Income percentile", colour = "",
    sources = src) +
  theme_e61(legend = "bottom")
save_both("atr_by_percentile", p_atr_pct)

# ---- By age, facet by sex ----
ag <- read.csv(file.path(clr, "Other", "AgeGender.csv")) |>
  filter(variable %in% names(atr_map)) |>
  mutate(
    series = factor(atr_map[variable], levels = atr_levels),
    age    = 2022 - YEAR_OF_BIRTH,
    sex    = ifelse(COMBINED_GENDER == 1, "Male", "Female")
  ) |>
  filter(age >= 20, age <= 75) |>
  arrange(series, sex, age)

p_atr_age <- ggplot(ag, aes(age, mean * 100, colour = series)) +
  geom_line(aes(linewidth = series == "Actual")) +
  scale_linewidth_manual(values = c(`TRUE` = 1.1, `FALSE` = 0.7), guide = "none") +
  facet_wrap(~sex) +
  scale_colour_manual(values = pal_atr) +
  labs_e61(
    title = "Ten-year average tax rate: actual vs averaged benchmarks",
    subtitle = "By age and sex, 2012-2022",
    y = "ATR (%)", x = "Age in 2022", colour = "",
    sources = src) +
  theme_e61(legend = "bottom")
save_both("atr_by_age", p_atr_age, w = 9)

cat("C. ATR benchmark charts done\n")
cat("Previews in:", prev, "\n")
