# ============================================================
# Income Averaging Datalab - Chart Production
# ============================================================

library(theme61)
library(ggplot2)
library(dplyr)
library(tidyr)
library(zoo)

# Disable spell check (en_AU.dic not installed)
assignInNamespace("check_spelling", function(x) NULL, "theme61")

setwd("C:/Users/MatthewMaltman/Documents/IncomeAveragingDatalab")

# Shared constants
fn_avgincome <- "A person must report at least 8 years of taxable income over the 
decade to be included in the sample. Nominal incomes deflated by average income growth since 2012,
    averaged, then assigned to each year and re-inflated into nominal values."
fn_cpi <- "A person must report at least 8 years of taxable income over the
decade to be included in the sample. Income averaged by apportioning real income across 2012-2022, deflated to nominal using CPI in each year."
fn_nominal <- "A person must report at least 8 years of taxable income over the
decade to be included in the sample. Nominal incomes averaged across 2012-2022 without deflation."
src <- c("e61", "ABS")
pal2 <- palette_e61(2)

# ============================================================
# 1. AGE CHARTS
# ============================================================

age_avg <- read.csv("AgeIncomeAveraging_averageincome.csv") |> arrange(AGE_FY_START, SEX)
age_cpi <- read.csv("AgeIncomeAveraging_CPI.csv") |> arrange(AGE_FY_START, SEX)

# --- Age: % change, avg income adjustment ---
age_avg$y <- age_avg$mean_diff * 100
label_x <- 35

p_age_pct_avgincome <- ggplot(age_avg, aes(x = AGE_FY_START, y = y, colour = SEX)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Average change in long-run tax rate from income averaging",
    subtitle = "By age and sex, 2012-2022",
    y = "ppt.", x = "Age in 2022",
    footnotes = "Nominal incomes deflated by average income growth since 2012,
    averaged, then assigned to each year and re-inflated into nominal for 
    the respective year.",
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Female", x = label_x + 1, y = -2.4, colour = pal2[1]) +
  plot_label("Male", x = label_x + 1, y = -1, colour = pal2[2])

save_e61("age_pct_avgincome", plot = p_age_pct_avgincome, format = c("svg", "pdf"))

# --- Age: $ reduction, avg income adjustment ---
age_avg$y <- age_avg$mean_tax_reduction
m_y <- age_avg$y[age_avg$SEX == "Male" & age_avg$AGE_FY_START == label_x]
f_y <- age_avg$y[age_avg$SEX == "Female" & age_avg$AGE_FY_START == label_x]

p_age_dollar_avgincome <- ggplot(age_avg, aes(x = AGE_FY_START, y = y, colour = SEX)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Average annual tax reduction from income averaging",
    subtitle = "By age and sex, 2012-2022",
    y = "$", x = "Age",
    footnotes = "Nominal incomes deflated by average income growth since 2012,
    averaged, then assigned to each year and re-inflated into nominal values",
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Female", x = label_x + 1, y = -750, colour = pal2[1]) +
  plot_label("Male", x = label_x + 1, y = -1200, colour = pal2[2])

save_e61("age_dollar_avgincome", plot = p_age_dollar_avgincome, format = c("svg", "pdf"), spell_check = FALSE)

# --- Age: % change, CPI adjustment ---
age_cpi$y <- age_cpi$mean_diff * 100
m_y <- age_cpi$y[age_cpi$SEX == "Male" & age_cpi$AGE_FY_START == label_x]
f_y <- age_cpi$y[age_cpi$SEX == "Female" & age_cpi$AGE_FY_START == label_x]

p_age_pct_cpi <- ggplot(age_cpi, aes(x = AGE_FY_START, y = y, colour = SEX)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Average change in long-run tax rate from income averaging",
    subtitle = "By age and sex, 2012-2022",
    y = "ppt.", x = "Age",
    footnotes = fn_cpi,
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Female", x = label_x + 1, y = -3.2, colour = pal2[1]) +
  plot_label("Male", x = label_x + 1, y = -1.8, colour = pal2[2])

save_e61("age_pct_cpi", plot = p_age_pct_cpi, format = c("svg", "pdf"), spell_check = FALSE)

# --- Age: $ reduction, CPI adjustment ---
age_cpi$y <- age_cpi$mean_tax_reduction
m_y <- age_cpi$y[age_cpi$SEX == "Male" & age_cpi$AGE_FY_START == label_x]
f_y <- age_cpi$y[age_cpi$SEX == "Female" & age_cpi$AGE_FY_START == label_x]

p_age_dollar_cpi <- ggplot(age_cpi, aes(x = AGE_FY_START, y = y, colour = SEX)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Average annual tax reduction from income averaging",
    subtitle = "By age and sex, 2012-2022 ",
    y = "$", x = "Age",
    footnotes = fn_cpi,
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Female", x = label_x + 1, y = -1200, colour = pal2[1]) +
  plot_label("Male", x = label_x + 1, y = -2000, colour = pal2[2])

save_e61("age_dollar_cpi", plot = p_age_dollar_cpi, format = c("svg", "pdf"), spell_check = FALSE)

cat("Age charts done\n")

# ============================================================
# 2. INCOME CHARTS - Average income adjustment
# ============================================================

inc_avg <- read.csv("IncomeIncomeAveraging_averageincome.csv") |>
  arrange(income_tile) |>
  mutate(
    percentile = income_tile / 10,
    mean_diff_smooth = rollmean(mean_diff, k = 10, fill = NA, align = "center"),
    mean_tax_smooth = rollmean(mean_tax_reduction, k = 10, fill = NA, align = "center"),
    better_off_smooth = rollmean(better_off, k = 10, fill = NA, align = "center"),
    worse_off_smooth = rollmean(worse_off, k = 10, fill = NA, align = "center")
  )

# --- Income: % by percentile, avg income ---
p_income_pct_avgincome <- ggplot(inc_avg, aes(x = percentile, y = mean_diff_smooth * 100)) +
  geom_line(colour = pal2[1], linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Change in long-tax rate from income averaging",
    subtitle = "By income percentile, 2012-2022 ",
    y = "%", x = "Income percentile",
    footnotes = fn_avgincome,
    sources = src
  ) +
  theme_e61()

save_e61("income_pct_avgincome", plot = p_income_pct_avgincome, format = c("svg", "pdf"), spell_check = FALSE)

# --- Income: better/worse off by percentile, avg income ---
inc_avg_bw <- inc_avg |>
  select(percentile, better_off_smooth, worse_off_smooth) |>
  pivot_longer(cols = c(better_off_smooth, worse_off_smooth), names_to = "outcome", values_to = "share") |>
  mutate(outcome = ifelse(outcome == "better_off_smooth", "Better off", "Worse off"))

mid_idx <- which.min(abs(inc_avg$percentile - 30))
bo_y <- inc_avg$better_off_smooth[mid_idx] * 100
wo_y <- inc_avg$worse_off_smooth[mid_idx] * 100

p_income_betteroff_avgincome <- ggplot(inc_avg_bw, aes(x = percentile, y = share * 100, colour = outcome)) +
  geom_line(linewidth = 0.8) +
  labs_e61(
    title = "Who benefits from income averaging?",
    subtitle = "Share better or worse off, 2012-2022",
    y = "%", x = "Income percentile",
    footnotes = fn_avgincome,
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Better off", x = 45, y = bo_y, colour = pal2[1]) +
  plot_label("Worse off", x = 45, y = wo_y, colour = pal2[2])

save_e61("income_betteroff_avgincome", plot = p_income_betteroff_avgincome, format = c("svg", "pdf"), spell_check = FALSE)

# --- Income: % by mean annual income, avg income ---
inc_avg_byinc <- inc_avg |>
  arrange(mean_annual_income) |>
  mutate(mean_diff_smooth2 = rollmean(mean_diff, k = 10, fill = NA, align = "center"))

p_income_byincome_avgincome <- ggplot(inc_avg_byinc, aes(x = mean_annual_income / 1000, y = mean_diff_smooth2 * 100)) +
  geom_line(colour = pal2[1], linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Change in long-tax rate from income averaging",
    subtitle = "By mean annual income, 2012-2022",
    y = "ppt.", x = "Mean annual income ($'000)",
    footnotes = fn_avgincome,
    sources = src
  ) +
  theme_e61() + xlim(0, 250)

save_e61("income_byincome_avgincome", plot = p_income_byincome_avgincome, format = c("svg", "pdf"), spell_check = FALSE)

# --- Income: share of total tax reduction by percentile, avg income ---
inc_avg_share <- inc_avg |>
  mutate(pctile_group = pmin(ceiling(percentile), 100)) |>
  group_by(pctile_group) |>
  summarise(group_tax_reduction = sum(total_tax_reduction, na.rm = TRUE), .groups = "drop") |>
  mutate(share = group_tax_reduction / sum(group_tax_reduction) * 100)

p_income_share_avgincome <- ggplot(inc_avg_share, aes(x = pctile_group, y = share)) +
  geom_col(fill = pal2[2], width = 0.8) +
  labs_e61(
    title = "Who gets the tax savings?",
    subtitle = "Share of total reduction in tax paid by income percentile, 2012-2022",
    y = "% of total", x = "Income percentile",
    footnotes = fn_avgincome,
    sources = src
  ) +
  theme_e61()

save_e61("income_share_avgincome", plot = p_income_share_avgincome, format = c("svg", "pdf"), spell_check = FALSE)

# ============================================================
# 2b. INCOME CHARTS - CPI adjustment
# ============================================================

inc_cpi <- read.csv("IncomeIncomeAveraging_CPI.csv") |>
  arrange(income_tile) |>
  mutate(
    percentile = income_tile / 10,
    mean_diff_smooth = rollmean(mean_diff, k = 10, fill = NA, align = "center"),
    mean_tax_smooth = rollmean(mean_tax_reduction, k = 10, fill = NA, align = "center"),
    better_off_smooth = rollmean(better_off, k = 10, fill = NA, align = "center"),
    worse_off_smooth = rollmean(worse_off, k = 10, fill = NA, align = "center")
  )

# --- Income: % by percentile, CPI ---
p_income_pct_cpi <- ggplot(inc_cpi, aes(x = percentile, y = mean_diff_smooth * 100)) +
  geom_line(colour = pal2[1], linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Change in long-tax rate from income averaging",
    subtitle = "By income percentile, 2012-2022",
    y = "ppt", x = "Income percentile",
    footnotes = fn_cpi,
    sources = src
  ) +
  theme_e61()

save_e61("income_pct_cpi", plot = p_income_pct_cpi, format = c("svg", "pdf"), spell_check = FALSE)

# --- Income: % by mean annual income, CPI ---
inc_cpi_byinc <- inc_cpi |>
  arrange(mean_annual_income) |>
  mutate(mean_diff_smooth2 = rollmean(mean_diff, k = 10, fill = NA, align = "center"))

p_income_byincome_cpi <- ggplot(inc_cpi_byinc, aes(x = mean_annual_income / 1000, y = mean_diff_smooth2 * 100)) +
  geom_line(colour = pal2[1], linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Change in long-tax rate from income averaging",
    subtitle = "By mean annual income, 2012-2022",
    y = "%", x = "Mean annual income ($'000)",
    footnotes = fn_cpi,
    sources = src
  ) +
  theme_e61() + xlim(0, 250)

save_e61("income_byincome_cpi", plot = p_income_byincome_cpi, format = c("svg", "pdf"), spell_check = FALSE)

# --- Income: share of total tax reduction by percentile, CPI ---
inc_cpi_share <- inc_cpi |>
  mutate(pctile_group = pmin(ceiling(percentile), 100)) |>
  group_by(pctile_group) |>
  summarise(group_tax_reduction = sum(total_tax_reduction, na.rm = TRUE), .groups = "drop") |>
  mutate(share = group_tax_reduction / sum(group_tax_reduction) * 100)

p_income_share_cpi <- ggplot(inc_cpi_share, aes(x = pctile_group, y = share)) +
  geom_col(fill = pal2[2], width = 0.8) +
  labs_e61(
    title = "Who gets the tax savings?",
    subtitle = "Share of total reduction by income percentile, 2012-2022",
    y = "% of total", x = "Income percentile",
    footnotes = fn_cpi,
    sources = src
  ) +
  theme_e61()

save_e61("income_share_cpi", plot = p_income_share_cpi, format = c("svg", "pdf"), spell_check = FALSE)

cat("Income charts done\n")

# ============================================================
# 3. OCCUPATION CHARTS
# ============================================================

occ_avg <- read.csv("OccupationIncomeAveraging_averageincome.csv")
occ_cpi <- read.csv("OccupationIncomeAveraging_CPI.csv")

occ_names <- c(
  "1" = "Managers", "2" = "Professionals", "3" = "Technicians\n& Trades",
  "4" = "Community\n& Personal", "5" = "Clerical",
  "6" = "Sales", "7" = "Machinery\nOperators", "8" = "Labourers"
)

pal8 <- palette_e61(8)

# Shorthand ANZSCO names for outlier labelling
occ_labels <- c(
  "1111" = "CEOs", "1112" = "Gen. Managers", "1213" = "Primary Producers",
  "1311" = "Advertisers", "1321" = "Construction Mgrs", "1322" = "Engineering Mgrs",
  "1323" = "Importers", "1324" = "Manufacturers", "1331" = "ICT Mgrs",
  "1332" = "Misc. ICT Mgrs", "1334" = "Stockbrokers",
  "1335" = "Production Mgrs", "1336" = "Supply Mgrs",
  "1342" = "Health Svc Mgrs", "1343" = "School Principals",
  "1344" = "Welfare Mgrs", "1351" = "Cafe Mgrs", "1391" = "Commissioned Officers",
  "1399" = "Misc. Mgrs", "1411" = "Cafe Owners", "1413" = "Transport Svc Mgrs",
  "1421" = "Retailers", "1492" = "Gallery Mgrs",
  "1493" = "Sports Admin.", "1494" = "Cane Growers", "1499" = "Misc. Mgrs",
  "2121" = "Architects", "2124" = "Surveyors",
  "2211" = "Accountants", "2212" = "Auditors",
  "2221" = "Tax Advisors", "2223" = "Financial Brokers",
  "2231" = "Human Resources", "2241" = "Actuaries", "2242" = "Mathematicians",
  "2244" = "Economists", "2247" = "Mgmt Consultants",
  "2249" = "Misc. Business", "2251" = "Advertising",
  "2252" = "ICT Sales", "2253" = "PR Mgrs", "2254" = "Technical Sales",
  "2311" = "Air Transport", "2321" = "Architects",
  "2324" = "Geologists", "2326" = "Mining Engineers",
  "2332" = "Civil Engineers", "2333" = "Electrical Engineers",
  "2335" = "Mechanical Eng.", "2339" = "Misc. Engineers",
  "2342" = "Chemists", "2343" = "Env. Scientists",
  "2345" = "Life Scientists", "2346" = "Medical Scientists",
  "2411" = "Lecturers", "2412" = "Uni Tutors",
  "2414" = "Secondary Teachers", "2415" = "Special Ed.",
  "2419" = "Misc. Teachers", "2421" = "Uni Lecturers",
  "2422" = "Vocational Trainers",
  "2491" = "Art Teachers", "2492" = "Private Tutors",
  "2512" = "Pharmacists", "2513" = "Dentists",
  "2515" = "Physiotherapists", "2524" = "Optometrists",
  "2525" = "Physiotherapists", "2527" = "Speech Path.",
  "2531" = "Surgeons", "2539" = "Medical Specialists",
  "2541" = "Midwives", "2544" = "Nurse Practitioners",
  "2611" = "ICT Analysts", "2613" = "Software Engineers",
  "2621" = "Database Admins", "2631" = "Networking",
  "2632" = "ICT Security", "2713" = "Solicitors",
  "2721" = "Counsellors", "2722" = "Ministers of Religion",
  "2723" = "Psychologists", "2725" = "Social Workers",
  "3112" = "Civil Drafters", "3114" = "Science Technicians",
  "3121" = "Architecture Assoc.", "3123" = "Electrical Eng. Assoc.",
  "3129" = "Misc. Eng. Tech.", "3131" = "ICT Support",
  "3211" = "Auto Electricians", "3212" = "Electricians",
  "3223" = "Cabinetmakers", "3232" = "Metal Fitters",
  "3312" = "Carpenters", "3322" = "Painting Trades",
  "3332" = "Plasterers", "3341" = "Plumbers",
  "3411" = "Electricians", "3421" = "Aircon Mechanics",
  "3422" = "Electrical Mechanics", "3423" = "Fitters",
  "3424" = "Toolmakers", "3511" = "Bakers",
  "3513" = "Chefs", "3514" = "Cooks",
  "3613" = "Jockeys", "3626" = "Stonemasons",
  "3627" = "Upholsterers", "3911" = "Canvas Workers",
  "3941" = "Cabinetmakers", "3999" = "Misc. Technicians",
  "4111" = "Ambulance Officers", "4114" = "Enrolled Nurses",
  "4117" = "Welfare Workers", "4211" = "Childcare Workers",
  "4221" = "Education Aides", "4231" = "Aged Care",
  "4232" = "Disability Care", "4233" = "Nursing Support",
  "4311" = "Bar Attendants", "4312" = "Cafe Workers",
  "4315" = "Flight Attendants", "4319" = "Waiters",
  "4411" = "Defence Force", "4412" = "Fire Fighters",
  "4413" = "Police", "4421" = "Prison Officers",
  "4422" = "Security Officers", "4511" = "Beauty Therapists",
  "4521" = "Fitness Instructors", "4523" = "Sports Coaches",
  "5111" = "Contract Admins", "5121" = "Office Managers",
  "5122" = "Practice Managers", "5211" = "Personal Assistants",
  "5212" = "Secretaries",
  "5310" = "General Clerks", "5311" = "General Clerks", "5321" = "Keyboard Operators",
  "5411" = "Accounts Clerks", "5421" = "Bank Workers",
  "5511" = "Call Centre", "5512" = "Inquiry Clerks",
  "5513" = "Receptionists", "5521" = "Accounting Clerks",
  "5523" = "HR Clerks", "5612" = "Insurance Clerks",
  "5911" = "Purchasing Officers", "5912" = "Supply Clerks",
  "5992" = "Court Clerks", "5995" = "Survey Interviewers",
  "5999" = "Misc. Clerical",
  "6113" = "Insurance Agents", "6121" = "Real Estate Agents",
  "6211" = "Retail Cashiers", "6214" = "Pharmacy Assistants",
  "6215" = "Retail Supervisors", "6219" = "Misc. Sales",
  "6311" = "Checkout Operators", "6391" = "Telemarketers",
  "7119" = "Misc. Machine Ops", "7122" = "Train Drivers",
  "7129" = "Misc. Train Ops", "7211" = "Bus Drivers",
  "7212" = "Charter Drivers", "7213" = "Taxi Drivers",
  "7312" = "Crane Operators", "7313" = "Drillers",
  "7321" = "Forklift Drivers", "7331" = "Storepersons",
  "7411" = "Delivery Drivers",
  "8112" = "Crop Farm Workers", "8114" = "Garden Workers",
  "8116" = "Mixed Crop Workers", "8211" = "Building Labourers",
  "8212" = "Concreters", "8215" = "Paving Workers",
  "8217" = "Plumbers Assistants", "8219" = "Misc. Construction",
  "8311" = "Food Process Workers", "8313" = "Meat Process Workers",
  "8321" = "Packers", "8322" = "Product Assemblers",
  "8399" = "Misc. Factory Workers",
  "8422" = "Laundry Workers", "8423" = "Housekeepers",
  "8513" = "Domestic Cleaners", "8993" = "Recyclers", "8999" = "Misc. Labourers"
)

# Helper to prep occupation data (just data wrangling, not chart building)
prep_occ <- function(df, y_col) {
  df <- df |>
    mutate(occ_1digit = as.character(floor(occ / 1000)), y = .data[[y_col]]) |>
    filter(as.integer(occ_1digit) <= 8) |>
    arrange(occ)

  present_groups <- sort(unique(df$occ_1digit))
  group_colors <- setNames(pal8[seq_along(present_groups)], present_groups)
  group_bg <- setNames(
    sapply(group_colors, function(col) adjustcolor(col, alpha.f = 0.12)),
    present_groups
  )

  group_summary <- df |>
    group_by(occ_1digit) |>
    summarise(
      mean_y = mean(y, na.rm = TRUE),
      min_occ = min(occ), max_occ = max(occ),
      .groups = "drop"
    ) |>
    mutate(
      xmin = as.integer(occ_1digit) * 1000,
      xmax = as.integer(occ_1digit) * 1000 + 999,
      mid_occ = (xmin + xmax) / 2
    )

  # Tight y-axis limits
  y_range <- range(df$y, na.rm = TRUE)
  y_span <- abs(diff(y_range))
  y_pad <- y_span * 0.10
  y_label_pad <- y_span * 0.18  # room for category labels + top outlier text

  group_summary$label_y <- y_range[2] + y_pad

  # Tight coord limits: room for data + labels + outlier text
  y_lim <- c(y_range[1] - y_pad, y_range[2] + y_label_pad)

  # Rects match y_lim so they fill the visible area exactly
  rects <- group_summary |>
    mutate(fill_col = group_bg[occ_1digit],
           rect_ymin = y_lim[1], rect_ymax = y_lim[2])

  # Bottom outliers (benefit most - most negative y per group)
  outliers_bottom <- df |>
    group_by(occ_1digit) |>
    slice_min(y, n = 1) |>
    ungroup() |>
    mutate(occ_name = ifelse(as.character(occ) %in% names(occ_labels),
                             occ_labels[as.character(occ)],
                             as.character(occ)),
           vjust_dir = -1)

  # Top outliers (benefit least - least negative y per group)
  outliers_top <- df |>
    group_by(occ_1digit) |>
    slice_max(y, n = 1) |>
    ungroup() |>
    mutate(occ_name = ifelse(as.character(occ) %in% names(occ_labels),
                             occ_labels[as.character(occ)],
                             as.character(occ)),
           vjust_dir = 1.5)

  outliers <- bind_rows(outliers_bottom, outliers_top)

  list(df = df, group_summary = group_summary, rects = rects,
       outliers = outliers, group_colors = group_colors, y_lim = y_lim)
}

# --- Occupation: $ reduction, avg income ---
d <- prep_occ(occ_avg, "mean_tax_reduction")

p_occ_dollar_avgincome <- ggplot(d$df, aes(x = occ, y = y)) +
  geom_rect(data = d$rects, aes(xmin = xmin, xmax = xmax, ymin = rect_ymin, ymax = rect_ymax, fill = fill_col),
            inherit.aes = FALSE) +
  add_baseline() +
  geom_segment(data = d$group_summary,
               aes(x = xmin, xend = xmax, y = mean_y, yend = mean_y),
               colour = d$group_colors[d$group_summary$occ_1digit], linewidth = 0.7, inherit.aes = FALSE) +
  geom_point(aes(colour = occ_1digit), shape = 21, fill = NA, size = 1.8, stroke = 0.5, alpha = 0.7) +
  scale_colour_manual(values = d$group_colors, guide = "none") +
  scale_fill_identity() +
  annotate("text", x = d$group_summary$mid_occ, y = d$group_summary$label_y,
           label = occ_names[d$group_summary$occ_1digit], size = 1.5, fontface = "bold", lineheight = 0.75) +
  geom_text(data = d$outliers, aes(label = occ_name, vjust = vjust_dir), size = 1.6, colour = "grey30", check_overlap = TRUE) +
  labs_e61(
    title = "Tax savings by occupation",
    subtitle = "By 4-digit ANZSCO code, 2012-2022",
    y = "$ (lines = group avg.)", x = "Occupation code (ANZSCO)",
    footnotes = fn_avgincome,
    sources = src
  ) +
  scale_x_continuous(breaks = seq(1000, 8000, 1000), limits = c(1000, 9000)) +
  coord_cartesian(ylim = d$y_lim, clip = "off") +
  theme_e61()

save_e61("occ_dollar_avgincome", plot = p_occ_dollar_avgincome, format = c("svg", "pdf"), spell_check = FALSE, auto_scale = FALSE, chart_type = "wide")

# --- Occupation: % change, avg income ---
d <- prep_occ(occ_avg |> mutate(mean_diff_pct = mean_diff * 100), "mean_diff_pct")

p_occ_pct_avgincome <- ggplot(d$df, aes(x = occ, y = y)) +
  geom_rect(data = d$rects, aes(xmin = xmin, xmax = xmax, ymin = rect_ymin, ymax = rect_ymax, fill = fill_col),
            inherit.aes = FALSE) +
  add_baseline() +
  geom_segment(data = d$group_summary,
               aes(x = xmin, xend = xmax, y = mean_y, yend = mean_y),
               colour = d$group_colors[d$group_summary$occ_1digit], linewidth = 0.7, inherit.aes = FALSE) +
  geom_point(aes(colour = occ_1digit), shape = 21, fill = NA, size = 1.8, stroke = 0.5, alpha = 0.7) +
  scale_colour_manual(values = d$group_colors, guide = "none") +
  scale_fill_identity() +
  annotate("text", x = d$group_summary$mid_occ, y = d$group_summary$label_y,
           label = occ_names[d$group_summary$occ_1digit], size = 1.5, fontface = "bold", lineheight = 0.75) +
  geom_text(data = d$outliers, aes(label = occ_name, vjust = vjust_dir), size = 1.6, colour = "grey30", check_overlap = TRUE) +
  labs_e61(
    title = "Reduction in Long-Run Tax Rate occupation",
    subtitle = "By 4-digit ANZSCO code, 2012-2022",
    y = "mean ppt. (lines = Occuaption Code AVerage.)", x = "Occupation code (ANZSCO)",
    footnotes = fn_avgincome,
    sources = src
  ) +
  scale_x_continuous(breaks = seq(1000, 8000, 1000), limits = c(1000, 9000)) +
  coord_cartesian(ylim = d$y_lim, clip = "off") +
  theme_e61()

save_e61("occ_pct_avgincome", plot = p_occ_pct_avgincome, format = c("svg", "pdf"), spell_check = FALSE, auto_scale = FALSE, chart_type = "wide")

# --- Occupation: $ reduction, CPI ---
d <- prep_occ(occ_cpi, "mean_tax_reduction")

p_occ_dollar_cpi <- ggplot(d$df, aes(x = occ, y = y)) +
  geom_rect(data = d$rects, aes(xmin = xmin, xmax = xmax, ymin = rect_ymin, ymax = rect_ymax, fill = fill_col),
            inherit.aes = FALSE) +
  add_baseline() +
  geom_segment(data = d$group_summary,
               aes(x = xmin, xend = xmax, y = mean_y, yend = mean_y),
               colour = d$group_colors[d$group_summary$occ_1digit], linewidth = 0.7, inherit.aes = FALSE) +
  geom_point(aes(colour = occ_1digit), shape = 21, fill = NA, size = 1.8, stroke = 0.5, alpha = 0.7) +
  scale_colour_manual(values = d$group_colors, guide = "none") +
  scale_fill_identity() +
  annotate("text", x = d$group_summary$mid_occ, y = d$group_summary$label_y,
           label = occ_names[d$group_summary$occ_1digit], size = 1.5, fontface = "bold", lineheight = 0.75) +
  geom_text(data = d$outliers, aes(label = occ_name, vjust = vjust_dir), size = 1.6, colour = "grey30", check_overlap = TRUE) +
  labs_e61(
    title = "Tax savings by occupation",
    subtitle = "By 4-digit ANZSCO code, 2012-2022",
    y = "$ (lines = group avg.)", x = "Occupation code (ANZSCO)",
    footnotes = fn_cpi,
    sources = src
  ) +
  scale_x_continuous(breaks = seq(1000, 8000, 1000), limits = c(1000, 9000)) +
  coord_cartesian(ylim = d$y_lim, clip = "off") +
  theme_e61()

save_e61("occ_dollar_cpi", plot = p_occ_dollar_cpi, format = c("svg", "pdf"), spell_check = FALSE, auto_scale = FALSE, chart_type = "wide")

# --- Occupation: % change, CPI ---
d <- prep_occ(occ_cpi |> mutate(mean_diff_pct = mean_diff * 100), "mean_diff_pct")

p_occ_pct_cpi <- ggplot(d$df, aes(x = occ, y = y)) +
  geom_rect(data = d$rects, aes(xmin = xmin, xmax = xmax, ymin = rect_ymin, ymax = rect_ymax, fill = fill_col),
            inherit.aes = FALSE) +
  add_baseline() +
  geom_segment(data = d$group_summary,
               aes(x = xmin, xend = xmax, y = mean_y, yend = mean_y),
               colour = d$group_colors[d$group_summary$occ_1digit], linewidth = 0.7, inherit.aes = FALSE) +
  geom_point(aes(colour = occ_1digit), shape = 21, fill = NA, size = 1.8, stroke = 0.5, alpha = 0.7) +
  scale_colour_manual(values = d$group_colors, guide = "none") +
  scale_fill_identity() +
  annotate("text", x = d$group_summary$mid_occ, y = d$group_summary$label_y,
           label = occ_names[d$group_summary$occ_1digit], size = 1.5, fontface = "bold", lineheight = 0.75) +
  geom_text(data = d$outliers, aes(label = occ_name, vjust = vjust_dir), size = 1.6, colour = "grey30", check_overlap = TRUE) +
  labs_e61(
    title = "Tax savings by occupation",
    subtitle = "By 4-digit ANZSCO code, 2012-2022",
    y = "ppt. (lines = group avg.)", x = "Occupation code (ANZSCO)",
    footnotes = fn_cpi,
    sources = src
  ) +
  scale_x_continuous(breaks = seq(1000, 8000, 1000), limits = c(1000, 9000)) +
  coord_cartesian(ylim = d$y_lim, clip = "off") +
  theme_e61()

save_e61("occ_pct_cpi", plot = p_occ_pct_cpi, format = c("svg", "pdf"), spell_check = FALSE, auto_scale = FALSE, chart_type = "wide")

cat("Occupation charts (CPI & avg income) done\n")

# ============================================================
# 4. AGE CHARTS - Nominal (no deflation)
# ============================================================

age_nom <- read.csv("AgeIncomeAveraging.csv") |> arrange(AGE_FY_START, SEX)

# --- Age: % change, nominal ---
age_nom$y <- age_nom$mean_diff * 100

p_age_pct_nominal <- ggplot(age_nom, aes(x = AGE_FY_START, y = y, colour = SEX)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Average change in long-run tax rate from income averaging",
    subtitle = "By age and sex, 2012-2022",
    y = "ppt.", x = "Age in 2022",
    footnotes = fn_nominal,
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Female", x = label_x + 1, y = -2.2, colour = pal2[1]) +
  plot_label("Male", x = label_x + 1, y = -1.0, colour = pal2[2])

save_e61("age_pct_nominal", plot = p_age_pct_nominal, format = c("svg", "pdf"), spell_check = FALSE)

# --- Age: $ reduction, nominal ---
age_nom$y <- age_nom$mean_tax_reduction

p_age_dollar_nominal <- ggplot(age_nom, aes(x = AGE_FY_START, y = y, colour = SEX)) +
  geom_line(linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Average annual tax reduction from income averaging",
    subtitle = "By age and sex, 2012-2022",
    y = "$", x = "Age",
    footnotes = fn_nominal,
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Female", x = label_x + 1, y = -800, colour = pal2[1]) +
  plot_label("Male", x = label_x + 1, y = -620, colour = pal2[2])

save_e61("age_dollar_nominal", plot = p_age_dollar_nominal, format = c("svg", "pdf"), spell_check = FALSE)

cat("Age nominal charts done\n")

# ============================================================
# 5. INCOME CHARTS - Nominal (no deflation)
# ============================================================

inc_nom <- read.csv("IncomeIncomeAveraging.csv") |>
  arrange(income_tile) |>
  mutate(
    percentile = income_tile / 10,
    mean_diff_smooth = rollmean(mean_diff, k = 10, fill = NA, align = "center"),
    mean_tax_smooth = rollmean(mean_tax_reduction, k = 10, fill = NA, align = "center"),
    better_off_smooth = rollmean(better_off, k = 10, fill = NA, align = "center"),
    worse_off_smooth = rollmean(worse_off, k = 10, fill = NA, align = "center")
  )

# --- Income: % by percentile, nominal ---
p_income_pct_nominal <- ggplot(inc_nom, aes(x = percentile, y = mean_diff_smooth * 100)) +
  geom_line(colour = pal2[1], linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Change in long-tax rate from income averaging",
    subtitle = "By income percentile, 2012-2022",
    y = "ppt.", x = "Income percentile",
    footnotes = fn_nominal,
    sources = src
  ) +
  theme_e61()

save_e61("income_pct_nominal", plot = p_income_pct_nominal, format = c("svg", "pdf"), spell_check = FALSE)

# --- Income: better/worse off by percentile, nominal ---
inc_nom_bw <- inc_nom |>
  select(percentile, better_off_smooth, worse_off_smooth) |>
  pivot_longer(cols = c(better_off_smooth, worse_off_smooth), names_to = "outcome", values_to = "share") |>
  mutate(outcome = ifelse(outcome == "better_off_smooth", "Better off", "Worse off"))

mid_idx <- which.min(abs(inc_nom$percentile - 30))
bo_y <- inc_nom$better_off_smooth[mid_idx] * 100
wo_y <- inc_nom$worse_off_smooth[mid_idx] * 100

p_income_betteroff_nominal <- ggplot(inc_nom_bw, aes(x = percentile, y = share * 100, colour = outcome)) +
  geom_line(linewidth = 0.8) +
  labs_e61(
    title = "Who benefits from income averaging?",
    subtitle = "Share better or worse off, 2012-2022",
    y = "%", x = "Income percentile",
    footnotes = fn_nominal,
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61() +
  plot_label("Better off", x = 45, y = bo_y, colour = pal2[1]) +
  plot_label("Worse off", x = 45, y = wo_y, colour = pal2[2])

save_e61("income_betteroff_nominal", plot = p_income_betteroff_nominal, format = c("svg", "pdf"), spell_check = FALSE)

# --- Income: % by mean annual income, nominal ---
inc_nom_byinc <- inc_nom |>
  arrange(mean_annual_income) |>
  mutate(mean_diff_smooth2 = rollmean(mean_diff, k = 10, fill = NA, align = "center"))

p_income_byincome_nominal <- ggplot(inc_nom_byinc, aes(x = mean_annual_income / 1000, y = mean_diff_smooth2 * 100)) +
  geom_line(colour = pal2[1], linewidth = 0.8) +
  add_baseline() +
  labs_e61(
    title = "Change in long-tax rate from income averaging",
    subtitle = "By mean annual income, 2012-2022",
    y = "ppt.", x = "Mean annual income ($'000)",
    footnotes = fn_nominal,
    sources = src
  ) +
  theme_e61() + xlim(0, 250)

save_e61("income_byincome_nominal", plot = p_income_byincome_nominal, format = c("svg", "pdf"), spell_check = FALSE)

cat("Income nominal charts done\n")

# ============================================================
# 6. OCCUPATION CHARTS - Nominal (no deflation)
# ============================================================

occ_nom <- read.csv("OccupationIncomeAveraging.csv")

# --- Occupation: $ reduction, nominal ---
d <- prep_occ(occ_nom, "mean_tax_reduction")

p_occ_dollar_nominal <- ggplot(d$df, aes(x = occ, y = y)) +
  geom_rect(data = d$rects, aes(xmin = xmin, xmax = xmax, ymin = rect_ymin, ymax = rect_ymax, fill = fill_col),
            inherit.aes = FALSE) +
  add_baseline() +
  geom_segment(data = d$group_summary,
               aes(x = xmin, xend = xmax, y = mean_y, yend = mean_y),
               colour = d$group_colors[d$group_summary$occ_1digit], linewidth = 0.7, inherit.aes = FALSE) +
  geom_point(aes(colour = occ_1digit), shape = 21, fill = NA, size = 1.8, stroke = 0.5, alpha = 0.7) +
  scale_colour_manual(values = d$group_colors, guide = "none") +
  scale_fill_identity() +
  annotate("text", x = d$group_summary$mid_occ, y = d$group_summary$label_y,
           label = occ_names[d$group_summary$occ_1digit], size = 1.5, fontface = "bold", lineheight = 0.75) +
  geom_text(data = d$outliers, aes(label = occ_name, vjust = vjust_dir), size = 1.6, colour = "grey30", check_overlap = TRUE) +
  labs_e61(
    title = "Tax savings by occupation",
    subtitle = "By 4-digit ANZSCO code, 2012-2022",
    y = "$ (lines = group avg.)", x = "Occupation code (ANZSCO)",
    footnotes = fn_nominal,
    sources = src
  ) +
  scale_x_continuous(breaks = seq(1000, 8000, 1000), limits = c(1000, 9000)) +
  coord_cartesian(ylim = d$y_lim, clip = "off") +
  theme_e61()

save_e61("occ_dollar_nominal", plot = p_occ_dollar_nominal, format = c("svg", "pdf"), spell_check = FALSE, auto_scale = FALSE, chart_type = "wide")

# --- Occupation: % change, nominal ---
d <- prep_occ(occ_nom |> mutate(mean_diff_pct = mean_diff * 100), "mean_diff_pct")

p_occ_pct_nominal <- ggplot(d$df, aes(x = occ, y = y)) +
  geom_rect(data = d$rects, aes(xmin = xmin, xmax = xmax, ymin = rect_ymin, ymax = rect_ymax, fill = fill_col),
            inherit.aes = FALSE) +
  add_baseline() +
  geom_segment(data = d$group_summary,
               aes(x = xmin, xend = xmax, y = mean_y, yend = mean_y),
               colour = d$group_colors[d$group_summary$occ_1digit], linewidth = 0.7, inherit.aes = FALSE) +
  geom_point(aes(colour = occ_1digit), shape = 21, fill = NA, size = 1.8, stroke = 0.5, alpha = 0.7) +
  scale_colour_manual(values = d$group_colors, guide = "none") +
  scale_fill_identity() +
  annotate("text", x = d$group_summary$mid_occ, y = d$group_summary$label_y,
           label = occ_names[d$group_summary$occ_1digit], size = 1.5, fontface = "bold", lineheight = 0.75) +
  geom_text(data = d$outliers, aes(label = occ_name, vjust = vjust_dir), size = 1.6, colour = "grey30", check_overlap = TRUE) +
  labs_e61(
    title = "Reduction in Long-Run Tax Rate by occupation",
    subtitle = "By 4-digit ANZSCO code, 2012-2022",
    y = "mean ppt. (lines = group avg.)", x = "Occupation code (ANZSCO)",
    footnotes = fn_nominal,
    sources = src
  ) +
  scale_x_continuous(breaks = seq(1000, 8000, 1000), limits = c(1000, 9000)) +
  coord_cartesian(ylim = d$y_lim, clip = "off") +
  theme_e61()

save_e61("occ_pct_nominal", plot = p_occ_pct_nominal, format = c("svg", "pdf"), spell_check = FALSE, auto_scale = FALSE, chart_type = "wide")

cat("Occupation nominal charts done\n")

# ============================================================
# 7. DECOMPOSITION CHART - Stacked area (Shapley)
# ============================================================
# ============================================================
# 7. DECOMPOSITION CHART - Stacked area (Shapley)
# ============================================================
decomp <- read.csv("Decomp.csv") |>
  mutate(percentile = income_tile / 10) |>
  group_by(dimension) |>
  arrange(percentile) |>
  mutate(pct_smooth = rollmean(pct_of_variance, k = 10, fill = NA, align = "center")) |>
  ungroup() |>
  filter(!is.na(pct_smooth))

# Rename dimensions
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

# Factor order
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

pal5 <- palette_e61(5)
dim_colours <- setNames(pal5, levels(decomp$dimension))

# Manual label positions (X and Y)
label_positions <- tibble::tibble(
  dimension = levels(decomp$dimension),
  lbl_x = c(20, 85, 30, 80, 70),     # tweak X positions
  lbl_y = c(80, 15, 25, 75, 60)       # tweak Y positions individually
)

# Plot
p_decomp <- ggplot(decomp, aes(x = percentile, y = pct_smooth, fill = dimension)) +
  geom_area(position = "stack", alpha = 1) +
  add_baseline() +
  scale_fill_manual(values = dim_colours, guide = "none") +
  geom_text(
    data = label_positions,
    aes(x = lbl_x, y = lbl_y, label = dimension),
    colour = "white",
    fontface = "plain",
    size = 2  # same small size for all
  ) +
  coord_cartesian(ylim = c(-20, 120)) +
  labs_e61(
    subtitle = "By income percentile, 2012-2022",
    y = "% of variance", x = "Income percentile",
    sources = src
  ) +
  theme_e61()

# Save chart
save_e61("decomp_stacked", plot = p_decomp, format = c("svg", "pdf"), spell_check = FALSE, chart_type = "wide")

cat("Decomp chart done\n")
# ============================================================
# 8. DISTRIBUTION CHARTS
# ============================================================

dist <- read.csv("distribution.csv") |>
  mutate(
    percentile = income_tile / 10,
    spread = p90 - p10
  ) |>
  group_by(variable) |>
  arrange(income_tile) |>
  mutate(spread_smooth = rollmean(spread, k = 10, fill = NA, align = "center")) |>
  ungroup() |>
  filter(!is.na(spread_smooth))

# --- Distribution: p90-p10 spread, all variables ---
pal7 <- palette_e61(7)
var_order <- sort(unique(dist$variable))
var_colours <- setNames(pal7, var_order)

p_dist_spread <- ggplot(dist, aes(x = percentile, y = spread_smooth, colour = variable)) +
  geom_line(linewidth = 0.8) +
  labs_e61(
    title = "Dispersion of tax rates across income percentiles",
    subtitle = "p90-p10 range by income percentile, 2012-2022",
    y = "p90 - p10", x = "Income percentile",
    sources = src
  ) +
  scale_colour_manual(values = var_colours, guide = "none") +
  theme_e61()

# Labels top-right, evenly spaced with 0.02 gap
lbl_dist <- dist |>
  group_by(variable) |>
  slice(1) |>
  ungroup() |>
  arrange(variable)

top_y <- max(dist$spread_smooth, na.rm = TRUE)
for (i in seq_len(nrow(lbl_dist))) {
  p_dist_spread <- p_dist_spread +
    plot_label(lbl_dist$variable[i], x = 50,
               y = top_y - (i - 1) * 0.02,
               colour = var_colours[lbl_dist$variable[i]])
}

save_e61("dist_spread", plot = p_dist_spread, format = c("svg", "pdf"), spell_check = FALSE)


save_e61("dist_spread_all", plot = p_dist_spread, format = c("svg", "pdf"), spell_check = FALSE)

# --- Distribution: tax_full median + p10-p90 ribbon ---
dist_tf <- read.csv("distribution.csv") |>
  filter(variable == "TI_nothing") |>
  mutate(percentile = income_tile / 10) |>
  arrange(income_tile) |>
  mutate(
    p10_smooth = rollmean(p10 *100, k = 10, fill = NA, align = "center"),
    p50_smooth = rollmean(p50 * 100, k = 10, fill = NA, align = "center"),
    p90_smooth = rollmean(p90 * 100, k = 10, fill = NA, align = "center")
  ) |>
  filter(!is.na(p50_smooth))

dist_tf <- subset(dist_tf, dist_tf$percentile > 5)


p_dist_tf <- ggplot(dist_tf, aes(x = percentile)) +
  geom_ribbon(aes(ymin = p10_smooth, ymax = p90_smooth),
              fill = e61_tealdark, alpha = 0.35) +
  geom_line(aes(y = p50_smooth), linewidth = 0.5) +
  labs_e61(
    title = "Distribution of effective tax rates",
    subtitle = "Median (line) with p10-p90 range (shaded), 2012-2022",
    y = "Effective tax rate", x = "Income percentile",
    sources = src
  ) +
  theme_e61()

save_e61("dist_taxfull_median", plot = p_dist_tf, format = c("svg", "pdf"), spell_check = FALSE)

p_dist_tf <- ggplot(dist_tf, aes(x = percentile, y = p90_smooth - p10_smooth )) +
  geom_line(linewidth = 0.5) +
  labs_e61(
    title = "Dispersion effective tax rates",
    subtitle = "p10-p90 range, 2012-2022",
    y = "Effective tax rate", x = "Income percentile",
    sources = src
  ) +
  theme_e61() + scale_y_continuous_e61(limits = c(0, 10, 2.5))

save_e61("dist_taxfull_p90p10", plot = p_dist_tf, format = c("svg", "pdf", "png"), spell_check = FALSE)



# --- Distribution: TI_nothing vs TI_averaged p90-p10 spread ---
dist_compare <- read.csv("distribution.csv") |>
  filter(variable %in% c("TI_nothing", "TI_averaged")) |>
  mutate(
    percentile = income_tile / 10,
    spread = (p90 - p10) * 100
  ) |>
  group_by(variable) |>
  arrange(income_tile) |>
  mutate(spread_smooth = rollmean(spread, k = 10, fill = NA, align = "center")) |>
  ungroup() |>
  filter(!is.na(spread_smooth), percentile > 5)

plot_labels <- c(
  "TI_nothing"  = "Current Dispersion",
  "TI_averaged" = "Under Income\nAveraging"
)

dist_compare$label <- plot_labels[dist_compare$variable]

p_compare <- ggplot(dist_compare, aes(x = percentile, y = spread_smooth, colour = label)) +
  geom_line(linewidth = 0.8) +
  labs_e61(
    title = "Dispersion of effective tax rates",
    subtitle = "p90-p10 range by income percentile, 2012-2022",
    y = "p90 - p10 (ppt)", x = "Income percentile",
    sources = src
  ) +
  scale_colour_e61() +
  theme_e61()

save_e61("dist_nothing_vs_averaged", plot = p_compare, format = c("svg", "pdf", "png"), spell_check = FALSE)

cat("Distribution charts done\n")
cat("\nAll charts saved to:", getwd(), "\n")
