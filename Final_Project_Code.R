# STAT 184 Final Project - Anush Desai
# Complete R code from Final_Project_Report.qmd (same code, same order).
#
# Question: Did the electric range of battery electric cars improve from
# model year 2011 to 2020, and is the improvement explained by Tesla alone?
#
# Data: Washington State Department of Licensing, Electric Vehicle Population Data
#   https://data.wa.gov/Transportation/Electric-Vehicle-Population-Data/f6w7-q2d2
#   Downloaded Dec 19, 2026 from https://data.wa.gov/resource/f6w7-q2d2.csv?$limit=1000000
#   Saved unchanged as Electric_Vehicle_Population_Data.csv.gz. License: ODbL 1.0.
#
# How to run in RStudio:
#   1. Keep this script and Electric_Vehicle_Population_Data.csv.gz in the same
#      folder (or open Final_Project.Rproj, which sets the folder automatically).
#   2. Install packages once (line below).
#   3. Press Cmd/Ctrl + Shift + Enter (Source with Echo) so every table and plot shows.

# Install once in the Console, if needed:
# install.packages(c("readr", "dplyr", "tidyr", "ggplot2", "knitr", "scales"))
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(knitr)

ev_raw <- read_csv("Electric_Vehicle_Population_Data.csv.gz", show_col_types = FALSE)
n_raw  <- nrow(ev_raw)
n_cols <- ncol(ev_raw)
year_min <- min(ev_raw$model_year)
year_max <- max(ev_raw$model_year)

# Check for repeated vehicles (each car has a unique DOL vehicle ID)
n_dupe_ids <- sum(duplicated(ev_raw$dol_vehicle_id))

# Counts by vehicle type
type_counts <- count(ev_raw, ev_type)

# Battery electric vehicles only: plug-in hybrids also have a gas engine,
# so their "electric range" means something different.
bev <- ev_raw |>
  filter(ev_type == "Battery Electric Vehicle (BEV)")
n_bev <- nrow(bev)

# Share of BEVs with a recorded range (> 0) for each model year.
# DOL records 0 when the range "has not been researched".
range_known <- bev |>
  group_by(model_year) |>
  summarise(vehicles = n(),
            pct_with_range = mean(electric_range > 0, na.rm = TRUE) * 100)

# Keep model years 2011-2020: the first year with more than a handful
# of cars through the last year where range is recorded.
bev_1120 <- bev |>
  filter(model_year >= 2011, model_year <= 2020)
n_1120 <- nrow(bev_1120)

n_zero_range <- sum(bev_1120$electric_range == 0 | is.na(bev_1120$electric_range))

# Vehicle-level table: one row per registered car with a known range
bev_cars <- bev_1120 |>
  filter(!is.na(electric_range), electric_range > 0) |>
  mutate(tesla = if_else(make == "TESLA", "Tesla", "Other brands"))
n_cars <- nrow(bev_cars)

# Model-level table: one row per make-model-year.
# A few models list two ranges in one year (different battery sizes);
# keep the longest range, which is the best version available that year.
bev_models <- bev_cars |>
  group_by(make, model, model_year, tesla) |>
  summarise(range = max(electric_range),
            n_registered = n(),
            .groups = "drop")
n_models <- nrow(bev_models)
n_multi_range <- bev_cars |>
  distinct(make, model, model_year, electric_range) |>
  count(make, model, model_year) |>
  filter(n > 1) |>
  nrow()

bev |>
  filter(model_year >= 2010) |>
  mutate(range_status = if_else(electric_range > 0, "Range recorded", "Range missing (0)")) |>
  count(model_year, range_status) |>
  ggplot(aes(x = model_year, y = n, fill = range_status)) +
  geom_col() +
  geom_vline(xintercept = 2020.5, linetype = "dashed") +
  scale_fill_manual(values = c("Range missing (0)" = "darkorange", "Range recorded" = "steelblue")) +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(x = "Model year", y = "Registered BEVs", fill = NULL) +
  theme_bw() +
  theme(legend.position = "top")

summary_tbl <- bind_rows(
  bev_models |>
    group_by(Group = tesla) |>
    summarise(Unit = "Models", n = n(), Min = min(range), Median = median(range),
              Mean = mean(range), Max = max(range)),
  bev_cars |>
    group_by(Group = tesla) |>
    summarise(Unit = "Cars", n = n(), Min = min(electric_range),
              Median = median(electric_range), Mean = mean(electric_range),
              Max = max(electric_range))
)
kable(summary_tbl, digits = 0)

ggplot(bev_models, aes(x = model_year, y = range, color = tesla)) +
  geom_point(position = position_jitter(width = 0.15, height = 0, seed = 184),
             alpha = 0.8, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  scale_x_continuous(breaks = 2011:2020) +
  scale_color_manual(values = c("Other brands" = "steelblue", "Tesla" = "firebrick")) +
  labs(x = "Model year", y = "EPA electric range (miles)", color = NULL) +
  theme_bw() +
  theme(legend.position = "top")

bev_cars |>
  group_by(model_year, tesla) |>
  summarise(avg_range = mean(electric_range), .groups = "drop") |>
  ggplot(aes(x = model_year, y = avg_range, color = tesla)) +
  geom_line(linewidth = 1) +
  geom_point() +
  scale_x_continuous(breaks = 2011:2020) +
  scale_color_manual(values = c("Other brands" = "steelblue", "Tesla" = "firebrick")) +
  labs(x = "Model year", y = "Average range (miles)", color = NULL) +
  theme_bw() +
  theme(legend.position = "top")

range_model <- lm(range ~ model_year + tesla, data = bev_models)
model_sum <- summary(range_model)
ci <- confint(range_model)

year_slope <- coef(range_model)[["model_year"]]
year_lo    <- ci["model_year", 1]
year_hi    <- ci["model_year", 2]
tesla_gap  <- coef(range_model)[["teslaTesla"]]
tesla_lo   <- ci["teslaTesla", 1]
tesla_hi   <- ci["teslaTesla", 2]
r2         <- model_sum$r.squared
resid_se   <- model_sum$sigma

# Does the year trend differ for Tesla? Compare with an interaction model.
model_int <- lm(range ~ model_year * tesla, data = bev_models)
int_test  <- anova(range_model, model_int)
int_p     <- int_test$`Pr(>F)`[2]
slope_other <- coef(model_int)[["model_year"]]
slope_tesla <- slope_other + coef(model_int)[["model_year:teslaTesla"]]

coef_tbl <- data.frame(
  Term      = c("Intercept", "Model year (per year)", "Tesla (vs other brands)"),
  Estimate  = coef(range_model),
  Std_Error = model_sum$coefficients[, 2],
  CI_low    = ci[, 1],
  CI_high   = ci[, 2],
  p_value   = format.pval(model_sum$coefficients[, 4], digits = 3)
)

kable(coef_tbl, digits = 1, row.names = FALSE,
      col.names = c("Term", "Estimate", "Std. Error", "95% CI low", "95% CI high", "p-value"))

bev_models <- bev_models |>
  mutate(fitted = fitted(range_model), resid = resid(range_model))

diag_data <- bind_rows(
  data.frame(panel = "Residuals vs fitted", x = bev_models$fitted, y = bev_models$resid),
  data.frame(panel = "Normal Q-Q",
             x = qnorm(ppoints(nrow(bev_models))), y = sort(bev_models$resid))
) |>
  mutate(panel = factor(panel, levels = c("Residuals vs fitted", "Normal Q-Q")))

ggplot(diag_data, aes(x = x, y = y)) +
  geom_point(alpha = 0.6) +
  geom_hline(data = data.frame(panel = factor("Residuals vs fitted",
                                              levels = levels(diag_data$panel))),
             aes(yintercept = 0), linetype = "dashed") +
  geom_abline(data = data.frame(panel = factor("Normal Q-Q", levels = levels(diag_data$panel)),
                                intercept = mean(bev_models$resid), slope = sd(bev_models$resid)),
              aes(intercept = intercept, slope = slope), color = "red") +
  geom_smooth(data = filter(diag_data, panel == "Residuals vs fitted"),
              method = "loess", formula = y ~ x, se = FALSE, color = "red") +
  facet_wrap(~ panel, scales = "free") +
  labs(x = NULL, y = NULL) +
  theme_bw()

bev_models |>
  arrange(desc(abs(resid))) |>
  head(5) |>
  transmute(Make = make, Model = model, Year = model_year,
            `Range (mi)` = range, `Predicted (mi)` = round(fitted),
            `Difference` = round(resid)) |>
  kable()


summary_tbl
coef_tbl
summary(range_model)
int_test
