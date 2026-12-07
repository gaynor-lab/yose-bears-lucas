# =============================================================================
# summer-model.R
# Summer models of black bear incidents in Yosemite
# =============================================================================
# Aggregates monthly data to one summer (June-September) per year and fits negative
# binomial GLMs (glmmTMB) of food-related and VEHICLE incidents (stored in the
# vehicle_incidents column). Covariates are summer visitation and prior
# growing-season (November-April) precipitation, with a quadratic time trend.
#
# Input:   monthly_incidents_publication.csv

# =============================================================================
# LOAD LIBRARIES
# =============================================================================
library(glmmTMB)
library(DHARMa)
library(broom.mixed)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)

# =============================================================================
# READ IN AND FILTER DATA
# =============================================================================
# Read in incidents
incidents <- read_csv("monthly_incidents_publication.csv") %>% 
  mutate(
    year  = as.factor(year),
    month = as.factor(month)
  ) 

# Look at conflicts per month
monthly_totals <- incidents %>%
  group_by(month) %>%
  summarise(total_incidents = sum(total_incidents, na.rm = TRUE),
            food_incidents = sum(food_incidents, na.rm = TRUE),
            vehicle_incidents = sum(vehicle_incidents, na.rm = TRUE))

ggplot(monthly_totals, aes(x = month, y = food_incidents)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "month",
    y = "Total Incidents"
  ) +
  theme_minimal()

# Precipitation plot (for figuring out when to call growing season)
ggplot(incidents, aes(x = month, y = precipitation_monthly_in)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "month",
    y = "Precip"
  ) +
  theme_minimal()

# filter to summer months (June-September)
incidents_summer <- incidents %>% 
  filter(substr(month_year, 6, 7) %in% c("06", "07", "08", "09")) %>% 
  filter( year != "2010")

# =============================================================================
# GROWING SEASON (NOVEMBER–APRIL) PRECIPITATION
# =============================================================================
growing_season <- incidents %>%
  mutate(
    month = as.integer(as.character(month)),
    year  = as.integer(as.character(year)),
    # Nov/Dec belong to the growing season of the *following* year
    season_year = if_else(month %in% c(11, 12), year + 1L, year)
  ) %>%
  filter(month %in% c(11, 12, 1, 2, 3, 4)) %>%
  group_by(season_year) %>%
  summarise(
    growing_season_precip = sum(precipitation_monthly_in, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(year = season_year)

growing_season$year <- as.factor(growing_season$year)

# =============================================================================
# GROUP MONTHLY DATA TO yearLY
# =============================================================================
incidents_yearly <- incidents_summer %>%
  group_by(year) %>%
  summarise(
    total_incidents_summer = sum(total_incidents, na.rm = TRUE),
    food_incidents_summer = sum(food_incidents, na.rm = TRUE),
    vehicle_incidents_summer = sum(vehicle_incidents, na.rm = TRUE),
    visitors       = sum(visitors, na.rm = TRUE),
  )  %>%
  left_join(growing_season, by = "year")

# =============================================================================
# SCALE COVARIATES
# =============================================================================

# Scale all numeric variables except incident counts (response variables).
# Adds new "_scaled" columns alongside the originals so raw values are retained.
# scale() returns a matrix; [, 1] drops the matrix dimension to a plain vector.
incidents_yearly <- incidents_yearly %>%
  mutate(across(
    where(is.numeric) & !contains("incidents"),
    ~ scale(.)[, 1],
    .names = "{.col}_scaled"
  ))

colnames(incidents_yearly) # checking

# =============================================================================
# COVARIATE COLLINEARITY: CORRELATION MATRIX
# =============================================================================
incidents_yearly %>%
  dplyr::select(visitors_scaled, growing_season_precip_scaled) %>%
  cor(use = "pairwise.complete.obs") 

# =============================================================================
# CREATE TIME VARIABLE
# =============================================================================
# add polynomial for management over time # poly(time, 2) and an autoregressive term? ar1(time + 0 | 1), (can change to year)
# Create integer time index 
# Must be ordered chronologically 
incidents_yearly <- incidents_yearly[order(incidents_yearly$year), ]
incidents_yearly$time <- seq_len(nrow(incidents_yearly)) # make as number

# =============================================================================
# MODELS FOR VEHICLE AND FOOD INCIDENTS
# =============================================================================

# -------------------------
# Food
# -------------------------
food_mod  <- glmmTMB(
  food_incidents_summer ~ visitors_scaled + growing_season_precip_scaled +
    poly(time, 2),
  family = nbinom2(),
  data = incidents_yearly
)

# -------------------------
# VEHICLE
# -------------------------
hbv_mod  <- glmmTMB(
  vehicle_incidents_summer ~ visitors_scaled + growing_season_precip_scaled +
    poly(time, 2),
  family = nbinom2(),
  data = incidents_yearly
)

# =============================================================================
# CLEAN MODEL TABLES
# =============================================================================

# -------------------------
# Food
# -------------------------
(coef_df_full <- tidy(food_mod, effects = "fixed", conf.int = TRUE) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  dplyr::select(-c(effect, component, statistic)))

# -------------------------
# VEHICLE
# -------------------------
(coef_df_full <- tidy(hbv_mod, effects = "fixed", conf.int = TRUE) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  dplyr::select(-c(effect, component, statistic)))

# =============================================================================
# COEFFICIENT ESTIMATES
# =============================================================================

# -------------------------
# Food
# -------------------------
(coef_df <- tidy(food_mod, effects = "fixed", conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%  # exclude since it's on a different scale
  filter(!grepl("time", term)))


(coef_plot_food <- ggplot(coef_df, aes(x = estimate, 
                                      y = reorder(dplyr::recode(term,
                                                                "visitors_scaled" = "Visitors",
                                                                "growing_season_precip_scaled" = "Growing-season precipitation"
                                      ), estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), color = "darkolivegreen", size = 0.7) +
  labs(
    x = "Estimate (log scale)",
    y = NULL
  ) +
  theme_classic())

# -------------------------
# VEHICLE
# -------------------------
(coef_df <- tidy(hbv_mod, effects = "fixed", conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%  # usually excluded since it's on a different scale
  filter(!grepl("time", term)))

(coef_plot_hbv <- ggplot(coef_df, aes(x = estimate, 
                                     y = reorder(dplyr::recode(term,
                                                               "visitors_scaled" = "Visitors",
                                                               "growing_season_precip_scaled" = "Growing-season precipitation"
                                     ), estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), color = "navy", size = 0.7) +
  labs(
    x = "Estimate (log scale)",
    y = NULL
  ) +
  theme_classic())


# =============================================================================
# OBSERVED VS PREDICTED
# =============================================================================

# -------------------------
# Food
# -------------------------
incidents_yearly <- incidents_yearly %>%
  mutate(predicted = predict(food_mod, type = "response"))

(obs_pred_food <- incidents_yearly %>%
  dplyr::select(year, food_incidents_summer, predicted) %>%
  tidyr::pivot_longer(-year, names_to = "type", values_to = "incidents") %>%
  ggplot(aes(x = year, y = incidents, color = type, group = type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(
    values = c("food_incidents_summer" = "darkolivegreen", "predicted" = "black"),
    labels = c("Observed", "Predicted")
  ) +
  labs(
    x = "year",
    y = "Incidents",
    color = NULL
  ) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)))

# -------------------------
# VEHICLE
# -------------------------
incidents_yearly <- incidents_yearly %>%
  mutate(predicted = predict(hbv_mod, type = "response"))

(obs_pred_hbv <- incidents_yearly %>%
  dplyr::select(year, vehicle_incidents_summer, predicted) %>%
  tidyr::pivot_longer(-year, names_to = "type", values_to = "incidents") %>%
  ggplot(aes(x = year, y = incidents, color = type, group = type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(
    values = c("vehicle_incidents_summer" = "navy", "predicted" = "black"),
    labels = c("Observed", "Predicted")
  ) +
  labs(
    x = "year",
    y = "Incidents",
    color = NULL
  ) +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)))


# =============================================================================
# DIAGNOSTICS
# =============================================================================
set.seed(123)

# -------------------------
# Food
# -------------------------
sim_res <- simulateResiduals(food_mod)
plot(sim_res) #all good
testDispersion(sim_res)

# temporal autocorrelation
testTemporalAutocorrelation(sim_res, time = incidents_yearly$time)
plotResiduals(sim_res, incidents_yearly$time) # lower quantile significant
acf(residuals(sim_res)) # all good

# -------------------------
# VEHICLE
# -------------------------
sim_res <- simulateResiduals(hbv_mod)
plot(sim_res) #all good
testDispersion(sim_res)

# temporal autocorrelation
testTemporalAutocorrelation(sim_res, time = incidents_yearly$time)
plotResiduals(sim_res, incidents_yearly$time) # upper quantile deviation
acf(residuals(sim_res)) # all good

