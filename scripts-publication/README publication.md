## Data and code for: Patterns and drivers of human–black bear conflict in Yosemite National Park

Data and R code for modelling monthly and summer counts of food-related bear incidents and bear–vehicle collisions in Yosemite National Park, January 2011–December 2025.

---

### Files

**`monthly_incidents_publication.csv`**: Data file with monthly incident counts and covariates

**`yearround-model-publication.R`**: Script to run year-round negative binomial GAM models of monthly incident counts

**`summer-model-publication.R`**: Script to run summer-only (June-September) negative binomial GLM models

---

### Data files

#### Monthly conflict incidents (`monthly_incidents_publication.csv`)

| Column | Type | Description |
|---|---|---|
| `month_year` | text (`YYYY-MM`) | Year and month of record |
| `food_incidents` | integer | Number of food-related incidents (bears seeking food or trash, or damaging property) |
| `vehicle_incidents` | integer | Number of bear–vehicle collisions (referred to as HBV in the scripts) |
| `total_incidents` | integer | Sum of `food_incidents` and `vehicle_incidents` |
| `year` | integer | Calendar year |
| `month` | integer | Month of year (1–12) |
| `precipitation_monthly_in` | numeric | Total precipitation for the month (inches), Yosemite Village station (USW00053150) |
| `prior_precipitation_in` | numeric | Total precipitation in the prior year (inches), used as a proxy for forage availability |
| `acorn_chrysolepis` | numeric | Monthly acorn abundance index, canyon live oak (*Quercus chrysolepis*) |
| `acorn_kelloggii` | numeric | Monthly acorn abundance index, California black oak (*Quercus kelloggii*) |
| `visitors` | integer | Monthly recreational visitation to Yosemite, obtained from NPS IRMA |

**Notes:**

- Contains one row per calendar month (192 rows)
- Incident columns are `NA` for all 12 months of 2010. Incident data are analysed from January 2011 onward; 2010 is retained only because it supplies prior-precipitation context.
- Four months (March–June 2020) are retained in the file but excluded from the year-round models because the park was fully closed to visitors during the COVID-19 pandemic.
- Acorn indices are relative, not absolute, measures of production. See manuscript methods for full description of indices.

---

### R Scripts

We modelled temporal variation in the number of food-related incidents and bear–vehicle collisions. For each conflict type, two sets of models were fit to examine temporal patterns at different scales. Each R script fits a food-incident model and a bear–vehicle collision model, prints coefficient tables, draws coefficient plots and observed-vs-predicted plots, and runs DHARMa residual diagnostics.

#### **Year-round models** (`yearround-model-publication.R`)

- All conflict data were binned by month, allowing characterisation of seasonal and interannual variation.
- **Model type:** generalised additive models (GAM) fit in `glmmTMB` with a negative binomial error distribution (`nbinom2`) and log link to account for overdispersion.
- **Covariates:** month of year, total precipitation in the prior year (to capture preceding developmental and growing seasons for plants), visitation, and acorn abundance indices for each oak species.
- **Seasonality:** month was converted to a numeric variable and modelled with a cyclic cubic spline. Basis functions were built with `mgcv` and entered as fixed effects in both the conditional and zero-inflation components.
- **Temporal structure:** temporal autocorrelation was handled with an AR(1) correlation structure, and a second-degree polynomial term for time captured general trends across years.
- **Offset:** the natural log of days per month, to account for differences in month length.

#### **Summer-only models** (`summer-model-publication.R`). These were restricted to summer (1 June–30 September), the period of highest visitation and forage availability for black bears in Yosemite Valley, and therefore highest conflict.

- **Unit of analysis:** the total number of conflicts per summer (year), isolating between-year differences.
- **Model type:** generalised linear models (GLM) in `glmmTMB`, with a negative binomial error distribution and log link.
- **Covariates:** precipitation in the preceding wet season (1 November–30 April; November and December count toward the following year's season), total visitation across the summer months, and a second-degree polynomial term for time.

**Notes:**

- All continuous covariates were mean-centred and scaled (z-transformation) to aid convergence and allow effect-size comparison. Coefficients therefore represent the change in the log of expected incident counts per 1 SD increase in a predictor.
- Covariates were confirmed not to be highly correlated (|r| < 0.7).
- Model fit was checked with the `DHARMa` package to confirm that residuals were appropriately distributed, that the data were not overdispersed, and that no temporal autocorrelation remained.

---

This README file was prepared using Claude, and edited and checked by K. Gaynor.
