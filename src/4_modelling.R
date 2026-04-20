# -----------------------------
# Libraries
# -----------------------------
library(dplyr)
library(car)
library(emmeans)
library(lme4)
library(tsibble)
library(feasts)
library(tidyverse)
library(here)
library(kableExtra)
library(knitr)
library(lubridate)
library(patchwork)

#--------------------------------
#ARIMA
ARIMA_Benchmark_accuracy <- readRDS(here("results", "ARIMA_Benchmark_accuracy.rds"))
ARIMA_downweight_accuracy <- readRDS(here("results", "ARIMA_downweight_accuracy.rds"))
ARIMA_excludecovid_accuracy <- readRDS(here("results", "ARIMA_excludecovid_accuracy.rds"))
ARIMA_updated_accuracy <- readRDS(here("results", "ARIMA_updated_accuracy.rds"))
#ETS
ETS_Benchmark_accuracy <- readRDS(here("results", "ETS_Benchmark_accuracy.rds"))
ETS_downweight_accuracy <- readRDS(here("results", "ETS_downweight_accuracy.rds"))
ETS_excludecovid_accuracy <- readRDS(here("results", "ETS_excludecovid_accuracy.rds"))
ETS_updated_accuracy <- readRDS(here("results", "ETS_updated_accuracy.rds"))
#dhr
dhr_Benchmark_accuracy <- readRDS(here("results", "dhr_Benchmark_accuracy.rds"))
dhr_downweight_accuracy <- readRDS(here("results", "dhr_downweight_accuracy.rds"))
dhr_excludecovid_accuracy <- readRDS(here("results", "dhr_excludecovid_accuracy.rds"))
dhr_updated_accuracy <- readRDS(here("results", "dhr_updated_accuracy.rds"))
#TABTS
TBATS_Benchmark_accuracy <- readRDS(here("results", "TBATS_Benchmark_accuracy.rds"))
TBATS_downweight_accuracy <- readRDS(here("results", "TBATS_downweight_accuracy.rds"))
TBATS_excludecovid_accuracy <- readRDS(here("results", "TBATS_excludecovid_accuracy.rds"))
TBATS_updated_accuracy <- readRDS(here("results", "TBATS_updated_accuracy.rds"))
```

```{r, echo=FALSE}
# processing data
District <- rep(ARIMA_Benchmark_accuracy$district, times = 16)
Data <- rep(c("Full", "Downweight", "Excluded", "Updated"), each=26, times =4)
Model <- rep(c("ARIMA", "ETS", "DHR", "TBATS"), each=104)
RMSE <- c(ARIMA_Benchmark_accuracy$RMSE,
          ARIMA_downweight_accuracy$RMSE,
          ARIMA_excludecovid_accuracy$RMSE,
          ARIMA_updated_accuracy$RMSE,
          ETS_Benchmark_accuracy$RMSE,
          ETS_downweight_accuracy$RMSE,
          ETS_excludecovid_accuracy$RMSE,
          ETS_updated_accuracy$RMSE,
          dhr_Benchmark_accuracy$RMSE,
          dhr_downweight_accuracy$RMSE,
          dhr_excludecovid_accuracy$RMSE,
          dhr_updated_accuracy$RMSE,
          TBATS_Benchmark_accuracy$RMSE,
          TBATS_downweight_accuracy$RMSE,
          TBATS_excludecovid_accuracy$RMSE,
          TBATS_updated_accuracy$RMSE)
data <- tibble(District, Data, Model, RMSE)
data_clean <- data |>
  mutate(RMSE = ifelse(is.nan(RMSE), NA, RMSE))
#--------------------------------

# ARIMA
ARIMA_Benchmark_accuracy$type <- "Benchmark"
ARIMA_downweight_accuracy$type <- "Downweight"
ARIMA_excludecovid_accuracy$type <- "Exclude COVID19"
ARIMA_updated_accuracy$type <- "Updated"


# ETS
ETS_Benchmark_accuracy$type <- "Benchmark"
ETS_downweight_accuracy$type <- "Downweight"
ETS_downweight_accuracy$.model <- "stl_ets"
ETS_excludecovid_accuracy$type <- "Exclude COVID19"
ETS_updated_accuracy$type <- "Updated"

# dhr
dhr_Benchmark_accuracy$type <- "Benchmark"
dhr_downweight_accuracy$type <- "Downweight"
dhr_downweight_accuracy$.model <- "dhr"
dhr_excludecovid_accuracy$type <- "Exclude COVID19"
dhr_updated_accuracy$type <- "Updated"

# TBATS
TBATS_Benchmark_accuracy$type <- "Benchmark"
TBATS_downweight_accuracy$type <- "Downweight"
TBATS_downweight_accuracy$.model <- "tbats"
TBATS_excludecovid_accuracy$type <- "Exclude COVID19"
TBATS_updated_accuracy$type <- "Updated"


full_dataset <-  ARIMA_Benchmark_accuracy |>
  bind_rows(ARIMA_downweight_accuracy) |>
  bind_rows(ARIMA_excludecovid_accuracy) |>
  bind_rows(ARIMA_downweight_accuracy) |>
  bind_rows(ARIMA_updated_accuracy) |>
  bind_rows(ETS_Benchmark_accuracy) |>
  bind_rows(ETS_downweight_accuracy) |>
  bind_rows(ETS_excludecovid_accuracy) |>
  bind_rows(ETS_updated_accuracy) |>
  bind_rows(dhr_Benchmark_accuracy) |>
  bind_rows(dhr_downweight_accuracy) |>
  bind_rows(dhr_excludecovid_accuracy) |>
  bind_rows(dhr_updated_accuracy) |>
  bind_rows(TBATS_Benchmark_accuracy) |>
  bind_rows(TBATS_downweight_accuracy) |>
  bind_rows(TBATS_excludecovid_accuracy) |>
  bind_rows(TBATS_updated_accuracy) 
#dim(full_dataset)
#head(full_dataset)

full_dataset <- full_dataset |>
  rename(model = .model)
head(full_dataset)
unique(full_dataset$model)

full_dataset_clean <- full_dataset |>
  filter(!is.na(MAE) & !is.na(model) & !is.na(type))

# -----------------------------
# 1. Linear model 
# -----------------------------
fit_lm <- lm(log(RMSE) ~ model * type + district,
             data = full_dataset_clean)

# Type II ANOVA
anova_lm <- Anova(fit_lm, type = "II")
print(anova_lm)

# Residual diagnostics
res <- residuals(fit_lm)
fitted_vals <- fitted(fit_lm)
plot(fitted_vals, res, xlab = "Fitted values", ylab = "Residuals", main = "Residuals vs Fitted")
abline(h = 0, col = "red", lty = 2)
qqnorm(res); qqline(res, col = "red")
shapiro.test(res)

# -----------------------------
# 2. Estimated Marginal Means (EMMs)
# -----------------------------
emm_lm <- emmeans(fit_lm, ~ model * type | district)
emm_df_lm <- as.data.frame(emm_lm)

# -----------------------------
# 3. Best combination per district
# -----------------------------
best_comb_lm <- emm_df_lm %>%
  group_by(district) %>%
  slice_min(order_by = emmean, n = 1) %>%
  select(district, model, type, emmean, SE, df, lower.CL, upper.CL)

print("Best model × type per district (linear model):")
print(best_comb_lm)

# -----------------------------
# 4. Tukey-adjusted pairwise comparisons (optional)
# -----------------------------
pairs(emm_lm, adjust = "tukey")

# -----------------------------
# 5. Mixed-effects model (better if districts differ)
# -----------------------------
fit_mixed <- lmer(log(RMSE) ~ model * type + (1|district),
                  data = full_dataset_clean)

emm_mixed <- emmeans(fit_mixed, ~ model * type | district)
emm_df_mixed <- as.data.frame(emm_mixed)

best_comb_mixed <- emm_df_mixed %>%
  group_by(district) %>%
  slice_min(order_by = emmean, n = 1) %>%
  select(district, model, type, emmean, SE, df, lower.CL, upper.CL)

print("Best model × type per district (mixed-effects model):")
print(best_comb_mixed)

#############
library(coin)

fit_perm <- aov(log(RMSE) ~ model * type + district, data = full_dataset_clean)

# Permutation test
library(lmPerm)
fit_perm2 <- lmp(log(RMSE) ~ model * type + district, data = full_dataset_clean)
summary(fit_perm2)
head(full_dataset_clean)
