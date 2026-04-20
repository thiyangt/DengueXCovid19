## Date: 16 Feb 2026
## ARIMA

## ---- packages
## Helper packages - need dplyr and ggplot
rm(list=ls())
library(conflicted)
suppressPackageStartupMessages(library(tidymodels))
tidymodels_prefer()
suppressPackageStartupMessages(library(tidyverse))
library(knitr)
library(denguedatahub)
# library(kableExtra)
# install.packages("devtools")
# devtools::install_github("thiyangt/denguedatahub")
library(denguedatahub)
library(tidyverse)
library(tsibble)
library(fable)
library(fabletools)
library(lubridate)
library(broom)
library(prophet)
library(here)

## ---- preprocessing
data("srilanka_weekly_data")
df <- srilanka_weekly_data |>
  mutate(yearweek = yearweek(start.date))
duplicaterws <- df |> 
  mutate(
    yearweek = yearweek(start.date)) |> 
  duplicates(key = district, index = yearweek)
duplicaterws
df_tsibble <- df |>
  distinct(district, yearweek, .keep_all = TRUE) |>
  as_tsibble(index = yearweek, key = district)
df_tsibble |> head() 
df_tsibble |> tail() 
 
## ---- training
train_tsibble <- df_tsibble |> 
  filter(year(yearweek) < 2025)
train_tsibble 

## ---- trainingexcludeinteruppted
train_tsibble_excludecovid <- train_tsibble |>
  filter(yearweek >= yearweek("2023 W01") & yearweek < yearweek("2025 W01"))
train_tsibble_excludecovid |> head()
train_tsibble_excludecovid |> tail()

## ---- trainingupdated
## This is the taining and test to compute updated values
train_tsibble_before_covid <- train_tsibble |> filter(year(yearweek) < 2020)
test_tsibble_20_21_22  <- train_tsibble |> filter(year(yearweek) == 2020 | 
                                            year(yearweek) == 2021 | 
                                            year(yearweek) == 2022)
train_tsibble_before_covid |> head()
train_tsibble_before_covid |> tail()

test_tsibble_20_21_22 |> head()
test_tsibble_20_21_22 |> tail()

## ---- test
test_tsibble  <- df_tsibble |> 
  filter(year(yearweek) == 2025)
test_tsibble


## ---- ARIMAbenchmark
ARIMA_Benchmark <- train_tsibble |> model(arima = ARIMA(cases))
saveRDS(ARIMA_Benchmark, file = here("results", "ARIMA_Benchmark.rds"))
ARIMA_Benchmark_accuracy <- ARIMA_Benchmark |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble)
View(ARIMA_Benchmark_accuracy)
saveRDS(ARIMA_Benchmark_accuracy, file = here("results", "ARIMA_Benchmark_accuracy.rds"))

## ---- ARIMAexcludeinterrupted
ARIMA_excludecovid <- train_tsibble_excludecovid |> model(arima = ARIMA(cases))
saveRDS(ARIMA_excludecovid, file = here("results", "ARIMA_excludecovid.rds"))
ARIMA_excludecovid_accuracy <-  ARIMA_excludecovid |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble)
View(ARIMA_excludecovid_accuracy)
saveRDS(ARIMA_excludecovid_accuracy, file = here("results", "ARIMA_excludecovid_accuracy.rds"))

## ---- ARIMA.updatedinterrupted
fit_models_ARIMA <- train_tsibble_before_covid |>
  model(
    ARIMA  = ARIMA(cases)
  )
saveRDS(fit_models_ARIMA, file = here("results", "fit_models_ARIMA.rds"))

fc <-   fit_models_ARIMA |> 
  forecast(test_tsibble_20_21_22) |> # why 157? test_tsibble_20_21_22  |> filter(district == "Ampara") |>dim()
  mutate(.mean = round(.mean, 0))
ARIMA_train_tsibble_updated <- train_tsibble |>
  left_join(fc , by = c("district", "yearweek")) |>
  mutate(
    cases = if_else(!is.na(.mean), .mean, cases.x)  # Replace only if .mean is available
  ) |>
  select(-c(.mean, cases.x, cases.y))
ARIMA_updated <- ARIMA_train_tsibble_updated  |> model(arima = ARIMA(cases))
saveRDS(ARIMA_updated, file = here("results", "ARIMA_updated.rds"))
ARIMA_updated_accuracy <- ARIMA_updated |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble)
View(ARIMA_updated_accuracy)
saveRDS(ARIMA_updated_accuracy, file = here("results", "ARIMA_updated_accuracy.rds"))

## ---- downweight
down_ARIMA1 <- ARIMA_excludecovid |>
  forecast(new_data = test_tsibble)
down_ARIMA2 <- ARIMA_Benchmark |>
  forecast(new_data = test_tsibble) 
fc_a3mean <- (0.7*down_ARIMA1$.mean) + (0.3*down_ARIMA2$.mean)
fc_arima_downweight <- data.frame(district=test_tsibble$district,
                                  predicted = fc_a3mean,
                                  actual=test_tsibble$cases)
ARIMA_downweight_accuracy <- fc_arima_downweight |>
  group_by(district) |>
  summarise(RMSE = sqrt(mean((actual - predicted)^2)),
            MAE = mean(abs(actual - predicted)),
            .groups = "drop")
View(ARIMA_downweight_accuracy)
saveRDS(ARIMA_downweight_accuracy, file = here("results", "ARIMA_downweight_accuracy.rds"))
