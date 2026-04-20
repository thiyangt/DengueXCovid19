## Date: 16 Feb 2026
## dhr

## ---- packages
## Helper packages - need dplyr and ggplot
rm(list=ls())
library(here)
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
#pak::pkg_install("JSzitas/fable.tbats")
library(fable.tbats)
library(fpp3)
library(fable)
library(tsibble)
library(feasts)
library(broom)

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

## ---- test
test_tsibble  <- df_tsibble |> 
  filter(year(yearweek) == 2025)
test_tsibble
test_tsibble |> head()


## ---- dhrbenchmark
dhr_Benchmark_accuracy <- train_tsibble |> 
  model(dhr = ARIMA(cases ~ PDQ(0, 0, 0) + fourier(K = 6))) |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble) |>
  select(1:8)

saveRDS(dhr_Benchmark_accuracy, file = here("results", "dhr_Benchmark_accuracy.rds"))

## ---- dhrexcludeinterrupted
dhr_excludecovid_accuracy <- train_tsibble_excludecovid |>
  model(dhr = ARIMA(cases ~ PDQ(0, 0, 0) + fourier(K = 6))) |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble) |>
  select(1:8)
saveRDS(dhr_excludecovid_accuracy, file = here("results", "dhr_excludecovid_accuracy.rds"))

## ---- dhr.updatedinterrupted
## Step 1: Forecasting interrupted period: training and test sets
fit_model_dhr <- train_tsibble_before_covid |>
  model(
    dhr = ARIMA(cases ~ PDQ(0, 0, 0) + fourier(K = 6))
  )

fc.dhr <- fit_model_dhr |> 
  forecast(new_data = test_tsibble_20_21_22) |>
  mutate(.mean = round(.mean, 0))

dhr_train_tsibble_updated <- train_tsibble |>
  left_join(fc.dhr , by = c("district", "yearweek")) |>
  mutate(
    cases = if_else(!is.na(.mean), .mean, cases.x)  # Replace only if .mean is available
  ) |>
  select(-c(.mean, cases.x, cases.y))
## Step 2: Using the updated training set forecast using ETS seasonally adjusted
dhr_updated_accuracy <- dhr_train_tsibble_updated |>
  model(dhr = ARIMA(cases ~ PDQ(0, 0, 0) + fourier(K = 6))) |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble)

saveRDS(dhr_updated_accuracy, file = here("results", "dhr_updated_accuracy.rds"))


##  ---- DownweightTBATS
down_dhr1 <- train_tsibble_excludecovid |>
  model(dhr = ARIMA(cases ~ PDQ(0, 0, 0) + fourier(K = 6))) |>
  forecast(new_data = test_tsibble) 

down_dhr2 <- train_tsibble |>
  model(dhr = ARIMA(cases ~ PDQ(0, 0, 0) + fourier(K = 6))) |>
  forecast(new_data = test_tsibble) 
fc_a3mean_dhr <- (0.7*down_dhr1$.mean) + (0.3*down_dhr2$.mean)
fc_dhr_downweight <- data.frame(district=test_tsibble$district,
                                  predicted = fc_a3mean_dhr,
                                  actual=test_tsibble$cases)
dhr_downweight_accuracy <- fc_dhr_downweight |>
  group_by(district) |>
  summarise(RMSE = sqrt(mean((actual - predicted)^2)),
            MAE = mean(abs(actual - predicted)),
            .groups = "drop")
View(dhr_downweight_accuracy)
saveRDS(dhr_downweight_accuracy, file = here("results", "dhr_downweight_accuracy.rds"))
