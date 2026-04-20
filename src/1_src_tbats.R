## Date: 16 Feb 2026
## Revised: 30 March 2026 (Add a constant to dengue cases)
## TBATS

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
df_tsibble$cases <- df_tsibble$cases + 0.01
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


## ---- TBATSbenchmark
TBATS_Benchmark <- train_tsibble |> model(tbat = TBATS(cases))
saveRDS(TBATS_Benchmark, file = here("results", "TBATS_Benchmark.rds"))
TBATS_Benchmark_accuracy <- TBATS_Benchmark |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble)
saveRDS(TBATS_Benchmark_accuracy, file = here("results", "TBATS_Benchmark_accuracy.rds"))

## ---- TBATSexcludeinterrupted
TBATS_excludecovid_accuracy <- train_tsibble_excludecovid |>
  model(tbats = TBATS(cases)) |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble)

saveRDS(TBATS_excludecovid_accuracy, file = here("results", "TBATS_excludecovid_accuracy.rds"))

## ---- TBATS.updatedinterrupted
## Step 1: Forecasting interrupted period: training and test sets
fit_models_tbats <- train_tsibble_before_covid |>
  model(
    tbats  = TBATS(cases)
  )

fc.tbats <- fit_models_tbats |> 
  forecast(new_data = test_tsibble_20_21_22) |>
  mutate(.mean = round(.mean, 0))

TBATS_train_tsibble_updated <- train_tsibble |>
  left_join(fc.tbats , by = c("district", "yearweek")) |>
  mutate(
    cases = if_else(!is.na(.mean), .mean, cases.x)  # Replace only if .mean is available
  ) |>
  select(-c(.mean, cases.x, cases.y))
## Step 2: Using the updated training set forecast using ETS seasonally adjusted
TBATS_updated_accuracy <- TBATS_train_tsibble_updated |>
  model(tbats = TBATS(cases)) |>
  forecast(new_data = test_tsibble) |>
  fabletools::accuracy(test_tsibble)

saveRDS(TBATS_updated_accuracy, file = here("results", "TBATS_updated_accuracy.rds"))


##  ---- DownweightTBATS
down_TBATS1 <- train_tsibble_excludecovid |>
  model(tbats = TBATS(cases)) |>
  forecast(new_data = test_tsibble) 

down_TBATS2 <- train_tsibble |>
  model(tbats = TBATS(cases)) |>
  forecast(new_data = test_tsibble) 
fc_a3mean_tbats <- (0.7*down_TBATS1$.mean) + (0.3*down_TBATS2$.mean)
fc_tbats_downweight <- data.frame(district=test_tsibble$district,
                                  predicted = fc_a3mean_tbats,
                                  actual=test_tsibble$cases)
TBATS_downweight_accuracy <- fc_tbats_downweight |>
  group_by(district) |>
  summarise(RMSE = sqrt(mean((actual - predicted)^2)),
            MAE = mean(abs(actual - predicted)),
            .groups = "drop")
View(TBATS_downweight_accuracy)
saveRDS(TBATS_downweight_accuracy, file = here("results", "TBATS_downweight_accuracy.rds"))
