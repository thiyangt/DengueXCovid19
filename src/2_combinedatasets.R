library(here)
library(tidyverse)
# ARIMA
ARIMA_Benchmark_accuracy <- readRDS(here("results", "ARIMA_Benchmark_accuracy.rds"))
ARIMA_Benchmark_accuracy$type <- "Benchmark"
ARIMA_downweight_accuracy <- readRDS(here("results", "ARIMA_downweight_accuracy.rds"))
ARIMA_downweight_accuracy$type <- "Downweight"
ARIMA_downweight_accuracy$.model <- "arima"
ARIMA_excludecovid_accuracy <- readRDS(here("results", "ARIMA_excludecovid_accuracy.rds"))
ARIMA_excludecovid_accuracy$type <- "Exclude COVID19"
ARIMA_updated_accuracy <- readRDS(here("results", "ARIMA_updated_accuracy.rds"))
ARIMA_updated_accuracy$type <- "Updated"


# ETS
ETS_Benchmark_accuracy <- readRDS(here("results", "ETS_Benchmark_accuracy.rds"))
ETS_Benchmark_accuracy$type <- "Benchmark"
ETS_downweight_accuracy <- readRDS(here("results", "ETS_downweight_accuracy.rds"))
ETS_downweight_accuracy$type <- "Downweight"
ETS_downweight_accuracy$.model <- "stl_ets"
ETS_excludecovid_accuracy <- readRDS(here("results", "ETS_excludecovid_accuracy.rds"))
ETS_excludecovid_accuracy$type <- "Exclude COVID19"
ETS_updated_accuracy <- readRDS(here("results", "ETS_updated_accuracy.rds"))
ETS_updated_accuracy$type <- "Updated"

# dhr
dhr_Benchmark_accuracy <- readRDS(here("results", "dhr_Benchmark_accuracy.rds"))
dhr_Benchmark_accuracy$type <- "Benchmark"
dhr_downweight_accuracy <- readRDS(here("results", "dhr_downweight_accuracy.rds"))
dhr_downweight_accuracy$type <- "Downweight"
dhr_downweight_accuracy$.model <- "dhr"
dhr_excludecovid_accuracy <- readRDS(here("results", "dhr_excludecovid_accuracy.rds"))
dhr_excludecovid_accuracy$type <- "Exclude COVID19"
dhr_updated_accuracy <- readRDS(here("results", "dhr_updated_accuracy.rds"))
dhr_updated_accuracy$type <- "Updated"

# TBATS
TBATS_Benchmark_accuracy <- readRDS(here("results", "TBATS_Benchmark_accuracy.rds"))
TBATS_Benchmark_accuracy$type <- "Benchmark"
TBATS_Benchmark_accuracy$.model <- "tbats"
TBATS_downweight_accuracy <- readRDS(here("results", "TBATS_downweight_accuracy.rds"))
TBATS_downweight_accuracy$type <- "Downweight"
TBATS_downweight_accuracy$.model <- "tbats"
TBATS_excludecovid_accuracy <- readRDS(here("results", "TBATS_excludecovid_accuracy.rds"))
TBATS_excludecovid_accuracy$type <- "Exclude COVID19"
TBATS_updated_accuracy <- readRDS(here("results", "TBATS_updated_accuracy.rds"))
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
dim(full_dataset)
head(full_dataset)



full_dataset <- full_dataset |>
  rename(model = .model)
head(full_dataset)
unique(full_dataset$model)

full_dataset_clean <- full_dataset |>
  filter(!is.na(MAE) & !is.na(model) & !is.na(type))

########### Modelling #########################
