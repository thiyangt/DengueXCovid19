library(denguedatahub)
library(readr)
library(here)
data("srilanka_weekly_data")
write_csv(srilanka_weekly_data, 
         file = here("results", "srilanka_weekly_data.csv"))
