library(readxl)
library(dplyr)
library(here)

raw <- read_excel(here("data_raw", "amr_surveillance_raw.xlsx"))

glimpse(raw)
count(raw, Organism, sort = TRUE) |> print(n = 40)
count(raw, Sex)
count(raw, Ward)
count(raw, AMX)
summary(raw$Age)
