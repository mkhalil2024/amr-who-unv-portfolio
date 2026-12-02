# ------------------------------------------------------------
# Script : 00_explore.R
# Purpose: First look at the example_isolates dataset (AMR package)
# Input  : AMR::example_isolates (built-in)
# Output : none (console exploration only)
# ------------------------------------------------------------

library(AMR)
library(dplyr)

dim(example_isolates)
glimpse(example_isolates)
names(example_isolates)[1:8]

example_isolates |> count(ward)
example_isolates |> count(gender)

# Lesson 2: first dplyr verbs
class(example_isolates$mo)
mo_name(example_isolates$mo[1:5])
ab_name("AMX")

# Example of a verb: filter keeps rows that satisfy a condition
example_isolates |> filter(ward == "ICU")
example_isolates |> summarise(n_distinct(patient))
example_isolates |> filter(ward == "ICU" , age > 60)
# age range: use summarise(), name each result column
example_isolates |> group_by(ward) |> summarise(n = n(), max(age), min(age))
# most repeated patients
example_isolates |> count(patient, sort = TRUE)
# first isolates
example_isolates |> filter(first_isolate()) |> nrow()

# For each patient: in how many different wards did they appear?
example_isolates |>
  group_by(patient) |>
  summarise(n_wards = n_distinct(ward)) |>
  count(n_wards)

d <- example_isolates |>
  mutate(is_first = first_isolate(info = FALSE))

ecoli <- d |> filter(mo_name(mo) == "Escherichia coli")

ecoli |> summarise(n_rows = n(), r_all = resistance(AMX))
ecoli |> filter(is_first) |> summarise(n_rows = n(), r_first = resistance(AMX))
