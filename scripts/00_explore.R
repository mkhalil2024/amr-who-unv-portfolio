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
