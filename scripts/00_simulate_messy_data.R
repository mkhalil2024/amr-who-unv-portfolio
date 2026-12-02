# ------------------------------------------------------------
# Script : 00_simulate_messy_data.R
# Purpose: Build a realistic "dirty" Excel file from AMR::example_isolates
# Input  : AMR::example_isolates (built-in, synthetic)
# Output : data_raw/amr_surveillance_raw.xlsx
# Note   : errors are injected on purpose; set.seed() makes it reproducible
# ------------------------------------------------------------

library(AMR)
library(dplyr)
library(writexl)
library(here)

set.seed(2026)

# --- helpers: each one injects a different kind of mess ----------------

# Replace a share of S/I/R values with inconsistent spellings, add some blanks
messy_sir <- function(x, share = 0.08) {
  x <- as.character(x)
  tested <- which(!is.na(x))
  for (i in sample(tested, floor(share * length(tested)))) {
    x[i] <- switch(x[i],
                   S = sample(c("s", "Sensitive", "S "), 1),
                   I = sample(c("i", "Intermediate"), 1),
                   R = sample(c("r", "Resistant", " R"), 1),
                   x[i])
  }
  missing <- which(is.na(x))
  x[sample(missing, floor(0.02 * length(missing)))] <- ""
  x
}

# Write organism names in mixed styles: full, short (E. coli), UPPER, lower, padded
messy_mo <- function(mo_vec, share = 0.30) {
  full  <- mo_name(mo_vec)
  short <- mo_shortname(mo_vec)
  out   <- full
  idx   <- sample(length(out), floor(share * length(out)))
  kind  <- sample(c("short", "upper", "lower", "space"), length(idx), replace = TRUE)
  out[idx[kind == "short"]] <- short[idx[kind == "short"]]
  out[idx[kind == "upper"]] <- toupper(full[idx[kind == "upper"]])
  out[idx[kind == "lower"]] <- tolower(full[idx[kind == "lower"]])
  out[idx[kind == "space"]] <- paste0(" ", full[idx[kind == "space"]], " ")
  out
}

# Swap a share of values for alternative spellings listed in `variants`
vary <- function(x, variants, share = 0.15) {
  for (i in sample(length(x), floor(share * length(x)))) {
    v <- variants[[x[i]]]
    if (!is.null(v)) x[i] <- sample(v, 1)
  }
  x
}

# --- build the raw table ----------------------------------------------
abx <- c("AMX", "AMC", "CRO", "GEN", "CIP", "SXT", "TMP", "VAN")

raw <- example_isolates |>
  transmute(
    `Patient ID`  = patient,
    `Sample Date` = date,
    Age           = age,
    Sex           = gender,
    Ward          = ward,
    # specimen type is NOT in example_isolates: assigned at random (synthetic)
    Specimen      = sample(c("Blood", "Urine", "Wound swab", "Sputum"),
                           n(), replace = TRUE, prob = c(0.25, 0.40, 0.25, 0.10)),
    Organism      = messy_mo(mo),
    across(all_of(abx), messy_sir)
  ) |>
  mutate(
    `Sample Date` = if_else(runif(n()) < 0.10,
                            format(`Sample Date`, "%d/%m/%Y"),
                            format(`Sample Date`, "%Y-%m-%d")),
    Sex      = vary(Sex, list(F = c("female", "Female", "f"), M = c("male", "Male", " M"))),
    Ward     = vary(Ward, list(Clinical = c("clinical", "CLINICAL"),
                               ICU = c("icu", "ICU ", " Icu"),
                               Outpatient = c("outpatient", "Out-patient"))),
    Specimen = vary(Specimen, list(Blood = c("blood", "BLOOD"), Urine = c("urine", "Urine "))),
  )

# implausible and missing ages
raw$Age[sample(nrow(raw), 5)]  <- c(999, 999, -1, 150, 200)
raw$Age[sample(nrow(raw), 10)] <- NA

# exact duplicate rows
raw <- bind_rows(raw, slice_sample(raw, n = 40))

# --- save --------------------------------------------------------------
dir.create(here("data_raw"), showWarnings = FALSE)
write_xlsx(raw, here("data_raw", "amr_surveillance_raw.xlsx"))
cat("Rows written:", nrow(raw), "\n")