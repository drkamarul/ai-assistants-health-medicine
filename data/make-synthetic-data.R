#!/usr/bin/env Rscript
# make-synthetic-data.R
#
# Generates the synthetic cohort used in the practicals, above all in Topic 8
# (REAAAPP). Nothing here comes from a real patient. The data are deliberately
# imperfect: implausible values, inconsistent missing-value codes, a duplicated
# record and messy factor labels — because the point of the Explore stage is to
# find such things before they reach a model.
#
# Run from the project root:  Rscript data/make-synthetic-data.R
# Output: data/cohort_synthetic.csv  and  data/data_dictionary.csv

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(readr)
})

set.seed(2026)

n <- 600

states <- c("Kelantan", "Terengganu", "Pulau Pinang", "Selangor", "Johor", "Sabah")

cohort <- tibble(
  id        = sprintf("P%04d", seq_len(n)),
  age       = round(rnorm(n, mean = 56, sd = 13)),
  sex       = sample(c("Male", "Female"), n, replace = TRUE, prob = c(0.48, 0.52)),
  state     = sample(states, n, replace = TRUE),
  smoking   = sample(c("Never", "Former", "Current"), n, replace = TRUE,
                     prob = c(0.55, 0.25, 0.20)),
  diabetes  = rbinom(n, 1, 0.28),
  sbp       = round(rnorm(n, mean = 138, sd = 19)),
  bmi       = round(rnorm(n, mean = 27.4, sd = 4.6), 1),
  treatment = sample(c("Standard", "Enhanced"), n, replace = TRUE)
) |>
  mutate(
    # Outcome depends on age, diabetes, smoking and treatment — a real signal to find.
    lp = -5.4 +
      0.045 * age +
      0.62  * diabetes +
      0.55  * (smoking == "Current") +
      0.018 * (sbp - 138) -
      0.48  * (treatment == "Enhanced"),
    outcome = rbinom(n, 1, plogis(lp)),
    followup_days = round(rexp(n, rate = 1 / 420)) + 30
  ) |>
  select(-lp)

# --- Deliberate messiness, for the Explore stage to catch -------------------

mess <- function(x, idx, value) { x[idx] <- value; x }

cohort <- cohort |>
  mutate(
    # Impossible ages
    age = mess(age, c(17, 132, 401), c(-3, 199, 0)),
    # Impossible blood pressures
    sbp = mess(sbp, c(45, 260, 511), c(0, 999, 12)),
    # BMI recorded in the wrong unit for a handful of records
    bmi = mess(bmi, c(88, 203, 355), c(274, 301, 266)),
    # Three different conventions for "missing"
    smoking = mess(smoking, c(12, 66, 140, 288), c(NA, "", "Unknown", "unknown")),
    # Inconsistent capitalisation and stray whitespace in a factor
    sex   = mess(sex,   c(30, 91, 175, 402), c("male", "FEMALE", " Male", "f")),
    state = mess(state, c(58, 219, 377), c("kelantan", "P. Pinang", "Selangor ")),
    # A sentinel value that is not really missing-as-NA
    followup_days = mess(followup_days, c(101, 322, 480), c(-99, -99, -99))
  )

# One duplicated record, to be found by the row-count check.
cohort <- bind_rows(cohort, cohort[7, ])

# Missing outcomes for a few records.
cohort$outcome[c(150, 301, 455)] <- NA

write_csv(cohort, "data/cohort_synthetic.csv", na = "NA")

# --- Data dictionary --------------------------------------------------------

dictionary <- tribble(
  ~variable,        ~type,        ~unit,     ~description,                                          ~expected_range,
  "id",             "character",  "",        "Anonymous participant identifier",                    "P0001-P0600",
  "age",            "integer",    "years",   "Age at recruitment",                                  "18 to 90",
  "sex",            "character",  "",        "Sex at birth as recorded",                            "Male, Female",
  "state",          "character",  "",        "State of residence in Malaysia",                      "6 states",
  "smoking",        "character",  "",        "Smoking status at recruitment",                       "Never, Former, Current",
  "diabetes",       "integer",    "0/1",     "Known diabetes at recruitment",                       "0 or 1",
  "sbp",            "integer",    "mmHg",    "Systolic blood pressure at recruitment",              "60 to 250",
  "bmi",            "numeric",    "kg/m2",   "Body mass index at recruitment",                      "12 to 60",
  "treatment",      "character",  "",        "Allocated care pathway",                              "Standard, Enhanced",
  "outcome",        "integer",    "0/1",     "Primary event within follow-up",                      "0 or 1",
  "followup_days",  "integer",    "days",    "Days of follow-up; -99 is a sentinel, not a value",   "30 to 2000"
)

write_csv(dictionary, "data/data_dictionary.csv")

cat("Wrote data/cohort_synthetic.csv  (", nrow(cohort), "rows )\n")
cat("Wrote data/data_dictionary.csv\n")
cat("\nThese data are synthetic. They describe no real person.\n")
