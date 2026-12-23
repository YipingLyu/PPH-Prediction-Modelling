# Project: Postpartum Haemorrhage Prediction Modelling
# Script: 00_generate_synthetic_data.R
# Author: Yiping Lyu

# IMPORTANT:
# This dataset is entirely synthetic.
# It does not contain original ALERT study records.
# All generated results are illustrative only.
# ============================================================


# 1. Set random seed

set.seed(20261023)

# 2. Define sample sizes and country characteristics ----------

country_name <- data.frame(country = c("A", "B", "C", "D"),
                           n = c(25457, 43163, 19743, 34637),
                           pph_p = c(0.09, 0.08, 0.12, 0.11))

stopifnot(sum(country_name$n) == 123000)


# 3. Define helper functions

# Generate categorical variables
generate_category <- function(n, categories, probabilities) {

  sample(
    categories,
    size = n,
    replace = TRUE,
    prob = probabilities / sum(probabilities)
  )
}


# Generate binary variables
generate_binary <- function(n, prevalence) {

  rbinom(n, size = 1, prob = prevalence)
}


# Generate approximately normally distributed continuous data
# using country-specific median and IQR.

generate_continuous <- function(n, median, q1, q3,
                                lower, upper,
                                integer = FALSE) {

  sd_estimated <- (q3 - q1) / 1.349

  x <- rnorm(
    n,
    mean = median,
    sd = max(sd_estimated, 0.1)
  )

  x <- pmax(lower, pmin(upper, x))

  if (integer) {
    x <- round(x)
  }

  x
}


# Generate country-specific missing values
# Missingness percentages are based on the supplied reference table.

introduce_missingness <- function(x, country,
                                  missing_rates) {

  for (i in seq_along(missing_rates)) {

    idx <- which(country == names(missing_rates)[i])

    n_missing <- round(
      length(idx) * missing_rates[i] / 100
    )

    if (n_missing > 0) {

      missing_idx <- sample(
        idx,
        size = min(n_missing, length(idx))
      )

      x[missing_idx] <- NA
    }
  }

  x
}


# Calibrate country-specific outcome intercepts
# to achieve the intended expected PPH prevalence.

calibrate_intercept <- function(linear_predictor, target) {

  uniroot(
    function(intercept) {
      mean(plogis(intercept + linear_predictor)) - target
    },
    interval = c(-20, 20)
  )$root
}


# 4. Generate country labels -----------------------------------

country <- rep(
  country_parameters$country,
  times = country_parameters$n
)

n_total <- length(country)

country <- factor(
  country,
  levels = c("A", "B", "C", "D")
)


# 5. Generate admission and personal characteristics ---------

# Maternal age: median and IQR based on reference table

age_parameters <- data.frame(
  country = c("A", "B", "C", "D"),
  median = c(27, 22, 25, 24),
  q1 = c(22, 19, 20, 20),
  q3 = c(31, 28, 32, 29)
)

maternal_age <- numeric(n_total)

for (i in 1:4) {

  idx <- which(country == age_parameters$country[i])

  maternal_age[idx] <- generate_continuous(
    length(idx),
    median = age_parameters$median[i],
    q1 = age_parameters$q1[i],
    q3 = age_parameters$q3[i],
    lower = 15,
    upper = 49,
    integer = TRUE
  )
}


# Referral status

referral_probabilities <- list(
  A = c(0.470, 0.003, 0.476, 0.050),
  B = c(0.775, 0.133, 0.091, 0.001),
  C = c(0.942, 0.010, 0.045, 0.004),
  D = c(0.814, 0.039, 0.122, 0.019)
)

referral_status <- character(n_total)

for (ct in levels(country)) {

  idx <- which(country == ct)

  referral_status[idx] <- generate_category(
    length(idx),
    categories = c(
      "No referral",
      "Home/community",
      "Lower-level facility",
      "Other hospital"
    ),
    probabilities = referral_probabilities[[ct]]
  )
}


# 6. Multiple pregnancy ----------------------------------------

multiple_probabilities <- list(
  A = c(0.919, 0.079, 0.002),
  B = c(0.983, 0.017, 0.000),
  C = c(0.980, 0.020, 0.000),
  D = c(0.963, 0.035, 0.001)
)

multiple_pregnancy <- character(n_total)

for (ct in levels(country)) {

  idx <- which(country == ct)

  multiple_pregnancy[idx] <- generate_category(
    length(idx),
    categories = c("Singleton", "Twins", "Triplets"),
    probabilities = multiple_probabilities[[ct]]
  )
}


# 7. Parity / number of previous births ------------------------

# A synthetic discrete distribution with median approximately 1.

parity <- sample(
  x = 0:7,
  size = n_total,
  replace = TRUE,
  prob = c(0.28, 0.35, 0.20, 0.10, 0.045, 0.015, 0.008, 0.002)
)


# 8. Previous pregnancy outcome --------------------------------

previous_pregnancy_outcome <- character(n_total)

previous_pregnancy_probabilities <- list(
  A = c(0.867, 0.089, 0.025),
  B = c(0.931, 0.062, 0.004),
  C = c(0.935, 0.056, 0.004),
  D = c(0.889, 0.078, 0.006)
)

for (ct in levels(country)) {

  idx <- which(country == ct)

  for (j in idx) {

    if (parity[j] == 0) {

      previous_pregnancy_outcome[j] <- "No previous birth"

    } else {

      previous_pregnancy_outcome[j] <- generate_category(
        1,
        categories = c(
          "Other outcomes",
          "Abortion/miscarriage",
          "Stillbirth"
        ),
        probabilities = previous_pregnancy_probabilities[[ct]]
      )
    }
  }
}


# 9. Previous caesarean section -------------------------------

previous_cs_prevalence <- c(
  A = 0.234,
  B = 0.068,
  C = 0.105,
  D = 0.122
)

previous_caesarean <- numeric(n_total)

for (ct in levels(country)) {

  idx <- which(country == ct)

  previous_caesarean[idx] <- generate_binary(
    length(idx),
    previous_cs_prevalence[ct]
  )
}


# 10. ANC visits -----------------------------------------------

anc_parameters <- data.frame(
  country = c("A", "B", "C", "D"),
  median = c(4, 4, 5, 4),
  q1 = c(3, 3, 4, 3),
  q3 = c(6, 5, 6, 5)
)

anc_visits <- numeric(n_total)

for (i in 1:4) {

  idx <- which(country == anc_parameters$country[i])

  anc_visits[idx] <- generate_continuous(
    length(idx),
    median = anc_parameters$median[i],
    q1 = anc_parameters$q1[i],
    q3 = anc_parameters$q3[i],
    lower = 0,
    upper = 15,
    integer = TRUE
  )
}


# 11. Gestational age ------------------------------------------

gestational_age_parameters <- data.frame(
  country = c("A", "B", "C", "D"),
  median = c(38, 38, 39, 38),
  q1 = c(37, 37, 38, 38),
  q3 = c(40, 38, 40, 40)
)

gestational_age <- numeric(n_total)

for (i in 1:4) {

  idx <- which(
    country == gestational_age_parameters$country[i]
  )

  gestational_age[idx] <- generate_continuous(
    length(idx),
    median = gestational_age_parameters$median[i],
    q1 = gestational_age_parameters$q1[i],
    q3 = gestational_age_parameters$q3[i],
    lower = 28,
    upper = 42,
    integer = TRUE
  )
}


# 12. Cervical dilatation at admission -------------------------

cervical_parameters <- data.frame(
  country = c("A", "B", "C", "D"),
  median = c(2, 6, 5, 6),
  q1 = c(1, 4, 2, 4),
  q3 = c(4, 10, 8, 8)
)

cervical_dilatation <- numeric(n_total)

for (i in 1:4) {

  idx <- which(country == cervical_parameters$country[i])

  cervical_dilatation[idx] <- generate_continuous(
    length(idx),
    median = cervical_parameters$median[i],
    q1 = cervical_parameters$q1[i],
    q3 = cervical_parameters$q3[i],
    lower = 0,
    upper = 10,
    integer = TRUE
  )
}


# 13. Clinical conditions --------------------------------------

clinical_prevalence <- list(

  severe_anaemia = c(
    A = 0.022, B = 0.001, C = 0.006, D = 0.005
  ),

  hypertensive_disorders = c(
    A = 0.171, B = 0.011, C = 0.041, D = 0.043
  ),

  diabetes_mellitus = c(
    A = 0.005, B = 0.001, C = 0.001, D = 0.003
  ),

  gestational_diabetes = c(
    A = 0.004, B = 0.001, C = 0.001, D = 0.002
  ),

  malaria = c(
    A = 0.009, B = 0.004, C = 0.010, D = 0.018
  ),

  prom = c(
    A = 0.081, B = 0.005, C = 0.006, D = 0.018
  )
)


generate_country_binary <- function(prevalence) {

  result <- numeric(n_total)

  for (ct in levels(country)) {

    idx <- which(country == ct)

    result[idx] <- generate_binary(
      length(idx),
      prevalence[ct]
    )
  }

  result
}


severe_anaemia <- generate_country_binary(
  clinical_prevalence$severe_anaemia
)

hypertensive_disorders <- generate_country_binary(
  clinical_prevalence$hypertensive_disorders
)

diabetes_mellitus <- generate_country_binary(
  clinical_prevalence$diabetes_mellitus
)

gestational_diabetes <- generate_country_binary(
  clinical_prevalence$gestational_diabetes
)

malaria <- generate_country_binary(
  clinical_prevalence$malaria
)

prom <- generate_country_binary(
  clinical_prevalence$prom
)


# 14. Generate PPH outcome -------------------------------------

# The outcome is generated using an illustrative logistic model.
# Coefficients are artificial and are NOT estimated from ALERT data.

linear_predictor <-

  0.35 * severe_anaemia +
  0.40 * hypertensive_disorders +
  0.25 * diabetes_mellitus +
  0.20 * gestational_diabetes +
  0.25 * malaria +
  0.45 * prom +
  0.35 * (multiple_pregnancy != "Singleton") +
  0.25 * previous_caesarean +
  0.015 * (maternal_age - 25) +
  0.04 * (parity - 1) +
  0.025 * (cervical_dilatation - 5) +
  0.015 * (gestational_age - 38)

pph_target_by_country <- setNames(
  country_parameters$pph_target,
  country_parameters$country
)

pph_probability <- numeric(n_total)

for (ct in levels(country)) {

  idx <- which(country == ct)

  intercept <- calibrate_intercept(
    linear_predictor[idx],
    pph_target_by_country[ct]
  )

  pph_probability[idx] <- plogis(
    intercept + linear_predictor[idx]
  )
}

pph <- generate_binary(
  n_total,
  pph_probability
)


# 15. Combine variables into one dataset -----------------------

synthetic_data <- data.frame(

  country = country,

  pph = pph,

  referral_status = referral_status,

  maternal_age = maternal_age,

  parity = parity,

  previous_pregnancy_outcome =
    previous_pregnancy_outcome,

  previous_caesarean = previous_caesarean,

  anc_visits = anc_visits,

  gestational_age = gestational_age,

  severe_anaemia = severe_anaemia,

  hypertensive_disorders = hypertensive_disorders,

  diabetes_mellitus = diabetes_mellitus,

  gestational_diabetes = gestational_diabetes,

  multiple_pregnancy = multiple_pregnancy,

  prom = prom,

  malaria = malaria,

  cervical_dilatation = cervical_dilatation

)


# 16. Introduce missing values ---------------------------------

missing_rates <- list(

  maternal_age = c(
    A = 0.1, B = 0.1, C = 0.0, D = 0.1
  ),

  referral_status = c(
    A = 0.0, B = 0.0, C = 0.0, D = 0.6
  ),

  multiple_pregnancy = c(
    A = 0.0, B = 0.0, C = 0.0, D = 0.2
  ),

  parity = c(
    A = 0.6, B = 0.6, C = 0.6, D = 0.6
  ),

  previous_pregnancy_outcome = c(
    A = 1.9, B = 0.2, C = 0.4, D = 2.8
  ),

  previous_caesarean = c(
    A = 1.8, B = 0.1, C = 0.4, D = 0.5
  ),

  cervical_dilatation = c(
    A = 3.9, B = 3.9, C = 3.9, D = 3.9
  ),

  anc_visits = c(
    A = 0.7, B = 0.7, C = 0.7, D = 0.7
  ),

  gestational_age = c(
    A = 2.0, B = 2.0, C = 2.0, D = 2.0
  ),

  prom = c(
    A = 0.1, B = 0.0, C = 0.0, D = 0.1
  ),

  severe_anaemia = c(
    A = 0.1, B = 0.0, C = 0.0, D = 0.1
  ),

  hypertensive_disorders = c(
    A = 0.0, B = 0.0, C = 0.0, D = 0.1
  ),

  gestational_diabetes = c(
    A = 0.0, B = 0.0, C = 0.0, D = 0.2
  ),

  diabetes_mellitus = c(
    A = 0.0, B = 0.0, C = 0.0, D = 0.1
  ),

  malaria = c(
    A = 0.0, B = 0.0, C = 0.0, D = 0.7
  )
)


for (variable in names(missing_rates)) {

  synthetic_data[[variable]] <-
    introduce_missingness(
      synthetic_data[[variable]],
      country = as.character(country),
      missing_rates = missing_rates[[variable]]
    )
}


# 17. Convert categorical variables to factors ----------------

categorical_variables <- c(
  "country",
  "referral_status",
  "previous_pregnancy_outcome",
  "multiple_pregnancy"
)

synthetic_data[categorical_variables] <- lapply(
  synthetic_data[categorical_variables],
  factor
)


# 18. Check dataset dimensions ---------------------------------

cat("\n--- Dataset dimensions ---\n")
print(dim(synthetic_data))

cat("\n--- Country distribution ---\n")
print(table(synthetic_data$country))

cat("\n--- PPH distribution ---\n")
print(table(synthetic_data$pph))


# 19. Calculate PPH prevalence by country ----------------------

pph_summary <- aggregate(
  pph ~ country,
  data = synthetic_data,
  FUN = function(x) {
    c(
      cases = sum(x == 1),
      prevalence = mean(x) * 100
    )
  }
)

cat("\n--- PPH prevalence by country ---\n")
print(pph_summary)


# 20. Calculate missingness ------------------------------------

missing_summary <- data.frame(

  variable = names(synthetic_data),

  missing_n = sapply(
    synthetic_data,
    function(x) sum(is.na(x))
  ),

  missing_percentage = sapply(
    synthetic_data,
    function(x) mean(is.na(x)) * 100
  )

)

cat("\n--- Overall missing data summary ---\n")
print(missing_summary)


# 21. Export synthetic dataset ---------------------------------

output_dir <- file.path("data", "synthetic")

if (!dir.exists(output_dir)) {

  dir.create(
    output_dir,
    recursive = TRUE
  )
}

write.csv(
  synthetic_data,
  file = file.path(
    output_dir,
    "pph_synthetic_data.csv"
  ),
  row.names = FALSE,
  na = ""
)

write.csv(
  missing_summary,
  file = file.path(
    output_dir,
    "missing_data_summary.csv"
  ),
  row.names = FALSE
)


# 22. Completion message ---------------------------------------

cat("\n============================================\n")
cat("Synthetic dataset generation completed.\n")
cat("Number of observations:", nrow(synthetic_data), "\n")
cat("Number of variables:", ncol(synthetic_data), "\n")
cat("Overall PPH prevalence:",
    round(mean(synthetic_data$pph) * 100, 2), "%\n")
cat("============================================\n")

cat("\nSynthetic data saved in:", output_dir, "\n")
