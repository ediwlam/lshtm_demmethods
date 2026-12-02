# Demographic Methods - Practical 9
# Cohort fertility and parity progression

# This practical compares period and cohort fertility and uses retrospective
# survey data to calculate parity progression ratios.

# 1. Setup ----------------------------------------------------------------

# Clear objects from the current R environment.
rm(list = ls())

# Load data.table for reading, preparing, and summarising the data.
library(data.table)

# 2. Read the cohort fertility data ---------------------------------------

# Read age-period-cohort fertility data for Sweden, 1891-2024.
cohort_data <- fread("https://raw.githubusercontent.com/Romero-Prieto/teaching/main/Demographic%20Methods/practical_9.csv")

# Sort the data by year and age.
setorder(cohort_data, Year, x)

# Inspect the beginning and end of the data.
head(cohort_data)
tail(cohort_data)

# Main variables:
# Year   = calendar year
# Cohort = year of birth
# x      = age
# B      = number of births
# PY     = person-years of exposure

# 3. Prepare cohort and period fertility tables --------------------------

# Add births and person-years for each cohort and age.
cohort_table <- cohort_data[
  !is.na(Cohort),
  list(
    B = sum(B, na.rm = TRUE),
    PY = sum(PY, na.rm = TRUE)
  ),
  by = list(Cohort, x)
]

# Sort the cohort table and identify reproductive ages 15-49.
setorder(cohort_table, Cohort, x)
cohort_table[, reproductive_age := between(x, 15, 49)]

# Identify cohorts with all 35 reproductive ages available.
complete_cohorts <- cohort_table[
  reproductive_age == TRUE,
  .N,
  by = Cohort
][N == 35, Cohort]

# Retain only complete cohort fertility schedules.
cohort_table <- cohort_table[Cohort %in% complete_cohorts]

# Add births and person-years for each year and age.
period_table <- cohort_data[
  ,
  list(
    B = sum(B, na.rm = TRUE),
    PY = sum(PY, na.rm = TRUE)
  ),
  by = list(Year, x)
]

# Sort the period table and identify reproductive ages 15-49.
setorder(period_table, Year, x)
period_table[, reproductive_age := between(x, 15, 49)]

# Identify years with all 35 reproductive ages available.
complete_years <- period_table[
  reproductive_age == TRUE,
  .N,
  by = Year
][N == 35, Year]

# Retain only complete period fertility schedules.
period_table <- period_table[Year %in% complete_years]

# 4. Examples a-c: the 1970 cohort and the year 2000 ---------------------

# Example a:
# Calculate the Total Fertility Rate of the cohort, TFR_c, for the 1970
# cohort.

# Solution: calculate the age-specific fertility rate f_x = B / PY, then sum
# the rates across reproductive ages 15-49 for the 1970 cohort.
cohort_table[, fertility_rate := B / PY]

example_a <- cohort_table[
  Cohort == 1970 & reproductive_age == TRUE]

example_a <- cohort_table[
  Cohort == 1970 & reproductive_age == TRUE,
  list(TFR = sum(fertility_rate, na.rm = TRUE))
]
print(example_a)

# Answer: TFR_c = 1.998520 children per woman.

# Example b:
# Calculate the mean age of the fertility schedule, mu_cf, for the 1970
# cohort.

# Solution: weight each fertility rate by the midpoint age x + 0.5, sum the
# weighted rates, and divide by TFR_c.
cohort_table[, age_weighted_rate := (x + 0.5) * fertility_rate]

example_b <- cohort_table[
  Cohort == 1970 & reproductive_age == TRUE,
  list(
    mean_age = sum(age_weighted_rate, na.rm = TRUE) /
      sum(fertility_rate, na.rm = TRUE)
  )
]
print(example_b)

# Answer: mu_cf = 29.723400 years.

# Example c:
# Calculate the Total Fertility Rate and the mean age of the fertility
# schedule, mu_f, for the year 2000.

# Solution: apply the same calculations to the period table and select the
# year 2000.
period_table[, fertility_rate := B / PY]
period_table[, age_weighted_rate := (x + 0.5) * fertility_rate]

example_c <- period_table[
  Year == 2000 & reproductive_age == TRUE,
  list(
    TFR = sum(fertility_rate, na.rm = TRUE),
    mean_age = sum(age_weighted_rate, na.rm = TRUE) /
      sum(fertility_rate, na.rm = TRUE)
  )
]
print(example_c)

# Answer: TFR = 1.558514 children per woman and mu_f = 29.850890 years.

# 5. Exercise 1: all cohorts and all years -------------------------------

# Exercise 1a:
# Calculate the Total Fertility Rate, TFR_c, and the mean age of fertility,
# mu_cf, for all cohorts.

# Solution: collapse the cohort table by Cohort without selecting one cohort.
cohort_results <- cohort_table[
  reproductive_age == TRUE,
  list(
    TFR = sum(fertility_rate, na.rm = TRUE),
    mean_age = sum(age_weighted_rate, na.rm = TRUE) /
      sum(fertility_rate, na.rm = TRUE)
  ),
  by = Cohort
]
print(cohort_results)

# Answer: 101 complete cohorts, from 1875 to 1975.

# Exercise 1b:
# Calculate the Total Fertility Rate, TFR, and the mean age of fertility,
# mu_f, for all years.

# Solution: collapse the period table by Year.
period_results <- period_table[
  reproductive_age == TRUE,
  list(
    TFR = sum(fertility_rate, na.rm = TRUE),
    mean_age = sum(age_weighted_rate, na.rm = TRUE) /
      sum(fertility_rate, na.rm = TRUE)
  ),
  by = Year
]
print(period_results)

# Answer: 134 complete years, from 1891 to 2024.

# 6. Exercise 2: compare cohort and period fertility ---------------------

# Exercise 2:
# Plot the period TFR and cohort TFR in the same figure and discuss the
# results.

# Solution: place each cohort estimate at its average year of childbearing.
cohort_results[, comparison_year := Cohort + mean_age]

# Place each period estimate at the midpoint of its calendar year.
period_results[, comparison_year := Year + 0.5]

# Plot period and cohort TFR estimates on the same time scale.
plot(
  period_results[["comparison_year"]],
  period_results[["TFR"]],
  type = "l",
  main = "Period and cohort total fertility rates",
  xlab = "Year",
  ylab = "Children per woman",
  col = "black",
  lwd = 2
)
lines(
  cohort_results[["comparison_year"]],
  cohort_results[["TFR"]],
  col = "red",
  lwd = 2
)
legend(
  "topright",
  legend = c("Period TFR", "Cohort TFR"),
  col = c("black", "red"),
  lwd = 2
)

# Answer:
# Both measures show a long-term decline in fertility. Period TFR fluctuates
# more sharply because it responds immediately to changes in the timing of
# births. Cohort TFR is smoother because it summarises fertility over the
# reproductive lifetime of each cohort.

# 7. Read the parity-progression data ------------------------------------

# Read survey data for women aged 45-49 in Malawi in 2019-20.
parity_data <- fread("https://raw.githubusercontent.com/Romero-Prieto/teaching/main/Demographic%20Methods/practical_9B.csv")

# Inspect the beginning and end of the data.
head(parity_data)
tail(parity_data)

# Main variables:
# Parity    = number of children ever born
# W         = survey weight
# UR        = residence: 1 urban, 2 rural
# Education = 1 less than complete primary,
#             2 incomplete secondary,
#             3 complete secondary or higher

# 8. Exercise 3a-3d: parity progression ----------------------------------

# Exercise 3a:
# Calculate the parity progression ratios and the TFR for this cohort.

# Solution, step by step:
# Step 1. Estimate w(i), the frequency at each parity, by summing the
# survey weights W.
parity_summary <- parity_data[
  ,
  list(Wi = sum(W, na.rm = TRUE)),
  by = Parity
][order(Parity)]

# Step 2. Create a table with every parity from zero to the observed maximum,
# so parities that nobody reports are kept with a frequency of zero.
maximum_parity <- max(parity_data[["Parity"]], na.rm = TRUE)
ppr_table <- data.table(
  Parity = 0:maximum_parity,
  Wi = rep(0, maximum_parity + 1)
)
ppr_table[parity_summary, on = "Parity", Wi := i.Wi]

# Step 3. Calculate P_i, the frequency of women reaching parity i or higher.
ppr_table[, Pi := rev(cumsum(rev(Wi)))]

# Step 4. Calculate PPR_i = P_i / P_(i - 1).
ppr_table[, PPRi := c(NA_real_, tail(Pi, -1) / head(Pi, -1))]

# Step 5. Calculate PPR_(0,i) = P_i / P_0 as a cumulative product.
ppr_table[, PPRoi := c(NA_real_, cumprod(tail(PPRi, -1)))]

# Step 6. The cohort TFR is the sum of PPR_(0,i) over all parities.
overall_tfr <- sum(ppr_table[["PPRoi"]], na.rm = TRUE)

print(ppr_table)
print(data.table(Population = "All women", TFR = overall_tfr))

# Answer: TFR_c = 5.915388 children per woman.

# Exercise 3b:
# Calculate the probability that a woman of this cohort would have exactly
# three children.

# Solution: divide w(3), the frequency of women with exactly three children,
# by P_0, the total number of women. Every woman has reached parity zero,
# so P_0 represents the full cohort.
probability_exactly_3 <- ppr_table[Parity == 3, Wi] /
  ppr_table[Parity == 0, Pi]
print(probability_exactly_3)

# Answer: 0.062321, or 6.23%.

# Exercise 3c:
# Calculate the probability that a woman of this cohort would have at least
# three children.

# Solution: calculate P_3 / P_0, which equals PPR_(0,3).
probability_at_least_3 <- ppr_table[Parity == 3, PPRoi]
print(probability_at_least_3)

# Answer: 0.914877, or 91.49%.

# Exercise 3d:
# Calculate the probability that a woman would have at least three children
# if she already has one child.

# Solution: calculate P_3 / P_1, or PPR_(0,3) / PPR_(0,1).
probability_1_to_3 <- ppr_table[Parity == 3, PPRoi] /
  ppr_table[Parity == 1, PPRoi]
print(probability_1_to_3)

# Answer: 0.929630, or 92.96%.

# 9. A reusable parity-progression function ------------------------------

# Exercises 3e and 3f repeat Exercise 3a for subgroups of women.
# This function wraps Steps 1-6 so they can be applied to any subset of the
# data. It returns the PPR table and the cohort TFR.
calculate_ppr <- function(input_data) {
  parity_summary <- input_data[
    ,
    list(Wi = sum(W, na.rm = TRUE)),
    by = Parity
  ][order(Parity)]

  maximum_parity <- max(input_data[["Parity"]], na.rm = TRUE)
  ppr_table <- data.table(
    Parity = 0:maximum_parity,
    Wi = rep(0, maximum_parity + 1)
  )
  ppr_table[parity_summary, on = "Parity", Wi := i.Wi]

  ppr_table[, Pi := rev(cumsum(rev(Wi)))]
  ppr_table[, PPRi := c(NA_real_, tail(Pi, -1) / head(Pi, -1))]
  ppr_table[, PPRoi := c(NA_real_, cumprod(tail(PPRi, -1)))]

  cohort_tfr <- sum(ppr_table[["PPRoi"]], na.rm = TRUE)

  return(list(PPR = ppr_table, TFR = cohort_tfr))
}

# Check: the function reproduces the TFR from Exercise 3a.
calculate_ppr(parity_data)[["TFR"]]

# 10. Exercise 3e: urban-rural fertility ----------------------------------

# Exercise 3e:
# Using parity progression tables, calculate the urban-rural TFR gap for
# this cohort and comment on the results.

# Solution: calculate the cohort TFR separately for each residence category.
residence_results <- parity_data[
  ,
  list(TFR = calculate_ppr(.SD)[["TFR"]]),
  by = UR
]

# Add descriptive residence labels.
residence_results[, Residence := fcase(
  UR == 1, "Urban",
  UR == 2, "Rural",
  default = "Unknown"
)]

# Calculate the rural-minus-urban fertility gap.
urban_tfr <- residence_results[UR == 1, TFR]
rural_tfr <- residence_results[UR == 2, TFR]
residence_gap <- rural_tfr - urban_tfr

# Present the residence estimates and gap in one table.
residence_output <- rbind(
  residence_results[UR %in% 1:2, list(Group = Residence, TFR)],
  data.table(Group = "Rural - urban gap", TFR = residence_gap)
)
print(residence_output)

# Answer:
# Urban TFR = 4.986598.
# Rural TFR = 6.067671.
# Rural - urban gap = 1.081072 children per woman.
# Fertility is higher among rural women by about 1.08 children per woman.

# 11. Exercise 3f: fertility by education ---------------------------------

# Exercise 3f:
# Using parity progression tables, calculate the TFR for each level of education
# and comment on the results.

# Solution: calculate the cohort TFR separately for each education category.
education_results <- parity_data[
  ,
  list(TFR = calculate_ppr(.SD)[["TFR"]]),
  by = Education
]

# Add descriptive education labels.
education_results[, Education_level := fcase(
  Education == 1, "Less than complete primary",
  Education == 2, "Incomplete secondary",
  Education == 3, "Complete secondary or higher",
  default = "Unknown"
)]

# Sort and display the education results.
setorder(education_results, Education)
print(education_results[, list(Education, Education_level, TFR)])

# Answer:
# Less than complete primary = 6.258818.
# Incomplete secondary = 5.170427.
# Complete secondary or higher = 2.808793.
# In this cohort, fertility decreases as education increases.

