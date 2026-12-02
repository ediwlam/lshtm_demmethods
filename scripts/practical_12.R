# ==============================================================================
# Demographic Methods 2057
# Practical 12: Multiple decrements
# ==============================================================================
#
#
# NOTATION IN THE COMMENTS
# nqx, nMx, nax, ndx, nLx = the life table function for the age interval [x, x+n)
# lx, Tx, ex             = the life table function at exact age x
# ^i and ^o              = cause i (neoplasms) and cause o (other causes)
# a * in front           = a cause-deleted function, e.g. *lx^o, *nLx^o

rm(list = ls())

# ==============================================================================
# 0. Synopsis ----
# ==============================================================================

# In this practical we first build a single and a multiple decrement life table (MDLT).
# In the MDLT, we distinguish mortality from neoplasms (cancer, cause i) and all other
# causes (cause o in the code below). We use the MDLT to estimate the probabilities of
# dying from cancer or from other causes at different ages. The data come from the
# example used in the lecture (U.S. females, 1991).
#
# In the second part, we construct a cause-deleted life table (or associated single
# decrement life table) to calculate the net gain in life expectancy from eliminating
# cancer as a cause of death.
#
# This script uses base R only. See moodle for a version using tidyverse.

# ==============================================================================
# 1. Reading the data ----
# ==============================================================================

# In the code, we leave out the subscripts n (the interval width) and x (the age) from
# the names of the objects.
#
# | Symbol | Code | Meaning                                                        |
# |:-------|:-----|:---------------------------------------------------------------|
# | x      | x    | age at the start of the interval                               |
# | n      | n    | width of the age interval                                      |
# | nMx    | M    | death rate, all causes                                         |
# | nMx^i  | Mi   | death rate, neoplasms (cause i)                                |
# | nMx^o  | Mo   | death rate, other causes (o)                                   |
# | nax    | a    | average fraction of the interval lived by those who die in it  |
#
# We enter the data as vectors. The last element of nax is NA because the fraction of
# the interval lived is undefined for the open-ended interval (85+).

# Starting age of each interval
x  <- c(0, 1, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85)

# Death rates: all causes, neoplasms, other causes
M  <- c(0.0078823, 0.0004212, 0.0001838, 0.0001799, 0.0004718,
        0.0005238, 0.0006292, 0.0008521, 0.0011706, 0.0016419,
        0.0026773, 0.0042307, 0.0068515, 0.0105655, 0.015917,
        0.0244444, 0.0380085, 0.0631204, 0.1529286)

Mi <- c(0.000032, 0.000037, 0.00003, 0.000025, 0.000038,
        0.000049, 0.000083, 0.000174, 0.000344, 0.000629,
        0.001172, 0.001946, 0.003144, 0.004491, 0.006059,
        0.007821, 0.009683, 0.011562, 0.015618)

Mo <- c(0.007851, 0.000385, 0.000154, 0.000155, 0.000434,
        0.000474, 0.000546, 0.000678, 0.000827, 0.001013,
        0.001505, 0.002285, 0.003707, 0.006074, 0.009858,
        0.016624, 0.028326, 0.051559, 0.137311)

# Fraction of the interval lived by those who die in it
a  <- c(0.1520, 0.4013, 0.4550, 0.5686, 0.5314,
        0.5094, 0.5100, 0.5232, 0.5354, 0.5370,
        0.5362, 0.5310, 0.5294, 0.5292, 0.5262,
        0.5256, 0.5236, 0.5140, NA)

# Quick sanity check: all vectors must have the same length
c(length(x), length(M), length(Mi), length(Mo), length(a))

# The cause-specific death rates should add up to the all-cause death rate:
# nMx = nMx^i + nMx^o. Because the rates were rounded, this holds up to a small
# rounding error:

# Largest absolute difference between the all-cause rate and the sum of the cause-specific rates
format(max(abs(M - (Mi + Mo))), scientific = FALSE)

# ==============================================================================
# 2. Single and Multiple Decrement Life Tables ----
# ==============================================================================

# ------------------------------------------------------------------------------
# 2.1 The all-cause or parent life table ----
# ------------------------------------------------------------------------------

# Our first job is to create the all-cause (or 'parent') life table from a set of death
# rates, nMx. This is a revision so we move through the steps rapidly.

# --- Interval widths and the open-ended interval ---

n <- c(diff(x), NA)
sEL = !is.na(n)

# Create two objects:
#   n   - the width of each age interval (NA for the open-ended interval 85+)
#   sEL - TRUE for the closed intervals, FALSE for the open-ended interval


# --- Probabilities of dying: nqx ---
#
# As we have values of nMx, we can calculate nqx through the conversion formula:
#
#     nqx = (n * nMx) / (1 + n * (1 - nax) * nMx)
#
# The computation of nqx is done in three steps. The first line creates an empty
# "container" vector of the same length as x. The second line uses the conversion
# formula above for all elements where sEL = TRUE. The last line sets nqx = 1 for the
# open age interval (not really necessary).

q <- numeric(length(x))
q[sEL] <- n[sEL] * M[sEL] / (1 + n[sEL] * (1-a[sEL]) * M[sEL])
q[!sEL] <- 1
round(q, 5)

# Create the vector q (the probabilities of dying) in three steps:
#   1. create an empty container vector of the same length as x
#   2. fill in the conversion formula for the closed intervals (sEL = TRUE)
#   3. set q = 1 for the open-ended interval
# Then print q, rounded to 5 decimals


# --- Survivors and life table deaths: lx and ndx ---
#
# We set the radix to 1 (i.e., l0 = 1). The survivors lx are then directly interpretable
# as the probability of surviving from birth to exact age x, and the life table deaths
# (ndx) as the proportion of newborns who die in the age interval. The survivors are the
# cumulative product of the survival probabilities npx = 1 - nqx (multiplied by the
# radix). The life table deaths are the decrease in cohort size over the interval.
# In the open-ended interval, all survivors die.

radix <- 1
l <- cumprod(c(1,1-q[sEL])) * radix
d <- c(-diff(l), l[length(l)])
round(l, 5)

# Create three objects:
#   radix - the radix of the life table
#   l     - the survivors
#   d     - the life table deaths
# Then print l, rounded to 5 decimals


# --- Person-years and the life expectancy: nLx, Tx, and ex ---
#
# To compute the person-years lived in an age interval (nLx), we add the years lived by
# those who survive the interval and those who die in the interval using:
#
#     nLx = n * (lx - ndx) + n * nax * ndx
#
# We close the table using the constant hazard assumption:
#
#     infLx (age 85+) = ndx (age 85+) / nMx (age 85+)

L <- numeric(length(x))
L[sEL] <- n[sEL] * (l[sEL] - d[sEL]) + n[sEL] * a[sEL] * d[sEL]
L[!sEL] <- d[!sEL] / M[!sEL]

# Create the vector L (person-years lived in each age interval):
#   - closed intervals: use the formula above
#   - open-ended interval: use the constant hazard assumption


# The total person-years lived above age x, Tx, is the sum of the person-years lived in
# all intervals from age x onwards:
#
#     Tx = sum of nLa over all ages a >= x
#
# We cumulate from right to left (hence the rev() before and after cumsum() in the
# code). The life expectancy ex is the simple division of Tx by lx, the years lived above
# age x divided by the number of survivors to that age.

T <- rev(cumsum(rev(L)))
e <- T / l
round(e, 2)

  # Create two objects:
#   T - the total person-years lived above age x
#   e - the life expectancy at age x
# Then print e, rounded to 2 decimals


# ------------------------------------------------------------------------------
# 2.2 The MDLT ----
# ------------------------------------------------------------------------------

# To obtain the MDLT - i.e., the cause-specific (conditional) probabilities of dying - we
# multiply the all-cause probability of dying by the fraction of the deaths (or death
# rates) that is due to the cause of interest, e.g.,
#
#     nqx^i = nqx * nMx^i / nMx
#
# The life table deaths from each cause are then obtained by multiplying these
# probabilities by the number of survivors to the start of the interval:
#
#     ndx^i = lx * nqx^i
#
# Finally, lx^i is the number (with a radix of 1: the proportion of newborns) of life
# table survivors to age x who will eventually die from cause i. It is the sum of the
# cause-specific deaths at ages x and above, so we again have to cumulate from right to
# left (i.e., reverse the vector, cumulate and reverse again):
#
#     lx^i = sum of nda^i over all ages a >= x
#
# Do the same for cause o.

qi <- q * Mi / M
qo <- q * Mo / M

di <- l * qi
do <- l * qo

li <- rev(cumsum(rev(di)))
lo <- rev(cumsum(rev(do)))

# Create the cause-specific probabilities of dying:                          qi, qo
# Create the cause-specific life table deaths:                               di, do
# Create the survivors to age x who will eventually die from the cause:      li, lo


# A good habit when constructing MDLTs: check that the cause-specific quantities add up
# to the all-cause quantities:

# Cause-specific probabilities and deaths should add up to the all-cause ones (allowing for a small rounding error or 'tolerance'). 
all.equal(qi + qo, q, tolerance = 1e-4)
all.equal(di + do, d, tolerance = 1e-4)
all.equal(li + lo, l,    tolerance = 1e-4)


# We now combine the all-cause and cause-specific life table columns into a data frame
# and display key columns for answering the substantive questions that follow:

MDLT <- data.frame(x, n, q, d, l, qi, qo, di, do, li, lo)

MDLT_display <- round(MDLT[, c("x", "q", "d", "l", "qi", "di", "li")], 5)
MDLT_display

# ------------------------------------------------------------------------------
# 2.3 Questions ----
# ------------------------------------------------------------------------------

# a - What is the lifetime risk of dying from cancer?

# >>> YOUR CODE HERE <<<

# YOUR ANSWER:
#
#


# b - What is the proportion that will die from cancer among those that reach age 80?

# >>> YOUR CODE HERE <<<

# YOUR ANSWER:
#
#


# c - What is the probability that a newborn dies from cancer before age 50?

# >>> YOUR CODE HERE <<<

# YOUR ANSWER:
#
#

# ==============================================================================
# 3. Cause-deleted life table ----
# ==============================================================================

# The MDLT describes mortality by cause in the presence of each other. To answer a
# counterfactual question - what would happen if cancer were eliminated? - we need a
# cause-deleted life table (also known as an associated single decrement life table).
# In this life table, only the 'other causes' of death operate. This method assumes
# that the mortality RATES from other causes remain unchanged when neoplasms are removed
# (i.e., that causes of death act independently).

# ------------------------------------------------------------------------------
# 3.1 Cause-deleted survival probabilities ----
# ------------------------------------------------------------------------------

# Under the assumption that the force of mortality of the other causes is constant within
# each age interval, the cause-deleted probability of surviving the interval is an
# exponential function of the (multiple decrement) death rate of the other causes:
#
#     *npx^o = exp(-n * nMx^o)

# >>> YOUR CODE HERE <<<
# Create the vector po: the probability of surviving the age interval in the absence
# of neoplasms (closed intervals only; nobody survives the open-ended interval)
# Then print po, rounded to 5 decimals


# ------------------------------------------------------------------------------
# 3.2 Completing the cause-deleted life table ----
# ------------------------------------------------------------------------------

# We now build the remainder of the cause-deleted life table. The radix is set to 1
# again, and the survivors *lx^o are the cumulative product of the cause-deleted survival
# probabilities. The number of deaths in each age interval is computed as the difference
# in the number of survivors:

# >>> YOUR CODE HERE <<<
# Create two objects:
#   lstar - the cause-deleted survivors (radix = 1)
#   dstar - the cause-deleted life table deaths (all survivors of the last interval die in it)


# As the constant hazard assumption also holds WITHIN each interval, the person-years
# lived are the cause-deleted life table deaths divided by the death rate (both closed
# and open age intervals):
#
#     *nLx^o = *ndx^o / nMx^o
#
# Once we have obtained *nLx^o, the remainder of the life table can be completed using
# standard procedures.

# >>> YOUR CODE HERE <<<
# Create three objects:
#   Lstar - the cause-deleted person-years lived
#   Tstar - the cause-deleted total person-years lived above age x
#   estar - the cause-deleted life expectancy at age x


# If you so wish, you can now print the cause-deleted life table functions:

LT_deleted <- data.frame(x, n, Mo, lstar = round(lstar, 5), dstar = round(dstar, 5),
                         Lstar = round(Lstar, 4), Tstar = round(Tstar, 2),
                         estar = round(estar, 2))
LT_deleted

# ------------------------------------------------------------------------------
# Life expectancy gain and follow up questions
# ------------------------------------------------------------------------------

# 1. Estimate the life expectancy gain from removing cancer mortality

# >>> YOUR CODE HERE <<<

# YOUR ANSWER:
#
#


# 2. On which assumptions does this estimate rest? In which direction could the
#    estimate be biased?

# YOUR ANSWER:
#
#


# 3. Why can we not obtain the cause-deleted probabilities by simply subtracting the
#    cancer deaths from the all-cause life table?

# >>> YOUR CODE HERE <<<
# (optional) use code to illustrate your argument

# YOUR ANSWER:
#
#

# ==============================================================================
# 4. Plotting the results (optional) ----
# ==============================================================================

# We conclude the practical with two plots: (left) the survival curves lx in the
# all-cause life table and in the cause-deleted life table, and (right) the life table
# deaths ndx by cause.
#
# Note that lx pertains to an EXACT AGE and is plotted at x, whereas ndx pertains to an
# AGE INTERVAL and is plotted at the interval midpoint (x + n/2).

# Midpoints of the age intervals (the open interval is plotted at x + e)
mid       <- x + n / 2
mid[!sEL] <- x[!sEL] + e[!sEL]
age_ticks <- seq(0, 85, by = 5)

# global option to avoid that R switches to scientific notation
options(scipen = 2)

par(mfrow = c(1, 2), mar = c(4, 4.5, 3, 1), oma = c(0, 0, 2, 0))

# 1. Survival curves: all causes versus neoplasms eliminated
plot(x, l, type = "b", pch = 16, col = "firebrick",
     xlab = "Age (exact)", ylab = expression(l[x]),
     main = "Survivors, lx", xaxt = "n")
lines(x, lstar, type = "b", pch = 17, col = "steelblue")
axis(1, at = age_ticks, labels = age_ticks)
legend("bottomleft", bty = "n", pch = c(16, 17), col = c("firebrick", "steelblue"),
       legend = c("All causes (MDLT)", "Neoplasms eliminated"))

# 2. Life table deaths by cause (stacked bars)
deaths_by_cause <- rbind(Neoplasms = di, Other = do)
barplot(deaths_by_cause, names.arg = x, col = c("firebrick", "grey70"),
        xlab = "Age group (start of interval)", ylab = expression({}[n]*d[x]),
        main = "Life table deaths by cause, ndx",
        legend.text = rownames(deaths_by_cause), args.legend = list(x = "topleft", bty = "n"))

mtext("Multiple decrement life table: neoplasms versus other causes (radix = 1)",
      outer = TRUE, cex = 1.1, font = 2)


# What do you observe?

# YOUR ANSWER:
#
#
