# =============================================================================
# Demographic Methods 2057
# Practical 3: Life tables (I) — Student template
# =============================================================================
# Work through each section in order. Each block tells you what to compute
# and gives the relevant formula. Fill in the R code where indicated.
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------
rm(list = ls())


# -----------------------------------------------------------------------------
# 1. Data entry: age-specific mortality rates  (nMx)
# -----------------------------------------------------------------------------
# nMx = nDx / nPx  (deaths per person-year at risk)

# Starting age of each interval
x   <- c(0, 1, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75)

# Age-specific mortality rates
nMx <- c(0.22650, 0.03430, 0.00198, 0.00038, 0.00180, 0.00252,
         0.00290, 0.00318, 0.00352, 0.00390, 0.00454, 0.00490,
         0.00622, 0.00998, 0.02066, 0.06748, 0.31780)

# Sanity check: both vectors must have the same length
length(x); length(nMx)


# -----------------------------------------------------------------------------
# 2.1  Interval width: n
# -----------------------------------------------------------------------------
# Use diff() on x to get successive differences.
# The last (open-ended) interval 75+ has no upper boundary — assign it NA.

n <-c(diff(x), NA)
  
  
# -----------------------------------------------------------------------------
# 2.2  Logical indicator for closed intervals: sEL
# -----------------------------------------------------------------------------
# sEL is TRUE for all closed intervals and FALSE for the open-ended 75+ interval.
# Hint: use is.na(n).

sEL <- is.na(n) == FALSE
  
  
  # -----------------------------------------------------------------------------
# 2.3  Distribution of deaths within intervals: nax
# -----------------------------------------------------------------------------
# nax is the average fraction of the interval [x, x+n) lived by those who die in it.
# Assumptions for this high-mortality setting:
#   age 0–1  : 0.3   (infant deaths concentrated early)
#   age 1–4  : 0.4
#   ages 5+  : 0.5   (deaths roughly uniform across the interval)
#   open-ended: NA   (undefined; handled separately)

nax <- c(0.3, 0.4, rep(0.5, length(x) - 3), NA)
  
  
  # -----------------------------------------------------------------------------
# 2.4  Probability of dying: nqx
# -----------------------------------------------------------------------------
# For closed intervals:
#   nqx = (n * nMx) / (1 + n * (1 - nax) * nMx)
# For the open-ended interval:
#   nqx = 1  (everyone who enters it eventually dies there — closure condition)

nqx <- numeric(length(x))   # initialise with zeros
  nqx[sEL]    <- n[sEL] * nMx[sEL] / (1 + n[sEL] * (1 - nax[sEL]) * nMx[sEL])
  nqx[!sEL]   <- 1

  round(nqx, 5)


# -----------------------------------------------------------------------------
# 2.5  Probability of surviving: npx
# -----------------------------------------------------------------------------
# npx + nqx = 1

npx <- 1 - nqx
  
  round(npx, 5)


# -----------------------------------------------------------------------------
# 2.6  Number of survivors: lx
# -----------------------------------------------------------------------------
# Start with a radix (synthetic birth cohort) of 100,000.
# Each subsequent value is the previous lx multiplied by npx.
# Hint: use cumprod() on a vector that starts with 1 followed by npx
#       for all closed intervals; multiply the result by the radix.

radix <- 100000

lx <- cumprod(c(1, npx[sEL]))*radix
  
  round(lx, 1)


# -----------------------------------------------------------------------------
# 2.7  Life table deaths: ndx
# -----------------------------------------------------------------------------
# ndx = lx - l(x+n)  (decrease in cohort size over the interval)
# Hint: use -diff(lx) for the closed intervals.
# In the open interval, all remaining survivors eventually die: ndx = lx[last].

ndx <- lx * nqx
  round(ndx, 1)


# -----------------------------------------------------------------------------
# 2.8  Person-years lived in each interval: nLx
# -----------------------------------------------------------------------------
# For closed intervals:
#   nLx = n * (lx - ndx) + n * nax * ndx
#   (survivors live the full interval; those who die contribute n*nax years on average)
#
# For the open-ended interval (constant-hazard assumption):
#   nLx = ndx / nMx  (equivalently: lx / nMx)

nLx <- numeric(length(x))   # initialise with zeros
nLx[sEL]  <- n[sEL] * (lx[sEL] - ndx[sEL]) + n[sEL] * nax[sEL] * ndx[sEL]
  nLx[!sEL] <- ndx[!sEL] / nMx[!sEL]
  
  round(nLx, 1)


# -----------------------------------------------------------------------------
# 2.9  Person-years above age x: Tx
# -----------------------------------------------------------------------------
# Tx = sum of nLx from age x onwards (right-to-left cumulative sum).
# Hint: reverse nLx, take cumsum(), then reverse again.

  Tx <- rev(cumsum(rev(nLx)))
  round(Tx, 1)


# -----------------------------------------------------------------------------
# 2.10  Life expectancy at age x: ex
# -----------------------------------------------------------------------------
# ex = Tx / lx

ex <- Tx / lx
  
  round(ex, 2)


# -----------------------------------------------------------------------------
# 3.  Assemble the complete life table
# -----------------------------------------------------------------------------
LT <- data.frame(x, n, nMx, nax, nqx, npx, lx, ndx, nLx, Tx, ex)

# Round for display
LT_display <- LT
LT_display[, c("nMx","nax","nqx","npx")] <- round(LT[, c("nMx","nax","nqx","npx")], 4)
LT_display[, c("lx","ndx","nLx","Tx")]   <- round(LT[, c("lx","ndx","nLx","Tx")], 0)
LT_display[, "ex"]                        <- round(LT[, "ex"], 2)
LT_display


# -----------------------------------------------------------------------------
# 4.  Reflective questions  (answer in comments or use sprintf() to print)
# -----------------------------------------------------------------------------

# Q1. What is the life expectancy at birth? Interpret the value.

# Q2. Is e0 the same as the median age at death? Why / why not?

# Q3. What is the life expectancy at age 40?

# Q4. What is the probability of dying in infancy (before age 1)?
#     How does this relate to the infant mortality rate (IMR)?

# Q5. How many people (out of the radix) survive to exact age 50?

# Q6. How many life-table deaths occur between exact ages 10 and 20?
#     (Try both approaches: summing ndx, and differencing lx.)

# Q7. What is the probability of surviving from exact age 60 to exact age 75?

# Q8. How many years is a newborn expected to live between exact ages 1 and 5?

# Q9. What is the mean age at death for children who die between ages 1 and 5?

# Q10. Why is e1 > e0 in this population?


# -----------------------------------------------------------------------------
# 5.  Plot four life-table functions
# -----------------------------------------------------------------------------
# Plot nqx, ndx, lx, and ex against age in a 2×2 panel.
# Note: interval quantities (nqx, ndx) are plotted at the midpoint (x + n/2);
#       exact-age quantities (lx, ex) are plotted at x.
# For nqx use a log scale on the y-axis.

# We first define mid (age interval midpoint) for plotting nqx & ndx
mid         <- x + n / 2
mid[!sEL]   <- x[!sEL] + ex[!sEL] # mid is starting age plus ex for the open interval

# Defining the tickmarks for the x-axis labels  
age_ticks <- seq(0, 75, by = 5)   

#global option to avoid that R switches to scientific notation
options(scipen = 2)      

#We envisage 4 plots and define the layout of the plot window first with par(). mfrow() defines the rows/columns; other functions control the inner/outer margins
par(mfrow = c(2, 2), mar = c(4, 4.5, 3, 1), oma = c(0, 0, 2, 0))

# 1. nqx — interval quantity → plot at midpoints
plot(mid, nqx,
     type = "b", pch = 16, col = "firebrick", 
     ylim = c(0.001, 1),
     xlab = "Age group", ylab = expression({}[n]*q[x]),
     main = "Probability of dying, nqx (log scale)",
     log  = "y",
     xaxt = "n")
axis(1, at = age_ticks, labels = age_ticks)

# 2. ndx — interval quantity → plot at midpoints
plot(mid, ndx,
     type = "b", pch = 16, col = "steelblue",
     xlab = "Age group", ylab = expression({}[n]*d[x]),
     main = "Life table deaths, ndx")
axis(1, at = age_ticks, labels = age_ticks)

# 3. lx — exact-age quantity → plot at x
plot(x, lx,
     type = "b", pch = 16, col = "darkgreen",
     xlab = "Age (exact)", ylab = expression(l[x]),
     main = "Survivors, lx")
axis(1, at = age_ticks, labels = age_ticks)

# 4. ex — exact-age quantity → plot at x
plot(x, ex,
     type = "b", pch = 16, col = "darkorchid",
     xlab = "Age (exact)", ylab = expression(e[x]),
     main = "Remaining life expectancy, ex")
axis(1, at = age_ticks, labels = age_ticks)
mtext("Life-table functions — West Africa, 1975  (radix = 100,000)",
      outer = TRUE, cex = 1.1, font = 2)