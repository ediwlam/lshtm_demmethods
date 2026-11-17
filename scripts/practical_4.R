# =============================================================================
# 2057 Demographic Methods - Practical 4 (Life Tables II)
# STUDENT TEMPLATE
# =============================================================================
# This practical consists of two parts:
#
#  * Part 1 is an application of stationary population theory. You are asked
#    to solve questions 1.a, 1.b and 1.c yourself.
#
#  * Part 2 is a fully worked demonstration in which we download lx values
#    for Japan from the Human Mortality Database (HMD), reconstruct an
#    unabridged and an abridged life table, and examine trends in the sex
#    difference in life expectancy at birth.
#
# This script uses base R only.
# =============================================================================


# -----------------------------------------------------------------------------
# PART 1: stationary population theory application
# -----------------------------------------------------------------------------

# --- 1.1 Entering the data ---------------------------------------------------

rm(list = ls())

x  = c(0, 10, 30, 40, 65)
lx = c(1000, 560, 450, 390, 180)
ex = c(NA, 41.7, 29.2, 23.5, 9.0)

LT = data.frame(x, lx, ex)
print(LT)

# In addition to the data above, we are told that the population is stationary
# and that 13.9% of the population is between 30 and 40 years old.
#
# Answer the following questions:
#
#   a. What is the value of e_0 ?
#   b. What is the death rate in the age interval [30, 40), i.e. 10_m_30 ?
#   c. What is the CBR in this population ?


# --- 1.a Compute the life expectancy at birth, e0 ----------------------------
#
# Hint: in a stationary population the age structure is given by:
#   nC_x = nL_x / T_0
# Rearranging: T_0 = nL_x / nC_x
#
# Start by computing Tx = ex * lx, then derive nLx as the first difference
# of Tx. Use the known value of nL_30 and nC_30 = 0.139 to solve for T_0.

# Write your code here


# --- 1.b Death rate in the interval [30, 40): 10_m_30 ------------------------
#
# Hint: nM_x = ndx / nLx, where ndx is the first difference of lx.

# Write your code here


# --- 1.c Crude Birth Rate (CBR) ----------------------------------------------
#
# Hint: in a stationary population CBR = CDR = 1 / e_0  (per 1 person);
# multiply by 1,000 to express per 1,000 population.

# Write your code here




# =============================================================================
# PART 2: extracting data from the HMD — life expectancy in Japan
# =============================================================================

# --- 2.1 Installing HMDHFDplus and loading lx by sex (latest year) ----------
#
# To access the HMD you need a free account at https://www.mortality.org
# Store your credentials in ~/.Renviron (restart R after saving):
#   HMD_USER="meganlam2009@gmail.com"
#   HMD_PASS='Hbellerin2!'

# Install HMDHFDplus if not already present, then load it
if (!requireNamespace("HMDHFDplus", quietly = TRUE)) {
  install.packages("HMDHFDplus")
}
library(HMDHFDplus)

# Read credentials from .Renviron (never hard-code passwords in a script)
hmd_user <- Sys.getenv("HMD_USER")
hmd_pass <- Sys.getenv("HMD_PASS")

# Download the 1x1 (single-year age, single-year period) life tables for Japan
lt_f <- readHMDweb(CNTRY = "JPN", item = "fltper_1x1",
                   username = hmd_user, password = hmd_pass)
lt_m <- readHMDweb(CNTRY = "JPN", item = "mltper_1x1",
                   username = hmd_user, password = hmd_pass)

# Keep the most recent year available in both series
latest <- min(max(lt_f$Year), max(lt_m$Year))
lt_f   <- lt_f[lt_f$Year == latest, ]
lt_m   <- lt_m[lt_m$Year == latest, ]

# Verify that the age vectors are identical before combining
stopifnot(identical(lt_f$Age, lt_m$Age))

# Single-year ages and lx columns
x    <- lt_f$Age
lx_f <- lt_f$lx
lx_m <- lt_m$lx

# Death rate in the open age interval (110+) — needed to close the life table
m_open_m <- lt_m$mx[lt_m$Age == 110]
m_open_f <- lt_f$mx[lt_f$Age == 110]

# cbind() places the two lx vectors as columns of a matrix (one column per sex)
# This allows us to run all life table calculations once for both sexes
lx     <- cbind(male = lx_m, female = lx_f)
m_open <- cbind(male = m_open_m, female = m_open_f)

cat("Year used:", latest, "\n")
print(data.frame(x, lx_m, lx_f))
m_open


# --- 2.2 Constructing the life tables for Japan, by sex ----------------------
#
# We start from lx rather than mx, which slightly changes the procedure.
# Convention for the open interval: L(110+) = l_110 / M(110+)

# Interval lengths: 1 year for every closed interval, NA for the open one (110+)
n   <- c(diff(x, 1), NA)
sEL <- !is.na(n)              # TRUE = closed interval; FALSE = open interval

# nax assumptions for a low-mortality population:
# 0.1 at age 0, 0.3 at age 1, 0.5 for all other closed intervals
nax <- c(0.1, 0.3, rep(0.5, length(x) - 3), NA)

# Deaths: first difference of lx; all survivors die in the open interval
ndx <- rbind(-diff(lx, 1), lx[!sEL, ])

# Probability of dying
nqx <- ndx / lx

# Person-years lived in closed intervals: standard formula
nLx <- n * (lx - ndx) + n * nax * ndx

# Open interval: L(110+) = l_110 / M(110+)
nLx[!sEL, ] <- lx[!sEL, ] / m_open

# Life table death rates
nmx <- ndx / nLx

# Cumulative person-years lived above age x: apply() runs the cumulative sum
# column by column (dimension = 2) so men and women are handled separately
Tx <- apply(nLx, 2, function(v) rev(cumsum(rev(v))))

# Life expectancy
ex <- Tx / lx


# --- 2.3 Plotting the life table functions ------------------------------------

# Midpoints for interval quantities (nmx, ndx); open interval uses ex as width
mid <- matrix(x + n / 2, nrow = length(x), ncol = 2,
              dimnames = list(NULL, colnames(lx)))
mid[!sEL, ] <- x[!sEL] + ex[!sEL, ]

age_ticks <- seq(0, 110, by = 10)
xlim_all  <- c(0, 112)

cols <- c(male = "steelblue", female = "firebrick")
ltys <- c(male = 1, female = 1)

# Summary statistics for legend labels
e0_val       <- ex[x == 0, ]

median_death <- apply(lx, 2, function(lx_col) {
  half <- lx_col[1] / 2
  i    <- max(which(lx_col >= half))
  x[i] + (half - lx_col[i]) / (lx_col[i + 1] - lx_col[i]) * 1
})

modal_death <- apply(ndx, 2, function(d) x[which.max(d)])

options(scipen = 2)
par(mfrow = c(2, 2), mar = c(4, 4.5, 3, 1), oma = c(0, 0, 2, 0))

# 1. nmx on a log scale
matplot(mid, nmx,
        type = "l", lty = ltys, lwd = 2, col = cols,
        ylim = range(nmx[nmx > 0]), xlim = xlim_all,
        xlab = "Age group", ylab = expression({}[n]*m[x]),
        main = "Death rate, nmx (log scale)",
        log = "y", xaxt = "n")
axis(1, at = age_ticks, labels = age_ticks)
legend("topleft", bty = "n", lty = ltys, lwd = 2, col = cols,
       legend = c("Men", "Women"))

# 2. ndx with modal age at death in the legend
matplot(mid, ndx,
        type = "l", lty = ltys, lwd = 2, col = cols,
        xlim = xlim_all,
        xlab = "Age group", ylab = expression({}[n]*d[x]),
        main = "Life table deaths, ndx", xaxt = "n")
axis(1, at = age_ticks, labels = age_ticks)
legend("topleft", bty = "n", lty = ltys, lwd = 2, col = cols,
       legend = c(paste0("Men   (mode = ",   modal_death["male"],   ")"),
                  paste0("Women (mode = ",   modal_death["female"], ")")))

# 3. lx with median age at death in the legend
matplot(x, lx,
        type = "l", lty = ltys, lwd = 2, col = cols,
        xlim = xlim_all,
        xlab = "Age (exact)", ylab = expression(l[x]),
        main = "Survivors, lx", xaxt = "n")
axis(1, at = age_ticks, labels = age_ticks)
legend("bottomleft", bty = "n", lty = ltys, lwd = 2, col = cols,
       legend = c(paste0("Men   (median = ", round(median_death["male"],   1), ")"),
                  paste0("Women (median = ", round(median_death["female"], 1), ")")))

# 4. ex with e0 in the legend
matplot(x, ex,
        type = "l", lty = ltys, lwd = 2, col = cols,
        xlim = xlim_all,
        xlab = "Age (exact)", ylab = expression(e[x]),
        main = "Remaining life expectancy, ex", xaxt = "n")
axis(1, at = age_ticks, labels = age_ticks)
legend("topright", bty = "n", lty = ltys, lwd = 2, col = cols,
       legend = c(paste0("Men   (e0 = ", round(e0_val["male"],   1), ")"),
                  paste0("Women (e0 = ", round(e0_val["female"], 1), ")")))

mtext(paste0("Life-table functions: Japan, ", latest, "  (radix = 100,000)"),
      outer = TRUE, cex = 1.1, font = 2)


# --- 2.4 Evaluating precision loss in an abridged life table (open age 85+) --

# Abridged age vector: 0, 1, 5, 10, ..., 85
x_ab <- c(0, 1, seq(5, 85, by = 5))
keep <- x %in% x_ab        # logical vector: TRUE where unabridged x matches x_ab

# Extract lx at abridged ages only
lx_ab <- lx[keep, ]

# Death rates in the open interval (85+), derived from HMD population data
M_open_ab_m <- 0.1482
M_open_ab_f <- 0.1112
M_open_ab   <- cbind(male = M_open_ab_m, female = M_open_ab_f)

# Interval lengths, nax, and open-interval indicator for the abridged table
n_ab   <- c(diff(x_ab, 1), NA)
sEL_ab <- !is.na(n_ab)
nax_ab <- c(0.1, 0.4, rep(0.5, length(x_ab) - 3), NA)

# Rebuild the abridged life table (same formulae as the unabridged one)
ndx_ab <- rbind(-diff(lx_ab, 1), lx_ab[!sEL_ab, ])
nqx_ab <- ndx_ab / lx_ab
nLx_ab <- n_ab * (lx_ab - ndx_ab) + n_ab * nax_ab * ndx_ab
nLx_ab[!sEL_ab, ] <- lx_ab[!sEL_ab, ] / M_open_ab
nmx_ab <- ndx_ab / nLx_ab
Tx_ab  <- apply(apply(apply(nLx_ab, 2, rev), 2, cumsum), 2, rev)
ex_ab  <- Tx_ab / lx_ab

# Compare e0: unabridged vs abridged
ex[x == 0, ]        # unabridged
ex_ab[x_ab == 0, ]  # abridged


# --- 2.5 Sex differences in life expectancy trends in Japan ------------------

rm(list = ls())

hmd_user <- Sys.getenv("HMD_USER")
hmd_pass <- Sys.getenv("HMD_PASS")

# Download e0 directly from the HMD (item "E0per") — much faster than
# downloading the full life tables and extracting e0 manually
e0_hmd <- readHMDweb(CNTRY = "JPN", item = "E0per",
                     username = hmd_user, password = hmd_pass)

# E0per returns: Year, Male, Female (and Total)
years <- e0_hmd$Year
e0    <- cbind(male   = e0_hmd$Male,
               female = e0_hmd$Female)
rownames(e0) <- years

# Sex gap in life expectancy (women minus men)
gap <- e0[, "female"] - e0[, "male"]

# Mean annual change in e0 by sex over the full period
n_years           <- max(years) - min(years)
mean_annual_change <- (e0[nrow(e0), ] - e0[1, ]) / n_years
print(round(mean_annual_change, 3))

# Plots
year_range <- paste0(min(years), "\u2013", max(years))
year_ticks <- seq(1950, max(years), by = 10)

par(mfrow = c(1, 2), mar = c(4, 4.5, 3, 1))

matplot(years, e0, type = "l", lty = 1, lwd = 2,
        col = c("steelblue", "firebrick"),
        xlab = "Year", ylab = expression(e[0]),
        main = paste0("Life expectancy at birth, Japan\n", year_range),
        xaxt = "n")
axis(1, at = year_ticks, labels = year_ticks)
legend("bottomright", legend = c("Men", "Women"),
       col = c("steelblue", "firebrick"), lty = 1, lwd = 2, bty = "n")

plot(years, gap, type = "l", lwd = 2, col = "darkgreen",
     xlab = "Year", ylab = "Years (women minus men)",
     main = paste0("Sex gap in life expectancy at birth\n", year_range),
     xaxt = "n")
axis(1, at = year_ticks, labels = year_ticks)
abline(h = 0, lty = 2, col = "grey40")