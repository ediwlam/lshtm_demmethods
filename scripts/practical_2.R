# ============================================================
# Demographic Methods @LSHTM
# Practical 2: Mortality & Standardisation 
# ============================================================


# In this practical, we consider and compare mortality in two populations (Kazachstan and Sweden) with
# different age structures. These example data come from the Preston et al. (2001, p.27) textbook and pertain
# to 1992.

# Data entry (population counts and deaths by age and country) is included in the script. Data are entered in
# ‘wide’ form, meaning that we are presented with a matrix with one row per age group. The columns contain
# the population counts and deaths in each country.

# In this practical, we will:
# 1. Read the data
# 2. Compute age-specific mortality rates (nMx) for both countries.
# 3. Plot the nMx on (a) an arithmetic and (b) a log scale.
# 4. Compute the Crude Death Rates (CDR).
# 5. Compute directly age-standardised death rates (CDR*) using the average of the two age distributions
# as the standard.
# 6. Apply indirect standardisation via the computation of the standardised or comparative mortality
# ratio (SMR/CMR) 


rm(list=ls())


# ============================================================
# 1. Read the data (wide form)
# ============================================================

dat <- read.csv(text = "
x,n,P_Sw,D_Sw,P_Kz,D_Kz
0,1,59727,279,174078,3720
1,4,229775,42,754758,1220
5,5,245172,31,879129,396
10,5,240110,33,808510,298
15,5,264957,61,720161,561
20,5,287176,87,622988,673
25,5,311111,98,733057,752
30,5,280991,140,732312,965
35,5,286899,197,612825,1113
40,5,308238,362,487996,1405
45,5,320172,643,284799,1226
50,5,242230,738,503608,2878
55,5,210785,972,301879,3266
60,5,216058,1640,374317,5212
65,5,224479,2752,256247,6866
70,5,222578,4509,154623,6182
75,5,184102,6745,149917,8199
80,5,140667,9587,88716,9013
85,,110242,17340,58940,10627
", stringsAsFactors = FALSE)

## Checking your data is good practice :-) 
## Inspecting the structure of the data: column names, types, number of rows and 
# a few values
str(dat)

## Displaying the entire data frame
dat

# counting the number of rows (i.e., age groups)
nrow(dat)

# ============================================================
# 2. Age-specific mortality rates (nMx)
# ============================================================
dat$M_Sw <- dat$D_Sw / dat$P_Sw * 1000
dat$M_Kz <- dat$D_Kz / dat$P_Kz * 1000


asmr_table <- data.frame(
  Age = dat$x,
  Sweden = round(dat$M_Sw, 3),
  Kazakhstan = round(dat$M_Kz, 3),
  Ratio_KZ_SE = round(dat$M_Kz / dat$M_Sw, 2)
)  # optional addition: mortality rate ratios for easier interpretation
  asmr_table
  
# ============================================================
# 3. Plotting the age-specific mortality rates (nMx)
# ============================================================
# Creating a variable for x-axis, which is age in the middle of x and n
# dat$n[19] <- 5 # adding arbitrary end for the empty cell
n_plot <- ifelse(is.na(dat$n), 5, dat$n)
dat$mid <- dat$x + n_plot / 2
dat[, c("x", "n", "mid")]

# ============================================================
# 3.1 Plotting rates: (a) Arithmetic y-axis
# ============================================================
ylim_all <- range(dat$M_Sw, dat$M_Kz)
plot(asmr_table$mid_age , dat$M_Kz, type = "b", pch = 16, col = "firebrick",
     ylim = ylim_all, xlab = "Age (interval midpoint)",
     ylab = "Death rate per 1,000", main = "Age-specific mortality rates 
     (arithmetic scale)")
lines(asmr_table$mid_age, dat$M_Sw, type = "b", pch = 17, col = "steelblue")
legend("topleft", legend = c("Kazakhstan", "Sweden"),
       col = c("firebrick", "steelblue"), pch = c(16, 17), lty = 1, bty = "n")

# ============================================================
# 3.2 (b) Plotting rates: Logarithmic y-axis
# ============================================================
## log = "y" puts the y-axis on a log scale. All rates are > 0, so this is safe.
plot(dat$mid, dat$M_Kz, type = "b", pch = 16, col = "firebrick",
     log = "y", ylim = ylim_all,
     xlab = "Age (interval midpoint)", ylab = "Death rate per 1,000 (log scale)",
     main = "Age-specific death rates (log scale)")
lines(dat$mid, dat$M_Sw, type = "b", pch = 17, col = "steelblue")
legend("topleft", legend = c("Kazakhstan", "Sweden"),
       col = c("firebrick", "steelblue"), pch = c(16, 17), lty = 1, bty = "n")

## the bulge in early adulthood is called the accident hump, more likely in 
# lower mortality contexts or areas with violence
## But this graph doesn't account for age structure

# ============================================================
# 4. Crude Death Rates
# ============================================================
cdr_Sw <- sum(dat$D_Sw) / sum(dat$P_Sw) * 1000
cdr_Kz <- sum(dat$D_Kz) / sum(dat$P_Kz) * 1000
round(c(Sweden = cdr_Sw, Kazakhstan = cdr_Kz), 2)

# ============================================================
# 5. Direct age standardisation
# ============================================================
## (i) relative age distributions: proportion of each country's population in 
## each age group
dat$C_Sw <- dat$P_Sw / sum(dat$P_Sw)
dat$C_Kz <- dat$P_Kz / sum(dat$P_Kz)
## (ii) the standard = simple average of the two proportions for each
dat$C_Avg <- (dat$C_Sw + dat$C_Kz) / 2

(cdr_Avg_Sw <- sum(dat$M_Sw*dat$C_Avg))
(cdr_Avg_Kz <- sum(dat$M_Kz*dat$C_Avg)) ## once we age-standardized, the 
# mortality rate became higher in Sweden than Kazakhstan, which is the opposite
# of what we saw in the crude death rates. This is because Sweden has a much 
# older population than Kazakhstan, and age-standardization accounts for that.


## Sanity check: each distribution must sum to 1
colSums(dat[, c("C_Sw", "C_Kz", "C_Avg")])

# ============================================================
# 6. Indirect standardisation: the Standardised or Comparative Mortality Ratio
# ============================================================
## Observed deaths in Kazakhstan: the only information on Kazakh deaths we are 
# "allowed" to use
O_Kz <- 64572
## Expected deaths in Kazakhstan = sum over age groups of (Swedish rate x Kazakh
# population)
dat$E_Kz <- dat$M_Sw / 1000 * dat$P_Kz
E_Kz <- sum(dat$E_Kz)
round(E_Kz, 1)
# Standardised mortality ratio
SMR_Kz <- O_Kz / E_Kz
round(SMR_Kz, 3)
round(100 * SMR_Kz, 1)
# The number of deaths in KZ are 76% higher than if they had the age-specific 
# mortality rates of Sweden. This is a measure of the excess mortality in KZ 
# compared to Sweden, after accounting for age structure differences.

