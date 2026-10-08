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

# Checking your data is good practice :-) 
# Inspecting the structure of the data: column names, types, number of rows and a few values
str(dat)

# Displaying the entire data frome
dat

# counting the number of rows (i.e., age groups)
nrow(dat)

# ============================================================
# 2. Age-specific mortality rates (nMx)
# ============================================================

# ============================================================
# 3. Plotting the age-specific mortality rates (nMx)
# ============================================================

# ============================================================
# 3.1 Plotting rates: (a) Arithmetic y-axis
# ============================================================
# ============================================================
# 3.2 (b) Plotting rates: Logarithmic y-axis
# ============================================================

# ============================================================
# 4. Crude Death Rates
# ============================================================


# ============================================================
# 5. Direct age standardisation
# ============================================================

# ============================================================
# 6. Indirect standardisation: the Standardised or Comparative Mortality Ratio
# ============================================================
