#Demographic Methods - Practical 5 (Fertility and Reproduction)

# Synopsis
# In this practical you learn how to combine data from the Human Mortality Database (HMD) and the Human Fertility Database (HFD) to calculate a number of fertility and reproduction indicators.

# The heading of the R Script
rm(list = ls())
library(HMDHFDplus)

# HMD_USER="meganlam2009@gmail.com"
# HMD_PASS='Hbellerin2!'

# Reading the data and preparation
username             = Sys.getenv("HMD_USER")                                   #Username and password are stored in the .Renviron file, which is not shared with the public.
password             = Sys.getenv("HMD_PASS")
country              = "USA"                                                    #Selects one country.
B                    = readHFDweb(country, "birthsRR", username, password)      #Extracts the number of births from the HFD database. Total is the default name of the variable. RR is the suffix for age-period data. 
B                    = B[, c("Year","Age","Total")]                             #Selects the relevant columns.          
colnames(B)          = c("Year", "x", "B")                                      #Allocates proper names. 
nLx                  = readHMDweb(country, "fltper_1x1", username, password)    #Extracts nLx from the HMD database. fltper indicates female life table, and 1x1 indicates single years for each age and period.
nLx                  = nLx[,c("Year", "Age", "Lx")]                             #Selects the relevant columns.
colnames(nLx)        = c("Year", "x", "nLx")                                    #Allocates proper names.
nNx                  = readHMDweb(country, "Exposures_1x1", username, password) #Extracts mid-year population data from the HMD database.
nNx                  = nNx[,c("Year", "Age", "Female", "Total")]                #Selects the relevant columns.           
colnames(nNx)        = c("Year", "x", "nWx", "nNx")                             #Allocates proper names.

HMD                  = merge(nNx, nLx, by = c("Year", "x"), all = TRUE)         #Merges HMD data into one single frame.
fertility            = merge(HMD, B, by = c("Year", "x"), all = TRUE)           #Merges the number of births and the HMD data.
sEL                  = is.na(fertility)                                         #Selects ages and years with NA number of births.
fertility[sEL]       = 0                                                        #Replaces NA values with 0, which is the default value for ages and years with no births.
rm(B, HMD, nNx, nLx, sEL, username, password)

year                 = 2001
radix                = 100000
x                    = fertility[fertility[, "Year"] == year, "x"]
nWx                  = fertility[fertility[, "Year"] == year, "nWx"]
nNx                  = fertility[fertility[, "Year"] == year, "nNx"]
nLx                  = fertility[fertility[, "Year"] == year, "nLx"]
B                    = fertility[fertility[, "Year"] == year, "B"]

n                    = c(diff(x,1),NA)
sEL                  = !is.na(n)                                                #Selects all age intervals except the last one, which is open-ended.
rEP                  = x >= 15 & x < 50                                         #Selects reproductive ages.

# Exercise 1: Fertility and reproduction question (Compulsory)
# Calculate the following values and comment on your results.
# a. Crude Birth Rate.

cbr = sum(B) / sum(nNx) * 1000

# b. Child-Woman Ratio.
# Hint: use the variable "rEP" to identify observations related to reproductive ages. 
 
cwr = sum(nNx[x < 5]) / sum(nWx[rEP])

# c. General Fertility Rate.

gfr = sum(B) / sum(nWx[rEP]) * 1000

# d. Age specific fertility rates $_nF_x$.

nFx = B / nWx

# e. Total Fertility Rate.

tfr = sum(nFx[rEP] * n[rEP])

# f. Gross Reproduction Rate.
# Hint: assume a Sex Ratio at Birth equal to 1.05 males per female. 
srb                 = 1.05

grr = tfr * (1 / (1 + srb))

# g. Net Reproduction Rate.

nrr = (1 / (1 + srb)) * sum(nLx[rEP] / radix * nFx[rEP])

# h. Calculate the Mean Age of the Fertility Schedule mu.
age = x + n / 2

muf =  sum(nFx[rEP] * n[rEP] * age[rEP]) / tfr

# i. Calculate the probability to survive to the Mean Age of the Fertility Schedule p(mu).

p = nrr / grr

# Exercise 2: Fertility and reproduction question (Compulsory)
# Plot the Fertility Schedule (i.e., nFx as a function of x).
# Hint: Rates are plotted at the midpoint of the age interval.

sEL2 = x >= 10 & x < 55

plot(x[sEL2], nFx[sEL2], type = "b", xlab = "Age", ylab = "Age-specific fertility rate (nFx)", main = "Fertility Schedule")

# Exercise 3: Fertility and reproduction question (Optional)
# Estimate the TFR and NRR for all available years, and address the following questions.
# In which year after World War II did fertility first fall below replacement level? Between 1933 and 1941, the Total Fertility Rate exceeded two children per woman, yet the net reproduction rate remained below replacement. What accounts for this discrepancy?
# Hint: Use a loop to consolidate the nLx and nFx matrices. Estimate all years simultaneously using a single line of code.
fertility            = data.frame(fertility)
fertility[,"nFx"]    = fertility[, "B"]/fertility[, "nWx"]
fertility            = fertility[, c("Year", "x", "nLx", "nFx")]
Year                 = min(fertility[, "Year"]):max(fertility[, "Year"])
nFx                  = matrix(NA, nrow = length(x), ncol = length(Year))
nLx                  = nFx

for (i in 1:length(Year)) {
  temp     = fertility[fertility[, "Year"] == Year[i],]
  nFx[, i] = temp[, "nFx"]
  nLx[, i] = temp[, "nLx"]
}

TFR                  = colSums(n[rEP]*nFx[rEP, ]) 
NRR                  = 1/(1 + SRB)*colSums(nLx[rEP, ]*nFx[rEP, ])/radix 
data.frame(Year,TFR,NRR)
