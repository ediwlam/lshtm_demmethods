#Demographic Methods - Practical 8 (Kitagawa decomposition), by Julia Calazans

rm(list = ls())                            #Clearing all generated data if any

# Reading the data
# Age groups

x = list(0, 1, 5, 10, 15, 20, 25, 30, 35, 40, 45, 50, 
        55, 60, 65, 70, 75, 80, 85)

# Sweden (Country 1)
# Population 
nNx.1 = c(59727, 229775, 245172, 240110, 264957, 
          287176, 311111, 280991, 286899, 308238, 
          320172, 242230, 210785, 216058, 224479, 
          222578, 184102, 140667, 110242)
    
# Deaths counts
nDx.1 = c(279, 42, 31, 33, 61, 87, 98, 140, 197, 
          362, 643, 738, 972, 1640, 2752, 4509, 
          6745, 9587, 17340)      

# Kazakhstan (Country 2)
# Population 
nNx.2 = c(174078, 754758, 879129, 808510, 720161,
          622988, 733057, 732312, 612825, 487996,
          284799, 503608, 301879, 374317, 256247, 
          154623, 149917, 88716, 58940)
    
# Deaths counts
nDx.2 = c(3720, 1220, 396, 298, 561, 673, 752, 
          965, 1113, 1405, 1226, 2878, 3266, 5212, 
          6866, 6182, 8199, 9013, 10627)

# Question 1: Age-specific mortality rates and age composition

# a. Compute the age-specific mortality rates for each country
# Age-specific mortality rates for Sweden (Country 1)
# 
#  Sanity check: both vectors must have the same length
length(nDx.1) == length(nNx.1)

nMx.1 = nDx.1 / nNx.1

# Age-specific mortality rates for Kazakhstan (Country 2)
# 
# Sanity check: both vectors must have the same length
length(nDx.2) == length(nNx.2)

nMx.2 = nDx.2 / nNx.2

# b. Plot the age-specific mortality rates for both countries together. What are 
# the main differences in mortality rates between the two countries?
plot(x, log(nMx.1),
     type = "l",
     col = "blue",
     lwd = 2,
     xlab = "Age groups",
     ylab = "ln(nMx)",
     ylim = range(log(c(nMx.1, nMx.2))))

lines(x, log(nMx.2), col = "red", lty = 2, lwd = 2)

legend("topleft",
       legend = c("Sweden", "Kazakhstan"),
       col    = c("blue", "red"),
       lty    = c(1, 2),
       lwd    = 2,
       bty    = "n",
       horiz  = FALSE,
       y.intersp = 0.1) 

#c. Compute the age distribution for both countries
# Age composition for Sweden (Country 1) 
nCx.1 = nNx.1/sum(nNx.1)

# Age composition for Kazakhstan (Country 2) 
nCx.2 = nNx.2/sum(nNx.2)

# Question 2: Crude death rates (CDR)
# a.	Compute the crude death rates (CDR) for both countries
# Hint: Crude Death Rates can be calculated either by dividing the total number 
# of deaths by the total population, or by taking the sum of age-specific 
# mortality rates weighted by the corresponding age structure.

# Get the crude death rate for Sweden (Country 1)
cdr.1 = sum(nMx.1 * nCx.1) # Sum of ASMR weighed by age structure
cdr.01 = sum(nDx.1) / sum(nNx.1) # Sum of total deaths / sum of population

# Crude death expressed by 1000
cdrper1000.1 = cdr.1 * 1000

# Get the crude death rate Kazakhstan (Country 2) 
cdr.2 = sum(nMx.2 * nCx.2) # Sum of ASMR weighed by age structure
cdr.02 = sum(nDx.2) / sum(nNx.2) # Sum of total deaths / sum of population

# Crude death expressed by 1000
cdrper1000.2 = cdr.2 * 1000

#b.	Compute the difference in CDR between the two countries
cdr_diff = cdrper1000.1 - cdrper1000.2

# Question 3: Kitagawa decomposition
# In the Kitagawa decomposition, the difference in CDR between the two countries
# can be partitioned into the composition effect and the rate effect.
# a. Compute the composition effect 
# CE represents the difference in the age structures of the two populations,
# weighted by the average of their age-specific mortality rates.
ce = sum((nCx.1 - nCx.2) * ((nMx.1 + nMx.2) / 2))
ce1000 = ce * 1000

# b. Compute the rate effect
# RE represents the difference in the age-specific mortality rates of the two
# populations, weighted by the average of their age compositions.
re = sum((nMx.1 - nMx.2) * ((nCx.1 + nCx.2) / 2))
re1000 = re * 1000

# c. Compare the decomposition results with the original difference
(cdr_diff)
(ce1000)
(re1000)

# d. Interpret each effect in relation to the total difference in CDR between
# the two countries
# Higher mortality rates in Sweden versus Kazakhstan can be explained by the age
# compositon, due to the higher proportion of older people in Sweden.


