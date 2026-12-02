########################################################################
### Practical 10 -  Sullivan's method + life table revision exercise ###
### v.21Nov2025                                                      ###
########################################################################

### Exercise 1. Sullivan's method ###

# In this exercise, we will compute the 'literate life expectancy' for men in rural areas of Egypt in 1986 (data from W.Lutz et al 2004). We accomplish this by applying Sullivan's method for 
# computing the 'healthy life expectancy'. In this application we will be discounting the years lived in an illiterate state, in analogy with discounting the years lived in poor health. 

# We first clear the workspace and read 4 vectors into a dataframe called 'data'. This dataset contains 4 variables: age, the life table survivor function (lx), 
# the person-years lived in the life table (nLx), and the proportions literate in each age group (nPLx). 

# Clearing the workspace and reading the data
rm(list = ls())
data <- data.frame(
  Age = c("0", "1", "5", "10", "15", "20", "25", "30", "35", "40", "45", "50", "55", "60", "65", "70", "75+"),
  lx   = c(100000, 90105, 87232, 86494, 86062, 85548, 84824, 83938, 82812, 81498, 80084, 77368, 72824, 64580, 56925, 42681, 30247),
  nLx   = c(93340, 353413, 434130, 431434, 429077, 426000, 421991, 416986, 410905, 404094, 393900, 375934, 344335, 304529, 250441, 183565, 186136),
  nPLx  = c(0.000, 0.000, 0.422, 0.844, 0.677, 0.783, 0.481, 0.481, 0.382, 0.382, 0.300, 0.300, 0.247, 0.247, 0.200, 0.200, 0.100)
)

# Print the data to reassure ourselves that everything looks ok
print(data)


### 1.a Compute the overall life expectancy as well as the literate life expectancy using Sullivan's method.  
data$Tx <- rev(cumsum(rev(data$nLx)))
data$ex <- data$Tx / data$lx

data$nLLx <- data$nPLx * data$nLx
data$LTx <- rev(cumsum(rev(data$nLLx)))
data$Lex <- data$LTx / data$lx
print(data)

### 1.b Interpret the Literate Life Expectancy (at birth) \newline
### A male newborn in Egypt could expect to live 23.8 years as a literate person.

### 1.c What would be the (overall) life expectancy if all boys who died before age 10, would have died at exactly age 10? \newline

(data$Tx[data$Age == "10"] + data$lx[data$Age == "0"] * 10 )/data$lx[data$Age == "0"]

## the total number of person years lived after age 10 + 
#### 2. LT revision exercise ####

#In this exercise, we will be using an extract from an English life table (males) for the 1980s. We first clear the workspace, read and print the data:

rm(list = ls())
data <- data.frame(
  age = c(0, 1, 5, 10, 20, 30, 40),
  lx  = c(100000, 98729, 98522, 98385, 97849, 97027, 95907),
  Tx  = c(7104298, 7005379, 6610963, 6118716, 5136675, 4162347, 3197022)
)
print(data)


### 2.1 Calculate  the person-years that a newborn can expect to live in the age interval 20‐30 
(data$Tx[data$age == "20"] - data$Tx[data$age == "30"]) / data$lx[data$age == "0"]
## need to divide by the radix to get it only for the interval
## I expect that a newborn will live 9.7 uears between ages 20 and 30

### 2.2 Calculate and interpret 10m10
(data$lx[data$age == "10"] - data$lx[data$age == "20"])/ (data$Tx[data$age == "10"] - data$Tx[data$age == "20"])

### 2.3 What is the average age at death for those who die between ages 1 and 5 
1 + ((data$Tx[data$age == "1"] - data$Tx[data$age == "5"]) - (data$lx[data$age == "5"] * 4)) / (data$lx[data$age == "1"] - data$lx[data$age == "5"])

### 2.4 Calculate the stationary population CDR 
data$lx[data$age == "0"] / data$Tx[data$age == "0"] * 1000
