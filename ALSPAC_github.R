install.packages("tydiverse")
library(tidyverse)
install.packages("dplyr")
library(dplyr)


#--------------LOAD DATASET
Pheno <- read.csv("alspacdata.csv")

#------------------------
#A) prepare dataset
#------------------------

#calculating gestational age at blood sampling (to measure gdf15)from weeks to days 
pheno$gdf15_gest_days <- pheno$Sample_Gestation*7


#-------------------------------
# B)prepare estimated blood value based on LBB method)#
#-------------------------------
# 1) calculating LBB blood volume (mls)
# Function to calculate total blood volume
calculate_blood_volume <- function(weight, height) {
  # Convert height from cm to meters
  height_m <- height / 100
  
  # Calculate BMI
  BMI <- weight / (height_m^2)
  
  # Calculate indexed EBV
  EBV <- 70 / sqrt(BMI / 22) # mls/kg
  
  # Calculate blood volume
  total_blood_volume <- EBV * weight #in mls
  
  return(total_blood_volume)
}
# the dataset contains 'height (cm) as (dw021)' and 'weight (kg) (dw002) '

# Apply the function to each row in the dataset
pheno$lbb <- mapply(calculate_blood_volume, 
                                   pheno$dw002, 
                                   pheno$dw021)


# 2)transform blood volumes from mls to L 
pheno$lbb <- pheno$total_blood_volume/1000


#-------------------------------------------
# C) generate gestational age adjusted z score of the outcome variable
#------------------------------------------

# Fit a linear model to adjust# 
ga_model0 <- lm(GD15_ante ~ gdf15_gest_days, data = pheno, na.action = na.exclude)

# Extract residuals (GA-adjusted values)
pheno$GD15_ante_adj <- residuals(ga_model0)

# Compute GA-adjusted Z-scores
pheno$gdf15_z <- scale(pheno$GD15_ante_adj)

summary(pheno$gdf15_z)
#############

#-----
#save asubset for analysis
#-----
pheno_small <- pheno_filt[, c("age","gdf15_gest_days","height", "weight", "bmi", "lbb", "GD15_ante", "gdf15_z", "ethnicty", "sex")]
print(pheno_small)
write.csv(pheno_small, "alspac variable_for IPD-MA.csv", row.names = FALSE)

#----upload the dataset used for analysis-----

alspac <- read.csv("alspac variable_for IPD-MA.csv")


#--------------------
#descriptive analysis
#--------------------

# To make Frequency table---replicate for all categorical variables
library(janitor)

tabyl(alspac$sex) %>%
  adorn_totals("row") %>%
  adorn_percentages("col") %>%
  adorn_pct_formatting(digits = 0) %>%
  adorn_ns()

#or
# Frequency table
tbl <- table(alspac$sex)
pct <- prop.table(tbl) * 100

# Combine
result <- data.frame(
  Sex = names(tbl),
  Count = as.vector(tbl),
  Percentage = round(pct, 1),
  Formatted = paste0(as.vector(tbl), " (", round(pct, 1), "%)")
)

print(result)


#describe quantitative variables 

install.packages("psych")
library(psych)

skimmed <- subset(alspac[, c("age", "height", "weight", "bmi",  "lbb", "gdf15_z" )])
describe (skimmed)
write.csv(skimmed, "descriptives.csv", row.names = FALSE)

###########################################################################

#-----------------
#fitting linear models--change exposures accordingly 
#---------------
lmbmi0 <- lm(gdf15_z ~ scale (bmi) data = alspac)
summary (lmbmi0)
AIC(lmbmi0)

summary_lmbmi0 <- summary(lmbmi0)
coef_table <- summary_lmbmi0$coefficients
ci_all <- confint(lmbmi0)

# Align rows by matching row names
ci_all <- ci_all[rownames(coef_table), ]

# Combine and rename
results_lm <- cbind(coef_table, ci_all)
colnames(results_lm) <- c("beta", "SE", "t_value", "p", "LCI", "UCI")
results_lm <- round(results_lm, 5)
print(results_lm)
###########################################



