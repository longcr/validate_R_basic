# validate R
# computational accuracy
# using NIST


# LOAD PACKAGES ###############################################################

library(here)
library(readxl)
library(dplyr)
library(janitor)
library(broom)




# Get R version ###############################################################

citation()

R.Version()




# LOAD DATA ###################################################################

# set path to data file
fpath <- here("NIST data", "StRD.xlsx")


# read data for descriptive statistics
d_desc <- read_excel(path = fpath, sheet = 'PiDigits') %>% clean_names()


# read data for anova
d_aov <- read_excel(path = fpath, sheet = 'SiRstv') %>% clean_names()


# read data for simple linear regression
d_linreg <- read_excel(path = fpath, sheet = 'Norris') %>% clean_names()





# VALIDATE DESCRIPTIVE STATISTICS #############################################

desc_out <- d_desc %>% 
  mutate(lag1 = lag(y, 1)) %>% 
  summarise(mean = mean(y), 
            stdev = sd(y),
            lag1ac = cor(y, lag1, use = 'complete.obs')) 

(desc_out)




# VALIDATE ONE-WAY ANOVA ######################################################
# instcat was created to ensure that the original coding of instrument
# which was digits 1 to 5 was seen as categorical, which is required for anova

fit_aov <- aov(resistance ~ instcat, data = d_aov)

anova(fit_aov)

(fit_aov)




# VALIDATE SIMPLE LINEAR REGRESSION ###########################################

fit_linreg <- lm(y ~ x, data = d_linreg)

summary(fit_linreg)






# END CODE ####################################################################