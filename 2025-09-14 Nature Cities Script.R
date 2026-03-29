# Load required packages

library(dplyr)
library(data.table)
library(R.utils)
library(pryr)
library(ggplot2)
library(car)
library(directlabels)
library(fixest)
library(didimputation)
library(plm)
library(did)
library(stringr)
library(rio)
library(bacondecomp)
library(MatchIt)
library(tidyverse)
library(fastDummies)
library(lmtest)
library(sandwich)
library(staggered)
library(plm)

### Set working directory if necessary ###

### Read in single .csv ###

data_raw_inflation_adjusted <- read.csv("2025-09-14 TNC Dataset Inflation Adjusted.csv")

data_adjusted <- data_raw_inflation_adjusted

########################################
########################################
################ METHODS 1 #############
########################################
###        MAIN PAPER RESULTS        ###
###      TABLE 1, FIGURES 1-3        ###
########################################
########################################
########################################

#####################################
################ METHOD 1 ###########
#####################################
### CALLAWAY SANT'ANNA ESTIMATION ###
###     UNIVERSAL BASE PERIOD     ###
#####################################

### SELECT OUTCOME VARIABLE ###

yname <- "logEmpPerCapWA"
yname <- "logEmpUPerCapWA"
yname <- "logEarnBegTotalPerCapWA"
yname <- "logEarnUTotalPerCapWA"
yname <- "logGDPPerCap"

# Compute group-time average treatment effects on the treated

group_time_ATT_adjusted <- att_gt(yname = yname,
                           tname="year",
                           idname="msa_code",
                           gname="uberX_entry",
                           control_group = "notyettreated",
                           data = data_adjusted,
                           est_method = "reg",
                           base_period = "universal",
                           bstrap=TRUE,
                           cband=TRUE)

#######################################
### Event study (Callaway Sant'Anna) ###
#######################################

summary(aggte(group_time_ATT_adjusted, type="dynamic"))

#####################################################
### Average treatment effect (Callaway Sant'Anna) ###
#####################################################

### Arguments min_e and max_e truncate for ###
### more balanced panel (years [-3, +2]) ###

summary(aggte(group_time_ATT_adjusted, type="group", min_e = -3, max_e = 2))

########################################
########################################
################ METHODS 2-5 ###########
########################################
###    SUPPLEMENTARY INFORMATION     ###
###      TABLE 5, FIGURES 3-6       ####
########################################
########################################
########################################

#####################################
################ METHOD 2 ###########
#####################################
### CALLAWAY SANT'ANNA ESTIMATION ###
###      VARYING BASE PERIOD      ###
#####################################

### SELECT OUTCOME VARIABLE ###

yname <- "logEmpPerCapWA"
yname <- "logEmpUPerCapWA"
yname <- "logEarnBegTotalPerCapWA"
yname <- "logEarnUTotalPerCapWA"
yname <- "logGDPPerCap"

# Compute group-time average treatment effects on the treated

group_time_ATT_adjusted <- att_gt(yname = yname,
                                  tname="year",
                                  idname="msa_code",
                                  gname="uberX_entry",
                                  control_group = "notyettreated",
                                  data = data_adjusted,
                                  est_method = "reg",
                                  base_period = "varying",
                                  bstrap=TRUE,
                                  cband=TRUE)

########################################
### Event study (Callaway Sant'Anna) ###
########################################

summary(aggte(group_time_ATT_adjusted, type="dynamic"))

#####################################################
### Average treatment effect (Callaway Sant'Anna) ###
#####################################################

summary(aggte(group_time_ATT_adjusted, type="group"))

#####################################
################ METHOD 2 ###########
#####################################
##### SUN AND ABRAHAM ESTIMATION ####
#####################################

### SELECT OUTCOME VARIABLE ###

yname <- "logEmpPerCapWA"
yname <- "logEmpUPerCapWA"
yname <- "logEarnBegTotalPerCapWA"
yname <- "logEarnUTotalPerCapWA"
yname <- "logGDPPerCap"

#####################################
### Event study (Sun and Abraham) ###
#####################################

staggered_sa(df = data_adjusted, 
             i = "msa_code",
             t = "year",
             g = "uberX_entry",
             y = yname, 
             estimand = "eventstudy",
             eventTime = -4:6)

##########################################
### Treatment Effect (Sun and Abraham) ###
##########################################

staggered_sa(df = data_adjusted, 
             i = "msa_code",
             t = "year",
             g = "uberX_entry",
             y = yname, 
             estimand = "simple")

##########################################
################ METHOD 3 ################
##########################################
### STACKED REGRESSION, NO TIME TRENDS ###
##########################################
##########################################

# Change TNC dataset to mikenguyen13 format
# (See citation in main paper) #

base_stagg_TNC <- data_adjusted
base_stagg_TNC$uber_region <- base_stagg_TNC$year - base_stagg_TNC$uberX_entry
base_stagg_TNC <- base_stagg_TNC[,c(2,3,5,4,23,25,30,31,34)]
base_stagg_TNC$year <- base_stagg_TNC$year - 2009
base_stagg_TNC$uberX_entry <- base_stagg_TNC$uberX_entry - 2009
colnames(base_stagg_TNC) <- c("id", "year", "year_treated", "time_to_treatment", "logEmpPerCapWA", "logEmpUPerCapWA", "logEarnBegTotalPerCapWA", "logEarnUTotalPerCapWA", "logGDPPerCap")
base_stagg_TNC$treated <- 1
base_stagg_TNC$treatment_effect_true <- ifelse(base_stagg_TNC$time_to_treatment > -1, 1, 0)

# Make stacked datasets

# get the treatment cohorts
cohorts <- base_stagg_TNC %>%
  select(year_treated) %>%
  # exclude never-treated group
  filter(year_treated != 10000) %>%
  unique() %>%
  pull()

# make formula to create the sub-datasets
getdata <- function(j, window) {
  #keep what we need
  base_stagg_TNC %>%
    # keep treated units and all units not treated within -window to window
    filter(year_treated == j | year_treated > j + window) %>%
    # keep just year -window to window
    filter(year >= j - window & year <= j + window) %>%
    # create an indicator for the dataset
    mutate(df = j)
}

# Set a window size

window_size <- 6

# get data stacked
stacked_data_TNC <- map_df(cohorts, ~getdata(., window = window_size)) %>%
  mutate(rel_year = if_else(df == year_treated, time_to_treatment, NA_real_)) %>%
  fastDummies::dummy_cols("rel_year", ignore_na = TRUE) %>%
  mutate(across(starts_with("rel_year_"), ~ replace_na(., 0)))

# create formula for outcome variable in question

formula_event_study <- as.formula(paste(yname, " ~ ", "`rel_year_-4` + `rel_year_-3` + `rel_year_-2` + rel_year_0 + rel_year_1 + rel_year_2 + rel_year_3 + rel_year_4 + rel_year_5 + rel_year_6 | id ^ df + year ^ df"))
formula_ATT <- as.formula(paste(yname, " ~ ", "treatment_effect_true | id ^ df + year ^ df"))

########################################
### Event Study (stacked regression) ###
########################################

stacked <- feols(formula_event_study, data = stacked_data_TNC)$coefficients
stacked_se <- feols(formula_event_study, data = stacked_data_TNC)$se

# add in 0 for omitted -1
stacked <- c(stacked[1:3], 0, stacked[4:8])
stacked_se <- c(stacked_se[1:3], 0, stacked_se[4:8])

stacked
stacked_se


#####################################################
### Average treatment effect (stacked regression) ###
#####################################################

feols(formula_ATT, data = stacked_data_TNC)$coefficients
feols(formula_ATT, data = stacked_data_TNC)$se[1]


##########################################
################ METHOD 4 ################
##########################################
########## TWO-WAY FIXED EFFECTS #########
##########################################
##########################################

### SELECT OUTCOME VARIABLE ###

yname <- "logEmpPerCapWA"
yname <- "logEmpUPerCapWA"
yname <- "logEarnBegTotalPerCapWA"
yname <- "logEarnUTotalPerCapWA"
yname <- "logGDPPerCap"


data_TWFE <- data_adjusted

data_TWFE$time_to_treat <- data_TWFE$year - data_TWFE$uberX_entry
data_TWFE$treatment_effect_true <- ifelse(data_TWFE$time_to_treat >- 0, 1, 0)
data_TWFE$t_min_4 <- ifelse(data_TWFE$time_to_treat == -4, 1, 0)
data_TWFE$t_min_3 <- ifelse(data_TWFE$time_to_treat == -3, 1, 0)
data_TWFE$t_min_2 <- ifelse(data_TWFE$time_to_treat == -2, 1, 0)
data_TWFE$t_min_1 <- ifelse(data_TWFE$time_to_treat == -1, 1, 0)
data_TWFE$t_0 <-     ifelse(data_TWFE$time_to_treat == 0, 1, 0)
data_TWFE$t_1 <- ifelse(data_TWFE$time_to_treat == 1, 1, 0)
data_TWFE$t_2 <- ifelse(data_TWFE$time_to_treat == 2, 1, 0)
data_TWFE$t_3 <- ifelse(data_TWFE$time_to_treat == 3, 1, 0)
data_TWFE$t_4 <- ifelse(data_TWFE$time_to_treat == 4, 1, 0)
data_TWFE$t_5 <- ifelse(data_TWFE$time_to_treat == 5, 1, 0)
data_TWFE$t_6 <- ifelse(data_TWFE$time_to_treat == 6, 1, 0)

formula_event_study_TWFE <- as.formula(paste(yname, " ~ ", "t_min_4 + t_min_3 + t_min_2 + t_0 + t_1 + t_2 + t_3 + t_4 + t_5 + t_6"))

event_study_TWFE <- plm(formula_event_study_TWFE, 
                        data = data_TWFE, model = "within", effect = "twoways",
                        index = c("msa_code", "year"))
summary(event_study_TWFE)


#######################################
### Average treatment effect (TWFE) ###
#######################################

formula_ATT_TWFE <- as.formula(paste(yname, " ~ ", "treatment_effect_true"))

average_treatment_effect_TWFE <- plm(formula_ATT_TWFE, 
                                     data = data_TWFE, model = "within", effect = "twoways",
                                     index = c("msa_code", "year"))
summary(average_treatment_effect_TWFE)


######################################
######################################
### Histogram of data availability ###
###   SUPPLEMENTARY INFORMATION    ###
###           FIGURE 8            ####
######################################
######################################


histogram_availability <- data.frame(-10:8,c(length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -10)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -9)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -8)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -7)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -6)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -5)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -4)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -3)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -2)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == -1)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 0)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 1)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 2)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 3)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 4)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 5)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 6)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 7)$uber_region)),
                                             length(unique(subset(data_raw_inflation_adjusted, year - uberX_entry == 8)$uber_region))))

colnames(histogram_availability) <- c("year","count")

counts <- c(histogram_availability$count)
names(counts) <- c(-10:8)
bar_pos <- barplot(counts,
                   col = "black",
                   ylim = c(0,200),
                   xlab = "Year relative to treatment \n (Percent of data available)", las = 1,
                   ylab = "Count of metropolitan areas", family = "Times New Roman")
text(x = bar_pos,
     y = counts +5,
     labels = paste(100*round(counts/167,2),"%", sep = ""), 
     col = "black",       
     cex = 0.8, family = "Times New Roman")  

#########################################
#########################################
### Scatterplot of population density ###
###    SUPPLEMENTARY INFORMATION      ###
###            FIGURE 9               ###
#########################################
#########################################

census_density_2010 <- read.csv("2025-09-14 Population Density 2010.csv")
census_density_2010 <- census_density_2010 %>% filter(msa_code %in% unique(data_adjusted$msa_code))
census_density_2010$population_density_2010 <- census_density_2010$population_2010/census_density_2010$mi_sq_2010
census_density_2010 <- merge(census_density_2010, data_adjusted, "msa_code", all.x = TRUE)

plot(census_density_2010$uberX_entry,
     census_density_2010$population_density_2010,
     pch = 20, xlab = "UberX or Lyft Entry", ylab = "Population Density per Square Mile, 2010 Decennial Census", family = "Times")

##############################################
##############################################
### Scatterplot of median household income ###
###       SUPPLEMENTARY INFORMATION        ###
###                FIGURE 10               ###
##############################################
##############################################

median_income_2010 <- read.csv("2025-09-14 Median Household Income 2010.csv")
median_income_2010 <- median_income_2010 %>% filter(msa_code %in% unique(data_adjusted$msa_code))
median_income_2010 <- merge(median_income_2010, data_adjusted, "msa_code", all.x = TRUE)

plot(median_income_2010$uberX_entry,
     median_income_2010$median_household_income_2010,
     pch = 20, xlab = "UberX or Lyft Entry", ylab = "Median Household Income (USD), 2010 Decennial Census", family = "Times")

##############################################
##############################################
###     Summary Statistics (2010, 2019)    ###
###       SUPPLEMENTARY INFORMATION        ###
###                 Table 2                ###
##############################################
##############################################

summary_stats_min <- subset(data_adjusted, year == 2010)
summary_stats_max <- subset(data_adjusted, year == 2019)

summary(summary_stats_min$msa_pop)
summary(summary_stats_min$pop_working_age)
summary(summary_stats_min$EmpPerCapWA)
summary(summary_stats_min$EmpUPerCapWA)
summary(summary_stats_min$EarnBegTotalPerCapWA)
summary(summary_stats_min$EarnUTotalPerCapWA)
summary(summary_stats_min$GDPPerCap)

summary(summary_stats_max$msa_pop)
summary(summary_stats_max$pop_working_age)
summary(summary_stats_max$EmpPerCapWA)
summary(summary_stats_max$EmpUPerCapWA)
summary(summary_stats_max$EarnBegTotalPerCapWA)
summary(summary_stats_max$EarnUTotalPerCapWA)
summary(summary_stats_max$GDPPerCap)

##############################################
##############################################
###   Summary Statistics (Before, After)   ###
###       SUPPLEMENTARY INFORMATION        ###
###                 Table 3                ###
##############################################
##############################################

summary_stats_before <- subset(data_adjusted, year < uberX_entry)
summary_stats_after <- subset(data_adjusted, year >= uberX_entry)

summary(summary_stats_before$EmpPerCapWA)
summary(summary_stats_before$EmpUPerCapWA)
summary(summary_stats_before$EarnBegTotalPerCapWA)
summary(summary_stats_before$EarnUTotalPerCapWA)
summary(summary_stats_before$GDPPerCap)

summary(summary_stats_after$EmpPerCapWA)
summary(summary_stats_after$EmpUPerCapWA)
summary(summary_stats_after$EarnBegTotalPerCapWA)
summary(summary_stats_after$EarnUTotalPerCapWA)
summary(summary_stats_after$GDPPerCap)

######################################################
######################################################
###         WALD TEST FOR PARALLEL TRENDS          ###
###           SUPPLEMENTARY INFORMATION            ###
###                    Table 4                     ###
######################################################
######################################################

# Stack TNC dataset using mikenguyen13 format

base_stagg_TNC <- data_adjusted
base_stagg_TNC$uber_region <- base_stagg_TNC$year - base_stagg_TNC$uberX_entry
base_stagg_TNC <- base_stagg_TNC[,c(2,3,5,4,23,25,30,31,34)]
base_stagg_TNC$year <- base_stagg_TNC$year - 2009
base_stagg_TNC$uberX_entry <- base_stagg_TNC$uberX_entry - 2009
colnames(base_stagg_TNC) <- c("id", "year", "year_treated", "time_to_treatment", "logEmpPerCapWA", "logEmpUPerCapWA", "logEarnBegTotalPerCapWA", "logEarnUTotalPerCapWA", "logGDPPerCap")
base_stagg_TNC$treated <- 1
base_stagg_TNC$treatment_effect_true <- ifelse(base_stagg_TNC$time_to_treatment > -1, 1, 0)

# Make stacked datasets

# get the treatment cohorts
cohorts <- base_stagg_TNC %>%
  select(year_treated) %>%
  # exclude never-treated group
  filter(year_treated != 10000) %>%
  unique() %>%
  pull()

# make formula to create the sub-datasets
getdata <- function(j, window) {
  #keep what we need
  base_stagg_TNC %>%
    # keep treated units and all units not treated within -window to window
    filter(year_treated == j | year_treated > j + window) %>%
    # keep just year -window to window
    filter(year >= j - window & year <= j + window) %>%
    # create an indicator for the dataset
    mutate(df = j)
}

# Set a window size

window_size <- 4

# get data stacked
stacked_data_TNC <- map_df(cohorts, ~getdata(., window = window_size)) %>%
  mutate(rel_year = if_else(df == year_treated, time_to_treatment, NA_real_)) %>%
  fastDummies::dummy_cols("rel_year", ignore_na = TRUE) %>%
  mutate(across(starts_with("rel_year_"), ~ replace_na(., 0)))

# Choose outcome variable

yname <- "logEmpPerCapWA"
yname <- "logEmpUPerCapWA"
yname <- "logEarnBegTotalPerCapWA"
yname <- "logEarnUTotalPerCapWA"
yname <- "logGDPPerCap"

est <- feols(
  as.formula(paste(yname, " ~ ", "`rel_year_-4` + `rel_year_-3` + `rel_year_-2` + rel_year_0 + rel_year_1 + rel_year_2 + rel_year_3 + rel_year_4 | id ^ df + year ^ df")),
  data = stacked_data_TNC,
  cluster = ~ id
)
coef_names <- names(coef(est))
print(coef_names)

hypothesis <- c(
  "`rel_year_-4` = 0",
  "`rel_year_-3` = 0",
  "`rel_year_-2` = 0")
wald_res <- linearHypothesis(
  est,
  hypothesis,
  vcov. = vcov(est, cluster = "id")
)

print(wald_res)

