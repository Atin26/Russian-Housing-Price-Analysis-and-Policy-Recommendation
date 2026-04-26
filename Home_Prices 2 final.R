Sys.setenv(R_MAX_VSIZE = "32Gb")

# ECON30530 – Advanced metrics: Microeconometrics
# Research Project – Home Prices Dataset
# Name: Atin Shanker
# Student No: 22201142
# Description: This script explores the relationship between
# property prices and property/location characteristics
# using OLS and panel data methods.
###########################################################


# CLEAR WORKSPACE
# Removes all existing objects to ensure reproducibility

rm(list = ls())
########################################################


# 1. INSTALL PACKAGES
# The following lines install required packages.
# They will only need to be run once on a new system.

if (!require("plm")) install.packages("plm")
if (!require("lmtest")) install.packages("lmtest")
if (!require("sandwich")) install.packages("sandwich")
if (!require("stargazer")) install.packages("stargazer")
#######################################################


# 2. LOAD PACKAGES

library(plm)
library(lmtest)
library(sandwich)
library(stargazer)
###################################


# 3. CHECKING/CONFIRMING WORKING DIRECTORY

getwd()
list.files()
###################################


# 4. LOADING DATA SET
# Importing the data set containing Home Prices

data <- read.csv("Home_prices.csv")
##################################


# 5. BASIC DATA CHECKS

# Number of observations
nrow(data)

# Number of variables
ncol(data)

# Display variable names
names(data)

# Inspect the structure of dataset
str(data)
#################################


# 6. CHECK PANEL STRUCTURE

# Number of unique properties
length(unique(data$id))

# Number of unique years
length(unique(data$year))

# Number of unique year-month periods
length(unique(data$yearmonth))

# Checks how many times each property appears
table(table(data$id))

# Gives the number of distinct regions (checking if could be used for clustering)
length(unique(data$region))
#################################


# 7. DATA TRANSFORMATIONS

# Checking for 0, negative or missing prices
summary(data$price)

sum(data$price <= 0, na.rm = TRUE)

sum(is.na(data$price))

# Removing invalid and implausibly low prices
# price > 0 removes negatives and zeros
# price > 100000 removes unrealistic 1-rouble transactions (gifts, intra-family transfers)

data <- subset(data, price > 100000)

# Create log price
data$log_price <- log(data$price)

# Convert categorical variables to factors
data$year      <- as.factor(data$year)
data$region    <- as.factor(data$region)
data$yearmonth <- as.factor(data$yearmonth)


# Descriptive statistics table
# Generating summary statistics for the key variables used in regressions
# Standard practice in econometric work to include this table in the write-up

desc_vars <- data.frame(
  log_price         = data$log_price,
  total_m2          = data$total_m2,
  kitchen_m2        = data$kitchen_m2,
  separate_rooms    = data$separate_rooms,
  studio            = data$studio,
  newbuild          = data$newbuild,
  gdpc_RUB          = data$gdpc_RUB,
  empl_rate         = data$empl_rate,
  firm_income_mnRUB = data$firm_income_mnRUB
)

stargazer(desc_vars,
          type   = "text",
          title  = "Descriptive Statistics",
          digits = 2)
##########################################


# 8. BASELINE MODEL
# OLS with property characteristics and year fixed effects
# Year dummies absorb aggregate shocks common to all regions in a given year

reg1 <- lm(log_price ~ total_m2 + separate_rooms + newbuild +
             year, data = data)

summary(reg1)
#################################


# 9. ADD REGION FIXED EFFECTS
# Controls for time-invariant regional differences
# e.g. geography, infrastructure, proximity to Moscow

reg2 <- lm(log_price ~ total_m2 + separate_rooms + newbuild +
             year + region,
           data = data)

summary(reg2)
###########################################################


# 10. CLUSTER STANDARD ERRORS BY REGION FOR REG1 AND REG2
# We cluster at region level because:
# - Prices within a region may share common shocks
# - Errors are likely correlated within region

# Clustered SE for baseline model (reg1)
cluster_se_reg1 <- vcovCL(reg1, cluster = ~ region)

coeftest(reg1, vcov = cluster_se_reg1)


# Clustered SE for region FE model (reg2)
cluster_se_reg2 <- vcovCL(reg2, cluster = ~ region)

coeftest(reg2, vcov = cluster_se_reg2)
###########################################################


# 11. COMPARE REG1 AND REG2 SIDE BY SIDE
# Run this table now, before removing model objects from memory

stargazer(reg1, reg2,
          type          = "text",
          title         = "OLS Regressions: Baseline and Region FE",
          column.labels = c("Baseline", "Region FE"),
          se = list(
            sqrt(diag(cluster_se_reg1)),
            sqrt(diag(cluster_se_reg2))
          ),
          keep = c("total_m2", "separate_rooms", "newbuild",
                   "year2019", "year2020", "year2021"),
          keep.stat = c("n", "rsq"))


# Remove large model objects and desc_vars to free memory for reg3's clustered SE
# The SE matrices (cluster_se_reg1, cluster_se_reg2) are kept for reference

rm(reg1, reg2, desc_vars)
gc()
###########################################################


# 12. CHECK MACRO VARIABLES BEFORE INCLUDING THEM
# We verify whether regional macroeconomic variables
# vary across years and within regions.
# This is important because if a variable does not vary
# within region over time, it may be absorbed by region FE.

# Summary statistics for regional GDP per capita
summary(data$gdpc_RUB)

# Summary statistics for employment rate
summary(data$empl_rate)

# Check distribution of observations across years
# Ensures that we have variation over time
table(data$year)
###########################################################


# 13. EXTENDED MODEL WITH MACRO VARIABLES
# Adds regional macroeconomic controls to the region + year FE model
# Controls for:
# - Property characteristics
# - Regional macro conditions: GDP per capita, employment rate, firm income
# - Year fixed effects (delta_t)
# - Region fixed effects (alpha_r)

reg3 <- lm(log_price ~ total_m2 + separate_rooms + newbuild +
             gdpc_RUB + empl_rate + firm_income_mnRUB +
             year + region,
           data = data)

summary(reg3)


# Clustered SE for extended model (reg3)
# reg1 and reg2 removed before this step to free memory
cluster_se_reg3 <- vcovCL(reg3, cluster = ~ region)

coeftest(reg3, vcov = cluster_se_reg3)


# Extended model results table

stargazer(reg3,
          type          = "text",
          title         = "Extended Model: Region FE + Macro Controls",
          column.labels = c("Region FE + Macro"),
          se            = list(sqrt(diag(cluster_se_reg3))),
          keep = c("total_m2", "separate_rooms", "newbuild",
                   "gdpc_RUB", "empl_rate", "firm_income_mnRUB",
                   "year2019", "year2020", "year2021"),
          keep.stat = c("n", "rsq"))
###########################################################


# 14. PANEL DATA ESTIMATION
# -------------------------------------------------------
# NOTE ON DATA STRUCTURE:
# Each property (id) appears exactly once in the data —
# confirmed by table(table(data$id)) above showing all 1s.
# There are no repeated observations at the property level.
# Therefore the panel dimension is at the REGION-YEAR level:
#   - Entity: region (82 regions)
#   - Time:   year   (2018-2021, 4 years)
#
# plm() requires a proper panel structure so we aggregate
# to region-year means (up to 328 rows) and run plm() on that.
# This matches the level at which the unobserved effects operate:
# regional prestige, climate, and infrastructure are region-wide
# phenomena and aggregating preserves the identifying variation
# that matters for the within estimator.
# -------------------------------------------------------

# Aggregate property-level data to region-year means
# Each cell = average across all properties sold in that region-year

panel_data <- aggregate(
  cbind(log_price, total_m2, kitchen_m2, separate_rooms,
        studio, newbuild, gdpc_RUB, empl_rate,
        firm_income_mnRUB, budget_exp_mnRUB,
        budget_rev_mnRUB, budget_bal_mnRUB) ~ region + year,
  data  = data,
  FUN   = mean,
  na.rm = TRUE
)

# Confirm dimensions: should be up to 82 regions x 4 years = 328 rows
# Fewer if some region-years have no observations (unbalanced panel)
nrow(panel_data)
head(panel_data)
###########################################################


# 15. DECLARE PANEL DATA OBJECT
# Convert year back to numeric for plm (pdata.frame needs numeric time)

panel_data$year <- as.numeric(as.character(panel_data$year))

panel_pdata <- pdata.frame(panel_data,
                           index = c("region", "year"))

# Check panel dimensions and whether it is balanced
pdim(panel_pdata)
###########################################################


# 16. POOLED OLS ON AGGREGATED PANEL
# No fixed effects — baseline for comparison
# Ignores all unobserved region-level heterogeneity
# Shows what happens when we do NOT control for regional differences

pooled_model <- plm(log_price ~ total_m2 + separate_rooms + newbuild +
                      gdpc_RUB + empl_rate + firm_income_mnRUB,
                    data  = panel_pdata,
                    model = "pooling")

summary(pooled_model)
###########################################################


# 17. RANDOM EFFECTS MODEL
# Assumes region-level unobserved effects are uncorrelated with regressors
# More efficient than FE if this assumption holds
# Required for the Hausman test below

re_model <- plm(log_price ~ total_m2 + separate_rooms + newbuild +
                  gdpc_RUB + empl_rate + firm_income_mnRUB,
                data  = panel_pdata,
                model = "random")

summary(re_model)
###########################################################


# 18. FIXED EFFECTS MODEL (Within Estimator)
# Controls for all time-invariant region-level unobserved heterogeneity
# e.g. geographic location, climate, institutional history
# model = "within" demeans data within each region
# effect = "twoways" includes both region AND year fixed effects

fe_model <- plm(log_price ~ total_m2 + separate_rooms + newbuild +
                  gdpc_RUB + empl_rate + firm_income_mnRUB,
                data   = panel_pdata,
                model  = "within",
                effect = "twoways")

summary(fe_model)
###########################################################


# 19. ROBUST STANDARD ERRORS FOR PANEL MODELS
# vcovHC computes heteroskedasticity-consistent (HC) standard errors
# for plm objects 
# type = "sss" applies the small-sample correction, which is appropriate
# here given the panel has only 323 region-year observations.

# HC robust SE for pooled OLS
coeftest(pooled_model, vcovHC(pooled_model, type = "sss"))

# HC robust SE for random effects model
coeftest(re_model, vcovHC(re_model, type = "sss"))

# HC robust SE for fixed effects model
coeftest(fe_model, vcovHC(fe_model, type = "sss"))
###########################################################


# 20. HAUSMAN TEST
# Chooses between Fixed Effects and Random Effects
# H0: RE is consistent and efficient (use Random Effects)
# H1: RE is inconsistent due to correlation between effects and regressors
#     (use Fixed Effects)
# Decision rule: if p-value < 0.05, reject H0 and prefer Fixed Effects

hausman_test <- phtest(fe_model, re_model)
hausman_test
###########################################################


# 21. COMPARE ALL PANEL MODELS SIDE BY SIDE
# Reporting HC robust standard errors (type = "sss") for all panel models

stargazer(pooled_model, re_model, fe_model,
          type          = "text",
          title         = "Panel Data Regressions – Region-Year Level",
          column.labels = c("Pooled OLS", "Random Effects", "Fixed Effects"),
          se = list(
            sqrt(diag(vcovHC(pooled_model, type = "sss"))),
            sqrt(diag(vcovHC(re_model,     type = "sss"))),
            sqrt(diag(vcovHC(fe_model,     type = "sss")))
          ),
          keep.stat = c("n", "rsq"))
###########################################################

# 22. DIAGNOSTIC FIGURES
# Histogram of log_price — confirms log transformation reduces skewness

hist(data$log_price,
     breaks = 80,
     col    = "steelblue",
     border = "white",
     main   = "Distribution of Log Property Prices",
     xlab   = "log(price)",
     ylab   = "Frequency")


# 23. RESIDUALS VS FITTED — PANEL FE MODEL
# plm objects need as.numeric() wrappers for plotting

fe_fitted <- as.numeric(fe_model$model[[1]] - fe_model$residuals)
fe_resid  <- as.numeric(fe_model$residuals)

plot(fe_fitted, fe_resid,
     pch  = 16,
     cex  = 0.6,
     col  = rgb(0.2, 0.4, 0.7, 0.5),
     main = "Residuals vs Fitted Values (Two-Way FE Model)",
     xlab = "Fitted Values",
     ylab = "Residuals")
abline(h = 0, col = "red", lwd = 2)
