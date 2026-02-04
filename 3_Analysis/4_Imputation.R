# ================================================
# Title: Imputation
#
# Description:
# This script is to impute the missing values using Multiple Imputation method with `MICE` package.
# One important thing is that in order to use information as much as possible, 
# the variables included in `MICE` function includes all outcomes and predictors.
# I assume this is the right way, but I haven't got time to find out if it is correct to include the outcomes.
# 
# Update: 
# 2026.01.13
# Mistakes in the previous MI: put both MOAGE_PREG & MOAGE_DELI in the model, leading to convergence problem. 
# This time, only MOAGE_PREG was included. So the default method is used.
# 
# Steps: 
#   1. input the Analysis data set, and describe the missing rate.
#   2. change the class of binary var into 'Factor' rather than 'Numeric'. 
#   3. use the MICE function for imputation. 
#   4. desc the imputed data set, to see if there are huge different the original one.
#   
#
# Input:
#   - './3_Analysis/1_Dataset/Analysis Set_26.01.03.xlsx'
#   - './3_Analysis/0_Var/Predictors_ELP.xlsx'
#
# Output:
#   - './3_Analysis/1_Dataset/Analysis Set_Imputated_default_26.01.13.xlsx'
#
# Author: Ruiheng Peng
# Last updated: 2026-01-13
# ================================================



library(mice)
library(tidyverse)
library(readxl)
library(writexl)
library(skimr)
source('./3_Analysis/0_support function.R')

df_raw <- read_excel('./3_Analysis/1_Dataset/Analysis Set_26.01.09.xlsx') %>% relocate(MOAGE_DELI, .after = 1)
df_var_ls <- read_excel('./3_Analysis/0_Var/Predictors_ELP.xlsx', sheet = 'Sheet1')

# Before Imputation. ================================================
# Preprocess. ====
## Change the Binary Var into 'Factor' Rather Than 'Numeric' ----
outcome_factor_var <- df_raw %>% select(starts_with('delphi'), starts_with('waos')) %>% colnames()
phase1_factor_var <- df_var_ls %>% filter(Final_var_phase1 == 1 & Var_class == 'Factor') %>% .[['ELP_var']]
for (i in c(outcome_factor_var, phase1_factor_var)) {
  df_raw[i] = as.factor(df_raw[[i]])
}


# Missing. ====
# check missing num & rate before imputation
df_raw %>% skim




# After Imputation. ================================================
# Multiple Imputation using `MICE`. ----
# default method.
imputation <- mice(df_raw[-c(1,2)], seed = 823)
imputation$method
plot(imputation)
complete(imputation, 1) %>% skim
# 
# meth <- imputation$method
# meth['GP_ABORTIONS'] <- 'lasso.logreg'
# 
# imputation_diy1 <- mice(df_raw[-1], method = meth, seed = 823)
# plot(imputation_diy1)
# 
# imputation_diy1_40 <- mice.mids(imputation_diy1, maxit = 35)
# plot(imputation_diy1_40)
# 
# 
# 
# 
# # using the default method, some models will not converge. 
# # instead, replace the 'logreg' method for binary vars with 'pmm' method to avoid this. 
# imputation_pmm <- mice(df_raw[-1], seed = 823, 
#                    defaultMethod = c('pmm', 'pmm', 'polyreg', 'ployr'))
# plot(imputation_pmm)
# 
# # To ensure the imputation has no trend, or the algorithm do converge. 
# # More imputation needs to be done, and the trend can been seen by plotting.
# imputation_pmm40 <- mice.mids(imputation_pmm, maxit = 35)
# plot(imputation_pmm40)
# 
# 
# 
# 
# # 2 predictors ('GP_CSTIMES', 'GP_TERMBIRTHS') have trend.
# # try other imputation method. 
# # `logreg` >> `rf` >> `midastouch.`
# ini <- mice(df_raw[-1], seed = 823, maxit = 0)
# meth_diy2 <- ini$method
# meth_diy2['GP_CSTIMES'] <-  'midastouch'
# meth_diy2['GP_TERMBIRTHS'] <-  'rf'
# imputation_diy2 <- mice(df_raw[-1], seed = 823, method = meth_diy2)
# 
# imputation_diy2_40 <- mice.mids(imputation_diy2, maxit = 35)
# plot(imputation_diy2_40)



# no trend was observed in 'GP_CSTIMES', 'GP_TERMBIRTHS'. But 'GP_LIVINGCHILD' showed trend.
# try other imputation method. 
# `logreg` >> `rf` >> `midastouch.`
ini <- mice(df_raw[-c(1,2)], seed = 823, maxit = 0, defaultMethod = c('pmm', 'pmm', 'polyreg', 'ployr'))
meth_diy3 <- ini$method
meth_diy3['GP_CSTIMES'] <-  'midastouch'
meth_diy3['GP_TERMBIRTHS'] <-  'rf'
meth_diy3['GP_LIVINGCHILD'] <- 'logreg'
imputation_diy3 <- mice(df_raw[-c(1,2)], seed = 823, method = meth_diy3, maxit = 5)
complete(imputation_diy3, 1) %>% skim

# imputation_diy3_40 <- mice.mids(imputation_diy3, maxit = 35)
# plot(imputation_diy3_40)

imputation_diy3.1 <- mice(complete(imputation_diy3, 1), seed = 823, maxit = 1)
complete(imputation_diy3.1, 1) %>% skim


df_imp <- df_raw[c(1,2)] %>% bind_cols(complete(imputation, 1))
write_xlsx(df_imp, './3_Analysis/1_Dataset/Analysis Set_Imputated_default_26.01.13.xlsx')
