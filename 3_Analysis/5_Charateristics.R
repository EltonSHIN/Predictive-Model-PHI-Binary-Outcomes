# ================================================
# Title: Characteristics
#
# Description:
# This script is to desc the outcomes and the baseline characteristics of the analysis data.
# Outcomes are described by training and testing sets (NOT IMPUTED)
# Baseline characteristics are described for both raw data, and imputed data, 
# and by both training set and set.
# 
# Update: 
# 2026.01.13
# Model performance is lower than the previous one. Need to find the reason.
# Thus, few methods were tried:
#   1. use training:testing = 7:3 (same as previous) on the 'selected' method MI dataset.
#   2. use training:testing = 8:2 on the 'default' method MI dataset.
# 
# Steps: 
#   1. input the raw Analysis data set, and the imputed Analysis data set.
#   2. split the imputed data to form training and testing set.
#   3. desc outcomes (training vs. testing).
#   4. desc predictors (raw vs. imputed) (training vs. testing). 
#   
#
# Input:
#   - './3_Analysis/1_Dataset/Analysis Set_26.01.09.xlsx'
#   - './3_Analysis/1_Dataset/Analysis Set_Imputated_default_26.01.13.xlsx'
#   - './3_Analysis/0_Var/Predictors_ELP.xlsx'
#
# Output:
#   - './3_Analysis/1_Dataset/Analysis Set_imputed_default_splited_0.8_26.01.13.xlsx'
#   - './3_Analysis/2_Output/Desc_outcomes_26.01.13.xlsx'
#   - './3_Analysis/2_Output/Desc_predictors_26.01.13.xlsx'
#   - './3_Analysis/2_Output/Desc_predictors_split_26.01.13.xlsx'
#
# Author: Ruiheng Peng
# Last updated: 2026-01-13
# ================================================


library(tidyverse)
library(readxl)
library(writexl)
library(caret)
library(tableone)
library(gtsummary)


df_imputed <- read_excel('./3_Analysis/1_Dataset/Analysis Set_imputed_default_26.01.13.xlsx')
df_raw <- read_excel('./3_Analysis/1_Dataset/Analysis Set_26.01.09.xlsx')
df_var <- read_excel('./3_Analysis/0_Var/Predictors_ELP.xlsx')
factor_var <- df_var %>% filter(Final_var_phase1 == 1 & Var_class == 'Factor') %>% .[['ELP_var']]
predictor_var <- df_var %>% filter(Final_var_phase1 == 1) %>% .[['ELP_var']]



# split data set. ================================================
## based on the composite outcome `adverse_outcome_cat`.
## set the training-testing rate to 8:2
set.seed(823)
# reduce the latitude of the outcome using `kmeans` for splitting data sets.
outcomes <- c('delphi_previa', 'delphi_pas', 'delphi_spe', 'delphi_pph', 'waos_icu', 'waos_bt', 
              'waos_trauma', 'delphi_lbw', 'delphi_ptb', 'delphi_cm', 'waos_nicu')
clusters <- kmeans(df_raw %>% select(all_of(outcomes)), centers = 5)$cluster
train_index <- createDataPartition(y = clusters, p = 0.8, list = F)


df_train_imputed <- df_imputed[train_index, ]
df_test_imputed <- df_imputed[-train_index, ]
df_imputed_splited <- bind_rows(df_train_imputed %>% mutate(set = 'train'), 
                                df_test_imputed  %>% mutate(set = 'test'))
# write_xlsx(df_imputed_splited, './3_Analysis/1_Dataset/Analysis Set_imputed_default_splited_0.8_26.01.13.xlsx')



# Desc. ================================================
## Outcomes. ====
df_outcome <- df_imputed_splited %>% select(starts_with('waos'), starts_with('delphi'), set)
outcome_var <- colnames(df_outcome)

# change var order.
new_order <- c(
  "waos_madeath", "delphi_afe", "delphi_previa", "delphi_pas", "delphi_dvt", 
  "delphi_spe", "delphi_pph", "waos_rupture", "waos_icu", "waos_bt", 
  "waos_peritear", "waos_neodeath", "waos_trauma", "delphi_lbw", "delphi_ptb", 
  "delphi_cm", "waos_nicu", "waos_apgar5", "set"
)
df_outcome <- df_outcome %>% select(all_of(new_order))

vars_to_fisher <- c('delphi_afe', 'waos_peritear')

gt_table1 <- df_outcome %>%
  tbl_summary(
    by = "set",
    statistic = list(all_continuous() ~ "{mean} ({sd})", 
                     all_categorical() ~ "{n} ({p})"),
    missing = "no",
    digits = all_categorical() ~ list(p = label_style_number(digits=2, scale = 100))
  ) %>% 
  add_overall() %>% 
  add_p(include = -waos_madeath, 
        test = list(all_of(vars_to_fisher) ~ 'fisher.test'),
        pvalue_fun = label_style_pvalue(digits = 3))

df_table1 <- gt_table1 %>% as.tibble()

# write_xlsx(df_table1, './2_Output/Desc/Desc_outcomes_25.03.10.xlsx')
# write_xlsx(df_table1, './3_Analysis/2_Output/Desc_outcomes_26.01.13.xlsx')



## Predictors. ====
### by imputation. ====
df_predictor_raw <- df_raw %>% 
  select(all_of(predictor_var)) %>% 
  mutate('status' = 'raw')

df_predictor_imputed <- df_imputed %>% 
  select(all_of(predictor_var)) %>% 
  mutate('status' = 'imputed')

# change var class.
for (i in factor_var) {
  df_predictor_raw[[i]] <- df_predictor_raw[[i]] %>% as.factor()
  df_predictor_imputed[[i]] <-  df_predictor_imputed[[i]] %>% as.factor()
}
# bind `raw` & `imputed`
df_predictor <- bind_rows(df_predictor_raw, df_predictor_imputed)
# gt summary
vars_to_fisher <- c('GP_ANEMIAP')
gt_table1_pred <- df_predictor %>%
  tbl_summary(
    by = "status",
    statistic = list(all_continuous() ~ "{mean} +- {sd}", 
                     all_categorical() ~ "{n} ({p})"),
    missing = "no",
    digits = list(all_continuous() ~ 2, 
                  all_categorical() ~ list(p = label_style_number(digits=1, scale = 100)))
  ) %>% 
  add_overall() %>% 
  add_p(test = list(all_of(vars_to_fisher) ~ 'fisher.test'),
        pvalue_fun = label_style_pvalue(digits = 3))

df_table1_pred <- gt_table1_pred %>% as.tibble()

write_xlsx(df_table1_pred, './3_Analysis/2_Output/Desc_predictors_26.01.13.xlsx')



### by split. ====
df_predictor_split <- df_imputed_splited %>% select(all_of(predictor_var), set)
vars_to_fisher <- c('GP_ANEMIAP')
gt_table1_pred <- df_predictor_split %>%
  tbl_summary(
    by = "set",
    statistic = list(all_continuous() ~ "{mean} +- {sd}", 
                     all_categorical() ~ "{n} ({p})"),
    missing = "no",
    digits = list(all_continuous() ~ 2, 
                  all_categorical() ~ list(p = label_style_number(digits=1, scale = 100)))
  ) %>% 
  add_overall() %>% 
  add_p(test = list(all_of(vars_to_fisher) ~ 'fisher.test'),
        pvalue_fun = label_style_pvalue(digits = 3))

df_table1_pred <- gt_table1_pred %>% as.tibble()

write_xlsx(df_table1_pred, './3_Analysis/2_Output/Desc_predictors_split_26.01.13.xlsx')
