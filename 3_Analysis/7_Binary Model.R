# ================================================
# Title: Characteristics
#
# Description:
# This script is to fit the Logistic Regression Model for 11 Outcomes.
# Including: 
# Maternal: delphi_previa, delphi_pas, delphi_spe, delphi_pph, waos_icu, waos_bt
# Neonatal: waos_trauma, delphi_lbw, delphi_ptb, delphi_cm, waos_nicu
# 
# Update: 
# 2026.01.13
# Model performance is lower than the previous one. Need to find the reason.
# Thus, few methods were tried:
#   1. TOP 10 selected features. (X)
#   2. Previous (WAOS) selected features. (X)
#   3. Importance > Mean, but with training:testing = 7:3. (X)
#   4. Importance > Mean, but default MI method. (O)
# 
# Steps: 
#   1. input the splitted imputed Analysis data set.
#   2. set the terms for the loop, including, 
#     2.1 define the folders to save the plots (AUC & calibration). 
#     2.2 define the outcomes
#     2.3 define the predictors for each outcome
#   3. define a `for` loop to fit the model and save the output.
#   
#
# Input:
#   - './3_Analysis/1_Dataset/Analysis Set_imputed_splited_0.8_26.01.13.xlsx'
#
# Output:
#   - 11 folders each contains 4 plots (training & testing * roc & calibration)
#   - './3_Analysis/2_Output/Performance_overmean_0.8_default/ROC_26.01.13.xlsx'
#   - './3_Analysis/2_Output/Performance_overmean_0.8_default/Model_desc_26.01.13.xlsx'
#
# Author: Ruiheng Peng
# Last updated: 2026-01-13
# ================================================


library(readxl)
library(writexl)
library(tidyverse)
library(caret)
library(rms)
library(rmda)
library(ResourceSelection)
library(broom)
source('./3_Analysis/0_support function.R')

# Set the Input and the Output. ================================================
# Input the splitted imputed Analysis data set. ====
df_raw <- read_excel('./3_Analysis/1_Dataset/Analysis Set_imputed_default_splited_0.8_26.01.13.xlsx') %>% relocate(set, .after = 1)
df_raw[-c(1,2)] <- df_raw[-c(1,2)] %>% mutate_all(as.numeric)
df_train <- df_raw %>% filter(set == 'train')
df_test  <- df_raw %>% filter(set == 'test')
df_predictors <- read_excel('./3_Analysis/1_Dataset/RF_feature_importance_without_EWS_26.01.25.xlsx')
# Output Path. ====
path_output <- './3_Analysis/2_Output/Performance_overmean_0.8_default_without_EWS/'




# Define the folder path for each outcome. ================================================
## folders to store the output.
# for 'Yifei Shao', I used to put the positive NO in the folder name in this project, plz update and replace the 'xx'.
output_folder <- c("1_ma_previa_xx", "2_ma_pas_xx", "3_ma_spe_xx", "4_ma_pph_xx", "5_ma_icu_xx", "6_bt_xx", 
                   "7_ne_trauma_xx", "8_ne_lbw_xx", "9_ne_ptb_xx", "10_ne_cm_xx", "11_ne_nicu_xx")
## path of `training` or `validation` set. 
dataset <- c('train', 'val')




# Define Outcomes and the Corresponding Predictors. ================================================
outcomes <- c('delphi_previa', 'delphi_pas', 'delphi_spe', 'delphi_pph', 'waos_icu', 'waos_bt', 
              'waos_trauma', 'delphi_lbw', 'delphi_ptb', 'delphi_cm', 'waos_nicu')

# # Previous Selected Feature (by WAOS, Above Mean)
# predictors <- c("MOAGE_PREG", "GP_TSH1", "GP_FT2_1", "GP_VITD1", "GP_TD1", 
#                 "GP_TPOAB_1", "GP_TG1", "GP_FBS1", "GP_BPC1", "GP_WEIGHT_PRE", 
#                 "GP_FT4_1", "GP_SDP", "GP_HB1", "GP_BDP", "GP_MOHEIGHT")
# df_predictors <- data.frame(rep(list(predictors), 11)) %>% tibble
# colnames(df_predictors) <- colnames(df_predictors_raw)


# define a `for` loop to fit the model and save the output. ================================================
df_record_roc <- tibble(outcome = character(), data = character(), roc = numeric(), upper = numeric(), lower = numeric())
df_record_prc <- tibble(outcome = character(), data = character(), prc = numeric(), upper = numeric(), lower = numeric())
ls_model_results <- list()
prob <- c()
start_time <- Sys.time()
# fit the model of 11 outcome
for (i in 1:length(outcomes)) {
  # train the model in training set.
  predictors <- df_predictors[[outcomes[i]]] %>% na.omit()
  df_train_fit <- df_train %>% select(outcomes[i], all_of(predictors))
  df_test_fit  <- df_test  %>% select(outcomes[i], all_of(predictors))
  
  formula <- paste(predictors, collapse = ' + ') %>% paste(outcomes[i], ., sep = ' ~ ') %>% as.formula()
  fit <- glm(formula, family = binomial, data = df_train_fit)
  fit %>% summary()
  
  ## model coef ====
  model_results <- tidy(fit, conf.int = TRUE) %>%
    mutate(estimate = estimate %>% round(4),
           lower = conf.low %>% round(4),
           upper = conf.high %>% round(4),
           Beta_CI = paste0(round(conf.low, 4), " to ", round(conf.high, 4)),
           OR = exp(estimate),
           Lower_95CI_OR = exp(conf.low),
           Upper_95CI_OR = exp(conf.high),
           OR_CI = paste0(round(OR, 4), " (", round(Lower_95CI_OR, 4), ", ", round(Upper_95CI_OR, 4), ")"),
           p.value = round(p.value, 3)) %>%
    rename(Variable = term, `95% CI` = Beta_CI, `OR (95% CI)` = OR_CI, `P-value` = p.value) %>%
    select(Variable, estimate, lower, upper, `P-value`)
  
  # 以 outcome 名称存入 list
  ls_model_results[[outcomes[i]]] <- model_results

  # evaluate models in the `training` & `validation` sets. ====
  for (j in 1:length(dataset)) {
    # remove all previous plots.
    objs_to_remove <- c('perf', 'calib_plot', 'dca_plot')
    rm(list = objs_to_remove[objs_to_remove %in% ls()])

    # define paths to save outputs.
    path_roc <- paste0(path_output, output_folder[i], '/', dataset[j], '_roc_26.01.25.pdf') # roc
    path_cal <- paste0(path_output, output_folder[i], '/', dataset[j], '_calibration_26.01.25.pdf') # calibration

    # evaluated model
    ## roc & prc ====
    if (dataset[j] == 'train') {
      df_model <- df_train_fit
    } else {
      df_model <- df_test_fit
    }
    perf <- binary_performance(model = fit, newdata = df_model, y_true = df_model[[outcomes[i]]])
    # save `AUROC` & `AUPRC`
    record_roc <- tibble(outcome = outcomes[i], data = dataset[j], roc = perf$auroc %>% as.numeric(), upper = perf$auroc_ci[1], lower = perf$auroc_ci[3])
    df_record_roc <- bind_rows(df_record_roc, record_roc)
    record_prc <- tibble(outcome = outcomes[i], data = dataset[j], prc = perf$auprc, upper = perf$auprc_ci[1], lower = perf$auprc_ci[2])
    df_record_prc <- bind_rows(df_record_prc, record_prc)
    # save plot
    pdf(path_roc, height = 5)
      perf$roc_plot %>% print
    dev.off()

    ## calibration ====
    val.prob(p = perf$y_prob, y = df_model[[outcomes[i]]],
             # statloc = c(0,0.2),
             statloc = NA,
             ylab = 'Observed Probability', g = 20, cex = 0.8, legendloc = c(0.65,0.4), lim = c(0,0.2))
    # Hosmer-Lemeshow test.
    hl_test <- hoslem.test(df_model[[outcomes[i]]], perf$y_prob, g = 10) # 分为10组
    text(0.16, 0.03, labels = paste0("Hosmer-Lemeshow P = ", round(hl_test$p.value, 3)), cex = 0.8)
    calib_plot <- recordPlot()
    # save plot
    pdf(path_cal, height = 5)
      calib_plot %>% print
    dev.off()

  }
  
}
end_time <- Sys.time()
end_time - start_time




# output `AUROC` & `AUPRC`. ================================================
write_xlsx(df_record_roc, paste0(path_output, 'ROC_26.01.25.xlsx'))
write_xlsx(ls_model_results, paste0(path_output, 'Model_desc_26.01.25.xlsx'))



