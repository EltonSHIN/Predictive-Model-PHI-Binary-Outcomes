# ================================================
# Title: Predictor Selection
#
# Description:
# This script select potential predictors from the RAW ELP data. 
# Potential predictors include all vars obtained from the first trimester. 
# 
# update: 2026.01.09
# .....
# 
# Steps: 
#   1. preprocess the predictors, including
#     1.1 replace the OLD WRONG data with the new applied ones.
#     1.2 set non-standard missing value to `NA`.
#     1.3 doing the re-calc to formulate new vars.
#   2. select all predictors which are defined in the file './3_Analysis/0_Var/Predictors_ELP.xlsx'.
#   
#
# Input:
#   - './3_Analysis/1_Dataset/ELP data_2024.04.22.xlsx'
#   - './3_Analysis/1_Dataset/ELP data_sup_2024.11.14.xlsx'
#   - './3_Analysis/1_Dataset/ELP data_sup_age_2025.12.31.xlsx'
#
# Output:
#   - './3_Analysis/1_Dataset/outcome/ELP Predictors_26.01.03.xlsx'
#
# Author: Ruiheng Peng
# Last updated: 2026-01-09
# ================================================



library(tidyverse)
library(readxl)
library(skimr)
source('./3_Analysis/0_support function.R')

df_participants <- read_excel('./3_Analysis/1_Dataset/ELP Participants_26.01.03.xlsx')
df_raw <- read_excel('./3_Analysis/1_Dataset/Raw/ELP data_2024.04.22.xlsx', sheet = '主表数据详情', skip = 3)
df_raw_sup <- read_excel('./3_Analysis/1_Dataset/Raw/ELP data_sup_2024.11.14.xlsx')
df_raw_sup_age <- read_excel('./3_Analysis/1_Dataset/Raw/ELP data_sup_age_2025.12.31.xlsx', sheet = 'Sheet2')
df_var_ls <- read_excel('./3_Analysis/0_Var/Predictors_ELP.xlsx')


# Preprocess. ================================================

## Replace / Add Those Problematic Vars with the New Applied Data. ====
# 2024.11.14
df_raw <- df_raw %>% select(!colnames(df_raw_sup)[-1]) %>% 
  left_join(df_raw_sup, by = 'QT_CODE')

# 2025.12.31
# The Missing of Delivery Age was A Lot, Which is Not Acceptable, 
# Since the Age is One of The Most Important Vars in a Whole Study.
# df_raw <- df_raw %>% left_join(df_raw_sup_age[-3], by = 'QT_CODE')


# 2026.01.09
# ....
df_raw <- df_raw %>% left_join(df_raw_sup_age[-3], by = 'QT_CODE') %>% 
  mutate(MOAGE_DELI = MOAGE_DELI %>% as.numeric(),
         MOAGE_DELI_sup = MOAGE_DELI_sup %>% as.numeric(),
         MOAGE_DELI_new = if_else(!is.na(MOAGE_DELI_sup), MOAGE_DELI_sup, MOAGE_DELI))

df_test <- df_raw %>% select(MOAGE_DELI, MOAGE_DELI_sup, MOAGE_DELI_new)


## Rename & Re-calc. ====
### MOAGE_DELI ====
# compare the `Delivery Age` between old and new data. 
df_moage_deli <- df_raw %>% 
  select(QT_CODE, MOAGE_DELI, MOAGE_DELI_sup) %>% 
  mutate(MOAGE_DELI_sup = MOAGE_DELI_sup %>% round(0), 
         MOAGE_DELI = MOAGE_DELI %>% as.numeric, 
         diff = if_else(MOAGE_DELI == MOAGE_DELI_sup, 'alligned', 'different')) %>% 
  arrange(QT_CODE)
df_moage_deli %>% skim

sum(df_moage_deli$MOAGE_DELI == df_moage_deli$MOAGE_DELI_sup, na.rm = T)

# There is Many Difference Between the Old and the New One. Data Needs to be Confirmed. 
# write_xlsx(df_moage_deli, './3_Analysis/1_Dataset/Questions/MOAGE_DELI_26.01.03.xlsx')

# Pretend the `Delivery Age` is Confirmed, So We Need to Replace the Var for the Afterwards 'Var Selection'.
df_raw <- df_raw %>% select(-MOAGE_DELI, -MOAGE_DELI_sup) %>% rename(MOAGE_DELI = MOAGE_DELI_new)




### Set Non-Standard Missing Value to `NA`. ==== 
df_raw[df_raw == '缺失值'] <- NA
df_raw[df_raw == '未测'] <- NA
df_raw[df_raw == '无'] <- NA
df_raw[df_raw == 77] <- NA # 不确定（妊娠史相关，不能当作没有，只能当做缺失）
df_raw[df_raw == 88] <- NA # 不知道
df_raw[df_raw == 99] <- NA #不明/未测/病史未有该项内容/不详
df_raw[df_raw == 999] <- NA #缺失值/未测
df_raw[df_raw == 9999] <- NA # 病史无该项内容


### Re-Calc Raw Vars. ====
df_predictors_raw <- df_raw %>% 
  # Change the Data Format. 
  mutate(MOAGE_DELI  = as.numeric(MOAGE_DELI), 
         GP_GW_DELI1 = as.numeric(GP_GW_DELI1), 
         GP_GW_DELI2 = as.numeric(GP_GW_DELI2), 
         GP_GW_DELI2 = if_else(is.na(GP_GW_DELI2), 0, GP_GW_DELI2)) %>% 
  mutate(
    # Demographic.
    MOAGE_PREG  = MOAGE_DELI - (GP_GW_DELI1*7+GP_GW_DELI2)/365.25 %>% round(1),
    GP_EDUCAT   = if_else(GP_EDUCAT <= 4, 0, 1),
    GP_MARRIAGE = if_else(GP_MARRIAGE == 2, 1, 0),
    GP_GW_DELI  = GP_GW_DELI1+GP_GW_DELI2/7,
    
    # Early Warning Score. 
    GP_EARLYWARM = if_else(GP_EARLYWARM_1 == 1, 1, 
                   if_else(GP_EARLYWARM_2 == 1, 2, 
                   if_else(GP_EARLYWARM_3 == 1, 3, 
                   if_else(GP_EARLYWARM_4 == 1, 4, 
                   if_else(GP_EARLYWARM_5 == 1, 5, NA))))), 
    
    # Lab Tests.
    GP_URINEGLU1   = if_else(GP_URINEGLU1 == 0, 0, 1),
    GP_LEUCORRHEA1 = if_else(GP_LEUCORRHEA1 == 4, '3', GP_LEUCORRHEA1),
    
    # Pregnancy Disease.
    GP_STDG          = if_else(GP_STDG == 0, 0, 1), # 妊娠后性传播疾病
    GP_THYROIDG_down = if_else(GP_THYROIDG == 0, 0, 
                       if_else(GP_THYROIDG_1 == 0, 1, 0)), # 甲状腺疾病类型-甲减-new
    GP_THYROIDG_up   = if_else(GP_THYROIDG == 0, 0, 
                       if_else(GP_THYROIDG_1 == 1, 1, 0)), # 甲状腺疾病类型-甲亢-new
    GP_THYROIDG2     = if_else(is.na(GP_THYROIDG), NA, 
                       if_else(!is.na(GP_THYROIDG2), GP_THYROIDG2 %>% as.numeric(), 0)), # 诊断为甲状腺疾病，目前是否治疗
    GP_HYPERG        = if_else(is.na(GP_HYPERG), 1, GP_HYPERG %>% as.numeric()), # 是否诊断妊娠期高血压疾病
    GP_HYPERGTYP     = if_else(!is.na(GP_HYPERGTYP), GP_HYPERGTYP %>% as.numeric(), 
                       if_else(!is.na(GP_HYPERG), 0, 1)),# 妊娠期高血压类型
    GP_GDM_1         = if_else(!is.na(GP_GDM_1), GP_GDM_1 %>% as.numeric(), 
                       if_else(!is.na(GP_GDM), 0, NA)), # 妊娠糖尿病是否使用胰岛素
    GP_GDM_2         = if_else(!is.na(GP_GDM_2), GP_GDM_2 %>% as.numeric(), 
                       if_else(!is.na(GP_GDM), 0, NA)), # 妊娠糖尿病是否使用口服降糖药
    GP_GDM_3         = if_else(!is.na(GP_GDM_3), GP_GDM_3 %>% as.numeric(), 
                       if_else(!is.na(GP_GDM), 0, NA)), # 是否饮食及生活方式调整
    
    GP_PLACENTAPREVIA = if_else(GP_PLACENTAPREVIA == 0, 0, 1), # 是否合并前置胎盘
    GP_PLACENTA1 = if_else(GP_PLACENTA1 == 0, 0, 1), # 产前是否考虑胎盘粘连与植入
    
    # Pregnancy History.
    GP_GRAVIDITY      = if_else(GP_GRAVIDITY == 0, 0, 1), # 妊娠次数(包括本次妊娠)
    GP_TERMBIRTHS     = if_else(GP_TERMBIRTHS == 0, 0, 1), # 足月产次(本次妊娠之前的产次)
    GP_PRETERMBIRTHS	= if_else(GP_PRETERMBIRTHS == 0, 0,1), # 早产产次数
    GP_MISCARRIAGES 	= if_else(GP_MISCARRIAGES == 0, 0, 1), # 自然流产次数
    GP_ABORTIONS      = if_else(GP_ABORTIONS == 0, 0, 1), # 人工流产次数
    GP_ECTOPICPERG    = if_else(GP_ECTOPICPERG == 0, 0, 1), # 宫外孕次数
    GP_PRESTILLBIRTH  = if_else(GP_PRESTILLBIRTH == 0, 0, 1), # 死胎、死产次数
    GP_CSTIMES        = if_else(GP_CSTIMES == 0, 0, 1), # 剖宫产次数
    GP_LIVINGCHILD    = if_else(GP_LIVINGCHILD == 0, 0, 1), # 目前孩子数
    GP_PGDM	          = if_else(GP_PGDM == 0, 0, 1), # 孕前糖尿病
    
    # Diseases History.
    ## Meds
    GP_PGDM_1 = if_else(!is.na(GP_PGDM_1), GP_PGDM_1 %>% as.numeric(), 
                if_else(!is.na(GP_PGDM), 0, NA)), # 孕前糖尿病是否使用胰岛素
    GP_PGDM_2 = if_else(!is.na(GP_PGDM_2), GP_PGDM_2 %>% as.numeric(), 
                if_else(!is.na(GP_PGDM), 0, NA)), # 孕前糖尿病是否口服降糖药
    GP_HYPERM = if_else(!is.na(GP_HYPERM), GP_HYPERM %>% as.numeric(), 
                if_else(!is.na(GP_HYPERP), 0, NA)), # 孕前是否使用降压药物
    
    ## Diseases
    # 孕前心脏病
    GP_HEARTP = if_else(GP_HEARTP_0 == 1, 0, 
                # sign `NA` to missing value.
                if_else(GP_HEARTP_99 == 1, NA, 
                if_else(GP_HEARTP_999 == 1, NA, 1))), 
    # 孕前肾脏疾病
    GP_RENALP = if_else(GP_RENALP_0 == 1, 0, 
                # sign `NA` to missing value.
                if_else(GP_RENALP_99 == 1, NA, 
                if_else(GP_RENALP_999 == 1, NA, 1))), 
    # 孕前自身免疫性疾病
    GP_AIDP = if_else(GP_AIDP_0 == 1, 0, 
              # sign `NA` to missing value.
              if_else(GP_AIDP_99 == 1, NA, 
              if_else(GP_AIDP_999 == 1, NA, 1))), 
    # 孕前甲状腺疾病
    GP_THYROIDP_up   = if_else(GP_THYROIDP == 1, 1, 0), # 甲状腺疾病类型-甲亢-new
    GP_THYROIDP_down = if_else(GP_THYROIDP == 2, 1, 0), # 甲状腺疾病类型-甲减-new
    # 孕前贫血史
    GP_ANEMIAP = if_else(GP_ANEMIAP_0 == 1, 0, 
                 # sign `NA` to missing value.
                 if_else(GP_ANEMIAP_999 == 0, NA, 1)), 
    # 孕前血液病史
    GP_HEMATOP = if_else(GP_HEMATOP_0 == 1, 0, 
                 # sign `NA` to missing value.
                 if_else(GP_HEMATOP_99 == 1, NA, 1)), 
    # 孕前消化道疾病史
    GP_DIGESTP = if_else(GP_DIGESTP_0 == 1, 0, 
                 # sign `NA` to missing value.
                 if_else(GP_DIGESTP_999 == 1, NA, 1)), 
    # 孕前性传播疾病史
    GP_STDP    = if_else(GP_STDP_0 == 1, 0, 
                 # sign `NA` to missing value.
                 if_else(GP_STDP_999 == 1, NA, 1)), 
    # 过敏史
    GP_ALLERGP = if_else(GP_ALLERGP_0 == 1, 0, 
                 # sign `NA` to missing value.
                 if_else(GP_ALLERGP_99 == 1, NA, 1)),
    # 孕前妇科疾病
    GP_GYNECOP = if_else(GP_GYNECOP_0 == 1, 0, 
                 # sign `NA` to missing value.
                 if_else(GP_GYNECOP_99 == 1, NA, 
                 if_else(GP_GYNECOP_999 == 1, NA, 1)))
  )




## Select Vars from the First Trimester. ====
pred_vars <- df_var_ls %>% filter(Final_var_phase1 == 1) %>% .[['ELP_var']]
df_predictors <- df_predictors_raw %>% select(QT_CODE, all_of(pred_vars))



## Change the Data Format ====
df_predictors[-1] <- df_predictors[-1] %>% map(as.numeric)


## Remove Outliers. ----
# continuous var. 
# based on the criterion of `mean +- 3sd`.
pred_num_vars <- df_var_ls %>% filter(Final_var_phase1 == 1 & Var_class == 'Numeric') %>% .[['ELP_var']]
for (i in pred_num_vars) {
  # remove outliers.
  without_outlier <- df_predictors %>% select(all_of(i)) %>% remove_outlier()
  df_predictors[[i]] <- without_outlier %>% .[[1]]
  # print how many outliers were removed.
  print(without_outlier[[2]])
}




## Desc to Ensure the Data is Correct for Analysis. ====
df_predictors %>% skim


# Output. ================================================
# write_xlsx(df_predictors, './3_Analysis/1_Dataset/ELP Predictors_26.01.03.xlsx')
# write_xlsx(df_predictors, './3_Analysis/1_Dataset/ELP Predictors_26.01.09.xlsx')