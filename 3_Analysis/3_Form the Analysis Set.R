# ================================================
# Title: Form the Analysis Set
#
# Description:
# This script is rather simple, just to join the `df_participants`, `df_outcomes`, `df_predictors` together. 
# 
# Steps: 
#   1. input three data sets, which by my way is to simply source the previous 2 R files.
#   2. left join them together.
#   
#
# Input:
#   - './3_Analysis/1_Participants & Outcome Selection.R'
#   - './3_Analysis/2_Predictor Selection.R'
#
# Output:
#   - './3_Analysis/1_Dataset/Analysis Set_26.01.09.xlsx'
#
# Author: Ruiheng Peng
# Last updated: 2026-01-09
# ================================================


source('./3_Analysis/1_Participants & Outcome Selection.R')
source('./3_Analysis/2_Predictor Selection.R')

df_ana <- df_participants %>% 
  left_join(df_outcome, by = 'QT_CODE') %>% 
  left_join(df_predictors, by = 'QT_CODE')

write_xlsx(df_ana, './3_Analysis/1_Dataset/Analysis Set_26.01.09.xlsx')
