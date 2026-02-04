# ================================================
# Title: Participants Selection
#
# Description:
# This script select participants for the analysis from the RAW ELP data.
# including those without any missing values
# 
# Steps: 
#   1. select all CAPO variables from the RAW ELP data, and form a new data set. 
#   2. rename & re-calculation.
#   3. remove participants with missing values. (choose completed cases)
#
# Input:
#   - './3_Analysis/1_Dataset/ELP data_2024.04.22.xlsx'
#
# Output:
#   - './3_Analysis/1_Dataset/outcome/ELP participants_26.01.03.xlsx'
#   - './3_Analysis/1_Dataset/outcome/ELP outcomes_26.01.03.xlsx'
#
# Author: Ruiheng Peng
# Last updated: 2026-01-03
# ================================================



library(readxl)
library(writexl)
library(tidyverse)
library(skimr)
source('./3_Analysis/0_support function.R')

df_raw <- read_excel('./3_Analysis/1_Dataset/Raw/ELP data_2024.04.22.xlsx', skip = 3)

# Input ================================================
# Select outcomes from raw data.
df_outcome_raw <- df_raw %>% select(
  QT_CODE,
  # maternal outcomes
  ## from delphi
  GP_HYPERG, 
  GP_HEMORRHAGEPOST, GP_HYPERG, GP_HYPERGTYP, GP_DVT, GP_AFE, 
  GP_PLACENTAPREVIA, GP_PLACENTA1, 
  ## from WAOS
  GP_MADEATH, GP_UTERINEAB, GP_ICU, GP_BLOODTRANSF, 
  GP_PERINEALTEAR, GP_PREMATURE2_1, GP_PREMATURE2, 
  
  # neonatal outcome.
  ## from delphi
  GP_BRWE, GP_BIRTHDEFECT, GP_BIRTHOUT, GP_GW_DELI1, 
  ## from WAOS
  GP_FETALDEALTH, GP_STILLBIRTH, 
  GP_BIRTHINJUR_0, GP_BIRTHINJUR_1, GP_BIRTHINJUR_2, GP_BIRTHINJUR_3, 
  GP_BIRTHINJUR_4, GP_BIRTHINJUR_5, GP_BIRTHINJUR_999, GP_BIRTHINJUROTH, 
  GP_NICUDAT, GP_APGAR5
)




# Preprocess ================================================
## Desc the Data Set to Find if There are Abnormal Values. ====
df_outcome_raw %>% skim
df_outcome_raw %>% select(-c('QT_CODE', 'GP_BIRTHINJUROTH')) %>% map(table)


## Set Non-Standard Missing Value to `NA`. ====
df_outcome_raw[df_outcome_raw == 999] <- NA
df_outcome_raw[df_outcome_raw == 99] <- NA


## Rename & Re-Calc Vars. ====
df_outcome <- df_outcome_raw %>% 
  transmute(
    QT_CODE, 
    # maternal outcomes.
    ## Delphi. 
    # `Postpartum Hemorrhage`
    delphi_pph = if_else(is.na(GP_HEMORRHAGEPOST), NA, 
                 if_else(GP_HEMORRHAGEPOST %in% c(1,2), 1, 0)),
    # `severe pre-eclampsia`
    delphi_spe = if_else(GP_HYPERGTYP %in% c(3, 4), 1, 
                 if_else(!is.na(GP_HYPERG), 0, NA)),
    # `Deep Vein Thrombosis`
    delphi_dvt = GP_DVT, 
    # `Amniotic Fluid Embolism`
    delphi_afe = GP_AFE, 
    # `Placenta Previa`
    delphi_previa = if_else(GP_PLACENTAPREVIA != 0, 1, 0),
    # `Morbidly Adherent Placenta`
    delphi_pas = if_else(GP_PLACENTA1 != 0, 1, 0),
    
    ## WAOS. 
    # `Maternal death`
    waos_madeath = GP_MADEATH, 
    # `Uterine rupture`
    waos_rupture = if_else(GP_UTERINEAB != 0, 1, 0),
    # `Maternal admission to ICU`
    waos_icu = GP_ICU, 
    # `Blood transfusion`
    waos_bt  = GP_BLOODTRANSF, 
    # `3º- or 4º-perineal tear`
    waos_peritear = if_else(is.na(GP_PERINEALTEAR), NA, 
                            if_else(GP_PERINEALTEAR %in% c(3,4), 1, 0)),
    
    # neonatal outcomes.
    ## Delphi.
    # `preterm birth`
    delphi_ptb = if_else(as.numeric(GP_GW_DELI1) < 37, 1, 0),
    # `low birth weight`
    delphi_lbw = if_else(as.numeric(GP_BRWE)<=2500, 1, 0),
    # `malformation`
    delphi_cm = if_else(is.na(GP_BIRTHDEFECT), 0, GP_BIRTHDEFECT %>% as.numeric()),
    
    ## WAOS.
    # `neonatal death`
    waos_neodeath = if_else(GP_BIRTHOUT == 2, 1, 
                    if_else(GP_FETALDEALTH == 1, 1, 
                    if_else(GP_STILLBIRTH == 1, 1, 0))),
    # `birth trauma`, 只有`GP_BIRTHINJUR_OTH`有记录产伤，其他有关产伤的变量全为0.
    # '缺失值'为0, 
    waos_trauma = if_else(!is.na(GP_BIRTHINJUROTH), 1, 0), 
    # `Admission to NICU >2,500 g & for > 24 hours†`
    waos_nicu = if_else(is.na(GP_NICUDAT), 0, 
                        if_else(GP_NICUDAT != 0, 1, 0)),
    # `5min APGAR`
    waos_apgar5 = if_else(as.numeric(GP_APGAR5) < 7, 1, 0)
  )

## Change the Data Class into `Numeric`
df_outcome[-1] <- df_outcome[-1] %>% map(as.numeric)

# Desc the Pre-processed Data.
df_outcome %>% skim



# Output ================================================
## Missing cleaned. ====
# missing rate after re-calc. mostly under 3%.
df_missing <- missing_rate_df(df_outcome)


## Data Set for the Outcomes. ====
ls_outcome <- list(outcome = df_outcome, missing = df_missing)
# write_xlsx(ls_outcome, './3_Analysis/1_Dataset/ELP Outcome_26.01.03.xlsx')


## Participants: Complete Cases. ====
df_participants <- df_outcome %>% filter(complete.cases(df_outcome)) %>% select(QT_CODE)
# write_xlsx(df_participants, './3_Analysis/1_Dataset/ELP Participants_26.01.03.xlsx')