# %%
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from sklearn.model_selection import train_test_split
from sklearn.ensemble import RandomForestClassifier
from sklearn.linear_model import Lasso, LassoCV



# %%
# read data.
df_imputed = pd.read_excel('./1_Dataset/Analysis Set_imputed_default_26.01.13.xlsx')



# %%
x_cols = df_imputed.columns[~df_imputed.columns.str.startswith(('QT_CODE', 'delphi', 'waos', 'MOAGE_DELI', 'GP_GW_DELI', 'GP_EARLYWARM'))]
X = df_imputed[x_cols]


y_cols = pd.Index(['delphi_previa', 'delphi_pas', 'delphi_spe', 'delphi_pph', 'waos_icu', 'waos_bt',
    'waos_trauma', 'delphi_lbw', 'delphi_ptb', 'delphi_cm', 'waos_nicu'])
Y = df_imputed[y_cols]




# %%
results = {}
for y_name in Y.columns:
    y = Y[y_name]

    rf = RandomForestClassifier(
        n_estimators=500,
        random_state=823,
        n_jobs=-1,
        class_weight="balanced"  # 推荐
    )

    rf.fit(X, y)

    imp_df = pd.DataFrame({
        "feature": X.columns,
        "importance": rf.feature_importances_
    })
    results[y_name] = imp_df




# %%
df_importance_raw = pd.concat(results.values(), axis=1)

col_idx = [0, 1, 3, 5, 7, 9, 11, 13, 15, 17, 19, 21]

df_importance = df_importance_raw.iloc[:, col_idx]
colname_fi = ["feature",
    "delphi_previa", "delphi_pas", "delphi_spe", "delphi_pph",
    "waos_icu", "waos_bt", "waos_trauma",
    "delphi_lbw", "delphi_ptb", "delphi_cm", "waos_nicu"
]
df_importance.columns = colname_fi

df_pred_all = pd.DataFrame()



# %%
# ver.1 
# choose var using '> mean importance'
for col in colname_fi[1:]:  # 跳过 feature
    mean_importance = df_importance[col].mean()

    df_pred_all[col] = np.where(
        df_importance[col] > mean_importance,
        df_importance["feature"],
        np.nan
    )


# %%
# ver.2 
# choose var with TOP 10 importance
for col in colname_fi[1:]:  # 跳过 feature

    # 1. 找到该 outcome 下 importance 前 10 的 feature 名
    top10_features = (
        df_importance
        .sort_values(col, ascending=False)
        .head(10)["feature"]
        .values
    )

    # 2. 如果 feature 在 top10 中 → 保留，否则 NA
    df_pred_all[col] = np.where(
        df_importance["feature"].isin(top10_features),
        df_importance["feature"],
        np.nan
    )


# %%
df_clean = df_pred_all.copy()

for col in df_clean.columns:
    values = df_clean[col].dropna().values
    df_clean[col] = pd.Series(
        list(values) + [np.nan] * (len(df_clean) - len(values))
    )

df_final = df_clean.loc[
    df_clean.notna().any(axis=1)
].reset_index(drop=True)


# %%
df_final.to_excel("./1_Dataset/RF_feature_importance_26.01.13.xlsx", index=False)

# %%
df_pred_all.to_excel('./1_Dataset/RF_feature_importance_raw_26.01.13.xlsx', index=False)

# %%
