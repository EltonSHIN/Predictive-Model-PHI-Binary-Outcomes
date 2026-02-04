# 
rate_by_group <- function(var1, var2) {
  table(var1, var2) %>% 
    matrix(2,5) %>% t %>% 
    as.data.frame %>% 
    transmute(rate = (V2/V1 * 100) %>% round(2) %>% paste0('%')) %>% t
}



# data desc
print_table_in_one <- function(var) {
  cls <-  var %>% table %>% names
  value <- var %>% table
  lbl <- paste0(' (', cls, ')', value, collapse = '; ')
  return(lbl)
}

print_desc_in_one <- function(var) {
  cls <- var %>%  quantile(na.rm = T) %>% names
  mean <- var %>% mean(na.rm = T) %>% round(2)
  sd <- var %>% sd(na.rm = T) %>% round(2)
  max <- var %>% max(na.rm = T) 
  min <- var %>% min(na.rm = T) 
  quantile <- var %>% quantile(na.rm = T)
  lbl <- paste0(' ', mean, ' (', sd, ')  /  min: ', min, '; max: ', max)
  return(lbl)
}


# calc missing rate of the dataframe.
missing_rate_df <- function(data) {
  missing_n <- colSums(is.na(data))
  missing_perc <- round(colSums(is.na(data))/nrow(data)*100, 2) %>% paste0(., '%')
  df.missing <- tibble(var = names(missing_n), 
                       missing = paste0(missing_n, ' (', missing_perc, ')'))
  return(df.missing)
}


# remove outliers based on `mean +- 5*sd`.
remove_outlier <- function(df_var) {
  var = df_var[[1]]
  mean = var %>% mean(na.rm = T)
  sd = var %>% sd(na.rm = T)
  upper = mean + 3*sd
  lower = mean - 3*sd
  var_without_outlier <- if_else(var > upper | var < lower, NA, var)
  
  # calc: how many data were removed?
  new_na <- is.na(var_without_outlier) %>% sum
  original_na <- is.na(var) %>% sum
  introduced_na <- new_na - original_na
  na.num <- paste0(introduced_na, ' NA were introduced to ', colnames(df_var))
  
  # output
  output <- list(var_without_outlier, na.num)
  
  return(output)
  
}


# ROC & PRC
binary_performance <- function(model, newdata, y_true) {  
  library(ggplot2)
  library(ROCR)
  library(pROC)
  
  y_prob <- predict(model, newdata = newdata, type = 'response')
  
  ## PRC (based on `pROC`)
  pred <- prediction(y_prob, y_true)
  perf_prc <- performance(pred, 'prec', 'rec')
  df_prc <- tibble(
    recall = perf_prc@x.values %>% unlist(), 
    precision = perf_prc@y.values %>% unlist()
  )
  # AUPRC
  perf_auprc <- performance(pred, 'aucpr')
  auprc <- perf_auprc@y.values[[1]]
  # PRC 95% CI (bootstrap)
  set.seed(823)
  bootstrap_auprc <- numeric(0)  # 用于存储有效 AUPRC
  for (i in 1:1000) {
    # resampling
    indices <- sample(seq_along(y_true), replace = TRUE)
    sampled_y_true <- y_true[indices]
    sampled_y_prob <- y_prob[indices]
    # 检查抽样后是否包含两个类别
    if (length(unique(sampled_y_true)) == 2) {
      pred_sampled <- prediction(sampled_y_prob, sampled_y_true)
      perf_sampled <- performance(pred_sampled, "aucpr")
      bootstrap_auprc <- c(bootstrap_auprc, perf_sampled@y.values[[1]])
    }
  }
  auprc_ci <- quantile(bootstrap_auprc, probs = c(0.025, 0.975))
  # PRC plot
  auprc_text <- paste0('AUPRC: ', round(auprc, 2), 
                       ' (95% CI: ', round(auprc_ci[1], 2), '-', round(auprc_ci[2], 2), ')')
  p_prc <- df_prc %>%
    ggplot(mapping = aes(x = recall, y = precision)) +
    geom_line(color = '#3b8188', linewidth = 1) +
    geom_abline(slope = -1, intercept = 1, linetype = 'dashed', color = 'gray') +
    annotate('text', x = 0.25, y = 0.1, label = auprc_text, size = 4) +
    theme_minimal() +
    xlim(0, 1) +
    ylim(0, 1) +
    labs(x = 'Recall', y = 'Precision')
  
  ## ROC (based on `pROC` and `ROCR`)
  roc_obj <- roc(y_true, y_prob)
  perf_auc <- performance(pred, 'sens', 'spec')
  df_roc <- tibble(`1-spec` = 1-perf_auc@x.values %>% unlist(), 
                   sens = perf_auc@y.values %>% unlist(), 
                   cutoff = perf_auc@alpha.values %>% unlist())
  # AUROC
  auroc <- auc(roc_obj)
  # ROC 95% CI
  roc_ci <- ci.auc(roc_obj)
  # ROC plot
  auroc_text <- paste0('AUROC: ', round(auroc, 2), 
                       ' (95% CI: ', round(roc_ci[1], 2), '-', round(roc_ci[3], 2), ')')
  p_roc <- df_roc %>% ggplot(mapping = aes(x = `1-spec`, y = sens))+
    geom_line(color = '#e57e29', linewidth = 1)+
    geom_abline(slope = 1, intercept = 0, linetype = 'dashed', color = 'gray')+
    annotate('text', x = 0.75, y = 0.1, label = auroc_text, size = 4)+
    theme_bw()+
    xlim(0,1)+
    ylim(0,1)+
    labs(x = '1-Specificity', 
         y = 'Sensitivity')+
    theme(panel.grid = element_blank(), 
          axis.text = element_text(size = 12), 
          axis.text.y = element_text(angle = 90, margin = margin(r = 8), hjust = 0.5),
          axis.text.x = element_text(margin = margin(t = 10)),
          axis.title = element_text(size = 12), 
          axis.title.y = element_text(margin = margin(r = 20)), 
          axis.title.x = element_text(margin = margin(t = 20)), 
          panel.border = element_rect(size = 1), 
          plot.margin = margin(l = 5, r = 30, b = -10, t = 35))+
    coord_fixed(ratio = 5/9)
  
  ## Best cutoff (Youden index)
  df_cutoff <- tibble(cutoff = roc_obj$thresholds,
                      sensitivity = roc_obj$sensitivities,
                      specificity = roc_obj$specificities) %>%
    mutate(yoden = sensitivity + specificity - 1)
  best_cutoff <- df_cutoff$cutoff[which.max(df_cutoff$yoden)]
  y_pred <- if_else(y_prob >= best_cutoff, 1, 0)
  
  ## Output
  output <- list(
    y_prob = y_prob,
    best_cutoff = best_cutoff,
    y_pred_yoden = y_pred,
    roc_plot = p_roc,
    auroc = auroc,
    auroc_ci = roc_ci,
    prc_plot = p_prc,
    auprc = auprc,
    auprc_ci = auprc_ci
  )
  
  return(output)
}


# round up to 0.1
# define where to put the `legend` in `DCA plot` automatically.
round_up <- function(x) {
  ceiling(x * 10) / 10
}
