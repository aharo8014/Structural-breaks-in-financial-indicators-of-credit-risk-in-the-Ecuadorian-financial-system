############################################################
# 0. Packages
############################################################

packages <- c(
  "tidyverse", "lubridate", "strucchange",
  "MSwM", "glmnet", "ranger", "xgboost",
  "pROC", "caret", "scales"
)

installed <- rownames(installed.packages())
for (p in packages) {
  if (!p %in% installed) install.packages(p)
}
invisible(lapply(packages, library, character.only = TRUE))


############################################################
# 1. Inspect raw data
# Assumes your data frame is called: data
# Expected columns: "Indicador", "Cooperativa", "Fecha", "Valor"
############################################################

glimpse(data)
names(data)


############################################################
# 2. Long-to-wide transformation and indicator renaming
############################################################

# Map Spanish indicator labels to English variable names
indicator_map <- c(
  "ACTIVOS IMPRODUCTIVOS NETOS / TOTAL ACTIVOS"                  = "nonproductive_assets_ratio",
  "ACTIVOS PRODUCTIVOS / TOTAL ACTIVOS"                          = "productive_assets_ratio",
  "MOROSIDAD DE LA CARTERA DE CONSUMO"                           = "npl_consumption",
  "MOROSIDAD DE LA CARTERA DE MICROCREDITO"                      = "npl_microcredit",
  "MOROSIDAD DE LA CARTERA TOTAL"                                = "npl_total",
  "COBERTURA DE LA CARTERA PROBLEMÁTICA"                         = "coverage_problem_loans",
  "RESULTADOS DEL EJERCICIO / PATRIMONIO PROMEDIO"               = "roe",
  "RESULTADOS DEL EJERCICIO / ACTIVO PROMEDIO"                   = "roa",
  "CARTERA BRUTA / (DEPOSITOS A LA VISTA + DEPOSITOS A PLAZO)"   = "loan_to_deposit_ratio",
  "MARGEN DE INTERMEDIACIÓN ESTIMADO / ACTIVO PROMEDIO"          = "net_interest_margin",
  "CARTERAS DE CREDITOS REFINANCIADAS"                          = "refinanced_portfolio",
  "CARTERAS DE CREDITOS REESTRUCTURADAS"                        = "restructured_portfolio",
  "FONDOS DISPONIBLES / TOTAL DEPOSITOS A CORTO PLAZO"           = "short_term_liquidity_ratio",
  "CARTERA IMPRODUCTIVA DESCUBIERTA / (PATRIMONIO + RESULTADOS)" = "uncovered_nonprod_to_equity",
  "CARTERA IMPRODUCTIVA / PATRIMONIO (DIC)"                      = "nonprod_loans_to_equity",
  "INDICE DE CAPITALIZACION NETO: FK / FI"                       = "net_capital_adequacy_index"
)

# Create wide-format panel: one row per Coop–Date, columns = indicators
df <- data %>%
  dplyr::mutate(
    Date = as.Date(Date),
    Coop = as.factor(Coop),
    indicator_raw = stringr::str_squish(as.character(Indicador))
  ) %>%
  dplyr::mutate(
    indicator_en = dplyr::recode(indicator_raw, !!!indicator_map)
  ) %>%
  dplyr::filter(!is.na(indicator_en)) %>%
  dplyr::select(Date, Coop, indicator_en, Valor) %>%
  tidyr::pivot_wider(
    names_from  = indicator_en,
    values_from = Valor
  ) %>%
  dplyr::arrange(Date, Coop)

str(df)
view(df)

############################################################
# 3. Descriptive statistics and missing values
############################################################

summary(df)

df_na <- df %>%
  dplyr::summarise(across(where(is.numeric), ~ mean(is.na(.x)))) %>%
  tidyr::pivot_longer(everything(),
                      names_to = "variable",
                      values_to = "prop_na") %>%
  dplyr::arrange(desc(prop_na))

print(df_na)


############################################################
# 4. System-level aggregation (simple average over cooperatives)
############################################################

df_sys <- df %>%
  dplyr::group_by(Date) %>%
  dplyr::summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE))) %>%
  dplyr::ungroup() %>%
  dplyr::arrange(Date) %>%
  dplyr::mutate(t = dplyr::row_number())

glimpse(df_sys)


############################################################
# 5. Plot system-wide NPL (total portfolio)
############################################################

ggplot(df_sys, aes(x = Date, y = npl_total)) +
  geom_line() +
  theme_minimal() +
  labs(
    title = "Non-performing loans (NPL) – System-wide total portfolio",
    x = "Date",
    y = "NPL ratio (total portfolio)"
  )


############################################################
# 6. Structural breaks (Bai & Perron) in system-wide NPL
############################################################
############################################################
# 6. Structural breaks (Bai & Perron) in system-wide NPL
############################################################

# 1) Estimate Bai & Perron breakpoints
bp_npl <- strucchange::breakpoints(npl_total ~ 1, data = df_sys)

# 2) Extract RSS for m = 0,1,2,... from the summary object
bp_sum  <- summary(bp_npl)
RSS_vec <- bp_sum$RSS              # this must be a numeric vector
print(RSS_vec)

# Number of observations
n_obs <- nrow(df_sys)

# 3) Compute BIC manually:
#    m = number of breaks, k = number of segments = m + 1
m_vec <- 0:(length(RSS_vec) - 1)
k_vec <- m_vec + 1

BIC_vec <- n_obs * log(RSS_vec / n_obs) + k_vec * log(n_obs)

# Inspect criteria for each m
crit_table <- cbind(m = m_vec, RSS = RSS_vec, BIC = BIC_vec)
print(crit_table)

# 4) Optimal number of breaks m*
m_opt <- m_vec[which.min(BIC_vec)]
m_opt

# 5) Refit model with optimal number of breaks (if any)
if (m_opt < 1) {
  message("BIC selected 0 breaks; using no breakpoints.")
  bp_npl_opt   <- bp_npl
  break_points <- integer(0)
  break_dates  <- as.Date(character(0))
} else {
  bp_npl_opt   <- strucchange::breakpoints(
    npl_total ~ 1,
    data   = df_sys,
    breaks = m_opt
  )
  break_points <- bp_npl_opt$breakpoints
  break_dates  <- df_sys$Date[break_points]
}

summary(bp_npl_opt)

# 6) Plot NPL with structural breaks
p_npl_breaks <- ggplot(df_sys, aes(x = Date, y = npl_total)) +
  geom_line() +
  theme_minimal() +
  labs(
    title = "Structural breaks in system-wide NPL ratio (Bai & Perron)",
    x = "Date",
    y = "NPL ratio (total portfolio)"
  )

if (length(break_dates) > 0) {
  p_npl_breaks <- p_npl_breaks +
    geom_vline(xintercept = break_dates,
               linetype   = "dashed",
               colour     = "red")
}

print(p_npl_breaks)

############################################################
# 7. Regime assignment based on Bai–Perron breakpoints
############################################################

if (length(break_points) > 0) {
  df_sys <- df_sys %>%
    dplyr::mutate(
      bp_regime = cut(
        t,
        breaks = c(0, break_points, Inf),
        labels = paste0("Regime ", 1:(length(break_points) + 1))
      )
    )
} else {
  df_sys <- df_sys %>%
    dplyr::mutate(bp_regime = factor("Regime 1"))
}

ggplot(df_sys, aes(x = Date, y = npl_total, color = bp_regime)) +
  geom_line(size = 1) +
  theme_minimal() +
  labs(
    title = "System-wide NPL ratio by structural break regimes",
    x = "Date",
    y = "NPL ratio (total portfolio)",
    color = "Bai–Perron regime"
  )


############################################################
# 8. Markov-Switching model on system-wide NPL
############################################################

library(MSwM)

# Work only with rows where npl_total is not NA
df_sys_msm <- df_sys %>%
  dplyr::filter(!is.na(npl_total)) %>%
  dplyr::arrange(Date)

# Baseline OLS model (intercept only)
ols_npl <- lm(npl_total ~ 1, data = df_sys_msm)

# sw: one entry per coefficient + 1 for the variance
sw_vec <- rep(TRUE, length(coef(ols_npl)) + 1)

# 2-regime Markov-Switching model with no AR lags
msm_npl <- msmFit(
  object = ols_npl,
  k      = 2,
  p      = 0,
  sw     = sw_vec
)

summary(msm_npl)

# Filtered regime probabilities (align lengths: drop initial state row if needed)
smo <- msm_npl@Fit@smoProb

n_dates <- nrow(df_sys_msm)
n_smo   <- nrow(smo)

if (n_smo == n_dates + 1) {
  # Drop the first row (initial state) to match the time series length
  smo <- smo[-1, , drop = FALSE]
}

if (nrow(smo) != n_dates) {
  stop("Length mismatch between dates and smoothed probabilities even after adjustment.")
}

prob_regime <- data.frame(
  Date    = df_sys_msm$Date,
  Regime1 = smo[, 1],
  Regime2 = smo[, 2]
)

ggplot(prob_regime, aes(x = Date, y = Regime2)) +
  geom_line() +
  theme_minimal() +
  labs(
    title = "Filtered probability of Regime 2 (Markov-Switching)",
    x = "Date",
    y = "Probability of Regime 2"
  )

############################################################
# 9. Correlation matrix of system-wide indicators
############################################################

df_sys_num <- df_sys %>%
  dplyr::select(where(is.numeric)) %>%
  dplyr::select(-t)

cor_mat <- cor(df_sys_num, use = "pairwise.complete.obs")

cor_df <- as.data.frame(as.table(cor_mat))
names(cor_df) <- c("var1", "var2", "correlation")

ggplot(cor_df, aes(var1, var2, fill = correlation)) +
  geom_tile() +
  scale_fill_gradient2(low = "red", high = "blue", mid = "white",
                       limits = c(-1, 1)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(
    title = "Correlation matrix – System-wide financial indicators",
    x = "",
    y = ""
  )

cor_df
############################################################
# 10. Machine Learning setup (coop-level)
#     Target: high NPL based on total NPL ratio
############################################################

npl_threshold <- quantile(df$npl_total, 0.75, na.rm = TRUE)
npl_threshold

df_ml <- df %>%
  dplyr::mutate(
    high_npl = dplyr::if_else(npl_total >= npl_threshold, 1L, 0L)
  ) %>%
  tidyr::drop_na()

df_ml$high_npl <- factor(df_ml$high_npl, levels = c(0, 1))

table(df_ml$high_npl)


############################################################
# 11. Train/test split
############################################################

set.seed(123)
train_idx <- caret::createDataPartition(df_ml$high_npl, p = 0.7, list = FALSE)
train <- df_ml[train_idx, ]
test  <- df_ml[-train_idx, ]

x_train <- train %>%
  dplyr::select(-Date, -Coop, -high_npl) %>%
  as.matrix()

x_test <- test %>%
  dplyr::select(-Date, -Coop, -high_npl) %>%
  as.matrix()

y_train <- train$high_npl
y_test  <- test$high_npl

y_train_num <- as.numeric(as.character(y_train))
y_test_num  <- as.numeric(as.character(y_test))


############################################################
# 12. Model 1: Lasso logistic regression (glmnet)
############################################################

set.seed(123)
cv_lasso <- glmnet::cv.glmnet(
  x_train, y_train_num,
  family = "binomial",
  alpha  = 1,
  nfolds = 5
)

plot(cv_lasso)

best_lambda <- cv_lasso$lambda.min
best_lambda

lasso_model <- glmnet(
  x_train, y_train_num,
  family = "binomial",
  alpha  = 1,
  lambda = best_lambda
)

pred_lasso_prob <- predict(lasso_model, newx = x_test, type = "response")
roc_lasso <- pROC::roc(response = y_test_num,
                       predictor = as.numeric(pred_lasso_prob))
auc_lasso <- pROC::auc(roc_lasso)
auc_lasso

plot(roc_lasso,
     main = paste("ROC – Lasso (AUC =", round(auc_lasso, 3), ")"))


############################################################
# 13. Model 2: Random Forest (ranger)
############################################################

set.seed(123)
rf_model <- ranger::ranger(
  high_npl ~ .,
  data        = train %>% dplyr::select(-Date, -Coop),
  probability = TRUE,
  importance  = "impurity"
)

rf_pred <- predict(rf_model, data = test %>% dplyr::select(-Date, -Coop))
rf_prob <- rf_pred$predictions[, "1"]

roc_rf <- pROC::roc(response = y_test_num, predictor = rf_prob)
auc_rf <- pROC::auc(roc_rf)
auc_rf

plot(roc_rf,
     main = paste("ROC – Random Forest (AUC =", round(auc_rf, 3), ")"))

imp_rf <- data.frame(
  variable   = names(rf_model$variable.importance),
  importance = rf_model$variable.importance
) %>%
  dplyr::arrange(desc(importance))

ggplot(imp_rf[1:min(15, nrow(imp_rf)), ],
       aes(x = reorder(variable, importance), y = importance)) +
  geom_col() +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Variable importance – Random Forest",
    x = "Indicator",
    y = "Importance (impurity)"
  )
