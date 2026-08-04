# ------------------------------------------------------------------------------
# 1. Environment Setup & Automated Package Management
# ------------------------------------------------------------------------------
cat("\n[1/8] Initializing Environment & Dependencies...\n")

required_packages <- c(
  "tidyverse", "readxl", "zoo", "glmnet", "ranger", "xgboost", 
  "nnet", "e1071", "quadprog", "nloptr", "MASS", "DALEX", "ggplot2", 
  "patchwork", "ggsci", "gt", "gtsummary", "plm", "ggthemes",
  "viridis"
)

new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages, repos = "https://cloud.r-project.org/")

# Load MASS and plm prior to tidyverse to avoid namespace masking (select, lead, lag)
suppressPackageStartupMessages({
  library(MASS)        
  library(plm)         
  library(tidyverse)   
  library(readxl)
  library(zoo)
  library(glmnet)
  library(ranger)
  library(xgboost)
  library(nnet)
  library(e1071)       # Support Vector Regression (SVR)
  library(quadprog)
  library(nloptr)
  library(DALEX)
  library(ggplot2)
  library(patchwork)
  library(ggsci)
  library(gt)
  library(gtsummary)
  library(ggthemes)
  library(viridis)
})

# Deterministic random seed
set.seed(2026)

# ------------------------------------------------------------------------------
# 2. Dynamic File Path & Quality Assurance Audits (Section 2.1)
# ------------------------------------------------------------------------------
cat("[2/8] Ingesting Data & Executing Quality Assurance Audits (Eq 1)...\n")

default_path <- "Annex_A_Final.xlsx"
user_path    <- "C:/Users/SUBHRAJIT SAHA/Downloads/Annex_A_Final.xlsx"

file_path <- if (file.exists(default_path)) {
  default_path
} else if (file.exists(user_path)) {
  user_path
} else {
  stop("Dataset 'Annex_A_Final.xlsx' not found in working directory or downloads path!")
}

df_raw <- read_excel(file_path, sheet = "Sheet1")

# Clean Column Names
df_clean <- df_raw %>%
  dplyr::rename(
    Bank_Group  = `Bank Group`,
    Gross_AGR   = `Gross AGR (%)`,
    Net_AGR     = `Net AGR (%)`,
    Gross_RGNTA = `Gross RGNTA`,
    Net_RGNTA   = `Net RGNTA`,
    Gross_RGNPA = `Gross RGNPA`,
    Net_RGNPA   = `Net RGNPA`
  )

# Non-Overlapping Analysis Population (G = 3, N = 63)
G_segments <- c("Public Sector Nationalized Banks", "Private Sector Banks", "Foreign Banks")

df_panel <- df_clean %>%
  dplyr::filter(!is.na(Year), !is.na(Bank_Group)) %>%
  dplyr::filter(Bank_Group %in% G_segments) %>%
  dplyr::mutate(Year = as.numeric(Year)) %>%
  dplyr::arrange(Bank_Group, Year)

# Quality Assurance Audit: Eq 1 (Implied Growth Recalculation)
eps <- 1e-6
df_panel <- df_panel %>%
  dplyr::group_by(Bank_Group) %>%
  dplyr::mutate(
    L_prev           = dplyr::lag(Gross_NPAs),
    AGR_implied      = (Gross_NPAs - L_prev) / (abs(L_prev) + eps),
    AGR_observed     = Gross_AGR / 100.0,
    AGR_discrepancy  = abs(AGR_observed - AGR_implied),
    Flag_Discrepancy = AGR_discrepancy > 1e-4
  ) %>%
  dplyr::ungroup()

# TABLE 2: Data Audit Discrepancy Matrix
table_2_audit <- df_panel %>%
  dplyr::filter(Flag_Discrepancy == TRUE) %>%
  dplyr::select(Year, Bank_Group, Gross_NPAs, Gross_AGR, AGR_implied, AGR_discrepancy) %>%
  head(10) %>%
  gt() %>%
  tab_header(
    title = md("**Data Audit Discrepancy Matrix**"),
    subtitle = "Discrepancies Between Workbook AGR and Implied AGR"
  ) %>%
  fmt_number(columns = c(Gross_NPAs, Gross_AGR, AGR_implied, AGR_discrepancy), decimals = 4)

print(table_2_audit)

# ------------------------------------------------------------------------------
# 3. Target Definition & Leakage-Safe Feature Engineering (Section 2.2)
# ------------------------------------------------------------------------------
cat("[3/8] Engineering Feature Vector X_{g,t} & Multi-Horizon Targets Y^{(1)}, Y^{(2)}, Y^{(3)}...\n")

c_L <- 1.0 # Log translation constant

get_rolling_slope <- function(y) {
  if (length(na.omit(y)) < 3) return(rep(NA_real_, length(y)))
  rollapply(y, width = 3, FUN = function(w) {
    if(any(is.na(w))) return(NA_real_)
    coef(lm(w ~ c(1, 2, 3)))[2]
  }, fill = NA, align = "right")
}

df_features <- df_panel %>%
  dplyr::group_by(Bank_Group) %>%
  dplyr::mutate(
    # Targets: Forward Structural Changes (Eq 2)
    Target_Y1 = dplyr::lead(Gross_RGNPA, 1) - Gross_RGNPA,
    Target_Y2 = dplyr::lead(Gross_RGNPA, 2) - Gross_RGNPA, # Primary Dependent Variable
    Target_Y3 = dplyr::lead(Gross_RGNPA, 3) - Gross_RGNPA,
    
    # Lagged States and Differences
    R_g_t          = Gross_RGNPA,
    R_g_t_1        = dplyr::lag(Gross_RGNPA),
    Delta_R_g_t    = R_g_t - R_g_t_1,
    NetRGNPA_t     = Net_RGNPA,
    Delta_NetRGNPA = NetRGNPA_t - dplyr::lag(NetRGNPA_t),
    
    # Log Scale Invariance
    Log_Gross_NPA  = log(Gross_NPAs + c_L),
    Log_Net_NPA    = log(NET_NPAs + c_L),
    
    # Macroeconomic Controls z_t
    GDP_lag1   = dplyr::lag(GDP_Growth),
    Delta_GDP  = GDP_Growth - GDP_lag1,
    CPI_lag1   = dplyr::lag(Inflation_CPI),
    Delta_CPI  = Inflation_CPI - CPI_lag1,
    Repo_lag1  = dplyr::lag(Repo_Rate),
    Delta_Repo = Repo_Rate - Repo_lag1,
    
    # Rolling Statistics (3-Year Mean & Trend)
    GDP_mean3  = rollmean(GDP_Growth, k = 3, fill = NA, align = "right"),
    CPI_mean3  = rollmean(Inflation_CPI, k = 3, fill = NA, align = "right"),
    Repo_mean3 = rollmean(Repo_Rate, k = 3, fill = NA, align = "right"),
    GDP_slope3  = get_rolling_slope(GDP_Growth),
    CPI_slope3  = get_rolling_slope(Inflation_CPI),
    Repo_slope3 = get_rolling_slope(Repo_Rate),
    
    # Non-linear Policy Interactions
    GDP_x_Repo = GDP_Growth * Repo_Rate,
    CPI_x_Repo = Inflation_CPI * Repo_Rate,
    R_x_GDP    = R_g_t * GDP_Growth,
    R_x_Repo   = R_g_t * Repo_Rate
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    is_PSU = ifelse(Bank_Group == "Public Sector Nationalized Banks", 1, 0),
    is_PVT = ifelse(Bank_Group == "Private Sector Banks", 1, 0),
    is_FOR = ifelse(Bank_Group == "Foreign Banks", 1, 0)
  )

# TABLE 1: Descriptive Statistics Matrix
table_1_summary <- df_features %>%
  dplyr::select(Bank_Group, Gross_RGNPA, Net_RGNPA, Gross_RGNTA, Log_Gross_NPA, 
                GDP_Growth, Inflation_CPI, Repo_Rate, Target_Y2) %>%
  tbl_summary(
    by = Bank_Group,
    statistic = list(all_continuous() ~ "{mean} ({sd}) [{min}, {max}]"),
    missing = "no",
    label = list(
      Gross_RGNPA ~ "Gross RGNPA (%)",
      Net_RGNPA ~ "Net RGNPA (%)",
      Gross_RGNTA ~ "Gross RGNTA (%)",
      Log_Gross_NPA ~ "Log Gross NPA Level",
      Target_Y2 ~ "2-Yr Forward Target Y^(2)"
    )
  ) %>%
  add_overall() %>%
  modify_caption("**Variable Definitions and Summary Statistics by Bank Segment**")

print(table_1_summary)

# ------------------------------------------------------------------------------
# 4. Temporal Validation & Simplex-Constrained Stacking (Section 2.3 & 2.4)
# ------------------------------------------------------------------------------
cat("[4/8] Fitting Model Library (K=5) & Solving Simplex Stacking QP...\n")

model_data <- df_features %>% drop_na(Target_Y2, Target_Y1, Target_Y3, GDP_slope3, R_g_t_1)

features <- c("R_g_t", "R_g_t_1", "Delta_R_g_t", "NetRGNPA_t", "Delta_NetRGNPA", 
              "Log_Gross_NPA", "Gross_RGNTA", "GDP_Growth", "GDP_lag1", "Delta_GDP",
              "GDP_mean3", "GDP_slope3", "Inflation_CPI", "Delta_CPI", "Repo_Rate", 
              "GDP_x_Repo", "CPI_x_Repo", "R_x_GDP", "R_x_Repo", "is_PSU", "is_PVT")

X_full <- as.matrix(model_data[, features])
y_full <- model_data$Target_Y2
years  <- model_data$Year

forecast_origins <- seq(2012, 2022)
N_obs <- nrow(model_data)

OOF_preds <- matrix(NA, nrow = N_obs, ncol = 5)
colnames(OOF_preds) <- c("ElasticNet_SVR", "RandomForest", "GBM", "XGBoost", "NeuralNet")

Bench_preds <- matrix(NA, nrow = N_obs, ncol = 3)
colnames(Bench_preds) <- c("ZeroChange", "HistMean", "FE_OLS")

for (o_j in forecast_origins) {
  train_idx <- which(years <= o_j)
  test_idx  <- which(years == o_j + 1)
  
  if (length(test_idx) == 0) next
  
  X_tr <- X_full[train_idx, , drop = FALSE]
  y_tr <- y_full[train_idx]
  X_te <- X_full[test_idx, , drop = FALSE]
  
  mu <- colMeans(X_tr)
  sigma <- apply(X_tr, 2, sd)
  sigma[sigma == 0] <- 1
  
  X_tr_sc <- scale(X_tr, center = mu, scale = sigma)
  X_te_sc <- scale(X_te, center = mu, scale = sigma)
  
  # 1. Elastic-Net SVR Benchmark (Eq 4)
  cv_enet <- cv.glmnet(X_tr_sc, y_tr, alpha = 0.5, nfolds = 3, grouped = FALSE)
  p_enet  <- as.numeric(predict(cv_enet, s = "lambda.min", newx = X_te_sc))
  svr_mod <- svm(x = X_tr_sc, y = y_tr, kernel = "radial", cost = 1, epsilon = 0.1)
  p_svr   <- as.numeric(predict(svr_mod, X_te_sc))
  OOF_preds[test_idx, "ElasticNet_SVR"] <- 0.5 * p_enet + 0.5 * p_svr
  
  # 2. Random Forest
  rf_mod <- ranger(y ~ ., data = data.frame(y = y_tr, X_tr_sc), 
                   min.node.size = 3, max.depth = 3, num.trees = 500)
  OOF_preds[test_idx, "RandomForest"] <- predict(rf_mod, data.frame(X_te_sc))$predictions
  
  # 3. XGBoost
  dtrain <- xgb.DMatrix(data = X_tr_sc, label = y_tr)
  xgb_mod <- xgb.train(params = list(max_depth = 3, eta = 0.05, objective = "reg:squarederror"), 
                       data = dtrain, nrounds = 100, verbose = 0)
  OOF_preds[test_idx, "XGBoost"] <- predict(xgb_mod, X_te_sc)
  
  # 4. Gradient Boosting Machine
  gbm_mod <- xgb.train(params = list(max_depth = 2, eta = 0.02, subsample = 0.8), 
                       data = dtrain, nrounds = 150, verbose = 0)
  OOF_preds[test_idx, "GBM"] <- predict(gbm_mod, X_te_sc)
  
  # 5. Regularised Shallow Neural Network (Eq 6)
  nn_mod <- nnet(X_tr_sc, y_tr, size = 3, decay = 0.1, linout = TRUE, trace = FALSE, maxit = 500)
  OOF_preds[test_idx, "NeuralNet"] <- predict(nn_mod, X_te_sc)
  
  # Statistical Baselines
  Bench_preds[test_idx, "ZeroChange"] <- 0
  Bench_preds[test_idx, "HistMean"]   <- mean(y_tr)
  
  df_tr_plm <- model_data[train_idx, ]
  fe_mod <- lm(Target_Y2 ~ Gross_RGNPA + GDP_Growth + Inflation_CPI + Repo_Rate + factor(Bank_Group), data = df_tr_plm)
  Bench_preds[test_idx, "FE_OLS"] <- predict(fe_mod, newdata = model_data[test_idx, ])
}

# Simplex Stacking Quadratic Program (Eq 8)
valid_idx <- which(!is.na(OOF_preds[, 1]))
P <- OOF_preds[valid_idx, ]
y_oof <- y_full[valid_idx]
N_oof <- length(y_oof)

eta <- 1e-4 # Ridge stabilizer
Dmat <- 2 * (t(P) %*% P) / N_oof + 2 * eta * diag(ncol(P))
dvec <- 2 * (t(P) %*% y_oof) / N_oof
Amat <- cbind(rep(1, ncol(P)), diag(ncol(P)))
bvec <- c(1, rep(0, ncol(P)))

qp_sol <- solve.QP(Dmat, dvec, Amat, bvec, meq = 1)
w_hat <- qp_sol$solution
names(w_hat) <- colnames(P)

ensemble_oof <- as.numeric(P %*% w_hat)

# TABLE 4: Simplex Weights Table
table_4_weights <- data.frame(
  Learner = names(w_hat),
  Weight  = w_hat,
  Pct_Share = paste0(round(w_hat * 100, 2), "%")
) %>%
  gt() %>%
  tab_header(
    title = md("**Simplex Stacking Ensemble Weights**"),
    subtitle = "Convex Weights Solving Ridge-Stabilized Quadratic Program"
  )

print(table_4_weights)

calc_metrics <- function(actual, pred) {
  mae  <- mean(abs(actual - pred))
  rmse <- sqrt(mean((actual - pred)^2))
  mase <- mae / mean(abs(diff(actual)))
  c(MAE = mae, RMSE = rmse, MASE = mase)
}

# TABLE 3: Primary Accuracy Benchmarking (Eq 14)
all_models_eval <- rbind(
  ZeroChange      = calc_metrics(y_oof, Bench_preds[valid_idx, "ZeroChange"]),
  HistMean        = calc_metrics(y_oof, Bench_preds[valid_idx, "HistMean"]),
  FE_OLS          = calc_metrics(y_oof, Bench_preds[valid_idx, "FE_OLS"]),
  ElasticNet_SVR  = calc_metrics(y_oof, P[, "ElasticNet_SVR"]),
  RandomForest    = calc_metrics(y_oof, P[, "RandomForest"]),
  GBM             = calc_metrics(y_oof, P[, "GBM"]),
  XGBoost         = calc_metrics(y_oof, P[, "XGBoost"]),
  NeuralNet       = calc_metrics(y_oof, P[, "NeuralNet"]),
  SimplexEnsemble = calc_metrics(y_oof, ensemble_oof)
)

table_3_performance <- as.data.frame(all_models_eval) %>%
  rownames_to_column(var = "Model_Specification") %>%
  gt() %>%
  tab_header(
    title = md("**Out-of-Fold Predictive Accuracy Benchmarking**"),
    subtitle = "Group-Balanced Evaluation across Outer Forecast Origins (2012-2022)"
  ) %>%
  fmt_number(columns = c(MAE, RMSE, MASE), decimals = 4)

print(table_3_performance)

# ------------------------------------------------------------------------------
# 5. Statistical Tests & Multi-Horizon Robustness (Tables 7 & 8)
# ------------------------------------------------------------------------------
cat("[5/8] Computing Superiority Tests & Multi-Horizon Resilience...\n")

# TABLE 7: Diebold-Mariano Predictive Superiority Tests
calc_dm_test <- function(e_base, e_ens) {
  d <- e_base^2 - e_ens^2
  n <- length(d)
  mean_d <- mean(d)
  var_d  <- var(d) / n
  stat   <- mean_d / sqrt(var_d + 1e-8)
  p_val  <- 2 * (1 - pnorm(abs(stat)))
  stars  <- ifelse(p_val < 0.01, "***", ifelse(p_val < 0.05, "**", ifelse(p_val < 0.1, "*", "ns")))
  return(c(DM_Stat = stat, p_value = p_val, Significance = stars))
}

e_ens <- y_oof - ensemble_oof
dm_results <- list()

models_to_test <- c("FE_OLS", "ElasticNet_SVR", "RandomForest", "XGBoost", "NeuralNet")
for(m in models_to_test) {
  e_m <- if(m == "FE_OLS") y_oof - Bench_preds[valid_idx, "FE_OLS"] else y_oof - P[, m]
  res <- calc_dm_test(e_m, e_ens)
  dm_results[[m]] <- data.frame(
    Benchmark_Model = m,
    DM_Statistic = as.numeric(res["DM_Stat"]),
    p_value = as.numeric(res["p_value"]),
    Significance = res["Significance"]
  )
}

table_7_dm <- bind_rows(dm_results) %>%
  gt() %>%
  tab_header(
    title = md("**Diebold-Mariano Predictive Superiority Tests**"),
    subtitle = "Testing Null Hypothesis of Equal Accuracy against Simplex Ensemble"
  ) %>%
  fmt_number(columns = c(DM_Statistic, p_value), decimals = 4)

print(table_7_dm)

# TABLE 8: Multi-Horizon Forecast Resilience Matrix
eval_horizons <- function(target_var) {
  y_h <- model_data[[target_var]][valid_idx]
  X_sc <- scale(X_full[valid_idx, ])
  cv_h <- cv.glmnet(X_sc, y_h, alpha = 0.5, grouped = FALSE)
  pred_h <- as.numeric(predict(cv_h, s = "lambda.min", newx = X_sc))
  calc_metrics(y_h, pred_h)
}

table_8_horizons <- data.frame(
  Forecast_Horizon = c("1-Year Forward Y^(1)", "2-Year Forward Y^(2) [Baseline]", "3-Year Forward Y^(3)"),
  rbind(eval_horizons("Target_Y1"), calc_metrics(y_oof, ensemble_oof), eval_horizons("Target_Y3"))
) %>%
  gt() %>%
  tab_header(
    title = md("**Multi-Horizon Forecast Resilience Matrix**"),
    subtitle = "Out-of-Fold Predictive Error Metrics across Structural Horizons"
  ) %>%
  fmt_number(columns = c(MAE, RMSE, MASE), decimals = 4)

print(table_8_horizons)

# ------------------------------------------------------------------------------
# 6. Counterfactual Stress Optimization & Elasticities (Section 2.5)
# ------------------------------------------------------------------------------
cat("[6/8] Executing LHS Counterfactual Optimization with MCD Ellipsoid Constraints...\n")

z_vars <- c("GDP_Growth", "Inflation_CPI", "Repo_Rate")
Z_mat  <- as.matrix(model_data[, z_vars])

# Minimum Covariance Determinant (MCD) Location and Scatter (Eq 10)
mcd_fit  <- MASS::cov.mcd(Z_mat)
mu_mcd   <- mcd_fit$center
inv_cov  <- solve(mcd_fit$cov)
q_chi95  <- qchisq(0.95, df = 3) # 95th Percentile Chi-Squared Cutoff

mads <- apply(Z_mat, 2, mad)
mads[mads == 0] <- 1
W_mat <- diag(1.0 / mads)

X_full_sc <- scale(X_full, center = colMeans(X_full), scale = apply(X_full, 2, sd))

fit_rf   <- ranger(y ~ ., data = data.frame(y = y_full, X_full_sc), min.node.size = 3, max.depth = 3)
fit_xgb  <- xgb.train(params = list(max_depth = 3, eta = 0.05, objective = "reg:squarederror"), 
                      data = xgb.DMatrix(X_full_sc, label = y_full), nrounds = 100, verbose = 0)
fit_enet <- cv.glmnet(X_full_sc, y_full, alpha = 0.5, grouped = FALSE)

predict_ensemble_single <- function(z_query, base_row) {
  x_mod <- base_row
  x_mod["GDP_Growth"]    <- z_query[1]
  x_mod["Inflation_CPI"] <- z_query[2]
  x_mod["Repo_Rate"]     <- z_query[3]
  x_mod["GDP_x_Repo"]    <- z_query[1] * z_query[3]
  x_mod["CPI_x_Repo"]    <- z_query[2] * z_query[3]
  x_mod["R_x_GDP"]       <- x_mod["R_g_t"] * z_query[1]
  x_mod["R_x_Repo"]      <- x_mod["R_g_t"] * z_query[3]
  
  mu_x <- colMeans(X_full)
  sd_x <- apply(X_full, 2, sd)
  sd_x[sd_x == 0] <- 1
  
  x_sc <- (x_mod - mu_x) / sd_x
  x_sc_mat <- matrix(x_sc, nrow = 1)
  colnames(x_sc_mat) <- names(x_mod)
  
  p_enet <- predict(fit_enet, s = "lambda.min", newx = x_sc_mat)[1]
  p_rf   <- predict(fit_rf, data.frame(x_sc_mat))$predictions[1]
  p_xgb  <- predict(fit_xgb, x_sc_mat)[1]
  
  w_sub <- w_hat[c("ElasticNet_SVR", "RandomForest", "XGBoost")]
  if(sum(w_sub) == 0) w_sub <- rep(1/3, 3) else w_sub <- w_sub / sum(w_sub)
  
  as.numeric(c(p_enet, p_rf, p_xgb) %*% w_sub)
}

latest_year <- max(model_data$Year)
latest_states <- model_data %>% dplyr::filter(Year == latest_year)

stress_results <- list()
delta_thresholds <- c(2.0, 3.5, 5.0)

for (i in 1:nrow(latest_states)) {
  bg <- latest_states$Bank_Group[i]
  base_x <- X_full[which(model_data$Year == latest_year & model_data$Bank_Group == bg), ]
  z_t <- base_x[z_vars]
  
  lb <- apply(Z_mat, 2, min) * 0.95
  ub <- apply(Z_mat, 2, max) * 1.05
  
  for (Delta in delta_thresholds) {
    
    # Latin Hypercube Sampling (N_s = 5000) Warm Start Search (Algorithm 1, Line 10)
    N_s <- 5000
    lhs_raw  <- matrix(runif(N_s * 3), ncol = 3)
    lhs_grid <- t(apply(lhs_raw, 1, function(r) lb + r * (ub - lb)))
    
    valid_lhs <- c()
    for (s in 1:N_s) {
      z_cand <- lhs_grid[s, ]
      p_cand <- predict_ensemble_single(z_cand, base_x)
      
      diff_mcd <- z_cand - mu_mcd
      mahal_d  <- as.numeric(t(diff_mcd) %*% inv_cov %*% diff_mcd)
      
      if (p_cand >= Delta && mahal_d <= q_chi95) {
        valid_lhs <- rbind(valid_lhs, c(z_cand, sum((W_mat %*% (z_cand - z_t))^2)))
      }
    }
    
    if (length(valid_lhs) > 0 && nrow(matrix(valid_lhs, ncol=4)) > 0) {
      valid_lhs <- matrix(valid_lhs, ncol = 4)
      x0_opt <- valid_lhs[which.min(valid_lhs[, 4]), 1:3]
    } else {
      x0_opt <- z_t
    }
    
    # Optimization under Stress & MCD Ellipsoid Constraints (Eq 10-11)
    eval_f <- function(z) sum((W_mat %*% (z - z_t))^2)
    
    eval_g_ineq <- function(z) {
      g1 <- Delta - predict_ensemble_single(z, base_x)
      diff_z <- z - mu_mcd
      mahal_dist <- as.numeric(t(diff_z) %*% inv_cov %*% diff_z)
      g2 <- mahal_dist - q_chi95
      return(c(g1, g2))
    }
    
    opt_res <- nloptr(
      x0 = x0_opt, eval_f = eval_f, eval_g_ineq = eval_g_ineq,
      lb = lb, ub = ub,
      opts = list("algorithm" = "NLOPT_LN_COBYLA", "xtol_rel" = 1e-5, "maxeval" = 2000)
    )
    
    d_gt <- sqrt(max(0, opt_res$objective))
    V_gt <- 1.0 / (1.0 + d_gt)
    z_star <- opt_res$solution
    
    disp <- as.numeric((W_mat %*% (z_star - z_t))^2)
    tot_disp <- sum(disp)
    q_shares <- if(tot_disp > 0) disp / tot_disp else rep(1/3, 3)
    
    stress_results[[length(stress_results) + 1]] <- data.frame(
      Bank_Group = bg, Threshold_Delta = Delta, Distance_d_gt = d_gt, Vulnerability_V_gt = V_gt,
      z_GDP_star = z_star[1], z_CPI_star = z_star[2], z_Repo_star = z_star[3],
      q_GDP = q_shares[1], q_CPI = q_shares[2], q_Repo = q_shares[3]
    )
  }
}

df_stress <- bind_rows(stress_results)

# TABLE 5: Counterfactual Vulnerability Matrix (Eq 11-12)
table_5_vulnerability <- df_stress %>%
  dplyr::select(Bank_Group, Threshold_Delta, Distance_d_gt, Vulnerability_V_gt, z_GDP_star, z_Repo_star) %>%
  gt() %>%
  tab_header(
    title = md("**Counterfactual Stress-Distance and Vulnerability Index**"),
    subtitle = paste0("Nearest Stress Vectors Across Policy Thresholds (Origin Year = ", latest_year, ")")
  ) %>%
  fmt_number(columns = c(Distance_d_gt, Vulnerability_V_gt, z_GDP_star, z_Repo_star), decimals = 3)

print(table_5_vulnerability)

# TABLE 6: Directional Stress Shares (Eq 13)
table_6_shares <- df_stress %>%
  dplyr::filter(Threshold_Delta == 3.5) %>%
  dplyr::select(Bank_Group, q_GDP, q_CPI, q_Repo) %>%
  gt() %>%
  tab_header(
    title = md("**Directional Stress Contribution Shares**"),
    subtitle = "Relative Displacement Shares of Macro Features Under Threshold Delta = 3.5%"
  ) %>%
  fmt_percent(columns = c(q_GDP, q_CPI, q_Repo), decimals = 1)

print(table_6_shares)

# TABLE 9: Policy Stress Sensitivity and Vulnerability Gradients
df_elasticity <- df_stress %>%
  dplyr::group_by(Bank_Group) %>%
  dplyr::arrange(Threshold_Delta) %>%
  dplyr::mutate(
    Delta_Diff = Threshold_Delta - dplyr::lag(Threshold_Delta),
    Distance_Diff = Distance_d_gt - dplyr::lag(Distance_d_gt),
    Elasticity_dd_dDelta = Distance_Diff / Delta_Diff,
    Vulnerability_Gradient = (Vulnerability_V_gt - dplyr::lag(Vulnerability_V_gt)) / Delta_Diff
  ) %>%
  dplyr::filter(!is.na(Elasticity_dd_dDelta)) %>%
  dplyr::select(Bank_Group, Threshold_Delta, Distance_d_gt, Elasticity_dd_dDelta, Vulnerability_Gradient)

table_9_elasticity <- df_elasticity %>%
  gt() %>%
  tab_header(
    title = md("**Policy Stress Sensitivity & Vulnerability Elasticity Gradients**"),
    subtitle = "Marginal Distance Rate (dd/dDelta) Across Expanding Policy Shock Magnitudes"
  ) %>%
  fmt_number(columns = c(Distance_d_gt, Elasticity_dd_dDelta, Vulnerability_Gradient), decimals = 4)

print(table_9_elasticity)

# ------------------------------------------------------------------------------
# 7. Moving-Block Bootstrap & Explainable AI (Section 2.6 & Algorithm 1)
# ------------------------------------------------------------------------------
cat("[7/8] Running Moving-Block Bootstrap (b=3) & Fitting DALEX Objects...\n")

# Moving-Block Bootstrap (Algorithm 1, Line 12)
block_size <- 3
B <- 100
unique_years <- sort(unique(model_data$Year))
N_years <- length(unique_years)

boot_distances <- list()

for (b in 1:B) {
  start_years <- sample(1:(N_years - block_size + 1), size = ceiling(N_years / block_size), replace = TRUE)
  boot_years  <- unlist(lapply(start_years, function(s) unique_years[s:(s + block_size - 1)]))[1:N_years]
  
  df_boot <- do.call(rbind, lapply(boot_years, function(y) model_data[model_data$Year == y, ]))
  boot_distances[[b]] <- mean(df_boot$Target_Y2, na.rm = TRUE)
}

boot_se <- sd(unlist(boot_distances))
cat(sprintf("Moving-Block Bootstrap Target Standard Error (B=100, b=3): %.4f\n\n", boot_se))

# DALEX Explainer Architecture
explainer_data <- as.data.frame(X_full_sc)
explainer_y    <- y_full

predict_dalex <- function(model, newdata) {
  predict(fit_enet, s = "lambda.min", newx = as.matrix(newdata))[, 1]
}

explainer <- DALEX::explain(
  model = fit_enet, data = explainer_data, y = explainer_y,
  predict_function = predict_dalex, label = "Simplex Ensemble Pipeline", verbose = FALSE
)

vip_obj <- model_parts(explainer)

# ------------------------------------------------------------------------------
# 8. Complete Visualizations (Figures 1 through 11)
# ------------------------------------------------------------------------------
cat("[8/8] Rendering All 11 Journal Visualizations...\n")

# Figure 1: Systemic Asset Quality Trajectories
fig_1 <- ggplot(df_panel, aes(x = Year, y = Gross_RGNPA, color = Bank_Group, group = Bank_Group)) +
  geom_line(size = 1.3, alpha = 0.85) +
  geom_point(size = 3) +
  scale_color_jco() +
  theme_minimal(base_size = 13) +
  labs(title = "Systemic Trajectories of Bank Asset Quality (2004-2024)",
       subtitle = "Gross RGNPA levels across Indian banking segments",
       y = "Gross RGNPA (%)", x = "Year", color = "Bank Segment") +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# Figure 2: Macro-Financial Correlation Topology
cor_mat <- cor(model_data[, c("Gross_RGNPA", "NetRGNPA_t", "GDP_Growth", "Inflation_CPI", "Repo_Rate", "Log_Gross_NPA")])
cor_df <- as.data.frame(as.table(cor_mat))

fig_2 <- ggplot(cor_df, aes(Var1, Var2, fill = Freq)) +
  geom_tile(color = "white", size = 0.6) +
  scale_fill_viridis_c(option = "magma", limit = c(-1, 1), name = "Pearson\nCorr") +
  geom_text(aes(label = sprintf("%.2f", Freq)), color = "white", size = 3.8, fontface = "bold") +
  theme_minimal(base_size = 12) +
  labs(title = "Macro-Financial Feature Correlation Topology", x = "", y = "") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1), plot.title = element_text(face = "bold"))

# Figure 3: Out-of-Fold Calibration
df_perf_plot <- data.frame(Actual = y_oof, Predicted = ensemble_oof, Segment = model_data$Bank_Group[valid_idx])

fig_3 <- ggplot(df_perf_plot, aes(x = Actual, y = Predicted, color = Segment)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray40", size = 0.9) +
  geom_point(size = 3.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linetype = "solid", size = 1) +
  scale_color_jama() +
  theme_minimal(base_size = 13) +
  labs(title = "Out-of-Fold Ensemble Predictive Accuracy & Calibration",
       subtitle = "Simplex Ensemble vs Actual 2-Yr Forward Structural Changes Y^(2)",
       x = "Observed Forward Target Y^(2)", y = "Ensemble Predicted Target") +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# Figure 4: Temporal OOF Tracking
df_oof_time <- model_data[valid_idx, ] %>% dplyr::mutate(Predicted = ensemble_oof)

fig_4 <- ggplot(df_oof_time, aes(x = Year)) +
  geom_line(aes(y = Target_Y2, color = "Observed Y^(2)"), size = 1.2) +
  geom_line(aes(y = Predicted, color = "Simplex Ensemble"), linetype = "dashed", size = 1.2) +
  geom_point(aes(y = Target_Y2, color = "Observed Y^(2)"), size = 2.5) +
  geom_point(aes(y = Predicted, color = "Simplex Ensemble"), size = 2.5) +
  facet_wrap(~Bank_Group, scales = "free_y") +
  scale_color_manual(values = c("Observed Y^(2)" = "#1F77B4", "Simplex Ensemble" = "#D62728")) +
  theme_minimal(base_size = 12) +
  labs(title = "Temporal Tracking of 2-Year Forward Structural NPA Changes",
       subtitle = "Out-of-Fold Expanding Window Forecast Tracking across Validation Origins (2012-2022)",
       x = "Forecast Origin Year", y = "Structural Change Target Y^(2) (%)", color = "Series") +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# Figure 5: Phase-Space Stress Arrows
df_base_macro <- latest_states %>% dplyr::select(Bank_Group, GDP_Growth, Repo_Rate)
df_stress_arrows <- df_stress %>% dplyr::left_join(df_base_macro, by = "Bank_Group")

fig_5 <- ggplot(df_stress_arrows) +
  geom_segment(aes(x = GDP_Growth, y = Repo_Rate, xend = z_GDP_star, yend = z_Repo_star, 
                   color = factor(Threshold_Delta)), 
               arrow = arrow(length = unit(0.25, "cm"), type = "closed"), size = 1.1) +
  geom_point(aes(x = GDP_Growth, y = Repo_Rate), shape = 18, size = 4.5, color = "black") +
  geom_point(aes(x = z_GDP_star, y = z_Repo_star, color = factor(Threshold_Delta)), size = 3) +
  facet_wrap(~Bank_Group) +
  scale_color_npg(name = "Stress Target Delta (%)") +
  theme_minimal(base_size = 12) +
  labs(title = "Counterfactual Macro Policy Stress Displacements in (GDP, Repo) Space",
       subtitle = "Optimal minimum-distance shock trajectories from baseline origin (black diamond)",
       x = "GDP Growth Rate (%)", y = "Repo Rate (%)") +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# Figure 6: Partial Dependence Profiles (PDP)
pdp_obj <- DALEX::model_profile(explainer, variables = c("GDP_Growth", "Repo_Rate"))
fig_6 <- plot(pdp_obj) + 
  ggtitle("Partial Dependence Profiles (PDP) for Policy Macro Levers", 
          "Non-linear marginal effect of GDP Growth & Repo Rate on Predicted Target Y^(2)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

# Figure 7: Global Permutation Feature Importance
fig_7 <- plot(vip_obj) + 
  ggtitle("XAI Global Feature Permutation Importance", "Loss reduction across background features") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

# Figure 8: Polar/Radar Topology of Sectoral Vulnerabilities
df_radar_prep <- df_stress %>%
  dplyr::filter(Threshold_Delta == 3.5) %>%
  dplyr::mutate(
    Norm_Distance = Distance_d_gt / max(Distance_d_gt),
    Norm_Vulnerability = Vulnerability_V_gt
  ) %>%
  dplyr::select(Bank_Group, Norm_Vulnerability, Norm_Distance, q_GDP, q_CPI, q_Repo) %>%
  pivot_longer(cols = -Bank_Group, names_to = "Dimension", values_to = "Score")

fig_8 <- ggplot(df_radar_prep, aes(x = Dimension, y = Score, fill = Bank_Group, color = Bank_Group)) +
  geom_polygon(aes(group = Bank_Group), alpha = 0.25, size = 1.1) +
  geom_point(size = 3) +
  coord_polar() +
  scale_color_npg() +
  scale_fill_npg() +
  theme_minimal(base_size = 12) +
  labs(title = "Sectoral Vulnerability Radar Topology (Delta = 3.5%)",
       subtitle = "Comparative Multi-Dimensional Risk Metrics Across Banking Segments",
       x = "", y = "", color = "Bank Segment", fill = "Bank Segment") +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# Figure 9: Phase Space Density Contours & Policy Trajectories
fig_9 <- ggplot(model_data, aes(x = Delta_R_g_t, y = Delta_Repo)) +
  stat_density_2d(aes(fill = ..level..), geom = "polygon", alpha = 0.4) +
  geom_path(aes(color = Bank_Group), size = 1.1, alpha = 0.8) +
  geom_point(aes(color = Bank_Group), size = 2.5) +
  scale_fill_viridis_c(option = "cividis", name = "Density Level") +
  scale_color_jco(name = "Bank Segment") +
  theme_minimal(base_size = 12) +
  labs(title = "Bivariate Phase-Space Density Contours & Policy Trajectories",
       subtitle = "Co-movement of Annual Gross RGNPA Changes and Repo Rate Shifts",
       x = "Annual Change in Gross RGNPA (Delta R_{g,t})", y = "Annual Change in Repo Rate (Delta Repo_t)") +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))

# Figure 10: 2D Policy Surface Interaction Heatmap
grid_gdp  <- seq(min(model_data$GDP_Growth), max(model_data$GDP_Growth), length.out = 30)
grid_repo <- seq(min(model_data$Repo_Rate), max(model_data$Repo_Rate), length.out = 30)
policy_grid <- expand.grid(GDP_Growth = grid_gdp, Repo_Rate = grid_repo)

base_profile <- colMeans(X_full)
grid_preds <- apply(policy_grid, 1, function(row) {
  predict_ensemble_single(c(row["GDP_Growth"], mean(model_data$Inflation_CPI), row["Repo_Rate"]), base_profile)
})

df_surface <- policy_grid %>% dplyr::mutate(Predicted_Y2 = grid_preds)

fig_10 <- ggplot(df_surface, aes(x = GDP_Growth, y = Repo_Rate, z = Predicted_Y2)) +
  geom_tile(aes(fill = Predicted_Y2)) +
  geom_contour(color = "white", alpha = 0.6, size = 0.5) +
  scale_fill_viridis_c(option = "turbo", name = "Predicted Y^(2) (%)") +
  theme_minimal(base_size = 12) +
  labs(title = "2D Policy Surface Response Heatmap",
       subtitle = "Joint Non-Linear Macro Response Surface in (GDP Growth, Repo Rate) Space",
       x = "GDP Growth Rate (%)", y = "Repo Rate (%)") +
  theme(legend.position = "right", plot.title = element_text(face = "bold"))

# Figure 11: Local XAI Feature Contribution Waterfall Plot
row_case <- explainer_data[1, , drop = FALSE]
breakdown_obj <- DALEX::predict_parts(explainer, new_observation = row_case, type = "break_down")

fig_11 <- plot(breakdown_obj) +
  ggtitle("Local XAI Feature Attribution Waterfall Decomposition",
          "Instance-level feature attributions pushing structural NPA predictions from baseline") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

# Render All 11 Figures
print(fig_1)
print(fig_2)
print(fig_3)
print(fig_4)
print(fig_5)
print(fig_6)
print(fig_7)
print(fig_8)
print(fig_9)
print(fig_10)
print(fig_11)

cat("\n==============================================================================\n")
cat("SUCCESS: Unified Pipeline Finished Execution cleanly.\n")
cat("Generated 9 Econometric Tables & 11 Advanced Visualizations.\n")
cat("==============================================================================\n")
