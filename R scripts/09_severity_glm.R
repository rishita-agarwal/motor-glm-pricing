# ============================================================
# Step 8: Severity GLM (Gamma with log link)
# ------------------------------------------------------------
# Response : AvgSeverity = ClaimAmount / ClaimNb (positive claims only)
# Family   : Gamma (compared with Inverse Gaussian and Lognormal)
# Link     : log  (multiplicative relativities)
# Weights  : ClaimNb (a policy with more claims counts proportionally more)
# Offset   : NONE (severity does not scale with exposure)
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(MASS)
})

cat("=== Step 8: Severity GLM ===\n\n")

# --- 0. Make the script self-locating -----------------------
# If outputs/ cannot be found in the current working directory,
# fall back to the parent of this script's folder (project root).
if (!dir.exists("outputs")) {
  # Try the parent of the script's folder (D:\Pricing module\R- GLM\)
  cand <- c("..", "../..", "D:/Pricing module/R- GLM")
  for (p in cand) {
    if (dir.exists(file.path(p, "outputs"))) {
      setwd(p); break
    }
  }
}
if (!dir.exists("outputs")) {
  stop("Can't find 'outputs/' folder. In the console, run:\n",
       "  setwd(\"D:/Pricing module/R- GLM\")\n",
       "then source this script again.")
}
cat("Working directory:", getwd(), "\n\n")

# --- 1. Load Step 3 (feature-engineered) data ---------------
F3 <- readRDS("outputs/04_feature_engineering.rds")
train_all <- F3$train
test_all  <- F3$test

cat("Full train:", nrow(train_all), "rows\n")
cat("Full test :", nrow(test_all), "rows\n\n")

# --- 2. Filter to positive claims only ----------------------
train <- train_all[train_all$ClaimNb > 0 & train_all$ClaimAmount > 0, ]
test  <- test_all [test_all$ClaimNb  > 0 & test_all$ClaimAmount  > 0, ]

train$AvgSeverity <- train$ClaimAmount / train$ClaimNb
test$AvgSeverity  <- test$ClaimAmount  / test$ClaimNb

cat("Train with claims:", nrow(train), "rows (",
    round(100 * nrow(train) / nrow(train_all), 2), "% )\n")
cat("Test  with claims:", nrow(test),  "rows (",
    round(100 * nrow(test)  / nrow(test_all),  2), "% )\n\n")

# --- 3. Distribution checks ---------------------------------
sev_mean   <- mean(train$AvgSeverity)
sev_median <- median(train$AvgSeverity)
sev_sd     <- sd(train$AvgSeverity)
sev_cv     <- sev_sd / sev_mean
sev_skew   <- mean(((train$AvgSeverity - sev_mean) / sev_sd)^3)

cat("--- AvgSeverity summary (train, positive claims) ---\n")
cat("Mean    :", round(sev_mean, 1),   "EUR\n")
cat("Median  :", round(sev_median, 1), "EUR\n")
cat("SD      :", round(sev_sd, 1),     "EUR\n")
cat("CV      :", round(sev_cv, 3),     "   (expect > 0.5 for Gamma to fit)\n")
cat("Skewness:", round(sev_skew, 2),   "   (> 0 = right-skewed; Gamma territory)\n\n")

# --- 4. Fit three families ----------------------------------
f_sev <- AvgSeverity ~ DrivAgeBand + VehAge + VehPowerFac +
                      VehBrandGrp + VehGas + BonusMalus + logDensity

cat("--- Fitting Gamma GLM ---\n")
m_gamma <- glm(f_sev, data = train,
               family = Gamma(link = "log"),
               weights = ClaimNb)

cat("--- Fitting Inverse Gaussian GLM ---\n")
m_ig <- tryCatch(
  glm(f_sev, data = train,
      family = inverse.gaussian(link = "log"),
      weights = ClaimNb,
      control = glm.control(maxit = 200)),
  error = function(e) { cat("IG failed:", e$message, "\n"); NULL }
)

cat("--- Fitting Lognormal (lm on log(AvgSeverity)) ---\n")
f_ln <- log(AvgSeverity) ~ DrivAgeBand + VehAge + VehPowerFac +
                           VehBrandGrp + VehGas + BonusMalus + logDensity
m_ln <- lm(f_ln, data = train, weights = ClaimNb)

# --- 5. Family comparison -----------------------------------
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2, na.rm = TRUE))
mae  <- function(y, yhat) mean(abs(y - yhat),     na.rm = TRUE)

pred_gamma_test <- predict(m_gamma, newdata = test, type = "response")
pred_ig_test    <- if (!is.null(m_ig)) predict(m_ig, newdata = test, type = "response") else rep(NA_real_, nrow(test))

# Lognormal back-transform with smearing (sigma^2/2 correction)
pred_ln_log  <- predict(m_ln, newdata = test)
sigma2_ln    <- sum(residuals(m_ln)^2 * weights(m_ln)) / sum(weights(m_ln))
pred_ln_test <- exp(pred_ln_log + sigma2_ln / 2)

compare_df <- data.frame(
  Family     = c("Gamma", "Inverse Gaussian", "Lognormal"),
  AIC        = c(AIC(m_gamma),
                 if (!is.null(m_ig)) AIC(m_ig) else NA,
                 AIC(m_ln)),
  Dispersion = c(summary(m_gamma)$dispersion,
                 if (!is.null(m_ig)) summary(m_ig)$dispersion else NA,
                 sigma2_ln),
  Test_RMSE  = c(rmse(test$AvgSeverity, pred_gamma_test),
                 rmse(test$AvgSeverity, pred_ig_test),
                 rmse(test$AvgSeverity, pred_ln_test)),
  Test_MAE   = c(mae(test$AvgSeverity, pred_gamma_test),
                 mae(test$AvgSeverity, pred_ig_test),
                 mae(test$AvgSeverity, pred_ln_test))
)

cat("\n--- Family comparison ---\n")
print(compare_df)

# --- 6. Final model = Gamma --------------------------------
m_final <- m_gamma

coefs <- summary(m_final)$coefficients
coef_df <- data.frame(
  Term       = rownames(coefs),
  Estimate   = coefs[, "Estimate"],
  StdError   = coefs[, "Std. Error"],
  tValue     = coefs[, "t value"],
  pValue     = coefs[, "Pr(>|t|)"],
  Relativity = exp(coefs[, "Estimate"]),
  row.names  = NULL
)

cat("\n--- Coefficient table (Gamma, log link) ---\n")
print(round(coef_df[, c("Estimate","StdError","pValue","Relativity")], 4))

# --- 7. Diagnostics ----------------------------------------
pred_train <- predict(m_final, newdata = train, type = "response")
pred_test  <- predict(m_final, newdata = test,  type = "response")

test$pred <- pred_test
decile_df <- test |>
  mutate(decile = ntile(pred, 10)) |>
  group_by(decile) |>
  summarise(
    n         = n(),
    mean_pred = mean(pred),
    mean_obs  = sum(AvgSeverity * ClaimNb) / sum(ClaimNb),
    .groups   = "drop"
  ) |>
  mutate(lift = mean_obs / mean_pred)

cat("\n--- Test calibration by decile ---\n")
print(decile_df)

# Deviance + Pearson residuals (train sample)
train$dev_resid   <- residuals(m_final, type = "deviance")
train$pears_resid <- residuals(m_final, type = "pearson")

# By-feature calibration for dashboard dropdown
by_feature <- function(feature_name, data = test) {
  data$pred <- predict(m_final, newdata = data, type = "response")
  df <- data.frame(
    level       = factor(data[[feature_name]]),
    AvgSeverity = data$AvgSeverity,
    pred        = data$pred,
    ClaimNb     = data$ClaimNb
  )
  df |>
    group_by(level) |>
    summarise(
      n         = n(),
      mean_obs  = sum(AvgSeverity * ClaimNb) / sum(ClaimNb),
      mean_pred = sum(pred        * ClaimNb) / sum(ClaimNb),
      .groups   = "drop"
    ) |>
    mutate(feature = feature_name)
}

features_for_dropdown <- c("DrivAgeBand", "VehAge", "VehPowerFac",
                           "VehBrandGrp", "VehGas", "BonusMalus")
feature_cal <- lapply(features_for_dropdown, by_feature)
names(feature_cal) <- features_for_dropdown

# Histograms for the "Data overview" view
sev_hist     <- hist(train$AvgSeverity,       breaks = 50, plot = FALSE)
log_sev_hist <- hist(log(train$AvgSeverity),  breaks = 50, plot = FALSE)

# --- 8. Save everything to one rds -------------------------
sev_out <- list(
  summary = list(
    n_train_all = nrow(train_all),
    n_test_all  = nrow(test_all),
    n_train_pos = nrow(train),
    n_test_pos  = nrow(test),
    mean   = sev_mean,
    median = sev_median,
    sd     = sev_sd,
    cv     = sev_cv,
    skew   = sev_skew
  ),
  sev_hist = list(
    linear = list(breaks = sev_hist$breaks,     counts = sev_hist$counts,     mids = sev_hist$mids),
    log    = list(breaks = log_sev_hist$breaks, counts = log_sev_hist$counts, mids = log_sev_hist$mids)
  ),
  family_compare     = compare_df,
  final_family       = "Gamma",
  coef_table         = coef_df,
  decile_cal         = decile_df,
  resid_sample       = {
    idx_r <- sample(nrow(train), min(1500, nrow(train)))
    data.frame(pred        = pred_train[idx_r],
               dev_resid   = train$dev_resid[idx_r],
               pears_resid = train$pears_resid[idx_r])
  },
  pred_vs_obs        = {
    idx <- sample(nrow(test), min(1500, nrow(test)))
    data.frame(pred = pred_test[idx], obs = test$AvgSeverity[idx],
               ClaimNb = test$ClaimNb[idx])
  },
  feature_cal        = feature_cal,
  sigma2_ln          = sigma2_ln,
  pearson_dispersion = summary(m_final)$dispersion
)

dir.create("outputs", showWarnings = FALSE)
saveRDS(sev_out, "outputs/10_severity_glm.rds")
cat("\nSaved: outputs/10_severity_glm.rds\n")
cat("=== Step 8 complete ===\n")
