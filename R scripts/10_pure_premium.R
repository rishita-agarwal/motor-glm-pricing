# ============================================================
# Step 9: Pure Premium
# ------------------------------------------------------------
# Pure Premium = Predicted Frequency x Predicted Severity
# Also fits a Tweedie GLM as an alternative single-model approach,
# then compares the two on the test set.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(MASS)
})

cat("=== Step 9: Pure Premium ===\n\n")

# --- Self-locating -----------------------------------------
if (!dir.exists("outputs")) {
  for (p in c("..", "../..", "D:/Pricing module/R- GLM")) {
    if (dir.exists(file.path(p, "outputs"))) { setwd(p); break }
  }
}
if (!dir.exists("outputs")) stop("Can't find 'outputs/' folder.")
cat("Working directory:", getwd(), "\n\n")

# --- Load data + models ------------------------------------
F3 <- readRDS("outputs/04_feature_engineering.rds")
M7 <- readRDS("outputs/09_final_frequency_glm.rds")
M8 <- readRDS("outputs/10_severity_glm.rds")

train <- F3$train
test  <- F3$test

# --- 1. Rebuild the freq and severity models ----------------
cat("--- Rebuilding frequency and severity models ---\n")

# Frequency: base model (what we decided in Step 7)
f_freq <- ClaimNb ~ DrivAgeBand + VehAge + VehPowerFac +
                    VehBrandGrp + VehGas + BonusMalus + logDensity +
                    offset(log(Exposure))
m_freq <- glm(f_freq, data = train, family = poisson(link = "log"))

# Severity: Gamma GLM on claims only
train_sev <- train[train$ClaimNb > 0 & train$ClaimAmount > 0, ]
train_sev$AvgSeverity <- train_sev$ClaimAmount / train_sev$ClaimNb
f_sev <- AvgSeverity ~ DrivAgeBand + VehAge + VehPowerFac +
                       VehBrandGrp + VehGas + BonusMalus + logDensity
m_sev <- glm(f_sev, data = train_sev,
             family = Gamma(link = "log"),
             weights = ClaimNb)

# --- 2. Predict on full test set ---------------------------
# Predicted frequency per policy-year (remove offset for rate)
test$pred_freq <- predict(m_freq, newdata = test, type = "response") / test$Exposure
test$pred_sev  <- predict(m_sev,  newdata = test, type = "response")

# Pure Premium per policy-year
test$pred_pp_2stage <- test$pred_freq * test$pred_sev

# Observed PP per policy-year
test$obs_pp <- ifelse(test$Exposure > 0,
                      test$ClaimAmount / test$Exposure, 0)

cat("Predicted PP summary (2-stage, test):\n")
print(summary(test$pred_pp_2stage))

# --- 3. Tweedie GLM alternative ----------------------------
# A Tweedie GLM models pure premium directly in one shot.
# var.power between 1 and 2 (we use 1.5 as a reasonable default).
cat("\n--- Fitting Tweedie GLM (power=1.5) ---\n")
tweedie_ok <- requireNamespace("statmod", quietly = TRUE)
if (tweedie_ok) {
  f_tweedie <- obs_pp ~ DrivAgeBand + VehAge + VehPowerFac +
                        VehBrandGrp + VehGas + BonusMalus + logDensity
  train$obs_pp <- ifelse(train$Exposure > 0,
                         train$ClaimAmount / train$Exposure, 0)
  m_tw <- tryCatch(
    glm(f_tweedie, data = train,
        family = statmod::tweedie(var.power = 1.5, link.power = 0),
        weights = Exposure),
    error = function(e) { cat("Tweedie failed:", e$message, "\n"); NULL }
  )
  if (!is.null(m_tw)) {
    test$pred_pp_tweedie <- predict(m_tw, newdata = test, type = "response")
  } else {
    test$pred_pp_tweedie <- NA_real_
  }
} else {
  cat("'statmod' package missing - skipping Tweedie.\n")
  test$pred_pp_tweedie <- NA_real_
  m_tw <- NULL
}

# --- 4. Model comparison -----------------------------------
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2, na.rm = TRUE))
mae  <- function(y, yhat) mean(abs(y - yhat), na.rm = TRUE)

# Weight-by-exposure where appropriate
wmean <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w, na.rm = TRUE)

compare_df <- data.frame(
  Model     = c("Two-stage (Freq x Sev)", "Tweedie (single GLM)"),
  Test_Mean = c(wmean(test$pred_pp_2stage, test$Exposure),
                wmean(test$pred_pp_tweedie, test$Exposure)),
  Test_RMSE = c(rmse(test$obs_pp, test$pred_pp_2stage),
                rmse(test$obs_pp, test$pred_pp_tweedie)),
  Test_MAE  = c(mae(test$obs_pp, test$pred_pp_2stage),
                mae(test$obs_pp, test$pred_pp_tweedie))
)

cat("\n--- Test-set comparison ---\n")
print(compare_df)

# --- 5. Calibration by decile ------------------------------
test$pp_dec <- ntile(test$pred_pp_2stage, 10)
decile_pp <- test |>
  group_by(pp_dec) |>
  summarise(
    n         = n(),
    exposure  = sum(Exposure),
    mean_pred = sum(pred_pp_2stage * Exposure) / sum(Exposure),
    mean_obs  = sum(ClaimAmount) / sum(Exposure),
    .groups   = "drop"
  ) |>
  mutate(ae_ratio = mean_obs / mean_pred)

cat("\n--- Pure Premium calibration by decile (test) ---\n")
print(decile_pp)

# --- 6. Save ----------------------------------------------
pp_out <- list(
  overall = list(
    n_test       = nrow(test),
    total_exp    = sum(test$Exposure),
    total_claims = sum(test$ClaimNb),
    total_amount = sum(test$ClaimAmount),
    mean_obs_pp  = sum(test$ClaimAmount) / sum(test$Exposure),
    mean_pred_pp_2stage  = wmean(test$pred_pp_2stage,  test$Exposure),
    mean_pred_pp_tweedie = wmean(test$pred_pp_tweedie, test$Exposure)
  ),
  compare_df   = compare_df,
  decile_pp    = decile_pp,
  pred_sample  = test[sample(nrow(test), min(2000, nrow(test))),
                      c("pred_freq","pred_sev","pred_pp_2stage",
                        "pred_pp_tweedie","obs_pp","Exposure","ClaimAmount")],
  model_used   = "2-stage freq x sev (base frequency model, Gamma severity)"
)

saveRDS(pp_out, "outputs/11_pure_premium.rds")
cat("\nSaved: outputs/11_pure_premium.rds\n")
cat("=== Step 9 complete ===\n")
