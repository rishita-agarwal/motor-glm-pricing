# =============================================================================
# 08_final_frequency_glm.R
# -----------------------------------------------------------------------------
# Step 7 - Final Frequency GLM
#
# Build the production frequency model:
#   - Use all 17 parameters from Step 3's engineered features (AIC confirmed)
#   - Add DrivAgeBand x BonusMalus interaction (strongest from Step 2)
#   - Fit Poisson with log link and offset = log(Exposure)
#   - Evaluate on test set (test deviance = honest performance)
#   - Build coefficient / relativity table for rating plan
#
# Input  : outputs/04_feature_engineering.rds
# Output : outputs/09_final_frequency_glm.rds
# =============================================================================


# ---- 0. setup --------------------------------------------------------------
PROJECT_ROOT <- "D:/Pricing module/R- GLM"
setwd(PROJECT_ROOT)
cat("Working directory:", getwd(), "\n")

suppressPackageStartupMessages({
  pkgs <- c("dplyr", "MASS")
  new  <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
  if (length(new)) install.packages(new)
  library(dplyr); library(MASS)
})
dir.create("outputs", showWarnings = FALSE)


# ---- 1. load Step 3 output -------------------------------------------------
stopifnot(file.exists("outputs/04_feature_engineering.rds"))
F3    <- readRDS("outputs/04_feature_engineering.rds")
train <- F3$train
test  <- F3$test

# Guard against zero exposures
train$Exposure <- pmax(train$Exposure, 1/365)
test$Exposure  <- pmax(test$Exposure,  1/365)

cat("Loaded train (", format(nrow(train), big.mark=","),
    ") and test (", format(nrow(test), big.mark=","), ").\n", sep = "")


# ---- 2. Base model (recap from Step 4) ------------------------------------
f_base <- ClaimNb ~ DrivAgeBand + VehAge + VehPowerFac + VehBrandGrp +
                   VehGas + BonusMalus + logDensity + offset(log(Exposure))

cat("\nFitting BASE model (Step 4 recap)...\n")
m_base <- glm(f_base, data = train, family = poisson(link = "log"))


# ---- 3. Final model: + DrivAge x BonusMalus interaction -----------------
# The interaction captures: "the BonusMalus slope varies by age band"
# (young drivers accumulate BM differently than old drivers)

f_final <- ClaimNb ~ DrivAgeBand + VehAge + VehPowerFac + VehBrandGrp +
                    VehGas + BonusMalus + logDensity +
                    DrivAgeBand:BonusMalus + offset(log(Exposure))

cat("Fitting FINAL model (+ DrivAgeBand x BonusMalus interaction)...\n")
m_final <- glm(f_final, data = train, family = poisson(link = "log"))


# ---- 4. Quasi-Poisson (for honest standard errors) -----------------------
cat("Fitting Quasi-Poisson for honest SEs...\n")
m_final_qp <- glm(f_final, data = train, family = quasipoisson(link = "log"))


# ---- 5. Safe Poisson deviance (for test-set evaluation) ------------------
safe_pois_dev <- function(y, mu) {
  mu <- pmax(mu, 1e-10)
  d_i <- ifelse(y == 0, 2 * mu,
                2 * (y * log(pmax(y, 1e-10) / mu) - (y - mu)))
  sum(d_i[is.finite(d_i)])
}


# ---- 6. Predictions on train + test ---------------------------------------
cat("\nComputing predictions...\n")
train$pred_base  <- predict(m_base,  newdata = train, type = "response")
train$pred_final <- predict(m_final, newdata = train, type = "response")
test$pred_base   <- predict(m_base,  newdata = test,  type = "response")
test$pred_final  <- predict(m_final, newdata = test,  type = "response")


# ---- 7. Model comparison table ------------------------------------------
# Test deviance is the HONEST metric (train AIC is in-sample)
train_dev_base  <- safe_pois_dev(train$ClaimNb, train$pred_base)
train_dev_final <- safe_pois_dev(train$ClaimNb, train$pred_final)
test_dev_base   <- safe_pois_dev(test$ClaimNb,  test$pred_base)
test_dev_final  <- safe_pois_dev(test$ClaimNb,  test$pred_final)

pearson_disp_base  <- sum(residuals(m_base,  type = "pearson")^2) / df.residual(m_base)
pearson_disp_final <- sum(residuals(m_final, type = "pearson")^2) / df.residual(m_final)

model_comparison <- data.frame(
  Model             = c("Base (Step 4)", "Final (+ interaction)"),
  `k (params)`      = c(length(coef(m_base)), length(coef(m_final))),
  AIC               = round(c(AIC(m_base), AIC(m_final)), 1),
  `Train deviance`  = round(c(train_dev_base, train_dev_final), 1),
  `Test deviance`   = round(c(test_dev_base, test_dev_final), 1),
  `Pearson disp`    = round(c(pearson_disp_base, pearson_disp_final), 3),
  `% dev explained` = round(c(
    100 * (m_base$null.deviance - m_base$deviance) / m_base$null.deviance,
    100 * (m_final$null.deviance - m_final$deviance) / m_final$null.deviance
  ), 2),
  check.names = FALSE, stringsAsFactors = FALSE)

cat("\nModel comparison:\n")
print(model_comparison, row.names = FALSE)

# Improvement verdict
improves_test <- test_dev_final < test_dev_base
cat("\nTest deviance improvement: ",
    ifelse(improves_test,
           sprintf("YES (drop of %.0f from %s to %s)",
                   test_dev_base - test_dev_final,
                   format(round(test_dev_base), big.mark = ","),
                   format(round(test_dev_final), big.mark = ",")),
           "NO (interaction did not improve out-of-sample)"), "\n", sep = "")


# ---- 8. Coefficient table with relativities ----------------------------
cat("\nBuilding coefficient table...\n")
sm <- summary(m_final_qp)  # Quasi-Poisson for honest SEs
cm <- coef(sm)

coef_table <- data.frame(
  Term        = rownames(cm),
  Estimate    = round(cm[, "Estimate"], 4),
  SE          = round(cm[, 2],          5),
  z_or_t      = round(cm[, 3],          2),
  p_value     = round(cm[, 4],          6),
  Relativity  = round(exp(cm[, "Estimate"]), 3),
  `Change %`  = paste0(ifelse(exp(cm[, "Estimate"]) >= 1, "+", ""),
                      round(100 * (exp(cm[, "Estimate"]) - 1), 1), "%"),
  check.names = FALSE, stringsAsFactors = FALSE)
rownames(coef_table) <- NULL

cat("Coefficient table (first 10):\n")
print(head(coef_table[, c("Term","Estimate","SE","p_value","Relativity","Change %")], 10),
      row.names = FALSE)


# ---- 9. Interaction heatmap data ---------------------------------------
# For each (DrivAgeBand, BM) combo, predict frequency on a standardised policy
cat("\nBuilding interaction heatmap grid...\n")

# Reference-level policy for other features
ref_policy <- data.frame(
  VehAge      = median(train$VehAge),
  VehPowerFac = factor("4", levels = levels(train$VehPowerFac)),
  VehBrandGrp = factor("B12", levels = levels(train$VehBrandGrp)),
  VehGas      = factor("Regular", levels = levels(train$VehGas)),
  logDensity  = median(train$logDensity),
  Exposure    = 1)

bm_grid        <- seq(50, 150, by = 5)
age_bands      <- levels(train$DrivAgeBand)
interaction_grid <- expand.grid(DrivAgeBand = age_bands, BonusMalus = bm_grid,
                                stringsAsFactors = FALSE)
interaction_grid$DrivAgeBand <- factor(interaction_grid$DrivAgeBand,
                                       levels = age_bands)

# Merge with the reference values for other features
for (c in c("VehAge","VehPowerFac","VehBrandGrp","VehGas","logDensity","Exposure")) {
  interaction_grid[[c]] <- ref_policy[[c]]
}

interaction_grid$pred_freq <- predict(m_final, newdata = interaction_grid,
                                      type = "response")


# ---- 10. Diagnostic: predicted vs observed by decile ------------------
cat("Building calibration-by-decile table...\n")

decile_calibration <- function(pred, y, exposure) {
  d <- data.frame(pred = pred, y = y, exp = exposure)
  d$dec <- cut(d$pred,
               breaks = unique(quantile(d$pred,
                                        probs = seq(0, 1, length.out = 11),
                                        na.rm = TRUE)),
               include.lowest = TRUE, labels = FALSE)
  agg <- aggregate(cbind(y = y, exp = exposure, pred = pred),
                   by = list(decile = d$dec), FUN = sum)
  agg$observed_freq  <- agg$y / pmax(agg$exp, 1e-10)
  agg$predicted_freq <- agg$pred / pmax(agg$exp, 1e-10)
  agg
}

calib_train <- decile_calibration(train$pred_final, train$ClaimNb, train$Exposure)
calib_test  <- decile_calibration(test$pred_final,  test$ClaimNb,  test$Exposure)
cat("Test calibration by decile (observed vs predicted):\n")
print(calib_test[, c("decile","observed_freq","predicted_freq")], row.names = FALSE)


# ---- 11. Rating plan output ---------------------------------------------
# Extract relativities grouped by original feature for an underwriter table
cat("Building rating plan (relativities per factor level)...\n")

build_rating_plan <- function(coef_tbl) {
  # Separate intercept from others
  intercept <- coef_tbl[coef_tbl$Term == "(Intercept)", ]
  non_intercept <- coef_tbl[coef_tbl$Term != "(Intercept)", ]

  # Classify each term by which feature it belongs to
  non_intercept$Feature <- NA_character_
  for (i in seq_len(nrow(non_intercept))) {
    trm <- non_intercept$Term[i]
    if (grepl("DrivAgeBand.*BonusMalus", trm) || grepl("BonusMalus.*DrivAgeBand", trm)) {
      non_intercept$Feature[i] <- "DrivAgeBand x BonusMalus (interaction)"
    } else if (grepl("DrivAgeBand", trm)) {
      non_intercept$Feature[i] <- "DrivAgeBand"
    } else if (grepl("VehAge", trm)) {
      non_intercept$Feature[i] <- "VehAge"
    } else if (grepl("VehPowerFac", trm)) {
      non_intercept$Feature[i] <- "VehPowerFac"
    } else if (grepl("VehBrandGrp", trm)) {
      non_intercept$Feature[i] <- "VehBrandGrp"
    } else if (grepl("VehGas", trm)) {
      non_intercept$Feature[i] <- "VehGas"
    } else if (grepl("BonusMalus", trm)) {
      non_intercept$Feature[i] <- "BonusMalus"
    } else if (grepl("logDensity", trm)) {
      non_intercept$Feature[i] <- "logDensity"
    } else {
      non_intercept$Feature[i] <- "Other"
    }
  }
  non_intercept
}

rating_plan <- build_rating_plan(coef_table)


# ---- 12. mentor notes --------------------------------------------------
mentor <- list(
  final = list(level = "Good",
    what = "Final frequency GLM = full feature set (AIC-confirmed) + DrivAgeBand x BonusMalus interaction.",
    why  = "AIC stepwise dropped 0 terms in Step 5 - every feature pulls its weight. The interaction captures that young drivers' BM slope is steeper than older drivers'.",
    cost = "6 extra parameters for the interaction (one per non-reference DrivAgeBand level).",
    alt  = "Keep base model without interaction - slightly simpler but misses the key risk pattern.",
    definition = "<b>Final frequency GLM.</b> The production-ready model used to predict claim counts. Takes the best feature set, adds any interactions that improve out-of-sample fit, and reports honest statistics."),

  interaction = list(level = "Check",
    what = "DrivAgeBand x BonusMalus interaction: BonusMalus effect varies by age band.",
    why  = "A high BM at age 25 means different than high BM at age 65. Young drivers haven't had time to accumulate BM, so a high BM in young is a stronger risk signal.",
    cost = "6 parameters (7 bands - 1 reference, each getting its own BM slope).",
    alt  = "Use a single BM slope across all ages (what Step 4 did).",
    definition = "<b>Interaction effect.</b> When the effect of one feature depends on the level of another. Captured in a GLM as a product term in the linear predictor."),

  test_dev = list(level = "Good",
    what = "Test deviance = evaluation metric computed on the held-out test set from Step 3.",
    why  = "AIC and training deviance are in-sample - they can be improved by overfitting. Test deviance measures how the model generalises.",
    cost = "Requires holding out ~20% of data from training (done in Step 3).",
    alt  = "Cross-validation (what we used in Step 5).",
    definition = "<b>Test deviance.</b> Out-of-sample Poisson deviance computed on the held-out test set. The honest measure of prediction quality."),

  qp = list(level = "Info",
    what = "Standard errors reported from Quasi-Poisson, not Poisson.",
    why  = "Poisson SEs are too tight under overdispersion (our dispersion = 1.66). Quasi inflates them by sqrt(1.66) for honest p-values.",
    cost = "No AIC for Quasi-Poisson (not a proper likelihood). We still use Poisson AIC for model comparison.",
    alt  = "Negative Binomial (another family that handles dispersion properly).",
    definition = "<b>Quasi-Poisson.</b> Shares Poisson's coefficient estimates but inflates standard errors by sqrt(dispersion)."))


# ---- 13. save ----------------------------------------------------------
saveRDS(list(
  m_base            = m_base,
  m_final           = m_final,
  m_final_qp        = m_final_qp,
  model_comparison  = model_comparison,
  coef_table        = coef_table,
  rating_plan       = rating_plan,
  interaction_grid  = interaction_grid,
  calib_train       = calib_train,
  calib_test        = calib_test,
  train_predictions = data.frame(ClaimNb = train$ClaimNb, Exposure = train$Exposure,
                                 pred_base = train$pred_base,
                                 pred_final = train$pred_final),
  test_predictions  = data.frame(ClaimNb = test$ClaimNb, Exposure = test$Exposure,
                                 pred_base = test$pred_base,
                                 pred_final = test$pred_final),
  mentor            = mentor,
  formula_text      = deparse(f_final)
), "outputs/09_final_frequency_glm.rds")

cat("\nSaved: outputs/09_final_frequency_glm.rds\n")
cat("Next: relaunch dashboard with shiny::runApp('dashboard')\n")
