# ============================================================
# Step 10: Rating Plan & Validation
# ------------------------------------------------------------
# Builds the final rating plan, scores the test portfolio,
# runs A-vs-E validation and computes Gini + lift.
# Also prices a few sample policies to show the rating plan in action.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(MASS)
})

cat("=== Step 10: Rating Plan & Validation ===\n\n")

# --- Self-locating -----------------------------------------
if (!dir.exists("outputs")) {
  for (p in c("..", "../..", "D:/Pricing module/R- GLM")) {
    if (dir.exists(file.path(p, "outputs"))) { setwd(p); break }
  }
}
if (!dir.exists("outputs")) stop("Can't find 'outputs/' folder.")

# --- Load --------------------------------------------------
F3 <- readRDS("outputs/04_feature_engineering.rds")
M7 <- readRDS("outputs/09_final_frequency_glm.rds")
M8 <- readRDS("outputs/10_severity_glm.rds")

train <- F3$train
test  <- F3$test

# --- Rebuild models ----------------------------------------
f_freq <- ClaimNb ~ DrivAgeBand + VehAge + VehPowerFac +
                    VehBrandGrp + VehGas + BonusMalus + logDensity +
                    offset(log(Exposure))
m_freq <- glm(f_freq, data = train, family = poisson(link = "log"))

train_sev <- train[train$ClaimNb > 0 & train$ClaimAmount > 0, ]
train_sev$AvgSeverity <- train_sev$ClaimAmount / train_sev$ClaimNb
f_sev <- AvgSeverity ~ DrivAgeBand + VehAge + VehPowerFac +
                       VehBrandGrp + VehGas + BonusMalus + logDensity
m_sev <- glm(f_sev, data = train_sev,
             family = Gamma(link = "log"),
             weights = ClaimNb)

# --- 1. Rating plan (relativities) -------------------------
freq_coefs <- coef(m_freq)
sev_coefs  <- coef(m_sev)

# Baseline PP = exp(freq intercept - log exposure term) x exp(sev intercept)
baseline_freq <- exp(freq_coefs["(Intercept)"])
baseline_sev  <- exp(sev_coefs["(Intercept)"])
baseline_pp   <- baseline_freq * baseline_sev

cat("Baseline frequency      :", round(baseline_freq, 4), "claims per policy-year\n")
cat("Baseline severity       :", round(baseline_sev,  1), "EUR per claim\n")
cat("Baseline pure premium   :", round(baseline_pp,   1), "EUR per policy-year\n\n")

# Build relativity table (for each non-intercept coefficient)
build_rel_table <- function(mdl, name) {
  co <- summary(mdl)$coefficients
  co <- co[rownames(co) != "(Intercept)", , drop = FALSE]
  data.frame(
    Model      = name,
    Term       = rownames(co),
    Estimate   = round(co[, "Estimate"], 4),
    Relativity = round(exp(co[, "Estimate"]), 3),
    `Change %` = paste0(round(100 * (exp(co[, "Estimate"]) - 1), 1), "%"),
    row.names  = NULL,
    check.names = FALSE
  )
}

rel_freq <- build_rel_table(m_freq, "Frequency")
rel_sev  <- build_rel_table(m_sev,  "Severity")

cat("--- Frequency relativities (first 10 rows) ---\n")
print(head(rel_freq, 10))
cat("\n--- Severity relativities (first 10 rows) ---\n")
print(head(rel_sev, 10))

# --- 2. Score test portfolio -------------------------------
test$pred_freq <- predict(m_freq, newdata = test, type = "response") / test$Exposure
test$pred_sev  <- predict(m_sev,  newdata = test, type = "response")
test$pred_pp   <- test$pred_freq * test$pred_sev
test$pred_loss <- test$pred_pp * test$Exposure

# --- 3. A vs E validation ----------------------------------
total_actual   <- sum(test$ClaimAmount)
total_expected <- sum(test$pred_loss)
ae_overall     <- total_actual / total_expected

cat("\n--- Overall A vs E on test ---\n")
cat("Total actual losses  :", round(total_actual, 0),   "EUR\n")
cat("Total expected losses:", round(total_expected, 0), "EUR\n")
cat("A/E ratio            :", round(ae_overall, 3),
    " (1.0 = perfect)\n\n")

# A vs E by decile
test$pp_dec <- ntile(test$pred_pp, 10)
ae_decile <- test |>
  group_by(pp_dec) |>
  summarise(
    n         = n(),
    exposure  = sum(Exposure),
    actual    = sum(ClaimAmount),
    expected  = sum(pred_loss),
    .groups   = "drop"
  ) |>
  mutate(ae_ratio = actual / expected,
         mean_pred_pp = expected / exposure,
         mean_obs_pp  = actual   / exposure)

cat("--- A vs E by predicted-PP decile ---\n")
print(ae_decile)

# --- 4. Gini coefficient (risk discrimination) -------------
gini_coeff <- function(actual, predicted, exposure) {
  d <- data.frame(a = actual, p = predicted, e = exposure)
  d <- d[order(d$p), ]
  d$cum_e <- cumsum(d$e)   / sum(d$e)
  d$cum_a <- cumsum(d$a)   / sum(d$a)
  # Lorenz: trapezoid integral
  lorenz <- sum(diff(c(0, d$cum_e)) * (c(0, d$cum_a[-nrow(d)]) + d$cum_a) / 2)
  1 - 2 * lorenz
}

gini <- gini_coeff(test$ClaimAmount, test$pred_pp, test$Exposure)
cat("\n--- Gini coefficient ---\n")
cat("Gini:", round(gini, 3), "  (0 = random, 1 = perfect)\n\n")

# --- 5. Sample policy pricing ------------------------------
# Pick 5 illustrative policies
set.seed(42)
sample_idx <- c(
  which(test$DrivAgeBand == "18-25" & test$BonusMalus >= 100)[1],
  which(test$DrivAgeBand == "26-35" & test$VehGas == "Diesel")[1],
  which(test$DrivAgeBand == "36-45")[1],
  which(test$DrivAgeBand == "46-55")[1],
  which(test$DrivAgeBand == "66-75" & test$BonusMalus <= 60)[1]
)
sample_idx <- sample_idx[!is.na(sample_idx)]

sample_quote <- test[sample_idx, c("DrivAgeBand","VehAge","VehPowerFac",
                                   "VehBrandGrp","VehGas","BonusMalus",
                                   "logDensity","Exposure",
                                   "pred_freq","pred_sev","pred_pp")]
sample_quote$annual_pure_premium <- round(sample_quote$pred_pp, 2)
sample_quote$pred_freq <- round(sample_quote$pred_freq, 4)
sample_quote$pred_sev  <- round(sample_quote$pred_sev,  1)
sample_quote$pred_pp   <- round(sample_quote$pred_pp,   2)

cat("--- Sample policy pricing (5 example policies) ---\n")
print(sample_quote)

# --- 6. Save ----------------------------------------------
rp_out <- list(
  baseline = list(
    freq = baseline_freq,
    sev  = baseline_sev,
    pp   = baseline_pp
  ),
  rel_freq      = rel_freq,
  rel_sev       = rel_sev,
  ae_overall    = ae_overall,
  ae_decile     = ae_decile,
  gini          = gini,
  sample_quote  = sample_quote,
  test_summary  = list(
    n            = nrow(test),
    total_exp    = sum(test$Exposure),
    total_actual = total_actual,
    total_pred   = total_expected,
    mean_obs_pp  = total_actual / sum(test$Exposure),
    mean_pred_pp = total_expected / sum(test$Exposure)
  )
)

saveRDS(rp_out, "outputs/12_rating_plan.rds")
cat("\nSaved: outputs/12_rating_plan.rds\n")
cat("=== Step 10 complete ===\n")
