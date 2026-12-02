# =============================================================================
# 05_basic_glm.R
# -----------------------------------------------------------------------------
# Step 4 - Family selection + basic frequency GLM
# Fits three candidate models on the engineered train set:
#   - Poisson  (default)
#   - Quasi-Poisson (for honest SEs when overdispersed)
#   - Negative Binomial (handles overdispersion with a proper distribution)
# Builds coefficient / relativity / fit-statistics tables, and keeps the
# Poisson fit as the 'base' model for later steps.
#
# Input  : outputs/04_feature_engineering.rds
# Output : outputs/05_basic_glm.rds
# =============================================================================


# ---- 0. setup --------------------------------------------------------------
PROJECT_ROOT <- "D:/Pricing module/R- GLM"
setwd(PROJECT_ROOT)
cat("Working directory:", getwd(), "\n")

suppressPackageStartupMessages({
  library(dplyr)
  library(MASS)        # for glm.nb (Negative Binomial)
})
dir.create("outputs", showWarnings = FALSE)


# ---- 1. load Step 3 output -------------------------------------------------
stopifnot(file.exists("outputs/04_feature_engineering.rds"))
F3    <- readRDS("outputs/04_feature_engineering.rds")
train <- F3$train
test  <- F3$test
cat("Loaded train (", format(nrow(train), big.mark=","), " rows) and test (",
    format(nrow(test), big.mark=","), " rows).\n", sep = "")


# ---- 2. the model formula --------------------------------------------------
# Use the engineered columns from Step 3.
f_main <- ClaimNb ~ DrivAgeBand + VehAge + VehPowerFac + VehBrandGrp +
                    VehGas + BonusMalus + logDensity
cat("\nFormula:\n")
print(f_main)


# ---- 3. fit the three families ---------------------------------------------
cat("\nFitting Poisson...\n")
m_pois <- glm(f_main,
  family = poisson(link = "log"),
  offset = log(Exposure),
  data   = train)

cat("Fitting Quasi-Poisson...\n")
m_qp <- glm(f_main,
  family = quasipoisson(link = "log"),
  offset = log(Exposure),
  data   = train)

cat("Fitting Negative Binomial... (may take ~30s)\n")
# glm.nb puts the offset inside the formula rather than as its own argument.
f_main_nb <- update(f_main, . ~ . + offset(log(Exposure)))
m_nb <- glm.nb(f_main_nb, data = train, control = glm.control(maxit = 50))


# ---- 4. family summary -----------------------------------------------------
# Pearson dispersion from the Poisson fit
pearson_resid  <- residuals(m_pois, type = "pearson")
pearson_disp   <- sum(pearson_resid^2) / df.residual(m_pois)

family_summary <- data.frame(
  Family           = c("Poisson", "Quasi-Poisson", "Negative Binomial"),
  `AIC`            = c(round(AIC(m_pois), 1), NA, round(AIC(m_nb), 1)),
  `Pearson disp`   = c(round(pearson_disp, 3), round(summary(m_qp)$dispersion, 3),
                       NA),
  `theta (NB)`     = c(NA, NA, round(m_nb$theta, 3)),
  `Null deviance`  = c(round(m_pois$null.deviance, 1), round(m_qp$null.deviance, 1),
                       round(m_nb$null.deviance, 1)),
  `Residual dev.`  = c(round(m_pois$deviance, 1), round(m_qp$deviance, 1),
                       round(m_nb$deviance, 1)),
  `df residual`    = c(df.residual(m_pois), df.residual(m_qp), df.residual(m_nb)),
  check.names = FALSE, stringsAsFactors = FALSE)

cat("\nFamily summary:\n")
print(family_summary, row.names = FALSE)

cat("\n% deviance explained (Poisson): ",
    round(100 * (m_pois$null.deviance - m_pois$deviance) / m_pois$null.deviance, 2),
    "%\n", sep = "")


# ---- 5. coefficient tables for each family --------------------------------
# One tidy data.frame per family: Term, Estimate, SE, z, p, relativity
coef_table <- function(model, family_label) {
  s  <- summary(model)
  cm <- coef(s)
  data.frame(
    Family     = family_label,
    Term       = rownames(cm),
    Estimate   = round(cm[, "Estimate"], 4),
    SE         = round(cm[, 2],          4),
    z_or_t     = round(cm[, 3],          2),
    p_value    = round(cm[, 4],          6),
    Relativity = round(exp(cm[, "Estimate"]), 3),
    stringsAsFactors = FALSE)
}

coef_pois <- coef_table(m_pois, "Poisson")
coef_qp   <- coef_table(m_qp,   "Quasi-Poisson")
coef_nb   <- coef_table(m_nb,   "Negative Binomial")

cat("\nPoisson coefficient table (first 10 rows):\n")
print(head(coef_pois, 10), row.names = FALSE)


# ---- 6. side-by-side coefficient compare ----------------------------------
# Join by Term so you can see how estimates and SEs differ across families.
compare <- Reduce(function(a, b) merge(a, b, by = "Term", all = TRUE),
  list(
    coef_pois[, c("Term","Estimate","SE","p_value","Relativity")] |>
      setNames(c("Term","Est_Pois","SE_Pois","p_Pois","Rel_Pois")),
    coef_qp  [, c("Term","Estimate","SE","p_value")] |>
      setNames(c("Term","Est_QP","SE_QP","p_QP")),
    coef_nb  [, c("Term","Estimate","SE","p_value")] |>
      setNames(c("Term","Est_NB","SE_NB","p_NB"))
  ))

# Keep the natural term order (same as Poisson)
compare <- compare[match(coef_pois$Term, compare$Term), ]
rownames(compare) <- NULL


# ---- 7. interpretation table - every term with a plain-language sentence --
# For each term, produce an interpretation line: either 'per unit change' or
# 'relative to reference level'.
interpret_row <- function(row) {
  trm <- row$Term; rel <- row$Rel_Pois
  if (trm == "(Intercept)") {
    sprintf("Baseline log-rate = %s; baseline rate per year = %s (all factors at reference, continuous = 0).",
            round(row$Est_Pois, 3), round(exp(row$Est_Pois), 4))
  } else if (trm %in% c("VehAge", "BonusMalus", "logDensity")) {
    pct <- round(100 * (rel - 1), 2)
    sprintf("Per 1-unit increase in %s, frequency multiplies by %s (%+.1f%%).",
            trm, rel, pct)
  } else {
    # Factor level: Term looks like 'DrivAgeBand18-25' - split name and level
    ref_map <- list(
      DrivAgeBand = "36-45", VehPowerFac = "4", VehBrandGrp = "B12", VehGas = "Regular"
    )
    var_name <- NA; level <- NA
    for (vn in names(ref_map)) {
      if (startsWith(trm, vn)) { var_name <- vn
        level <- sub(paste0("^", vn), "", trm); break }
    }
    pct <- round(100 * (rel - 1), 1)
    if (!is.na(var_name)) {
      sprintf("%s = %s: frequency is %sx vs reference level %s (%+.1f%%).",
              var_name, level, rel, ref_map[[var_name]], pct)
    } else {
      sprintf("%s: relativity %s (%+.1f%%).", trm, rel, round(100*(rel-1),1))
    }
  }
}

interpretation <- data.frame(
  Term        = compare$Term,
  Relativity  = compare$Rel_Pois,
  Meaning     = vapply(seq_len(nrow(compare)), function(i)
                       interpret_row(compare[i, , drop = FALSE]), character(1)),
  stringsAsFactors = FALSE)

cat("\nSample interpretation lines:\n")
print(head(interpretation, 8), row.names = FALSE)


# ---- 8. mentor notes -------------------------------------------------------
mentor <- list(
  family = list(level = "Check",
    what = "Three families fitted: Poisson, Quasi-Poisson, Negative Binomial. Poisson is the base; the other two are comparisons.",
    why  = "Pearson dispersion on Poisson is above 1 (overdispersion); NB handles it with a proper likelihood, Quasi corrects only the SEs.",
    cost = "Poisson has a likelihood (AIC works); Quasi-Poisson has none; NB has one plus an extra parameter theta.",
    alt  = "Zero-inflated Poisson / hurdle models for extreme zero-inflation (not needed here).",
    definition = "<b>Family.</b> The probability distribution used for the response in a GLM (Poisson for counts, Gamma for severity, Binomial for 0/1)."),
  link = list(level = "Good",
    what = "Log link paired with Poisson.",
    why  = "Keeps predicted counts non-negative, makes coefficients multiplicative (rating-plan friendly), canonical for Poisson so the balance property holds.",
    cost = "Interpretation is on the log scale - we always exponentiate for the pricing story.",
    alt  = "Identity link (produces negative predictions - rarely used for counts); square-root link (older, uncommon).",
    definition = "<b>Link function.</b> The function g such that g(mean) = linear predictor. For Poisson, log; for Gamma, log; for Binomial, logit."),
  offset = list(level = "Good",
    what = "log(Exposure) added as an offset with coefficient fixed at 1.",
    why  = "Makes the model predict rates per year instead of counts per row - a 6-month policy gets half the expected count of a 12-month policy with same features.",
    cost = "One degree of freedom saved (coefficient not estimated).",
    alt  = "Weight by Exposure (used for Gamma severity in Step 8); or drop Exposure entirely (wrong for counts).",
    definition = "<b>Offset.</b> A term with a known coefficient (fixed at 1) added to the linear predictor. Used to scale predictions by exposure."),
  interp = list(level = "Info",
    what = "Coefficients interpreted as multiplicative relativities via exp(beta).",
    why  = "Log link means each factor multiplies the base rate - matches how rating plans are built and quoted.",
    cost = "Mental arithmetic to convert log-scale to natural scale - exp(0.1) ~ 1.10, exp(0.5) ~ 1.65, exp(1) ~ 2.72.",
    alt  = "Report on log scale (standard for statisticians but confusing for underwriters).",
    definition = "<b>Relativity.</b> The multiplier a factor applies to the base rate. Equals exp(coefficient) in a log-link GLM.")
)


# ---- 9. save --------------------------------------------------------------
saveRDS(list(
  m_pois          = m_pois,
  m_qp            = m_qp,
  m_nb            = m_nb,
  pearson_disp    = pearson_disp,
  family_summary  = family_summary,
  coef_pois       = coef_pois,
  coef_qp         = coef_qp,
  coef_nb         = coef_nb,
  compare         = compare,
  interpretation  = interpretation,
  mentor          = mentor,
  formula_text    = deparse(f_main)
), "outputs/05_basic_glm.rds")

cat("\nSaved: outputs/05_basic_glm.rds\n")
cat("Done. Next: refresh the dashboard with  shiny::runApp('dashboard')\n")
