# =============================================================================
# 06_feature_selection.R
# -----------------------------------------------------------------------------
# Step 5 - Feature selection
#   1. AIC stepwise (both directions) starting from the Step 4 Poisson model
#   2. Lasso       (alpha = 1)  with cv.glmnet
#   3. Ridge       (alpha = 0)  with cv.glmnet
#   4. Elastic Net (alpha = 0.5) with cv.glmnet
#
# Produces coefficient/relativity tables, CV paths, and a side-by-side
# comparison of which features each method kept.
#
# Input  : outputs/04_feature_engineering.rds, outputs/05_basic_glm.rds
# Output : outputs/06_feature_selection.rds
# =============================================================================


# ---- 0. setup --------------------------------------------------------------
PROJECT_ROOT <- "D:/Pricing module/R- GLM"
setwd(PROJECT_ROOT)
cat("Working directory:", getwd(), "\n")

suppressPackageStartupMessages({
  pkgs <- c("dplyr", "MASS", "glmnet")
  new  <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
  if (length(new)) install.packages(new)
  library(dplyr); library(MASS); library(glmnet)
})
dir.create("outputs", showWarnings = FALSE)


# ---- 1. load Step 3 and Step 4 outputs -------------------------------------
stopifnot(file.exists("outputs/04_feature_engineering.rds"),
          file.exists("outputs/05_basic_glm.rds"))

F3    <- readRDS("outputs/04_feature_engineering.rds")
M4    <- readRDS("outputs/05_basic_glm.rds")
train <- F3$train
test  <- F3$test

cat("Loaded train (", format(nrow(train), big.mark = ","), " rows) and test (",
    format(nrow(test), big.mark = ","), " rows).\n", sep = "")


# ---- 2. the formula (same as Step 4) ---------------------------------------
f_main <- ClaimNb ~ DrivAgeBand + VehAge + VehPowerFac + VehBrandGrp +
                    VehGas + BonusMalus + logDensity


# ---- 3. AIC stepwise selection ---------------------------------------------
cat("\n[A] AIC stepwise selection (both directions)...\n")
m_full <- M4$m_pois
# step() uses AIC by default. "both" = can add or drop at each step.
m_step <- stepAIC(m_full,
  scope     = list(upper = f_main, lower = ~ 1),
  direction = "both",
  trace     = FALSE)

step_summary <- data.frame(
  Model         = c("Full (Step 4)", "AIC stepwise"),
  AIC           = c(round(AIC(m_full), 1), round(AIC(m_step), 1)),
  `k (params)`  = c(length(coef(m_full)), length(coef(m_step))),
  `Null dev.`   = c(round(m_full$null.deviance, 1), round(m_step$null.deviance, 1)),
  `Resid. dev.` = c(round(m_full$deviance, 1),      round(m_step$deviance, 1)),
  check.names = FALSE, stringsAsFactors = FALSE)
cat("\nStepwise summary:\n")
print(step_summary, row.names = FALSE)

# Which terms the stepwise kept
kept_terms   <- attr(terms(m_step), "term.labels")
dropped_terms <- setdiff(attr(terms(m_full), "term.labels"), kept_terms)
cat("\nKept terms   :", paste(kept_terms, collapse = ", "), "\n")
cat("Dropped terms:", ifelse(length(dropped_terms), paste(dropped_terms, collapse = ", "), "(none)"), "\n")


# ---- 4. Build the model matrix for glmnet ---------------------------------
# glmnet needs a numeric matrix. model.matrix() converts factors to dummies.
x_train <- model.matrix(f_main, data = train)[, -1]   # drop the intercept column
y_train <- train$ClaimNb
o_train <- log(train$Exposure)                        # offset

x_test  <- model.matrix(f_main, data = test)[, -1]
y_test  <- test$ClaimNb
o_test  <- log(test$Exposure)

cat("\nModel matrix size:", nrow(x_train), "x", ncol(x_train), "\n")


# ---- 5. Fit Lasso, Ridge, Elastic Net with CV -----------------------------
set.seed(42)
cat("\n[B] Lasso (alpha = 1)...\n")
cv_lasso <- cv.glmnet(x_train, y_train,
  family = "poisson",
  offset = o_train,
  alpha  = 1,
  nfolds = 5)

cat("[C] Ridge (alpha = 0)...\n")
cv_ridge <- cv.glmnet(x_train, y_train,
  family = "poisson",
  offset = o_train,
  alpha  = 0,
  nfolds = 5)

cat("[D] Elastic Net (alpha = 0.5)...\n")
cv_enet  <- cv.glmnet(x_train, y_train,
  family = "poisson",
  offset = o_train,
  alpha  = 0.5,
  nfolds = 5)

cat("\nLambda values:\n")
lambda_tbl <- data.frame(
  Method       = c("Lasso", "Ridge", "Elastic Net"),
  `lambda.min` = c(signif(cv_lasso$lambda.min, 4),
                   signif(cv_ridge$lambda.min, 4),
                   signif(cv_enet$lambda.min, 4)),
  `lambda.1se` = c(signif(cv_lasso$lambda.1se, 4),
                   signif(cv_ridge$lambda.1se, 4),
                   signif(cv_enet$lambda.1se, 4)),
  check.names = FALSE, stringsAsFactors = FALSE)
print(lambda_tbl, row.names = FALSE)


# ---- 6. Extract coefficients at lambda.1se --------------------------------
coef_at <- function(cv_fit, lbl) {
  co <- as.matrix(coef(cv_fit, s = "lambda.1se"))
  df <- data.frame(
    Term  = rownames(co),
    value = round(co[, 1], 4),
    stringsAsFactors = FALSE,
    check.names = FALSE)
  names(df)[2] <- lbl
  df
}
# Poisson full model (with same model matrix)
full_coef <- data.frame(
  Term   = c("(Intercept)", colnames(x_train)),
  Full   = round(coef(m_full)[match(c("(Intercept)", colnames(x_train)), names(coef(m_full)))], 4),
  stringsAsFactors = FALSE, check.names = FALSE)

step_coef <- data.frame(
  Term     = c("(Intercept)", colnames(x_train)),
  Stepwise = round(coef(m_step)[match(c("(Intercept)", colnames(x_train)), names(coef(m_step)))], 4),
  stringsAsFactors = FALSE, check.names = FALSE)

lasso_coef <- coef_at(cv_lasso, "Lasso")
ridge_coef <- coef_at(cv_ridge, "Ridge")
enet_coef  <- coef_at(cv_enet,  "ElasticNet")

compare_coef <- Reduce(function(a, b) merge(a, b, by = "Term", all = TRUE),
  list(full_coef, step_coef, lasso_coef, ridge_coef, enet_coef))

# Force natural order
term_order <- c("(Intercept)", colnames(x_train))
compare_coef <- compare_coef[match(term_order, compare_coef$Term), ]
rownames(compare_coef) <- NULL
# NA means the term wasn't in the model. For Lasso/Elastic Net where the coef
# was shrunk to 0, we keep 0 (not NA) so the table shows the shrinkage clearly.
cat("\nSide-by-side coefficient comparison (first 8 rows):\n")
print(head(compare_coef, 8), row.names = FALSE)


# ---- 7. Add relativities (exp of each coef) --------------------------------
compare_rel <- compare_coef
for (col in c("Full", "Stepwise", "Lasso", "Ridge", "ElasticNet")) {
  compare_rel[[col]] <- round(exp(compare_rel[[col]]), 3)
}
cat("\nSide-by-side relativities (first 8 rows):\n")
print(head(compare_rel, 8), row.names = FALSE)


# ---- 8. Features kept by each method --------------------------------------
kept_tbl <- data.frame(
  Term       = compare_coef$Term,
  Full       = !is.na(compare_coef$Full)       & compare_coef$Full       != 0,
  Stepwise   = !is.na(compare_coef$Stepwise)   & compare_coef$Stepwise   != 0,
  Lasso      = !is.na(compare_coef$Lasso)      & compare_coef$Lasso      != 0,
  Ridge      = !is.na(compare_coef$Ridge)      & compare_coef$Ridge      != 0,
  ElasticNet = !is.na(compare_coef$ElasticNet) & compare_coef$ElasticNet != 0,
  stringsAsFactors = FALSE)
cat("\nFeatures kept by each method (count):\n")
counts <- sapply(kept_tbl[-1], sum)
print(counts)


# ---- 9. CV path data (for plotting in the dashboard) ----------------------
cv_path <- function(cv_fit, name) {
  data.frame(
    Method      = name,
    log_lambda  = log(cv_fit$lambda),
    cvm         = cv_fit$cvm,
    cvup        = cv_fit$cvup,
    cvlo        = cv_fit$cvlo,
    nzero       = cv_fit$nzero,
    stringsAsFactors = FALSE)
}
cv_curves <- rbind(
  cv_path(cv_lasso, "Lasso"),
  cv_path(cv_ridge, "Ridge"),
  cv_path(cv_enet,  "ElasticNet"))


# ---- 10. Mentor notes -----------------------------------------------------
mentor <- list(
  step = list(level = "Good",
    what = "AIC stepwise with direction='both' starting from the Step 4 Poisson GLM.",
    why  = "Classical approach; interviewers expect to see it. Also acts as a sanity check against regularisation.",
    cost = "Greedy - doesn't guarantee the global best model.",
    alt  = "All-subsets (infeasible for 20+ features); regularisation (next).",
    definition = "<b>AIC stepwise.</b> Add or drop predictors one at a time, keep the change if AIC falls."),

  lasso = list(level = "Check",
    what = "L1 penalty (sum of |beta|) with cv.glmnet picking lambda.",
    why  = "Forces some coefficients to exactly 0 - automatic feature selection.",
    cost = "Can arbitrarily drop one from a correlated group, missing group-level signal.",
    alt  = "Elastic Net to retain correlated groups together.",
    definition = "<b>Lasso.</b> Regression with an L1 penalty. Shrinks some coefficients to exactly 0."),

  ridge = list(level = "Info",
    what = "L2 penalty (sum of beta^2) with cv.glmnet picking lambda.",
    why  = "Shrinks all coefficients toward 0 without eliminating any.",
    cost = "No feature selection - every term stays in the model.",
    alt  = "Lasso or Elastic Net for a leaner model.",
    definition = "<b>Ridge.</b> Regression with an L2 penalty. Shrinks coefficients without setting any to 0."),

  enet = list(level = "Good",
    what = "Elastic Net with alpha = 0.5 - half Lasso, half Ridge.",
    why  = "Best of both: can zero out weak features AND keep correlated groups together.",
    cost = "Two hyperparameters (alpha and lambda), though alpha is usually fixed.",
    alt  = "Grid search over alpha if time permits.",
    definition = "<b>Elastic Net.</b> alpha controls the L1/L2 mix. alpha=1 is Lasso, alpha=0 is Ridge."),

  cv = list(level = "Good",
    what = "5-fold cross-validation on the training set to choose lambda.",
    why  = "Picks the lambda that minimises out-of-sample error - avoids overfit lambda choices.",
    cost = "5x computation vs a single fit (fast here thanks to glmnet).",
    alt  = "10-fold CV (more accurate, slower); bootstrap resampling.",
    definition = "<b>Cross-validation.</b> Split into folds, fit on K-1, test on 1, repeat K times, average error.")
)


# ---- 11. Save --------------------------------------------------------------
saveRDS(list(
  m_full          = m_full,
  m_step          = m_step,
  cv_lasso        = cv_lasso,
  cv_ridge        = cv_ridge,
  cv_enet         = cv_enet,
  step_summary    = step_summary,
  lambda_tbl      = lambda_tbl,
  compare_coef    = compare_coef,
  compare_rel     = compare_rel,
  kept_tbl        = kept_tbl,
  kept_counts     = counts,
  cv_curves       = cv_curves,
  x_colnames      = colnames(x_train),
  dropped_terms   = dropped_terms,
  kept_terms      = kept_terms,
  mentor          = mentor,
  formula_text    = deparse(f_main)
), "outputs/06_feature_selection.rds")

cat("\nSaved: outputs/06_feature_selection.rds\n")
cat("Done. Next: refresh the dashboard with  shiny::runApp('dashboard')\n")
