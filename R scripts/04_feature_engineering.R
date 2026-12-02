# =============================================================================
# 04_feature_engineering.R
# -----------------------------------------------------------------------------
# Step 3 - Feature engineering (manual)
# Applies the transformations discussed in the Step 3 notes:
#   - DrivAge     -> 7 age bands (factor)
#   - VehAge      -> keep linear
#   - VehPower    -> cap at 9, factor
#   - BonusMalus  -> keep linear (already capped in Step 0)
#   - Density     -> log(Density)
#   - Area        -> drop (use log(Density) instead)
#   - VehBrand    -> B12 vs Other (factor)
#   - VehGas      -> keep as binary (reference = Regular)
# Then splits 80/20 into train/test with a fixed seed for reproducibility.
#
# Input  : outputs/01_data_setup.rds
# Output : outputs/04_feature_engineering.rds
# =============================================================================


# ---- 0. setup --------------------------------------------------------------
PROJECT_ROOT <- "D:/Pricing module/R- GLM"
setwd(PROJECT_ROOT)
cat("Working directory:", getwd(), "\n")

suppressPackageStartupMessages(library(dplyr))
dir.create("outputs", showWarnings = FALSE)


# ---- 1. load Step 0 output -------------------------------------------------
stopifnot(file.exists("outputs/01_data_setup.rds"))
idf <- readRDS("outputs/01_data_setup.rds")
cat("Loaded", format(nrow(idf), big.mark = ","), "policies.\n\n")


# ---- 2. apply the transformations ------------------------------------------
# DrivAge -> 7 bands
# Why: one-way is U-shaped (Step 2). Banding lets each age group have its own
# coefficient; linear would collapse the shape.
idf$DrivAgeBand <- cut(idf$DrivAge,
                       breaks = c(17, 25, 35, 45, 55, 65, 75, 100),
                       labels = c("18-25","26-35","36-45","46-55","56-65","66-75","76+"),
                       right = TRUE, include.lowest = TRUE)

# VehPower -> cap at 9, then factor
# Why: code isn't linear in kW; codes 10+ have thin exposure.
idf$VehPowerCap  <- pmin(idf$VehPower, 9)
idf$VehPowerFac  <- factor(idf$VehPowerCap)

# VehBrand -> B12 vs Other
# Why: small brands B10, B11, B13, B14 each have <2% of exposure; many medium
# brands have unstable coefficients. Simplest grouping that keeps the biggest
# brand clean.
idf$VehBrandGrp <- ifelse(as.character(idf$VehBrand) == "B12", "B12", "Other")
idf$VehBrandGrp <- factor(idf$VehBrandGrp, levels = c("B12", "Other"))

# Density -> log
# Why: spans 100 to 25,000 (many orders of magnitude); one-way linear on
# log scale.
idf$logDensity <- log(idf$Density)

# VehGas -> factor with Regular as reference
# Why: binary variable; the larger level (Regular) is the natural reference.
idf$VehGas <- factor(as.character(idf$VehGas), levels = c("Regular", "Diesel"))

# Keep VehAge and BonusMalus as plain numeric (linear in the GLM).

cat("Applied feature-engineering transformations.\n")


# ---- 3. summary of new columns ---------------------------------------------
feature_summary <- data.frame(
  Original      = c("DrivAge", "VehAge", "VehPower", "BonusMalus", "Density",
                    "Area", "VehBrand", "VehGas"),
  Transformation = c("7 age bands (factor)",
                     "kept linear",
                     "capped at 9, factor",
                     "kept linear (capped at 150 in Step 0)",
                     "log(Density)",
                     "dropped (collinear with log(Density))",
                     "B12 vs Other (factor)",
                     "binary factor, reference = Regular"),
  `New column`  = c("DrivAgeBand", "VehAge", "VehPowerFac", "BonusMalus",
                    "logDensity", "-", "VehBrandGrp", "VehGas"),
  Parameters    = c(6, 1, 5, 1, 1, 0, 1, 1),
  check.names = FALSE, stringsAsFactors = FALSE)

cat("\nFeature summary:\n")
print(feature_summary, row.names = FALSE)
cat("\nTotal parameters for features: ", sum(feature_summary$Parameters),
    " (+ 1 intercept)\n", sep = "")


# ---- 4. train/test split (80/20, seed 42) ---------------------------------
set.seed(42)
n        <- nrow(idf)
train_ix <- sample(seq_len(n), size = floor(0.8 * n))
train    <- idf[ train_ix, ]
test     <- idf[-train_ix, ]

split_check <- data.frame(
  Set        = c("Train", "Test"),
  Policies   = c(nrow(train), nrow(test)),
  Exposure   = c(sum(train$Exposure), sum(test$Exposure)),
  Claims     = c(sum(train$ClaimNb),  sum(test$ClaimNb)),
  Frequency  = c(sum(train$ClaimNb)/sum(train$Exposure),
                 sum(test$ClaimNb) /sum(test$Exposure))
)
cat("\nTrain/test split:\n")
print(split_check, row.names = FALSE)

# Sanity check: overall frequencies should be within ~0.5 percentage points
freq_gap <- 100 * abs(split_check$Frequency[1] - split_check$Frequency[2])
if (freq_gap > 1) warning("Train and test frequencies differ by ",
                          round(freq_gap, 2), " pp - consider a stratified split.")


# ---- 5. before/after summaries for the dashboard --------------------------
# For each original numeric feature, keep a tidy list showing the raw vs
# transformed distribution the dashboard can render.
before_after <- list(
  
  DrivAge = list(
    kind = "numeric_to_factor",
    before = idf$DrivAge,
    after_table = as.data.frame(table(idf$DrivAgeBand)),
    note = "Raw ages span 18-100; banded into 7 age groups so U-shape can be fit."
  ),
  
  VehPower = list(
    kind = "cap_and_factor",
    before = idf$VehPower,
    after_table = as.data.frame(table(idf$VehPowerFac)),
    note = "Capped at 9; codes 10+ had <150 policies total."
  ),
  
  Density = list(
    kind = "log_transform",
    before = idf$Density,
    after  = idf$logDensity,
    note = "log compresses the wide range and makes one-way linear."
  ),
  
  VehBrand = list(
    kind = "merge_levels",
    before_table = as.data.frame(table(idf$VehBrand)),
    after_table  = as.data.frame(table(idf$VehBrandGrp)),
    note = "Merged small brands into 'Other' so each GLM coefficient has enough exposure."
  ),
  
  Area = list(
    kind = "dropped",
    before_table = as.data.frame(table(idf$Area)),
    note = "Dropped - Cramer's V with log(Density) is ~0.66 (near-collinear). log(Density) is finer."
  )
)


# ---- 6. mentor notes -------------------------------------------------------
mentor <- list(
  DrivAge = list(level = "Check",
                 what     = "Banded into 7 groups: 18-25, 26-35, 36-45, 46-55, 56-65, 66-75, 76+.",
                 why      = "One-way frequency is U-shaped. A linear term cannot capture that; a factor can.",
                 cost     = "6 coefficients vs 1 for linear.",
                 alt      = "Hinge with knots at 25 and 70 (Step 6).",
                 definition = "<b>Binning (banding).</b> Replacing a continuous variable with a factor whose levels are value ranges."),
  VehPower = list(level = "Check",
                  what     = "Capped at 9, then treated as a factor with levels 4-9.",
                  why      = "Code isn't linear in kW; codes 10+ have thin exposure.",
                  cost     = "5 coefficients.",
                  alt      = "Ordinal integer 4-9 if the one-way turned out monotonic.",
                  definition = "<b>Factor conversion.</b> Treating a numeric code as a categorical factor so each level gets its own coefficient."),
  BonusMalus = list(level = "Good",
                    what     = "Kept as a continuous numeric (already capped at 150 in Step 0).",
                    why      = "One-way is monotonic and roughly linear on the log-frequency scale.",
                    cost     = "1 coefficient.",
                    alt      = "Natural cubic spline in the final model (Step 6).",
                    definition = "<b>Continuous feature.</b> A numeric variable entering the GLM as one column with one coefficient (one slope on the log scale)."),
  Density = list(level = "Check",
                 what     = "Replaced with log(Density). Kept as continuous.",
                 why      = "Density spans 100 to 25,000; log compresses the range and makes the one-way linear.",
                 cost     = "1 coefficient.",
                 alt      = "Band on log-scale percentiles.",
                 definition = "<b>Log transform.</b> Replacing x with log(x) so that multiplicative effects on x become additive on the linear predictor."),
  Area = list(level = "Info",
              what     = "Dropped in favour of log(Density).",
              why      = "Cramer's V with DensityBand is ~0.66; Area is essentially a banded Density.",
              cost     = "0 (removed).",
              alt      = "Keep both with regularisation (Step 5).",
              definition = "<b>Collinearity drop.</b> Removing one of two near-identical features so the GLM doesn't split one signal between them."),
  VehBrand = list(level = "Check",
                  what     = "Grouped into B12 (reference) vs Other.",
                  why      = "Small brands have <2% exposure each; coefficients would be unstable.",
                  cost     = "1 coefficient.",
                  alt      = "Keep B12, B4, B3, B1, B2 as separate levels; merge only B10, B11, B13, B14.",
                  definition = "<b>Level merging.</b> Combining thin categorical levels into one 'Other' group for stable estimation."),
  VehGas = list(level = "Good",
                what     = "Factor with Regular as reference, Diesel as the other level.",
                why      = "Clean binary; no thin levels; small but real signal.",
                cost     = "1 coefficient.",
                alt      = "None - binary stays binary.",
                definition = "<b>Reference level.</b> The level of a factor absorbed into the intercept. Every other level's coefficient reads 'how different from the reference'.")
)


# ---- 7. save ---------------------------------------------------------------
saveRDS(list(
  train            = train,
  test             = test,
  train_ix         = train_ix,
  feature_summary  = feature_summary,
  split_check      = split_check,
  before_after     = before_after,
  mentor           = mentor,
  seed             = 42
), "outputs/04_feature_engineering.rds")

cat("\nSaved: outputs/04_feature_engineering.rds\n")
cat("Done. Next: refresh the dashboard with  shiny::runApp('dashboard')\n")
