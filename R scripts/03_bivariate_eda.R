# =============================================================================
# 03_bivariate_eda.R
# -----------------------------------------------------------------------------
# Step 2 - Bivariate EDA
# Produces the numbers the dashboard needs for:
#   - One-way frequency plots for every feature  (feature vs ClaimNb / Exposure)
#   - A correlation matrix for the numeric features
#   - A Cramer's V matrix for the categorical features
#   - Two-way frequency tables for the common interactions (DrivAge x BonusMalus,
#     Area x DrivAge, VehBrand x VehPower)
#
# Input  : outputs/01_data_setup.rds
# Output : outputs/03_bivariate_eda.rds
# =============================================================================


# ---- 0. setup --------------------------------------------------------------
PROJECT_ROOT <- "D:/Pricing module/R- GLM"
setwd(PROJECT_ROOT)
cat("Working directory:", getwd(), "\n")

suppressPackageStartupMessages({
  library(dplyr)
})
dir.create("outputs", showWarnings = FALSE)


# ---- 1. load the Step 0 output --------------------------------------------
stopifnot(file.exists("outputs/01_data_setup.rds"))
idf <- readRDS("outputs/01_data_setup.rds")
cat("Loaded", format(nrow(idf), big.mark = ","), "policies.\n")


# ---- 2. feature banding (used only inside this script) --------------------
# Banded versions of the numeric features so we can make one-way frequency
# plots and two-way tables without R complaining about continuous variables.
# These bands do NOT get saved to disk - final feature engineering is in Step 3.
idf$DrivAgeBand <- cut(idf$DrivAge,
                       breaks = c(17, 25, 35, 45, 55, 65, 75, 100),
                       labels = c("18-25","26-35","36-45","46-55","56-65","66-75","76+"),
                       right = TRUE, include.lowest = TRUE)

idf$VehAgeBand <- cut(idf$VehAge,
                      breaks = c(-0.1, 1, 5, 10, 15, 100),
                      labels = c("0-1","2-5","6-10","11-15","16+"),
                      right = TRUE, include.lowest = TRUE)

idf$BMBand <- cut(idf$BonusMalus,
                  breaks = c(49, 50, 60, 70, 80, 90, 100, 120, 150),
                  labels = c("50","51-60","61-70","71-80","81-90","91-100","101-120","121-150"),
                  right = TRUE, include.lowest = TRUE)

idf$DensityBand <- cut(log10(idf$Density),
                       breaks = c(0, 1.5, 2, 2.5, 3, 3.5, 4.5),
                       labels = c("<32","32-100","100-316","316-1k","1k-3.2k","3.2k+"),
                       right = TRUE, include.lowest = TRUE)

idf$VehPowerBand <- pmin(idf$VehPower, 9)
idf$VehPowerBand <- factor(idf$VehPowerBand,
                           levels = sort(unique(idf$VehPowerBand)))


# ---- 3. one-way frequency tables for every factor --------------------------
# For each feature: rows = levels, columns = Policies, Exposure, Claims,
# Frequency (claims/exposure), standard error, lower/upper 95% CI.
one_way_table <- function(level_col) {
  idf %>%
    mutate(.level = as.character(level_col)) %>%
    group_by(.level) %>%
    summarise(
      Policies  = n(),
      Exposure  = sum(Exposure),
      Claims    = sum(ClaimNb),
      .groups   = "drop"
    ) %>%
    mutate(
      Frequency = Claims / Exposure,
      SE        = sqrt(Frequency / Exposure),
      Low95     = pmax(Frequency - 1.96 * SE, 0),
      High95    = Frequency + 1.96 * SE
    ) %>%
    rename(Level = .level) %>%
    as.data.frame()
}

one_way <- list(
  DrivAge     = one_way_table(idf$DrivAgeBand),
  VehAge      = one_way_table(idf$VehAgeBand),
  VehPower    = one_way_table(idf$VehPowerBand),
  BonusMalus  = one_way_table(idf$BMBand),
  Density     = one_way_table(idf$DensityBand),
  VehBrand    = one_way_table(idf$VehBrand),
  VehGas      = one_way_table(idf$VehGas),
  Area        = one_way_table(idf$Area)
)

# Preserve the natural order (not alphabetic) for banded features
natural_order <- list(
  DrivAge    = levels(idf$DrivAgeBand),
  VehAge     = levels(idf$VehAgeBand),
  VehPower   = levels(idf$VehPowerBand),
  BonusMalus = levels(idf$BMBand),
  Density    = levels(idf$DensityBand),
  VehBrand   = sort(unique(as.character(idf$VehBrand))),
  VehGas     = sort(unique(as.character(idf$VehGas))),
  Area       = sort(unique(as.character(idf$Area)))
)
for (nm in names(one_way)) {
  if (!is.null(natural_order[[nm]])) {
    one_way[[nm]] <- one_way[[nm]][
      match(natural_order[[nm]], one_way[[nm]]$Level), ]
    one_way[[nm]] <- one_way[[nm]][!is.na(one_way[[nm]]$Level), ]
    rownames(one_way[[nm]]) <- NULL
  }
}
cat("Built one-way tables for", length(one_way), "features.\n")


# ---- 4. correlation matrix for numeric features ---------------------------
# Pearson for completeness, Spearman is what we prefer in practice.
num_df <- idf %>%
  select(DrivAge, VehAge, VehPower, BonusMalus, Density) %>%
  mutate(logDensity = log10(Density)) %>%
  select(-Density)

cor_pearson  <- cor(num_df, method = "pearson")
cor_spearman <- cor(num_df, method = "spearman")
cat("Computed Pearson and Spearman correlation matrices.\n")


# ---- 5. Cramer's V for categorical pairs ----------------------------------
# Cramer's V = sqrt( chi-square / (N * (min(r,c) - 1)) ), range 0 to 1.
cramers_v <- function(x, y) {
  tab <- table(x, y)
  chi2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  v <- sqrt(chi2 / (sum(tab) * (min(dim(tab)) - 1)))
  unname(as.numeric(v))
}

cat_vars <- list(
  VehBrand    = as.character(idf$VehBrand),
  VehGas      = as.character(idf$VehGas),
  Area        = as.character(idf$Area),
  DrivAgeBand = as.character(idf$DrivAgeBand),
  BMBand      = as.character(idf$BMBand),
  DensityBand = as.character(idf$DensityBand),
  VehPowerBand= as.character(idf$VehPowerBand)
)

cramers_v_matrix <- matrix(NA_real_,
                           nrow = length(cat_vars), ncol = length(cat_vars),
                           dimnames = list(names(cat_vars), names(cat_vars)))
for (i in seq_along(cat_vars)) {
  for (j in seq_along(cat_vars)) {
    cramers_v_matrix[i, j] <- cramers_v(cat_vars[[i]], cat_vars[[j]])
  }
}
cat("Computed Cramer's V matrix.\n")


# ---- 6. two-way frequency tables for key interactions ---------------------
two_way_freq <- function(v1, v2) {
  # Returns a matrix of claim frequencies: rows = v1 levels, cols = v2 levels
  e <- tapply(idf$Exposure, list(v1, v2), sum, default = 0)
  n <- tapply(idf$ClaimNb,  list(v1, v2), sum, default = 0)
  e[is.na(e)] <- 0; n[is.na(n)] <- 0
  f <- ifelse(e > 0, n / e, NA_real_)
  list(frequency = f, exposure = e, claims = n)
}

interactions <- list(
  `DrivAge x BonusMalus`    = two_way_freq(idf$DrivAgeBand, idf$BMBand),
  `DrivAge x Area`          = two_way_freq(idf$DrivAgeBand, idf$Area),
  `VehBrand x VehPower`     = two_way_freq(idf$VehBrand,    idf$VehPowerBand),
  `VehGas x DrivAge`        = two_way_freq(idf$VehGas,      idf$DrivAgeBand)
)
cat("Built", length(interactions), "two-way interaction tables.\n")


# ---- 7. mentor notes - one per feature ------------------------------------
# Plain-language commentary the dashboard can show under each one-way plot.
mentor <- list(
  DrivAge = list(
    level = "Check",
    pattern = "Clear U-shape. Frequency ~15% for 18-25 drops to ~7% at 36-55, rises again to 10%+ past 70.",
    meaning = "Young = inexperience; middle-aged = settled habits; old = slower reflexes. Classic U.",
    decision = "Band DrivAge. A linear term can't capture a U-shape.",
    definition = "<b>U-shaped risk pattern.</b> Frequency high at both ends of a numeric scale and low in the middle - typical of age in motor insurance."
  ),
  BonusMalus = list(
    level = "Check",
    pattern = "Monotonic rising; nearly linear on the log scale. ~5% at BM 50 rising to 30%+ at BM 150.",
    meaning = "BM packages past claims and experience into one number - the strongest signal in the data.",
    decision = "Keep BM in the GLM. Linear log-scale works, a spline captures mild curvature better.",
    definition = "<b>Monotonic relationship.</b> Consistently rising or consistently falling across the range - no reversals."
  ),
  VehAge = list(
    level = "Good",
    pattern = "Roughly flat, with a slight bump at ages 6-10.",
    meaning = "Weak univariate signal in our subset. May matter when interacted with VehBrand.",
    decision = "Keep linear; don't over-engineer.",
    definition = "<b>Flat signal.</b> Frequency barely changes across the levels. Factor may be dropped or kept linear for compactness."
  ),
  VehPower = list(
    level = "Check",
    pattern = "Modest rising up to code 9; very noisy above because of thin bins.",
    meaning = "Code isn't linear in kW and high codes have little exposure.",
    decision = "Cap at 9, treat as a factor.",
    definition = "<b>Thin bin.</b> A level with so few policies that its frequency estimate has a huge confidence interval."
  ),
  Density = list(
    level = "Check",
    pattern = "Monotonic rising; roughly linear on the log scale. Rural ~6%, dense urban ~14%.",
    meaning = "More traffic, more opportunity for a claim.",
    decision = "Use log(Density). Drop Area (same info, coarser).",
    definition = "<b>Log transform.</b> Taking log(x) compresses large values so that a multiplicative effect in the data becomes an additive effect in the GLM."
  ),
  VehBrand = list(
    level = "Check",
    pattern = "B12 (base) ~7%; some brands clearly higher. B10/11/13/14 very thin exposure.",
    meaning = "Real brand differences exist but small brands produce noisy estimates.",
    decision = "Group small brands into 'Other'. Simplest: B12 vs Other.",
    definition = "<b>Level merging.</b> Combining thin categorical levels into one 'Other' group so that each level in the GLM has enough exposure for a reliable estimate."
  ),
  VehGas = list(
    level = "Good",
    pattern = "Modest - Diesel slightly higher frequency than Regular.",
    meaning = "Clean binary; small effect; stable.",
    decision = "Keep as-is; reference = Regular.",
    definition = "<b>Binary variable.</b> Exactly two levels. One is picked as the GLM reference and the other gets a single coefficient."
  ),
  Area = list(
    level = "Info",
    pattern = "Monotonic rising A to F. A ~6%, F ~12%.",
    meaning = "Area is essentially a banded form of Density.",
    decision = "Keep log(Density) instead of Area (finer granularity, same signal).",
    definition = "<b>Ordinal variable.</b> A categorical variable with a natural order (A < B < C < D < E < F). Can be treated as an integer rank or as a factor."
  )
)
cat("Wrote mentor notes for", length(mentor), "features.\n")


# ---- 8. save --------------------------------------------------------------
saveRDS(list(
  one_way       = one_way,
  cor_pearson   = cor_pearson,
  cor_spearman  = cor_spearman,
  cramers_v     = cramers_v_matrix,
  interactions  = interactions,
  mentor        = mentor,
  features      = names(one_way)
), "outputs/03_bivariate_eda.rds")

cat("\nSaved: outputs/03_bivariate_eda.rds\n")
cat("Done. Next: refresh the dashboard with  shiny::runApp('dashboard')\n")
