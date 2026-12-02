# =============================================================================
# 02_univariate_eda.R
# -----------------------------------------------------------------------------
# Step 1 - Univariate EDA
# Reads the cleaned Ile-de-France dataset from Step 0 and produces, for every
# variable, the numbers the dashboard needs to show its distribution:
#   - For numeric variables: five-number summary + mean + SD + skewness
#   - For categorical variables: count AND exposure breakdown per level
#   - For every variable: a short mentor note explaining what the shape means
#
# Input  : outputs/01_data_setup.rds
# Output : outputs/02_univariate_eda.rds
#
# Run from RStudio with  source("R scripts/02_univariate_eda.R")  or by
# double-clicking Start_dashboard.bat (which runs it automatically).
# =============================================================================


# ---- 0. setup ---------------------------------------------------------------
PROJECT_ROOT <- "D:/Pricing module/R- GLM"
setwd(PROJECT_ROOT)
cat("Working directory:", getwd(), "\n")

suppressPackageStartupMessages(library(dplyr))
dir.create("outputs", showWarnings = FALSE)


# ---- 1. load the Step 0 output ---------------------------------------------
stopifnot(file.exists("outputs/01_data_setup.rds"))
idf <- readRDS("outputs/01_data_setup.rds")
cat("Loaded", format(nrow(idf), big.mark = ","), "policies.\n")


# ---- 2. classify the variables ---------------------------------------------
# Features that go into the GLM later
numeric_vars     <- c("DrivAge", "VehAge", "VehPower", "Density", "BonusMalus")
categorical_vars <- c("VehBrand", "VehGas", "Area")

# Time variable (not a feature but needs looking at)
time_vars        <- c("Exposure")

# Responses
response_num     <- c("ClaimAmount")
response_count   <- c("ClaimNb")


# ---- 3. summary statistics for every numeric variable ----------------------
# Small helper so the output is consistent across variables.
num_summary <- function(x) {
  x  <- x[!is.na(x)]
  mn <- mean(x); s <- sd(x)
  skew <- if (s > 0) mean((x - mn)^3) / s^3 else 0
  data.frame(
    N        = length(x),
    Missing  = 0L,          # row-level NAs were handled in Step 0
    Min      = min(x),
    Q1       = unname(quantile(x, 0.25)),
    Median   = median(x),
    Mean     = mn,
    Q3       = unname(quantile(x, 0.75)),
    Max      = max(x),
    SD       = s,
    Skewness = skew
  )
}

numeric_stats <- do.call(rbind, lapply(
  c(time_vars, numeric_vars, response_count, response_num),
  function(v) cbind(Variable = v, num_summary(idf[[v]]))
))
rownames(numeric_stats) <- NULL
cat("Computed summary stats for",
    nrow(numeric_stats), "numeric / count variables.\n")


# ---- 4. count + exposure breakdown for every categorical variable ----------
cat_breakdown <- function(v) {
  x <- as.character(idf[[v]])
  tbl <- idf %>%
    mutate(.level = x) %>%
    group_by(.level) %>%
    summarise(
      Policies     = n(),
      Exposure     = sum(Exposure),
      Claims       = sum(ClaimNb),
      .groups      = "drop"
    ) %>%
    mutate(
      ShareCount   = Policies   / sum(Policies),
      ShareExposure = Exposure  / sum(Exposure),
      Frequency    = Claims     / Exposure        # claims per policy-year
    ) %>%
    arrange(desc(Exposure)) %>%
    rename(Level = .level)
  as.data.frame(tbl)
}

categorical_tables <- lapply(categorical_vars, cat_breakdown)
names(categorical_tables) <- categorical_vars
cat("Computed breakdowns for", length(categorical_tables), "categoricals.\n")


# ---- 5. mentor notes - one per variable ------------------------------------
# These are plain-language observations. The dashboard shows the matching one
# when the user picks a variable, so you (and anyone else looking) always see
# the "what this tells us" alongside the raw numbers.
mentor <- list(
  Exposure = list(
    level      = "Good",
    shape      = "Peak at 1.0 with a long shelf back towards 0.",
    meaning    = "Most policies ran the full year. A minority were new or cancelled partway.",
    decision   = "Used as log(Exposure) offset in the frequency GLM. Already capped at 1 in Step 0.",
    definition = "<b>Exposure.</b> Time at risk, measured in policy-years. One policy observed for a full year = 1.0."
  ),
  DrivAge = list(
    level      = "Check",
    shape      = "Bell-shape centred around 40 with thick tails at both ends.",
    meaning    = "Young and old drivers are over-represented vs a normal distribution. Classic motor pattern.",
    decision   = "Band it. A linear term cannot capture the U-shaped risk pattern we expect.",
    definition = "<b>Thick tails.</b> A distribution where values far from the mean are more common than a normal distribution would predict."
  ),
  VehAge = list(
    level      = "Check",
    shape      = "Strongly right-skewed: most cars 0-5 years old, long tail of older cars.",
    meaning    = "Portfolio is weighted towards new cars - typical for a motor book.",
    decision   = "Keep linear for now (one-way plot is almost flat); revisit in automated feature engineering (Step 6).",
    definition = "<b>Right skew.</b> A long tail on the high side of the distribution, so the mean is pulled above the median."
  ),
  VehPower = list(
    level      = "Check",
    shape      = "Concentrated at codes 4-7 (small/medium cars). Codes 10+ have very few policies.",
    meaning    = "High-power bins are too thin to fit reliably. The integer code is also not linear in kW.",
    decision   = "Cap at 9, treat as a factor (not continuous).",
    definition = "<b>Thin level.</b> A level with so few policies that its statistics are unreliable - usually under 2% of exposure."
  ),
  Density = list(
    level      = "Check",
    shape      = "Extremely right-skewed; spans several orders of magnitude (hundreds to tens of thousands).",
    meaning    = "Each doubling of density matters, not each unit increase.",
    decision   = "Use log(Density) in the GLM. After the log the distribution becomes roughly bell-shaped.",
    definition = "<b>Log transform.</b> Taking log(x) compresses large values and spreads small ones, turning multiplicative effects into additive ones a GLM can fit linearly."
  ),
  BonusMalus = list(
    level      = "Check",
    shape      = "Spike at 50 (max discount), secondary cluster at 100 (new drivers), thin tail to 150.",
    meaning    = "The dominant rating variable. Shape is clearly non-linear.",
    decision   = "Band it or spline it. The final model uses a natural cubic spline on BM.",
    definition = "<b>Bonus-malus.</b> French no-claims coefficient; 100 = new, 50 = max discount, >100 = malus. Capped at 150 in Step 0."
  ),
  VehBrand = list(
    level      = "Check",
    shape      = "B12 holds ~45% of exposure. B10, B11, B13, B14 each hold under 2%.",
    meaning    = "Severe class imbalance. Small brands won't give reliable coefficients.",
    decision   = "Group small brands into 'Other'. Simplest version: B12 vs Other.",
    definition = "<b>Class imbalance.</b> One level of a categorical variable holding most of the exposure, leaving other levels too thin to estimate reliably."
  ),
  VehGas = list(
    level      = "Good",
    shape      = "Binary: Diesel vs Regular, roughly split (Regular slightly more common in IdF).",
    meaning    = "Clean binary variable. No imbalance, no thin level, no missing.",
    decision   = "Use as-is. Reference level = Regular (the larger one).",
    definition = "<b>Binary variable.</b> A categorical variable with exactly two levels."
  ),
  Area = list(
    level      = "Info",
    shape      = "Six ordered levels A to F (rural to urban), skewed urban in IdF.",
    meaning    = "Ordinal, not just categorical - the order matters.",
    decision   = "Convert to integer 1-6 and treat as numeric in the GLM.",
    definition = "<b>Ordinal variable.</b> A categorical variable whose levels have a natural order (small/medium/large; A/B/C; grade 1-5)."
  ),
  ClaimNb = list(
    level      = "Info",
    shape      = "Massive spike at 0 (96.6% of policies). Thin tail at 1, 2, 3, 4.",
    meaning    = "Textbook zero-inflation. The response for the frequency GLM.",
    decision   = "Poisson GLM with log link and offset = log(Exposure). Already capped at 4 in Step 0.",
    definition = "<b>Zero-inflation.</b> A distribution with far more zeros than a standard distribution (Poisson, binomial) would produce from its mean."
  ),
  ClaimAmount = list(
    level      = "Info",
    shape      = "Zero for 96.6% of policies. For claims > 0: right-skewed, heavy tail, range euros to tens of thousands.",
    meaning    = "The response for the severity GLM. Fit only on policies with ClaimNb > 0.",
    decision   = "Gamma or lognormal in Step 8. Potentially cap the largest claims for stability.",
    definition = "<b>Heavy tail.</b> A distribution where very large values are far more likely than a Gamma or normal would predict - the classic fingerprint of insurance claim sizes."
  )
)

cat("Wrote mentor notes for", length(mentor), "variables.\n")


# ---- 6. write everything the dashboard needs -------------------------------
saveRDS(list(
  numeric_stats      = numeric_stats,
  categorical_tables = categorical_tables,
  mentor             = mentor,
  numeric_vars       = c(time_vars, numeric_vars, response_count, response_num),
  categorical_vars   = categorical_vars
), "outputs/02_univariate_eda.rds")

cat("\nSaved: outputs/02_univariate_eda.rds\n")
cat("Done. Next: refresh the dashboard with  shiny::runApp('dashboard')\n")