# =============================================================================
# 01_data_setup.R
# -----------------------------------------------------------------------------
# Step 0 - Understand the data.
# Loads the two freMTPL2 files, merges them, applies the row-level fixes the
# research paper calls for, restricts to Ile-de-France, and saves one tidy
# data.frame that every later script will read.
#
# Inputs  : data/freMTPL2freq.rda      policy-level file (one row per policy)
#           data/freMTPL2sev.rda       claim-level file (one row per claim)
#
# Output  : outputs/01_data_setup.rds  policy-level with ClaimAmount merged in
#
# How to get the input files (do this once, before you run this script)
#   Option 1 - install the CASdatasets package and copy the two files out:
#     install.packages("CASdatasets",
#                      repos = "http://cas.uqam.ca/pub/",
#                      type  = "source")
#     library(CASdatasets)
#     data(freMTPL2freq); save(freMTPL2freq, file = "data/freMTPL2freq.rda")
#     data(freMTPL2sev);  save(freMTPL2sev,  file = "data/freMTPL2sev.rda")
#
#   Option 2 - download the two .rda files from the CAS site:
#       http://cas.uqam.ca/pub/
#     and drop them into D:/Pricing module/R-GLM/data/
#
# Run this script
#   In RStudio: open the file, Ctrl+Shift+S (Source with echo).
#   It should finish in a few seconds and print the four portfolio numbers.
# =============================================================================


# ---- 0. setup ---------------------------------------------------------------
# Make the working directory this script's folder, so paths like
# "data/..." and "outputs/..." resolve from here no matter where RStudio
# was started.
# this.path is the easiest cross-platform way; fall back to RStudio API if
# the package isn't installed.
if (requireNamespace("this.path", quietly = TRUE)) {
  setwd(dirname(this.path::this.path()))
} else if (requireNamespace("rstudioapi", quietly = TRUE) &&
           rstudioapi::isAvailable()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
}
cat("Working directory:", getwd(), "\n")

# Packages. Install any that are missing.
pkgs <- c("dplyr")
new  <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new)) install.packages(new)
suppressPackageStartupMessages(library(dplyr))

# Make sure the folders this script writes to exist.
dir.create("data",    showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)


# ---- 1. load the two files --------------------------------------------------
# load() reads an .rda file and brings its objects into the global environment
# under the names they were saved with: freMTPL2freq and freMTPL2sev.
stopifnot(file.exists("data/freMTPL2freq.rda"),
          file.exists("data/freMTPL2sev.rda"))
load("data/freMTPL2freq.rda")
load("data/freMTPL2sev.rda")

cat("Loaded freMTPL2freq:",
    format(nrow(freMTPL2freq), big.mark = ","), "policies\n")
cat("Loaded freMTPL2sev :",
    format(nrow(freMTPL2sev),  big.mark = ","), "claim lines\n")


# ---- 2. attach total claim amount to every policy ---------------------------
# freMTPL2sev has one row per claim. We sum its amounts per policy, then
# left-join onto the policy file so each policy row carries its total claim
# cost. Policies with no claim keep NA from the join, which we replace with 0.
sev_by_pol <- freMTPL2sev %>%
  group_by(IDpol) %>%
  summarise(ClaimAmount = sum(ClaimAmount), .groups = "drop")

dat <- freMTPL2freq %>%
  left_join(sev_by_pol, by = "IDpol") %>%
  mutate(ClaimAmount = ifelse(is.na(ClaimAmount), 0, ClaimAmount))

cat("After merge   :", format(nrow(dat), big.mark = ","),
    "policy rows,", ncol(dat), "columns\n")


# ---- 3. row-level caps from the research paper ------------------------------
# These are structural caps described in Noll, Salzmann & Wuthrich (2018).
# They sit here, not in feature engineering, because they fix data-entry
# oddities (exposure > 1, impossible claim counts) rather than modelling
# decisions.
#   * ClaimNb    cap at 4    - a handful of 5+ claims, too few to fit on
#   * Exposure   cap at 1    - a few rows have 1.001 or similar in the raw file
#   * BonusMalus cap at 150  - only 24 policies above 150 in the subset
# The variable-shape decisions (DrivAge bands, VehAge groups, VehPower cap,
# log Density, brand grouping, etc.) belong to Step 3 - Feature engineering,
# not here.
dat <- dat %>%
  mutate(
    ClaimNb    = pmin(ClaimNb,    4L),
    Exposure   = pmin(Exposure,   1),
    BonusMalus = pmin(BonusMalus, 150)
  )


# ---- 4. restrict to Ile-de-France ------------------------------------------
# The Region column is a factor. Different CASdatasets versions use either
# the old INSEE code "R11" or the full name "Ile-de-France" / "Ile de France",
# so we match any of them.
idf_labels <- c("R11", "Ile-de-France", "Ile de France",
                "\u00cele-de-France")   # accented version
is_idf <- as.character(dat$Region) %in% idf_labels
if (!any(is_idf)) {
  stop("No rows matched Ile-de-France. Region values seen: ",
       paste(levels(dat$Region), collapse = ", "))
}
idf <- dat[is_idf, ]
cat("Ile-de-France :", format(nrow(idf), big.mark = ","), "policies\n\n")


# ---- 5. portfolio summary (sanity check) ------------------------------------
# These are the four headline numbers from Step 0 of the notes.
# You should see something like:
#   Policies                      69,789
#   Earned exposure (years)       30,197
#   Total claims (ClaimNb)         2,591
#   Overall claim frequency         8.6%
summary_tbl <- data.frame(
  Measure = c("Policies",
              "Earned exposure (policy-years)",
              "Total claims (ClaimNb)",
              "Overall claim frequency"),
  Value   = c(
    format(nrow(idf),                big.mark = ",", trim = TRUE),
    format(round(sum(idf$Exposure)), big.mark = ",", trim = TRUE),
    format(sum(idf$ClaimNb),         big.mark = ",", trim = TRUE),
    paste0(round(100 * sum(idf$ClaimNb) / sum(idf$Exposure), 1), "%")
  )
)
cat("Portfolio snapshot (Ile-de-France):\n")
print(summary_tbl, row.names = FALSE)


# ---- 6. save for the next step ----------------------------------------------
# Everything downstream reads this one file. Keeping each step's output in
# its own RDS makes it safe to re-run any step without re-running the ones
# before it.
saveRDS(idf, "outputs/01_data_setup.rds")
cat("\nSaved: outputs/01_data_setup.rds\n")
cat("Done. Next: open the dashboard with  shiny::runApp('dashboard')\n")
