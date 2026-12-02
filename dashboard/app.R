# =============================================================================
# dashboard/app.R
# GLM Pricing - Learning Dashboard
# Step 0, Step 1, Step 2 wired. Bivariate interaction view is now fully
# flexible - pick any two or three factors, choose from six chart types.
# =============================================================================

suppressPackageStartupMessages({
  pkgs <- c("shiny", "bslib", "DT", "glmnet", "MASS")
  new  <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
  if (length(new)) install.packages(new)
  library(shiny); library(bslib); library(DT); library(glmnet); library(MASS)
})

# ---- data ------------------------------------------------------------------
rds0 <- "../outputs/01_data_setup.rds"
rds1 <- "../outputs/02_univariate_eda.rds"
rds2 <- "../outputs/03_bivariate_eda.rds"
rds3 <- "../outputs/04_feature_engineering.rds"
rds4 <- "../outputs/05_basic_glm.rds"
rds5 <- "../outputs/06_feature_selection.rds"
rds7 <- "../outputs/09_final_frequency_glm.rds"
rds8 <- "../outputs/10_severity_glm.rds"
rds9 <- "../outputs/11_pure_premium.rds"
rds10 <- "../outputs/12_rating_plan.rds"
if (!file.exists(rds0)) stop("Run R scripts/01_data_setup.R first.")
if (!file.exists(rds1)) stop("Run R scripts/02_univariate_eda.R first.")
if (!file.exists(rds2)) stop("Run R scripts/03_bivariate_eda.R first.")
if (!file.exists(rds3)) stop("Run R scripts/04_feature_engineering.R first.")
has_step4 <- file.exists(rds4)
has_step5 <- file.exists(rds5)
has_step7 <- file.exists(rds7)
has_step8 <- file.exists(rds8)
has_step9 <- file.exists(rds9)
has_step10 <- file.exists(rds10)
idf  <- readRDS(rds0)
U    <- readRDS(rds1)
B    <- readRDS(rds2)
F3   <- readRDS(rds3)
M4   <- if (has_step4) readRDS(rds4) else NULL
M5   <- if (has_step5) readRDS(rds5) else NULL
M7   <- if (has_step7) readRDS(rds7) else NULL
M8   <- if (has_step8) readRDS(rds8) else NULL
M9   <- if (has_step9) readRDS(rds9) else NULL
M10  <- if (has_step10) readRDS(rds10) else NULL

n_policies   <- nrow(idf)
exposure     <- round(sum(idf$Exposure))
n_claims     <- sum(idf$ClaimNb)
frequency    <- sum(idf$ClaimNb) / sum(idf$Exposure)
share_france <- n_policies / 678013
overall_freq <- frequency

# All factors available for interaction pairs / triples (the banded versions
# of the numerics, plus the raw categoricals)
FACTOR_VARS <- c(
  "DrivAgeBand"  = "DrivAgeBand",
  "BMBand"       = "BMBand",
  "VehAgeBand"   = "VehAgeBand",
  "VehPowerBand" = "VehPowerBand",
  "DensityBand"  = "DensityBand",
  "Area"         = "Area",
  "VehBrand"     = "VehBrand",
  "VehGas"       = "VehGas"
)

dictionary <- data.frame(
  Column = c("IDpol","DrivAge","VehAge","VehPower","VehBrand","VehGas",
             "Area","Density","BonusMalus","Region",
             "Exposure","ClaimNb","ClaimAmount"),
  Type = c("Key","Numeric","Numeric","Numeric","Categorical","Categorical",
           "Ordinal","Numeric","Numeric","Categorical",
           "Numeric","Count","Numeric"),
  Group = c(rep("Driver / Car", 10), "Time", "Outcome", "Outcome"),
  Meaning = c(
    "Policy ID. Only used for the merge, never modelled.",
    "Driver's age in whole years. 18 is the minimum.",
    "Car's age in whole years at the start of the policy. 0 = brand new.",
    "Engine power band (integer code, 4 = small car, 15 = very powerful).",
    "Car brand, anonymised as B1-B14. B12 is the largest group (~45% of exposure).",
    "Fuel type: Diesel or Regular (petrol).",
    "Density band of the postcode: A (most rural) to F (most urban), ordered.",
    "Population density (people per km2) at the policyholder's postcode.",
    "French no-claims coefficient. 100 = new driver, 50 = max discount; capped at 150.",
    "French administrative region. Always Ile-de-France in this subset.",
    "How long the policy was observed, in years. Capped at 1.",
    "Number of claims on the policy during its exposure. Capped at 4.",
    "Total claim cost in euros across all claims. Zero if ClaimNb is zero."
  ),
  stringsAsFactors = FALSE
)


# ---- helpers ---------------------------------------------------------------
stat_card <- function(label, value, caption) {
  div(class = "p-4 rounded border bg-white",
      style = "box-shadow: 0 1px 2px rgba(0,0,0,0.04); min-height:160px;",
      div(class = "small text-muted mb-2", style="letter-spacing:.03em;", label),
      div(style = "font-size:2.4rem; font-weight:300; line-height:1.1;", value),
      div(class = "small text-muted mt-2", caption))
}
instr       <- function(...) div(class = "small text-muted mb-3",
                                 style = "line-height:1.5;", ...)
section_bar <- function(title) div(class = "px-3 py-2 mb-2 mt-4 rounded",
                                   style = "background:#f3f4f6; font-weight:500; color:#111;",
                                   title)
fix_item <- function(num, title, summary, body)
  accordion_panel(
    title = HTML(paste0("<span style='font-weight:600'>", num, ". ", title,
      "</span> <span class='text-muted small ms-2'>", summary, "</span>")),
    body)
badge <- function(level) {
  col <- c("Good"="#1b7f3b","Check"="#b26a00","Info"="#1d5fa8")[[level]]
  span(style = paste0("background:",col,";color:white;border-radius:4px;",
                      "padding:2px 10px;font-size:0.85em;"), level)
}
mentor_box <- function(title, level, lines, definition) {
  rows <- lapply(lines, function(x) {
    tags$p(class = "mb-2", tags$b(paste0(x$lab, ": ")), HTML(x$txt))
  })
  div(class = "border rounded p-4 mt-4", style = "background:#f8fafc;",
      div(class = "fw-semibold mb-3", badge(level), HTML("&nbsp;"), title),
      do.call(tagList, rows),
      div(class = "mt-2 p-3",
          style = "background:#eef4fb;border-left:3px solid #1d5fa8;border-radius:3px;",
          tags$b("Formal definition: "), HTML(definition)))
}

# Build a two-way frequency / exposure table from B$idf
two_way <- function(d, v1, v2) {
  x <- as.character(d[[v1]]); y <- as.character(d[[v2]])
  e <- tapply(d$Exposure, list(x, y), sum, default = 0)
  n <- tapply(d$ClaimNb,  list(x, y), sum, default = 0)
  e[is.na(e)] <- 0; n[is.na(n)] <- 0
  f <- ifelse(e > 0, n / e, NA_real_)
  list(frequency = f, exposure = e, claims = n)
}

# Pretty row/column order (uses levels if present)
level_order <- function(d, v) {
  if (is.factor(d[[v]])) levels(d[[v]]) else sort(unique(as.character(d[[v]])))
}

# ---- color helpers ---------------------------------------------------------
pal_lines <- function(n) colorRampPalette(c("#1d5fa8", "#b02a37"))(n)
pal_heat  <- function(n) colorRampPalette(c("white", "#fdd49e", "#fc8d59", "#b02a37"))(n)
pal_bars  <- function(n) colorRampPalette(c("#1d5fa8", "#b26a00", "#1b7f3b", "#b02a37"))(n)


# =============================================================================
# UI
# =============================================================================
ui <- page_navbar(
  title = "GLM Pricing - Ile-de-France",
  theme = bs_theme(
    bootswatch = "flatly", primary = "#1b365d",
    base_font = font_google("Inter"),
    heading_font = font_google("Inter"),
    "navbar-bg" = "#1b365d", "body-bg" = "#ffffff"
  ),
  bg = "#1b365d", underline = TRUE, fillable = FALSE,

  # ======================================================================
  # SETUP
  # ======================================================================
  nav_menu(title = "Setup",
    nav_panel("0. Data",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 240, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style = "letter-spacing:.06em;", "On this page"),
          tags$ul(class = "list-unstyled small mb-4",
            tags$li(class = "mb-1", "1.  Snapshot"),
            tags$li(class = "mb-1", "2.  Data fixes"),
            tags$li(class = "mb-1", "3.  Column dictionary")),
          hr(),
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style = "letter-spacing:.06em;", "Column filter"),
          checkboxGroupInput("dict_group", NULL,
            choices  = c("Driver / Car", "Time", "Outcome"),
            selected = c("Driver / Car", "Time", "Outcome"))),
        section_bar("Snapshot"),
        instr("The four numbers that frame the whole project."),
        fluidRow(
          column(3, stat_card("Ile-de-France policies",
            format(n_policies, big.mark = ","),
            sprintf("%s%% of France", formatC(100*share_france, digits=1, format="f")))),
          column(3, stat_card("Earned exposure",
            format(exposure, big.mark = ","), "policy-years observed")),
          column(3, stat_card("Claims",
            format(n_claims, big.mark = ","), "from the claims file")),
          column(3, stat_card("Overall frequency",
            paste0(round(100*frequency,1),"%"), "claims per policy-year"))),
        section_bar("Every data fix explained"),
        instr("Click a fix to open it."),
        accordion(open = NULL, multiple = FALSE,
          fix_item("1","Keep only Ile-de-France",
            paste0(format(678013-n_policies, big.mark=","), " policies removed"),
            p("Keep rows whose Region matches an Ile-de-France code.")),
          fix_item("2","Take claim counts from the claims file", "0 disagreements",
            p("Group severity by IDpol, sum, left-join onto the policy file.")),
          fix_item("3","Missing claim count / amount set to 0",
            paste0(format(sum(idf$ClaimNb == 0), big.mark=","), " policies with no claim"),
            p("The NA after the join is a genuine zero.")),
          fix_item("4","Cap ClaimNb at 4", "handful above 4", p("Wuthrich (2018).")),
          fix_item("5","Cap Exposure at 1", "a few at 1.001", p("Data-entry artefact.")),
          fix_item("6","Cap BonusMalus at 150", "~24 above 150",
            p("French tariff ceiling; too few points for a stable estimate."))),
        section_bar("Column dictionary"),
        instr("Every column, with role and plain-language meaning."),
        div(class = "border rounded bg-white p-3", DTOutput("dict"))
      )
    )
  ),

  # ======================================================================
  # EDA
  # ======================================================================
  nav_menu(title = "EDA",

    # ---- 1. Univariate --------------------------------------------------
    nav_panel("1. Univariate",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 260, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "Variable"),
          selectInput("u_var", NULL,
            choices = list(
              `Time` = c("Exposure" = "Exposure"),
              `Driver / car (numeric)` = c(
                "DrivAge" = "DrivAge", "VehAge" = "VehAge",
                "VehPower" = "VehPower", "Density" = "Density",
                "BonusMalus" = "BonusMalus"),
              `Driver / car (categorical)` = c(
                "VehBrand" = "VehBrand", "VehGas" = "VehGas", "Area" = "Area"),
              `Outcomes` = c(
                "ClaimNb" = "ClaimNb", "ClaimAmount" = "ClaimAmount")),
            selected = "DrivAge"),
          hr(),
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "Plot"),
          radioButtons("u_chart", NULL,
            choices = c("Histogram" = "hist", "Boxplot" = "box",
                        "Bar (count)" = "bar_n", "Bar (exposure)" = "bar_e"),
            selected = "hist"),
          hr(),
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "Options"),
          checkboxInput("u_log", "log-scale x-axis", FALSE),
          checkboxInput("u_smooth", "add smoothed curve", FALSE)
        ),
        section_bar(textOutput("u_header", inline = TRUE)),
        instr("Pick a variable on the left. Histograms show number of policies per bin."),
        fluidRow(
          column(7, div(class = "border rounded bg-white p-3", plotOutput("u_plot", height = "350px"))),
          column(5, div(class = "border rounded bg-white p-3",
            tags$h6(class = "mb-3 text-uppercase small text-muted",
                    style = "letter-spacing:.06em;", "Summary"),
            uiOutput("u_summary")))),
        uiOutput("u_mentor")
      )
    ),

    # ---- 2. Bivariate ---------------------------------------------------
    nav_panel("2. Bivariate",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 280, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("bv_view", NULL,
            choices = c("One-way frequency" = "oneway",
                        "Correlation (numeric)" = "cor",
                        "Cramer's V (categoricals)" = "cram",
                        "Interaction" = "inter"),
            selected = "oneway"),
          hr(),
          conditionalPanel("input.bv_view == 'oneway'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Feature"),
            selectInput("bv_feature", NULL, choices = B$features, selected = "BonusMalus"),
            checkboxInput("bv_show_ci", "show 95% confidence bands", TRUE),
            checkboxInput("bv_show_exp", "show exposure bars", TRUE)),
          conditionalPanel("input.bv_view == 'cor'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Method"),
            radioButtons("bv_cor_method", NULL,
              choices = c("Spearman (ranks)" = "spearman",
                          "Pearson (linear)" = "pearson"),
              selected = "spearman")),
          conditionalPanel("input.bv_view == 'inter'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Pick the factors"),
            selectInput("bv_x", "x-axis factor",   choices = FACTOR_VARS, selected = "DrivAgeBand"),
            selectInput("bv_y", "grouping factor", choices = FACTOR_VARS, selected = "BMBand"),
            selectInput("bv_z", "3rd factor (optional)",
              choices = c("None" = "", FACTOR_VARS), selected = ""),
            hr(),
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Chart type"),
            radioButtons("bv_inter_type", NULL,
              choices = c("Interaction plot (lines)" = "lines",
                          "Grouped bars (frequency)" = "grouped",
                          "Stacked bars (exposure)"  = "stacked",
                          "Heatmap (frequency)"      = "heat",
                          "Bubble plot (size = exposure)" = "bubble",
                          "Frequency distribution (hist)" = "hist"),
              selected = "lines"))),

        # --- Main area ---
        conditionalPanel("input.bv_view == 'oneway'",
          section_bar(textOutput("bv_oneway_header", inline = TRUE)),
          instr("Claim frequency by level of the chosen feature."),
          fluidRow(
            column(7, div(class = "border rounded bg-white p-3",
              plotOutput("bv_oneway_plot", height = "400px"))),
            column(5, div(class = "border rounded bg-white p-3",
              tags$h6(class="mb-3 text-uppercase small text-muted",
                      style = "letter-spacing:.06em;", "Table"),
              DTOutput("bv_oneway_table")))),
          uiOutput("bv_oneway_mentor")),

        conditionalPanel("input.bv_view == 'cor'",
          section_bar("Correlation between numeric features"),
          instr("Anything above |0.6| flags collinearity - consider dropping one."),
          div(class = "border rounded bg-white p-3",
              plotOutput("bv_cor_plot", height = "480px")),
          mentor_box(
            title = "What the correlation matrix tells us", level = "Check",
            lines = list(
              list(lab = "What to look for",
                   txt = "Cells far from zero - collinear pairs the GLM will struggle with."),
              list(lab = "In our data",
                   txt = "DrivAge and BonusMalus are negatively correlated (younger drivers have less time to build a bonus). We keep both; the GLM separates them."),
              list(lab = "Decision rule",
                   txt = "|r| &gt; 0.8 almost always means drop one. 0.6 to 0.8 means keep but watch.")
            ),
            definition = "<b>Correlation.</b> A number from -1 to +1 measuring how two numeric variables move together.")),

        conditionalPanel("input.bv_view == 'cram'",
          section_bar("Cramer's V between categorical features"),
          instr("A 0-to-1 measure of association."),
          div(class = "border rounded bg-white p-3",
              plotOutput("bv_cram_plot", height = "480px")),
          mentor_box(
            title = "What Cramer's V tells us", level = "Check",
            lines = list(
              list(lab = "What to look for", txt = "Cells with V above 0.5 - near-collinear categoricals."),
              list(lab = "In our data",
                   txt = "Area vs DensityBand is around 0.66 - very strong. We keep log(Density), drop Area."),
              list(lab = "Decision rule",
                   txt = "V &gt; 0.5 means drop one; 0.3-0.5 means consider; below 0.3 is safe.")
            ),
            definition = "<b>Cramer's V.</b> The categorical equivalent of correlation.")),

        conditionalPanel("input.bv_view == 'inter'",
          section_bar(textOutput("bv_inter_header", inline = TRUE)),
          instr("Pick the two (or three) factors on the left and choose a chart style.",
                " Each bar / cell shows its frequency in %. Hover over the chart for exact values.",
                " Non-parallel lines, non-uniform colour, or mismatched bar heights across levels = interaction."),
          div(class = "border rounded bg-white p-3",
              plotOutput("bv_inter_plot", height = "500px",
                hover = hoverOpts(id = "bv_inter_hover", delay = 100))),
          # Hover info panel
          div(class = "border rounded bg-white p-3 mt-2 small",
              style = "min-height: 60px;",
              uiOutput("bv_inter_hover_info")),
          mentor_box(
            title = "How to read an interaction", level = "Check",
            lines = list(
              list(lab = "What to look for",
                   txt = "Lines that fan out or cross, cells with non-uniform colour, bars of uneven heights across levels of the other factor."),
              list(lab = "In our data",
                   txt = "DrivAge x BonusMalus is the strongest interaction - the BM slope is steeper at young ages."),
              list(lab = "Decision rule",
                   txt = "Add an interaction to the GLM only if the test is significant, the lift is big, every joint cell has exposure, and the business explanation holds.")),
            definition = "<b>Interaction.</b> When the effect of one factor depends on the level of another. Captured in a GLM as a product term."))
      )
    ),

    # ---- 3. Feature engineering ----------------------------------------
    nav_panel("3. Feature engineering",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 240, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "Variable"),
          selectInput("fe_var", NULL,
            choices = names(F3$before_after), selected = "DrivAge"),
          hr(),
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("fe_view", NULL,
            choices = c("Before / After" = "ba",
                        "Train / Test split" = "split",
                        "Feature summary" = "summary"),
            selected = "ba")
        ),
        conditionalPanel("input.fe_view == 'ba'",
          section_bar(textOutput("fe_header", inline = TRUE)),
          instr("Each variable before and after the transformation. The parameter",
                " cost tells you how many coefficients this feature now takes in the GLM."),
          fluidRow(
            column(6, div(class = "border rounded bg-white p-3",
                tags$h6(class="mb-2 text-uppercase small text-muted", "Before"),
                plotOutput("fe_before", height = "300px"))),
            column(6, div(class = "border rounded bg-white p-3",
                tags$h6(class="mb-2 text-uppercase small text-muted", "After"),
                plotOutput("fe_after", height = "300px")))),
          uiOutput("fe_mentor")),

        conditionalPanel("input.fe_view == 'split'",
          section_bar("Train / Test split (80 / 20, seed = 42)"),
          instr("Train is used to fit coefficients; test is held out for honest performance.",
                " Frequencies should be close on both sides."),
          fluidRow(
            column(6, div(class = "border rounded bg-white p-3",
              tags$h6(class="mb-3 text-uppercase small text-muted", "Split summary"),
              DTOutput("fe_split_table"))),
            column(6, div(class = "border rounded bg-white p-3",
              tags$h6(class="mb-3 text-uppercase small text-muted", "Frequency on each side"),
              plotOutput("fe_split_plot", height = "280px")))),
          mentor_box(
            title = "Why split train/test now", level = "Info",
            lines = list(
              list(lab = "What it does",
                   txt = "Holds out 20% of policies as 'unseen' so we can honestly measure how well the final GLM generalises."),
              list(lab = "Why seed 42",
                   txt = "Reproducibility - same random split every time the script is run."),
              list(lab = "Sanity check",
                   txt = "Overall frequency should be close between train and test (within ~0.5 pp). Big gap = unlucky split or hidden structure.")),
            definition = "<b>Train / test split.</b> Random partition of the data; coefficients are estimated on train, performance metrics computed on test. Essential for detecting overfitting.")),

        conditionalPanel("input.fe_view == 'summary'",
          section_bar("Feature summary - all transformations at a glance"),
          instr("Every feature, what we did to it, and how many GLM coefficients it now costs.",
                " Lower parameter counts leave more degrees of freedom for interactions later."),
          div(class = "border rounded bg-white p-3", DTOutput("fe_summary_table")),
          mentor_box(
            title = "Parameter budget", level = "Check",
            lines = list(
              list(lab = "Current total",
                   txt = sprintf("~%d coefficients across the features plus 1 intercept = %d.",
                     sum(F3$feature_summary$Parameters), sum(F3$feature_summary$Parameters) + 1)),
              list(lab = "Rule of thumb",
                   txt = "Fewer parameters = more degrees of freedom left for interactions and less overfitting risk. We spend extra parameters only where the shape demands it (DrivAge, VehPower, VehBrand)."),
              list(lab = "What's next",
                   txt = "Step 4 fits the first GLM on this feature set. Step 5 lets automatic feature selection (lasso / elastic net) tune this further.")),
            definition = "<b>Parameter cost.</b> How many coefficients a feature contributes to the GLM. Linear = 1; factor with k levels = k-1."))
      )
    )
  ),

  nav_menu(title = "Frequency",

    # ---- 4. Basic GLM --------------------------------------------------
    nav_panel("4. Basic GLM",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 260, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("m4_view", NULL,
            choices = c("Family comparison"  = "fam",
                        "Coefficients & relativities" = "coef",
                        "Interpretation"    = "interp",
                        "Formula & fit"     = "fit"),
            selected = "fam"),
          hr(),
          conditionalPanel("input.m4_view == 'coef'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Family"),
            radioButtons("m4_family", NULL,
              choices = c("Poisson" = "Pois",
                          "Quasi-Poisson" = "QP",
                          "Negative Binomial" = "NB"),
              selected = "Pois"),
            hr(),
            checkboxInput("m4_show_sig", "colour significant p-values", TRUE))
        ),

        # ---- Family comparison ----
        conditionalPanel("input.m4_view == 'fam'",
          section_bar("Family comparison - Poisson vs Quasi-Poisson vs Negative Binomial"),
          instr("Three families, same formula and same offset. Poisson is the base. ",
                "Quasi-Poisson inflates the standard errors by sqrt(dispersion). ",
                "Negative Binomial uses a proper likelihood that allows the variance to exceed the mean."),
          fluidRow(
            column(4, uiOutput("m4_fam_card_pois")),
            column(4, uiOutput("m4_fam_card_qp")),
            column(4, uiOutput("m4_fam_card_nb"))),
          div(class = "border rounded bg-white p-3 mt-3",
              tags$h6(class="mb-3 text-uppercase small text-muted",
                      style = "letter-spacing:.06em;", "Side-by-side fit statistics"),
              DTOutput("m4_fam_table")),
          mentor_box(
            title = "How we pick a family", level = "Check",
            lines = list(
              list(lab = "What to look at",
                   txt = "Pearson dispersion for Poisson (want ~1), AIC gap between Poisson and NB (lower is better), theta for NB (small = strong overdispersion)."),
              list(lab = "In our data",
                   txt = "Dispersion sits above 1, NB AIC is lower than Poisson, so NB fits the spread better. Poisson stays as the base for its canonical offset and interpretable relativities; Quasi is kept only to report honest SEs."),
              list(lab = "Decision rule",
                   txt = "Poisson first. If dispersion is far from 1 and matters for inference, lean on NB for p-values or Quasi for SEs. Zero-inflated variants only when zeros are extreme AND structural.")),
            definition = "<b>Overdispersion.</b> Variance of the response larger than the mean. Poisson assumes Variance = Mean; Negative Binomial introduces a parameter theta so Variance = Mean + Mean^2 / theta.")),

        # ---- Coefficient table ----
        conditionalPanel("input.m4_view == 'coef'",
          section_bar(textOutput("m4_coef_header", inline = TRUE)),
          instr("Each row = one term of the GLM. Estimate is on the log scale; ",
                "Relativity = exp(Estimate). A relativity of 1.20 means +20% frequency vs the reference; 0.80 means -20%."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m4_coef_table")),
          mentor_box(
            title = "Reading a GLM coefficient table", level = "Info",
            lines = list(
              list(lab = "(Intercept)",
                   txt = "The log-rate when every factor is at its reference and every continuous feature is 0. exp(intercept) = baseline annual frequency."),
              list(lab = "Factor levels",
                   txt = "Each named level is 'how different from the reference level'. Reference level is absorbed into the intercept."),
              list(lab = "Continuous features",
                   txt = "Slope on the log scale per 1-unit change. exp(slope) is the per-unit multiplicative effect."),
              list(lab = "Significance",
                   txt = "p < 0.05 usually taken as meaningful. For Poisson with overdispersion, use the Quasi-Poisson p-values instead - they are the ones with inflated SEs.")),
            definition = "<b>Relativity.</b> The multiplier a factor applies to the base rate. Equals exp(coefficient) in a log-link GLM. This is the number underwriters quote in a rating plan.")),

        # ---- Interpretation ----
        conditionalPanel("input.m4_view == 'interp'",
          section_bar("One-line interpretation per term (Poisson model)"),
          instr("Each coefficient translated into plain English with the relativity attached. ",
                "This is the sentence you want handy for the interview."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m4_interp_table")),
          mentor_box(
            title = "The multiplicative story", level = "Good",
            lines = list(
              list(lab = "Rating-plan use",
                   txt = "Pick a policy. Start from the baseline frequency (exp intercept). Multiply by the relativity of each factor level that applies. That gives the expected claim frequency for that policy."),
              list(lab = "Why log link does this",
                   txt = "Log-link means exp(sum of betas) = product of exp(betas). Each factor contributes its own multiplier - clean, transparent, and the industry standard."),
              list(lab = "Sanity checks",
                   txt = "Young drivers should have relativities &gt; 1 vs mid-age; high BonusMalus should have relativities &gt; 1; log(Density) coefficient should be positive (cities riskier).")),
            definition = "<b>Multiplicative model.</b> A model where factors multiply rather than add. Log link makes a GLM multiplicative on the natural scale.")),

        # ---- Formula & fit ----
        conditionalPanel("input.m4_view == 'fit'",
          section_bar("The model formula and overall fit"),
          instr("What we fit, and how much of the variation it has explained."),
          fluidRow(
            column(8, div(class = "border rounded bg-white p-3",
              tags$h6(class="mb-3 text-uppercase small text-muted",
                      style="letter-spacing:.06em;", "Formula"),
              verbatimTextOutput("m4_formula"),
              tags$h6(class="mb-2 mt-3 text-uppercase small text-muted",
                      style="letter-spacing:.06em;", "Offset"),
              tags$p(class="small mb-0",
                "offset = log(Exposure) - predicts rate per year rather than count per row. ",
                "A 6-month policy is expected to produce half the claims of an otherwise identical 12-month one."))),
            column(4, uiOutput("m4_fit_stats"))),
          mentor_box(
            title = "Why log(Exposure) as an offset", level = "Good",
            lines = list(
              list(lab = "What",  txt = "A term added to the linear predictor with its coefficient fixed at 1."),
              list(lab = "Why",   txt = "The expected count of a Poisson claim-generation process scales linearly with time exposed. Putting log(Exposure) on the right with slope 1 encodes exactly that, making the model a rate model."),
              list(lab = "Cost",  txt = "Saves one degree of freedom (we don't estimate the coefficient - we know it is 1)."),
              list(lab = "If we drop it", txt = "The model would attribute 'fewer claims' to short policies as if they were lower-risk, which is wrong.")),
            definition = "<b>Offset.</b> A known-coefficient term in the linear predictor used to scale predictions by exposure."))
      )
    ),
    # ---- 5. Feature selection ------------------------------------------
    nav_panel("5. Feature selection",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 260, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("m5_view", NULL,
            choices = c("Method summary"             = "sum",
                        "AIC stepwise results"       = "step",
                        "CV curves (Lasso/Ridge/EN)" = "cv",
                        "Coefficient shrinkage path" = "shrink",
                        "Coefficients side by side"  = "coef",
                        "Features kept"              = "kept"),
            selected = "sum"),
          hr(),
          conditionalPanel("input.m5_view == 'cv'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Method"),
            radioButtons("m5_cv_method", NULL,
              choices = c("Lasso" = "Lasso",
                          "Ridge" = "Ridge",
                          "Elastic Net" = "ElasticNet"),
              selected = "Lasso")),
          conditionalPanel("input.m5_view == 'shrink'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Method"),
            radioButtons("m5_shrink_method", NULL,
              choices = c("Ridge" = "Ridge",
                          "Lasso" = "Lasso",
                          "Elastic Net" = "ElasticNet"),
              selected = "Ridge")),
          conditionalPanel("input.m5_view == 'coef'",
            checkboxInput("m5_show_rel", "Show relativities (exp of coef)", FALSE))
        ),

        # ---- Method summary ----
        conditionalPanel("input.m5_view == 'sum'",
          section_bar("Four methods tried, one story"),
          instr("We ran AIC stepwise plus three regularisation flavours (Lasso, Ridge, Elastic Net). ",
                "The cards below compare how many parameters each method kept and what their CV / AIC says."),
          fluidRow(
            column(3, uiOutput("m5_card_full")),
            column(3, uiOutput("m5_card_step")),
            column(3, uiOutput("m5_card_lasso")),
            column(3, uiOutput("m5_card_enet"))),
          div(class = "border rounded bg-white p-3 mt-3",
              tags$h6(class="mb-3 text-uppercase small text-muted",
                      style="letter-spacing:.06em;", "Lambda picked by CV"),
              DTOutput("m5_lambda_table")),
          mentor_box(
            title = "How we decide", level = "Check",
            lines = list(
              list(lab = "AIC stepwise",
                   txt = "Fast classical approach. Doesn't test every subset, but usually lands close to the best."),
              list(lab = "Lasso",
                   txt = "Produces the leanest model - drops some weak factor levels entirely."),
              list(lab = "Ridge",
                   txt = "Keeps every feature but shrinks all coefficients - good when you believe every term has some signal."),
              list(lab = "Elastic Net",
                   txt = "The one we tend to prefer - keeps correlated groups together AND can drop noise.")),
            definition = "<b>Feature selection.</b> Choosing which predictors stay in the final model, trading fit against complexity.")),

        # ---- AIC stepwise ----
        conditionalPanel("input.m5_view == 'step'",
          section_bar("AIC stepwise - full model vs selected"),
          instr("AIC comparison between the full Step 4 model and the model stepwise chose."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m5_step_table")),
          fluidRow(
            column(6, div(class = "border rounded bg-white p-3 mt-3",
              tags$h6(class="mb-2 text-uppercase small text-muted",
                      style="letter-spacing:.06em;", "Kept terms"),
              uiOutput("m5_kept_list"))),
            column(6, div(class = "border rounded bg-white p-3 mt-3",
              tags$h6(class="mb-2 text-uppercase small text-muted",
                      style="letter-spacing:.06em;", "Dropped terms"),
              uiOutput("m5_dropped_list")))),
          mentor_box(
            title = "What stepwise did", level = "Good",
            lines = list(
              list(lab = "What",  txt = "Ran step() with direction='both' starting from the full Step 4 Poisson GLM."),
              list(lab = "Why",   txt = "Benchmark against the regularisation methods and give a classical answer."),
              list(lab = "Watch", txt = "Stepwise is greedy. It can get stuck in a local optimum, especially with correlated predictors.")),
            definition = "<b>AIC stepwise.</b> Automatically add or drop predictors one at a time, keeping the change if AIC falls.")),

        # ---- CV curves ----
        conditionalPanel("input.m5_view == 'cv'",
          section_bar(textOutput("m5_cv_header", inline = TRUE)),
          instr("Cross-validation deviance (y-axis) across lambda values (x-axis, log scale). ",
                "Red dashed line = lambda.min (lowest CV error). Blue dashed line = lambda.1se (simplest within 1 SE)."),
          div(class = "border rounded bg-white p-3",
              plotOutput("m5_cv_plot", height = "600px")),
          mentor_box(
            title = "Reading the CV curve", level = "Check",
            lines = list(
              list(lab = "What you see",
                   txt = "Classic U-shape. At very high lambda (right side), the model is too shrunk to fit. At very low lambda (left side), it overfits."),
              list(lab = "lambda.min vs lambda.1se",
                   txt = "lambda.min = lowest CV deviance. lambda.1se = simplest model within 1 SE of the best - industry standard because it trades tiny CV loss for more interpretability."),
              list(lab = "Numbers at the top",
                   txt = "The count of non-zero features at each lambda. You can see Lasso 'dropping' features as lambda grows.")),
            definition = "<b>Cross-validation.</b> Split training into K folds, fit on K-1 and test on 1, repeat K times, average the error.")),

        # ---- Coefficient shrinkage path ----
        conditionalPanel("input.m5_view == 'shrink'",
          section_bar(textOutput("m5_shrink_header", inline = TRUE)),
          instr("Each line in the chart shows how one coefficient (β) changes as the ",
                "regularisation strength (lambda) grows. LEFT = little shrinkage, RIGHT = heavy shrinkage. ",
                "Ridge lines approach zero but never touch; Lasso / Elastic Net lines can hit zero exactly."),
          div(class = "border rounded bg-white p-3",
              plotOutput("m5_shrink_plot", height = "500px")),
          div(class = "border rounded bg-white p-3 mt-3",
              tags$h6(class="mb-3 text-uppercase small text-muted",
                      style = "letter-spacing:.06em;",
                      "Coefficient values at key lambdas (REAL values from our model)"),
              DTOutput("m5_shrink_table")),
          mentor_box(
            title = "How to read the shrinkage path", level = "Check",
            lines = list(
              list(lab = "Each coloured line",
                   txt = "One coefficient (one feature or factor level) and how its value changes as lambda grows."),
              list(lab = "Red dashed vertical line",
                   txt = "lambda.min - the best-fitting lambda from cross-validation."),
              list(lab = "Blue dashed vertical line",
                   txt = "lambda.1se - the simplest model whose CV error is tied with the best."),
              list(lab = "The table below",
                   txt = "Shows the actual numerical β values at 4 lambda milestones: min lambda (no shrinkage), lambda.min, lambda.1se, and max lambda (max shrinkage).")),
            definition = "<b>Shrinkage path.</b> A plot showing how every coefficient in the model changes across different penalty strengths. Reveals which features are robust (shrink slowly) vs weak (shrink fast to zero).")),

        # ---- Coefficient comparison ----
        conditionalPanel("input.m5_view == 'coef'",
          section_bar("Coefficients from every method, side by side"),
          instr("Full Step 4 model vs AIC stepwise vs Lasso vs Ridge vs Elastic Net. ",
                "Zero in a Lasso / Elastic Net column means that term was eliminated."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m5_coef_table")),
          mentor_box(
            title = "What the comparison tells us", level = "Good",
            lines = list(
              list(lab = "Strong predictors",
                   txt = "The terms with large non-zero coefficients across all five columns are the backbone of the model (BonusMalus, DrivAgeBand levels, logDensity)."),
              list(lab = "Where methods disagree",
                   txt = "Where Lasso has 0 but Stepwise keeps a term: that term is borderline. Where Ridge shrinks heavily but Stepwise keeps it: that term explains a small share."),
              list(lab = "Our conclusion",
                   txt = "Methods broadly agree on the top predictors. We go with the Elastic Net selection for the final frequency model in Step 7.")),
            definition = "<b>Relativity.</b> exp(coefficient). The multiplier a factor applies to the base rate.")),

        # ---- Features kept ----
        conditionalPanel("input.m5_view == 'kept'",
          section_bar("Which features each method kept"),
          instr("A tick means the method kept a non-zero coefficient for that term. ",
                "This is the fastest way to see which features are 'safe' (kept by everyone) vs 'borderline' (kept by some)."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m5_kept_table")),
          mentor_box(
            title = "How to read this table", level = "Check",
            lines = list(
              list(lab = "All five columns ticked",
                   txt = "A strong predictor - include in the final model."),
              list(lab = "Stepwise kept, Lasso dropped",
                   txt = "Borderline - AIC thought it was worth 1 degree of freedom, but Lasso's stricter penalty disagreed."),
              list(lab = "Only Ridge kept",
                   txt = "Weak predictor. Ridge keeps everything so this isn't a vote of confidence.")),
            definition = "<b>Shrinkage.</b> Pulling coefficients toward 0. Lasso can pull all the way to 0 (feature selection); Ridge can't."))
      )
    ),
    # ---- 6. Final frequency GLM --------------------------------------
    nav_panel("6. Final frequency GLM",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 260, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("m7_view", NULL,
            choices = c("Model evolution"          = "evo",
                        "Coefficient & relativity" = "coef",
                        "Interaction effect"       = "inter",
                        "Diagnostics"              = "diag"),
            selected = "evo"),
          hr(),
          conditionalPanel("input.m7_view == 'inter'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Chart type"),
            radioButtons("m7_inter_chart", NULL,
              choices = c("Line plot (interaction plot)" = "lines",
                          "Heatmap"                      = "heat",
                          "Grouped bars"                 = "bars"),
              selected = "lines")),
          conditionalPanel("input.m7_view == 'diag'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Diagnostic"),
            radioButtons("m7_diag_chart", NULL,
              choices = c("Calibration (pred vs obs)" = "calib",
                          "Lift chart (decile bars)"  = "lift",
                          "Residual vs predicted"     = "resid",
                          "Observed vs predicted by feature" = "feature"),
              selected = "calib"),
            conditionalPanel("input.m7_diag_chart == 'feature'",
              hr(),
              selectInput("m7_diag_feat", "Feature to check",
                choices = c("DrivAgeBand","VehPowerFac","VehBrandGrp",
                            "VehGas","BonusMalus","VehAge"),
                selected = "DrivAgeBand")))
        ),

        # ---- Model evolution ----
        conditionalPanel("input.m7_view == 'evo'",
          section_bar("Model evolution - Base vs Final"),
          instr("Comparison of the Step 4 base model with the Final model (base + DrivAgeBand x BonusMalus interaction). ",
                "The honest metric is TEST deviance - computed on held-out test data that wasn't used for training."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m7_evo_table")),
          mentor_box(
            title = "Why this comparison matters", level = "Good",
            lines = list(
              list(lab = "Base model",
                   txt = "The Step 4 Poisson GLM. Confirmed by Step 5's AIC stepwise as a solid baseline - every feature earned its parameter cost."),
              list(lab = "Final model",
                   txt = "Base + the strongest interaction we found in Step 2 (DrivAgeBand x BonusMalus). This captures that the BM slope is steeper for young drivers."),
              list(lab = "Why test deviance?",
                   txt = "Train AIC always improves when we add parameters. Test deviance tells us if the improvement is REAL (generalises to new data) or just training-noise fitting."),
              list(lab = "Our verdict",
                   txt = "If test deviance drops with the interaction, it's worth the 6 extra parameters. If not, we stay with the base model.")),
            definition = "<b>Test deviance.</b> Out-of-sample Poisson deviance on the held-out test set. The honest measure of generalisation.")),

        # ---- Coefficient & relativity ----
        conditionalPanel("input.m7_view == 'coef'",
          section_bar("Final model coefficients and relativities"),
          instr("Each row = one term in the final model. Relativity = exp(Estimate). ",
                "Change % shows how much each level multiplies the baseline frequency. ",
                "P-values are from Quasi-Poisson (honest under overdispersion)."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m7_coef_table")),
          mentor_box(
            title = "How to read this table", level = "Info",
            lines = list(
              list(lab = "(Intercept)",
                   txt = "Baseline log-rate. exp(intercept) = baseline frequency for a reference policy (all factors at reference level, continuous at 0)."),
              list(lab = "Main effects",
                   txt = "Each non-reference level or continuous feature gets its own beta. exp(beta) = multiplier on the baseline frequency."),
              list(lab = "Interaction terms",
                   txt = "DrivAgeBandXX:BonusMalus shows how much the BM slope differs for each age band compared to the reference (36-45). Positive = steeper slope for that band."),
              list(lab = "Significance",
                   txt = "p < 0.05 = statistically significant. We report Quasi-Poisson p-values because they're honest under overdispersion.")),
            definition = "<b>Rating plan.</b> The set of relativities that an underwriter applies to the baseline frequency to price a specific policy.")),

        # ---- Interaction effect ----
        conditionalPanel("input.m7_view == 'inter'",
          section_bar("Interaction effect: DrivAgeBand x BonusMalus"),
          instr("Pick a chart type on the left. ",
                "Line plot = classic interaction plot (non-parallel lines prove interaction). ",
                "Heatmap = colour-coded grid. Grouped bars = quick visual compare per BM level."),
          div(class = "border rounded bg-white p-3",
              plotOutput("m7_inter_plot", height = "500px",
                         hover = hoverOpts(id = "m7_inter_hover", delay = 150))),
          div(class = "border rounded bg-white p-3 mt-2 small",
              style = "min-height: 55px;",
              uiOutput("m7_inter_hover_info")),
          mentor_box(
            title = "What the interaction tells us", level = "Check",
            lines = list(
              list(lab = "No interaction",
                   txt = "Lines parallel (line plot) or stripes uniform (heatmap) = BM scales the same at every age."),
              list(lab = "With interaction",
                   txt = "Lines fan out or cross = BM scales DIFFERENTLY by age band. Young + high BM = extreme risk."),
              list(lab = "Business insight",
                   txt = "A young driver with BM=120 is riskier than an older driver with BM=120 because young drivers haven't had time to legitimately accumulate BM - high BM at young age signals bad driving history.")),
            definition = "<b>Interaction effect.</b> When one factor's effect depends on the level of another. Shown as non-parallel lines in an interaction plot.")),

        # ---- Diagnostics ----
        conditionalPanel("input.m7_view == 'diag'",
          section_bar(textOutput("m7_diag_header", inline = TRUE)),
          instr("Pick a diagnostic on the left sidebar. ",
                "Calibration = predicted vs observed by decile (points on diagonal = good). ",
                "Lift chart = ranked risk discrimination. ",
                "Residual vs predicted = patterns suggest model misspecification. ",
                "Observed vs predicted by feature = check if a single factor is biased."),
          div(class = "border rounded bg-white p-3",
              plotOutput("m7_diag_plot", height = "500px",
                         hover = hoverOpts(id = "m7_diag_hover", delay = 150))),
          div(class = "border rounded bg-white p-3 mt-2 small",
              style = "min-height: 55px;",
              uiOutput("m7_diag_hover_info")),
          conditionalPanel("input.m7_diag_chart == 'calib'",
            div(class = "border rounded bg-white p-3 mt-3",
                tags$h6(class="mb-3 text-uppercase small text-muted",
                        style="letter-spacing:.06em;",
                        "Test decile table (observed vs predicted)"),
                DTOutput("m7_calib_table"))),
          mentor_box(
            title = "How to read each diagnostic", level = "Good",
            lines = list(
              list(lab = "Calibration",
                   txt = "Points on the diagonal = predicted matches observed in each decile. Below = overprediction; above = underprediction."),
              list(lab = "Lift",
                   txt = "Observed frequency should RISE monotonically from low-risk decile to high-risk decile. A model with no discrimination shows a flat line."),
              list(lab = "Residual vs predicted",
                   txt = "Random scatter around 0 = good. A clear pattern (e.g. fan shape, curve) suggests the model missed something."),
              list(lab = "By feature",
                   txt = "Pick a feature. For each level, compare observed vs predicted. Mismatches flag where the model is biased for that level.")),
            definition = "<b>Diagnostics.</b> Visual checks that compare model predictions to reality in several ways. Different plots catch different kinds of model error."))
      )
    )),
  nav_menu(title = "Severity & PP",
    # ---- 7. Severity GLM ---------------------------------------------
    nav_panel("7. Severity GLM",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 260, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("m8_view", NULL,
            choices = c("Data overview"          = "data",
                        "Family comparison"      = "fam",
                        "Coefficients & relativities" = "coef",
                        "Diagnostics"            = "diag"),
            selected = "data"),
          hr(),
          conditionalPanel("input.m8_view == 'data'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Scale"),
            radioButtons("m8_data_scale", NULL,
              choices = c("Linear (EUR)" = "linear",
                          "Log scale"     = "log"),
              selected = "linear")),
          conditionalPanel("input.m8_view == 'diag'",
            div(class = "small fw-semibold text-uppercase text-muted mb-2",
                style="letter-spacing:.06em;", "Diagnostic"),
            radioButtons("m8_diag_chart", NULL,
              choices = c("Calibration by decile"       = "calib",
                          "Predicted vs Observed"       = "scatter",
                          "Residual vs Predicted"       = "resid",
                          "Observed vs Predicted by feature" = "feature"),
              selected = "calib"),
            conditionalPanel("input.m8_diag_chart == 'feature'",
              hr(),
              selectInput("m8_diag_feat", "Feature to check",
                choices = c("DrivAgeBand","VehAge","VehPowerFac",
                            "VehBrandGrp","VehGas","BonusMalus"),
                selected = "DrivAgeBand")))
        ),

        # ---- Data overview ----
        conditionalPanel("input.m8_view == 'data'",
          section_bar("Severity data overview"),
          instr("Severity is modelled only on policies that actually had a claim (ClaimNb > 0 and ClaimAmount > 0). ",
                "AvgSeverity = ClaimAmount / ClaimNb (mean claim size per policy). ",
                "Toggle Log scale on the left if the right tail makes the plot flat."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m8_data_summary")),
          div(class = "border rounded bg-white p-3 mt-2",
              plotOutput("m8_data_hist", height = "400px")),
          mentor_box(
            title = "Why we filter and what the shape tells us", level = "Good",
            lines = list(
              list(lab = "Why filter to positive claims",
                   txt = "Severity is UNDEFINED when there is no claim (0/0). We fit severity only on policies that had at least one claim, then multiply back by frequency later to get pure premium."),
              list(lab = "Why so few rows",
                   txt = "Our frequency is ~10%, so only about 1 in 10 policies ends up in the severity dataset. Severity is always noisier than frequency - fewer rows, higher variance."),
              list(lab = "Right-skewed shape",
                   txt = "Most claims cluster at small amounts (minor dents, windshields); a long tail of large claims (total losses, bodily injury). This is exactly Gamma territory."),
              list(lab = "Constant CV",
                   txt = "A group averaging EUR 500 might vary by +/-100; a group averaging EUR 5,000 by +/-1,000. Same % spread, bigger absolute spread - Var proportional to mean squared.")),
            definition = "<b>Coefficient of variation (CV).</b> SD divided by mean. Gamma assumes CV is constant across groups - the hallmark of insurance claim sizes.")),

        # ---- Family comparison ----
        conditionalPanel("input.m8_view == 'fam'",
          section_bar("Family comparison - Gamma vs Inverse Gaussian vs Lognormal"),
          instr("Three candidate families for severity. ",
                "Lower AIC = better in-sample fit. Lower Test RMSE / MAE = better out-of-sample prediction. ",
                "Dispersion for Gamma is squared CV; for Lognormal it's sigma squared on the log scale."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m8_fam_table")),
          mentor_box(
            title = "How to choose the family", level = "Check",
            lines = list(
              list(lab = "Gamma - our default",
                   txt = "Pairs with log link, delivers multiplicative relativities, assumes Var proportional to mean squared. Industry standard for motor severity."),
              list(lab = "Inverse Gaussian",
                   txt = "Heavier tail (Var proportional to mean cubed). Switch if claim sizes have extreme outliers that Gamma cannot absorb."),
              list(lab = "Lognormal",
                   txt = "Fit lm on log(AvgSeverity). Works if the log looks normal on a QQ-plot. Needs the smearing / sigma squared over 2 correction when back-transforming."),
              list(lab = "What we pick and why",
                   txt = "Compare AIC and test RMSE / MAE. Pick the family with the best out-of-sample fit; Gamma usually wins for motor TPL unless the tail is really heavy.")),
            definition = "<b>AIC.</b> -2 log-likelihood + 2k. Lower = better fit after paying for parameters. Note: not comparable across non-nested families unless on the same response scale; use test RMSE / MAE as the tiebreaker.")),

        # ---- Coefficients & relativities ----
        conditionalPanel("input.m8_view == 'coef'",
          section_bar("Severity coefficients and relativities (Gamma, log link)"),
          instr("Each row = one term in the final Gamma model. Relativity = exp(Estimate). ",
                "Interpretation: 'multiplier on the baseline average claim size'. ",
                "Example: relativity 1.15 for DrivAgeBand46-55 means claims from that band are 15% larger on average."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m8_coef_table")),
          mentor_box(
            title = "How to read severity relativities", level = "Info",
            lines = list(
              list(lab = "(Intercept)",
                   txt = "Baseline log average severity. exp(intercept) = average claim size for a reference policy (all factors at reference, continuous at 0)."),
              list(lab = "Main effects",
                   txt = "exp(beta) = multiplier on the baseline claim SIZE (not frequency). This is independent of how often claims happen."),
              list(lab = "Fewer features significant?",
                   txt = "Severity typically has WEAKER signal than frequency because the sample size is small and the response is very noisy. Expect more non-significant p-values here."),
              list(lab = "Signs often differ from frequency",
                   txt = "A feature can push frequency up but severity down (and vice versa). Young drivers have MORE claims but each one is often SMALLER. This is why we model them separately.")),
            definition = "<b>Severity relativity.</b> exp(beta) under a log link. Multiplier on the baseline claim SIZE conditional on a claim having happened.")),

        # ---- Diagnostics ----
        conditionalPanel("input.m8_view == 'diag'",
          section_bar(textOutput("m8_diag_header", inline = TRUE)),
          instr("Pick a diagnostic on the left. ",
                "Calibration = predicted vs observed average severity by decile. ",
                "Predicted vs Observed = scatter at the policy level. ",
                "Residual = deviance residual vs predicted - random scatter is good. ",
                "By feature = observed vs predicted average severity per level of a chosen feature."),
          div(class = "border rounded bg-white p-3",
              plotOutput("m8_diag_plot", height = "500px")),
          conditionalPanel("input.m8_diag_chart == 'calib'",
            div(class = "border rounded bg-white p-3 mt-3",
                tags$h6(class="mb-3 text-uppercase small text-muted",
                        style="letter-spacing:.06em;",
                        "Test decile table (observed vs predicted severity)"),
                DTOutput("m8_calib_table"))),
          mentor_box(
            title = "What each diagnostic shows", level = "Good",
            lines = list(
              list(lab = "Calibration by decile",
                   txt = "Sort test policies by predicted severity, split into 10 buckets, compare mean predicted vs mean observed. Points on the diagonal = well calibrated."),
              list(lab = "Predicted vs Observed",
                   txt = "Scatter at the policy level. Expect a lot of noise - severity is very noisy per policy. The AVERAGE trend should hug the diagonal."),
              list(lab = "Residual vs Predicted",
                   txt = "Deviance residuals vs predicted mean. Random scatter around 0 is the target. A funnel shape (increasing spread with predicted) suggests the variance assumption is off."),
              list(lab = "By feature",
                   txt = "Pick a factor. For each level, compare observed average severity vs predicted average severity. Mismatches flag where the model is biased for that level.")),
            definition = "<b>Deviance residual.</b> A signed measure of how far each observation sits from the model under the chosen family. Pearson residual is similar but scaled by root-variance."))
      )
    ),
    # ---- 8. Pure premium ---------------------------------------------
    nav_panel("8. Pure premium",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 260, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("m9_view", NULL,
            choices = c("Overview"            = "overview",
                        "Two-stage vs Tweedie" = "compare",
                        "Calibration by decile" = "calib"),
            selected = "overview")
        ),
        conditionalPanel("input.m9_view == 'overview'",
          section_bar("Pure premium overview"),
          instr("Pure premium = predicted frequency x predicted severity per policy-year. ",
                "This is the risk cost per policy before loading for expenses, profit, or risk margin."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m9_overview")),
          mentor_box(
            title = "Why two-stage over single Tweedie", level = "Good",
            lines = list(
              list(lab = "Two-stage (industry standard)",
                   txt = "Frequency (Poisson) x Severity (Gamma). Lets factors act differently on how OFTEN claims happen vs how BIG they are."),
              list(lab = "Tweedie",
                   txt = "Single GLM with power between 1 and 2. Clever but confounds frequency and severity. Harder to interpret in a rating plan."),
              list(lab = "What we did",
                   txt = "Two-stage as primary (Steps 7 and 8 reused). Tweedie fit for comparison only.")),
            definition = "<b>Pure premium.</b> Expected claim cost per policy-year. Does NOT include expenses, profit margin, or risk loading.")),
        conditionalPanel("input.m9_view == 'compare'",
          section_bar("Two-stage vs Tweedie on test set"),
          instr("Both models predict pure premium per policy-year. Lower RMSE / MAE = closer to observed PP."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m9_compare")),
          mentor_box(
            title = "How to read this table", level = "Info",
            lines = list(
              list(lab = "Test_Mean",
                   txt = "Exposure-weighted average predicted PP across the test set."),
              list(lab = "Test_RMSE",
                   txt = "Root mean square error vs observed PP. Sensitive to large claims."),
              list(lab = "Test_MAE",
                   txt = "Mean absolute error. More robust to large claims. Both small = better.")),
            definition = "<b>Tweedie.</b> A one-model approach that models PP directly. Common when freq and sev move in parallel.")),
        conditionalPanel("input.m9_view == 'calib'",
          section_bar("Pure premium calibration by decile (two-stage)"),
          instr("Sort test policies by predicted PP, split into 10 deciles. ",
                "A/E ratio close to 1 in every decile = calibrated; monotonically rising predicted PP = good discrimination."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m9_calib_table")),
          div(class = "border rounded bg-white p-3 mt-2",
              plotOutput("m9_calib_plot", height = "400px")),
          mentor_box(
            title = "What this proves", level = "Check",
            lines = list(
              list(lab = "If the diagonal holds",
                   txt = "Mean observed PP matches mean predicted PP in each decile - the model is well-calibrated."),
              list(lab = "Monotonic rise",
                   txt = "Observed PP goes up with predicted PP decile = model separates good risks from bad."),
              list(lab = "A/E ratio ~ 1",
                   txt = "Actual losses equal expected losses in every decile. Deployment-ready.")),
            definition = "<b>A/E ratio.</b> Actual / Expected losses. 1.0 = perfect calibration."))
      )
    )),
  # ---- 10. Rating plan ---------------------------------------------
  nav_menu(title = "Final",
    nav_panel("9. Rating plan & validation",
      layout_sidebar(fillable = FALSE,
        sidebar = sidebar(width = 260, open = "open", bg = "#fafafa", border = FALSE,
          div(class = "small fw-semibold text-uppercase text-muted mb-2",
              style="letter-spacing:.06em;", "View"),
          radioButtons("m10_view", NULL,
            choices = c("Baseline + relativities" = "rel",
                        "A vs E validation"       = "ae",
                        "Gini & lift"             = "gini",
                        "Sample policy quotes"    = "quote"),
            selected = "rel")
        ),
        conditionalPanel("input.m10_view == 'rel'",
          section_bar("Final rating plan - baseline and relativities"),
          instr("Baseline PP = exp(freq intercept) x exp(sev intercept). ",
                "Final premium = baseline x product of applicable relativities x exposure."),
          div(class = "border rounded bg-white p-3",
              uiOutput("m10_baseline_box")),
          div(class = "border rounded bg-white p-3 mt-3",
              tags$h6(class="mb-2 text-uppercase small text-muted", "Frequency relativities"),
              DTOutput("m10_rel_freq")),
          div(class = "border rounded bg-white p-3 mt-3",
              tags$h6(class="mb-2 text-uppercase small text-muted", "Severity relativities"),
              DTOutput("m10_rel_sev")),
          mentor_box(
            title = "How an underwriter uses this", level = "Good",
            lines = list(
              list(lab = "Step 1",
                   txt = "Start with the baseline pure premium."),
              list(lab = "Step 2",
                   txt = "Multiply by the frequency relativities for this policy's feature levels."),
              list(lab = "Step 3",
                   txt = "Multiply by the severity relativities for the same levels."),
              list(lab = "Step 4",
                   txt = "Multiply by exposure (if < 1 year) to get expected cost for the policy term."),
              list(lab = "Step 5 (outside the model)",
                   txt = "Add expenses, profit margin, risk loading to get the office premium.")),
            definition = "<b>Office premium.</b> The price shown to the customer. Pure premium is just the cost of risk.")),
        conditionalPanel("input.m10_view == 'ae'",
          section_bar("Actual vs Expected on test set"),
          instr("A/E close to 1.0 overall and in every decile = model is well-calibrated across the risk spectrum."),
          div(class = "border rounded bg-white p-3",
              uiOutput("m10_ae_overall")),
          div(class = "border rounded bg-white p-3 mt-3",
              DTOutput("m10_ae_decile")),
          mentor_box(
            title = "What A vs E tells you", level = "Check",
            lines = list(
              list(lab = "Overall A/E",
                   txt = "Does total predicted loss match total actual loss? If A/E = 1.0 - calibrated."),
              list(lab = "Per decile",
                   txt = "Does A/E hold across risk levels? If decile 10 shows A/E = 1.5, the model under-prices the top decile - action needed."),
              list(lab = "Interview use",
                   txt = "A vs E is the standard pricing validation metric. Mention it whenever a regulator or reviewer asks about model health.")),
            definition = "<b>A vs E.</b> The simplest and most important sanity check for a rating plan.")),
        conditionalPanel("input.m10_view == 'gini'",
          section_bar("Gini coefficient - risk discrimination"),
          instr("Gini measures how well the model ranks risks. 0 = random; 1 = perfect ranking. ",
                "Industry rule of thumb: motor PP models typically achieve Gini 0.20 - 0.35."),
          div(class = "border rounded bg-white p-3",
              uiOutput("m10_gini_box")),
          div(class = "border rounded bg-white p-3 mt-3",
              plotOutput("m10_lorenz", height = "450px")),
          mentor_box(
            title = "Interpreting Gini", level = "Info",
            lines = list(
              list(lab = "Gini 0 - 0.15",
                   txt = "Weak discrimination - model barely better than flat pricing."),
              list(lab = "Gini 0.15 - 0.25",
                   txt = "Moderate - typical for frequency-only models."),
              list(lab = "Gini 0.25 - 0.35",
                   txt = "Good - typical for full PP models in motor insurance."),
              list(lab = "Gini > 0.35",
                   txt = "Strong - usually requires either very clean portfolio or inclusion of telematics / claim-history features.")),
            definition = "<b>Gini.</b> Twice the area between the Lorenz curve and the diagonal. 0 = random, 1 = perfect.")),
        conditionalPanel("input.m10_view == 'quote'",
          section_bar("Sample policy quotes - rating plan in action"),
          instr("Five illustrative policies run through the full rating plan. ",
                "Each row shows the feature values, predicted frequency, predicted severity, and the resulting pure premium."),
          div(class = "border rounded bg-white p-3",
              DTOutput("m10_quote_table")),
          mentor_box(
            title = "Interview framing", level = "Good",
            lines = list(
              list(lab = "What this shows",
                   txt = "The rating plan applied end-to-end: input policy features -> output pure premium in EUR per year."),
              list(lab = "Reading a quote",
                   txt = "pred_freq = expected claims per year; pred_sev = expected EUR per claim; pred_pp = EUR per policy-year."),
              list(lab = "Caveat",
                   txt = "This is pure premium - the risk cost. The office premium adds expenses, profit margin, risk loading on top.")),
            definition = "<b>Quote.</b> The end output of a rating plan for one specific policy."))
      )
    ))
)


# =============================================================================
# server
# =============================================================================
server <- function(input, output, session) {

  # ---- Step 0 ------------------------------------------------------------
  dict_filtered <- reactive({
    d <- dictionary; d[d$Group %in% input$dict_group, , drop = FALSE]
  })
  output$dict <- renderDT({
    datatable(dict_filtered(), rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 15, dom = "t", ordering = FALSE,
        columnDefs = list(list(width = "110px", targets = 0),
                          list(width = "100px", targets = 1),
                          list(width = "140px", targets = 2)))) |>
      formatStyle("Group", fontWeight = "500",
        color = styleEqual(c("Driver / Car","Time","Outcome"),
                           c("#1b365d","#1b7f3b","#b02a37")))
  })

  # ---- Step 1 ------------------------------------------------------------
  is_cat <- reactive(input$u_var %in% U$categorical_vars)
  output$u_header <- renderText(paste0("Univariate - ", input$u_var))
  observeEvent(input$u_var, {
    if (input$u_var %in% U$categorical_vars) {
      updateRadioButtons(session, "u_chart", selected = "bar_e")
    } else { updateRadioButtons(session, "u_chart", selected = "hist") }
  })
  output$u_plot <- renderPlot({
    v <- input$u_var; op <- par(mar = c(4.5, 4.5, 2, 1)); on.exit(par(op))
    if (is_cat()) {
      tab <- U$categorical_tables[[v]]
      if (input$u_chart == "bar_n") {
        bp <- barplot(tab$Policies, names.arg = tab$Level, las = 2,
                      col = "#1d5fa8", border = "white",
                      ylab = "Number of policies",
                      main = paste(v, "- policies by level"))
        text(bp, tab$Policies, labels = formatC(tab$Policies, big.mark=",", format="d"),
             pos = 3, cex = 0.75, xpd = TRUE)
      } else {
        bp <- barplot(tab$Exposure, names.arg = tab$Level, las = 2,
                      col = "#1b7f3b", border = "white",
                      ylab = "Exposure (policy-years)",
                      main = paste(v, "- exposure by level"))
        text(bp, tab$Exposure, labels = formatC(tab$Exposure, big.mark=",", format="d"),
             pos = 3, cex = 0.75, xpd = TRUE)
      }
    } else {
      x  <- idf[[v]]
      ex <- idf$Exposure
      if (input$u_log) {
        keep <- x > 0 & !is.na(x)
        xp   <- log10(x[keep]); wt <- ex[keep]
        xlab <- paste0("log10(", v, ")")
      } else {
        keep <- !is.na(x)
        xp   <- x[keep]; wt <- ex[keep]
        xlab <- v
      }
      if (input$u_chart == "box") {
        boxplot(xp, horizontal = TRUE, col = "#eaf0f7", border = "#1b365d",
                xlab = xlab, main = paste(v, "- boxplot"))
      } else if (v %in% c("ClaimNb")) {
        t <- table(x)
        bp <- barplot(t, col = "#1d5fa8", border = "white",
          ylab = "Number of policies", xlab = v, main = paste(v, "- by claim count"))
        text(bp, t, labels = formatC(t, big.mark=",", format="d"),
             pos = 3, cex = 0.75, xpd = TRUE)
      } else if (input$u_chart == "bar_e") {
        # ---- Exposure-weighted histogram -------------------------
        h <- hist(xp, breaks = 40, plot = FALSE)
        nb <- length(h$mids)
        bin_exp <- numeric(nb)
        # Assign each observation to its bin
        bin_idx <- findInterval(xp, h$breaks, rightmost.closed = TRUE,
                                all.inside = TRUE)
        for (i in seq_len(nb)) {
          bin_exp[i] <- sum(wt[bin_idx == i], na.rm = TRUE)
        }
        bp <- barplot(bin_exp, names.arg = round(h$mids, 1), las = 2,
                      col = "#1b7f3b", border = "white",
                      ylab = "Exposure (policy-years)", xlab = xlab,
                      main = paste(v, "- EXPOSURE by", xlab),
                      cex.names = 0.75)
      } else {
        # ---- Histogram / Bar (count) -----------------------------
        h <- hist(xp, breaks = 40, col = "#eaf0f7", border = "white",
                  main = paste(v, "- number of policies by", xlab),
                  xlab = xlab, ylab = "Number of policies", freq = TRUE)
        if (isTRUE(input$u_smooth) && length(unique(xp)) > 5) {
          d <- density(xp, na.rm = TRUE)
          bin_width <- h$mids[2] - h$mids[1]
          lines(d$x, d$y * bin_width * length(xp), col = "#1b365d", lwd = 2)
        }
      }
    }
  })
  output$u_summary <- renderUI({
    v <- input$u_var; fmt <- function(x, d=2) format(round(x,d), big.mark=",", trim=TRUE)
    if (is_cat()) {
      tab <- U$categorical_tables[[v]]
      rows <- lapply(seq_len(nrow(tab)), function(i) {
        tags$tr(tags$td(tab$Level[i]),
          tags$td(style="text-align:right;", format(tab$Policies[i], big.mark=",")),
          tags$td(style="text-align:right;",
                  paste0(round(100*tab$ShareExposure[i],1), "%")))})
      tagList(tags$p(class="small text-muted mb-2", "Each level with policy count and exposure share."),
        tags$table(class="table table-sm table-striped small mb-0",
          tags$thead(tags$tr(tags$th("Level"),
            tags$th("Policies", style="text-align:right;"),
            tags$th("Exposure share", style="text-align:right;"))),
          tags$tbody(rows)))
    } else {
      s <- U$numeric_stats[U$numeric_stats$Variable == v, ]
      lab <- function(l, val) tags$tr(tags$td(l, class="small text-muted"),
                                      tags$td(style="text-align:right;", val))
      tagList(tags$table(class="table table-sm small mb-0",
        tags$tbody(
          lab("N", format(s$N, big.mark=",")),
          lab("Missing", s$Missing), lab("Min", fmt(s$Min, 3)),
          lab("Q1", fmt(s$Q1, 3)), lab("Median", fmt(s$Median, 3)),
          lab("Mean", fmt(s$Mean, 3)), lab("Q3", fmt(s$Q3, 3)),
          lab("Max", fmt(s$Max, 3)), lab("SD", fmt(s$SD, 3)),
          lab("Skewness", fmt(s$Skewness, 2)))))
    }
  })
  output$u_mentor <- renderUI({
    v <- input$u_var; m <- U$mentor[[v]]; if (is.null(m)) return(NULL)
    mentor_box(title = paste("What", v, "tells us"), level = m$level,
      lines = list(
        list(lab = "Shape", txt = m$shape),
        list(lab = "What this means", txt = m$meaning),
        list(lab = "Decision for the model", txt = m$decision)),
      definition = m$definition)
  })

  # ---- Step 2 ------------------------------------------------------------
  output$bv_oneway_header <- renderText(paste0("One-way claim frequency - ", input$bv_feature))

  output$bv_inter_header <- renderText({
    s <- paste("Interaction -", input$bv_x, "x", input$bv_y)
    if (nzchar(input$bv_z)) s <- paste0(s, " x ", input$bv_z)
    s
  })

  output$bv_oneway_plot <- renderPlot({
    f <- B$one_way[[input$bv_feature]]; req(nrow(f) > 0)
    ymax <- max(f$High95, na.rm = TRUE) * 1.15
    op <- par(mar = c(5, 4.5, 2, 4.5), xpd = NA); on.exit(par(op))
    bp <- barplot(f$Frequency * 100, names.arg = f$Level, las = 2,
                  col = "#1d5fa8", border = "white", ylim = c(0, ymax * 100),
                  ylab = "Claim frequency (%)",
                  main = paste("Frequency by", input$bv_feature))
    if (isTRUE(input$bv_show_ci)) {
      arrows(bp, f$Low95 * 100, bp, f$High95 * 100,
             angle = 90, code = 3, length = 0.04, col = "#b26a00", lwd = 1.3)
    }
    abline(h = overall_freq * 100, col = "#1b7f3b", lty = 2)
    text(par("usr")[2] - 0.2, overall_freq * 100,
         paste0("Overall  ", round(100*overall_freq,1), "%"),
         adj = c(1, -0.4), col = "#1b7f3b", cex = 0.85)
    if (isTRUE(input$bv_show_exp)) {
      par(new = TRUE)
      plot(bp, f$Exposure, type = "h", lwd = 8, col = adjustcolor("#b26a00", 0.25),
           axes = FALSE, xlab = "", ylab = "",
           xlim = par("usr")[1:2], ylim = c(0, max(f$Exposure) * 3))
      axis(4, col = "#b26a00", col.axis = "#b26a00",
           at = pretty(c(0, max(f$Exposure))))
      mtext("Exposure (policy-years)", side = 4, line = 2.6, col = "#b26a00", cex = 0.9)
    }
  })

  output$bv_oneway_table <- renderDT({
    f <- B$one_way[[input$bv_feature]]
    tbl <- data.frame(Level = f$Level,
      Policies = format(f$Policies, big.mark = ","),
      Exposure = formatC(f$Exposure, format = "d", big.mark = ","),
      Claims = f$Claims,
      Frequency = paste0(round(100*f$Frequency, 1), "%"),
      `95% CI` = paste0("(", round(100*f$Low95,1), ", ", round(100*f$High95,1), ")"),
      check.names = FALSE, stringsAsFactors = FALSE)
    datatable(tbl, rownames = FALSE, selection = "none", class = "stripe hover",
      options = list(dom = "t", pageLength = 20, ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:5))))
  })

  output$bv_oneway_mentor <- renderUI({
    m <- B$mentor[[input$bv_feature]]; if (is.null(m)) return(NULL)
    mentor_box(title = paste("What", input$bv_feature, "tells us"), level = m$level,
      lines = list(
        list(lab = "Pattern", txt = m$pattern),
        list(lab = "What this means", txt = m$meaning),
        list(lab = "Decision for the model", txt = m$decision)),
      definition = m$definition)
  })

  # Correlation heatmap
  output$bv_cor_plot <- renderPlot({
    mat <- if (input$bv_cor_method == "pearson") B$cor_pearson else B$cor_spearman
    op <- par(mar = c(5, 6, 2, 2)); on.exit(par(op))
    n <- nrow(mat)
    image(1:n, 1:n, mat[, n:1],
          col = colorRampPalette(c("#1d5fa8", "white", "#b02a37"))(60),
          axes = FALSE, xlab = "", ylab = "",
          main = paste(tools::toTitleCase(input$bv_cor_method), "correlation"))
    axis(1, at = 1:n, labels = rownames(mat), las = 2, cex.axis = 0.9)
    axis(2, at = 1:n, labels = rev(rownames(mat)), las = 2, cex.axis = 0.9)
    for (i in 1:n) for (j in 1:n) {
      text(i, n - j + 1, sprintf("%.2f", mat[j, i]),
           cex = 0.9, col = ifelse(abs(mat[j,i]) > 0.6, "white", "#1a1a1a"))
    }
  })

  # Cramer's V heatmap
  output$bv_cram_plot <- renderPlot({
    mat <- B$cramers_v
    op <- par(mar = c(6, 7, 2, 2)); on.exit(par(op))
    n <- nrow(mat)
    image(1:n, 1:n, mat[, n:1],
          col = colorRampPalette(c("white", "#1d5fa8", "#1b365d"))(60),
          axes = FALSE, xlab = "", ylab = "", main = "Cramer's V")
    axis(1, at = 1:n, labels = rownames(mat), las = 2, cex.axis = 0.85)
    axis(2, at = 1:n, labels = rev(rownames(mat)), las = 2, cex.axis = 0.85)
    for (i in 1:n) for (j in 1:n) {
      text(i, n - j + 1, sprintf("%.2f", mat[j, i]),
           cex = 0.9, col = ifelse(mat[j,i] > 0.5, "white", "#1a1a1a"))
    }
  })

  # =========================================================================
  # INTERACTION PLOT - value labels on every bar, plus hover panel below
  # =========================================================================

  # Reactive storing the current two-way table for the hover handler
  inter_table <- reactive({
    vx <- input$bv_x; vy <- input$bv_y
    req(vx, vy, vx != vy)
    d <- B$idf
    tw <- two_way(d, vx, vy)
    xord <- level_order(d, vx); yord <- level_order(d, vy)
    xord <- xord[xord %in% rownames(tw$frequency)]
    yord <- yord[yord %in% colnames(tw$frequency)]
    list(
      f  = tw$frequency[xord, yord, drop = FALSE] * 100,
      e  = tw$exposure [xord, yord, drop = FALSE],
      n  = tw$claims   [xord, yord, drop = FALSE],
      vx = vx, vy = vy
    )
  })

  output$bv_inter_plot <- renderPlot({
    d <- B$idf
    vx <- input$bv_x; vy <- input$bv_y; vz <- input$bv_z
    req(vx, vy, vx != vy)

    plot_one <- function(d_sub, title_suffix = "") {
      tw <- two_way(d_sub, vx, vy)
      f  <- tw$frequency * 100
      e  <- tw$exposure
      xord <- level_order(d_sub, vx); yord <- level_order(d_sub, vy)
      xord <- xord[xord %in% rownames(f)]
      yord <- yord[yord %in% colnames(f)]
      f <- f[xord, yord, drop = FALSE]; e <- e[xord, yord, drop = FALSE]

      nyl <- ncol(f); cols <- pal_lines(nyl)

      switch(input$bv_inter_type,

        "lines" = {
          matplot(f, type = "o", lty = 1, pch = 19, lwd = 2, col = cols,
            xaxt = "n", xlab = vx, ylab = "Claim frequency (%)",
            main = paste("Interaction -", vx, "x", vy, title_suffix),
            ylim = c(0, max(f, na.rm = TRUE) * 1.18))
          axis(1, at = 1:nrow(f), labels = rownames(f), las = 2, cex.axis = 0.85)
          for (j in 1:ncol(f)) for (i in 1:nrow(f)) {
            v <- f[i, j]; if (!is.na(v))
              text(i, v, labels = sprintf("%.0f", v), pos = 3,
                   cex = 0.65, col = cols[j])
          }
          legend("topleft", legend = colnames(f), lty = 1, pch = 19,
                 col = cols, bty = "n", cex = 0.8, ncol = 2, title = vy)
        },

        "grouped" = {
          bp <- barplot(t(f), beside = TRUE, col = cols, border = "white",
            las = 2, ylab = "Claim frequency (%)",
            main = paste("Grouped bars -", vx, "x", vy, title_suffix),
            ylim = c(0, max(f, na.rm = TRUE) * 1.32))
          # bp: rows = y levels, cols = x groups; same shape as t(f)
          ff <- t(f)
          for (jx in 1:ncol(bp)) for (iy in 1:nrow(bp)) {
            v <- ff[iy, jx]; if (!is.na(v))
              text(bp[iy, jx], v, labels = sprintf("%.0f", v),
                   pos = 3, cex = 0.60, col = "#333",
                   srt = 90, offset = 0.3, xpd = TRUE)
          }
          legend("topleft", legend = colnames(f), fill = cols, bty = "n",
                 cex = 0.8, ncol = 2, title = vy)
        },

        "stacked" = {
          bp <- barplot(t(e), col = cols, border = "white", las = 2,
            ylab = "Exposure (policy-years)",
            main = paste("Stacked exposure -", vx, "x", vy, title_suffix),
            ylim = c(0, max(colSums(e, na.rm = TRUE)) * 1.15))
          totals <- colSums(e, na.rm = TRUE)
          text(bp, totals, labels = formatC(totals, format = "d", big.mark = ","),
               pos = 3, cex = 0.7, col = "#333", xpd = TRUE)
          legend("topright", legend = colnames(e), fill = cols, bty = "n",
                 cex = 0.8, ncol = 2, title = vy)
        },

        "heat" = {
          n_r <- nrow(f); n_c <- ncol(f)
          image(1:n_c, 1:n_r, t(f[n_r:1, , drop = FALSE]),
            col = pal_heat(60), axes = FALSE, xlab = "", ylab = "",
            main = paste("Heatmap -", vx, "x", vy, title_suffix))
          axis(1, at = 1:n_c, labels = colnames(f), las = 2)
          axis(2, at = 1:n_r, labels = rev(rownames(f)), las = 2)
          mx <- max(f, na.rm = TRUE)
          for (i in 1:n_r) for (j in 1:n_c) {
            v <- f[i, j]; if (!is.na(v))
              text(j, n_r - i + 1, sprintf("%.1f", v), cex = 0.8,
                   col = ifelse(v > mx * 0.6, "white", "#1a1a1a"))
          }
        },

        "bubble" = {
          n_r <- nrow(f); n_c <- ncol(f)
          emax <- max(e, na.rm = TRUE)
          plot(NA, xlim = c(0.5, n_r + 0.5), ylim = c(0, max(f, na.rm=TRUE) * 1.2),
               xlab = vx, ylab = "Claim frequency (%)", xaxt = "n",
               main = paste("Bubble plot -", vx, "x", vy, title_suffix))
          axis(1, at = 1:n_r, labels = rownames(f), las = 2, cex.axis = 0.85)
          for (j in 1:n_c) {
            points(1:n_r, f[, j], pch = 21, bg = adjustcolor(cols[j], 0.6),
              col = cols[j], cex = 1 + 4 * (e[, j] / emax))
            for (i in 1:n_r) {
              v <- f[i, j]; if (!is.na(v))
                text(i, v, labels = sprintf("%.0f", v), pos = 3,
                     cex = 0.55, col = cols[j], offset = 0.9)
            }
          }
          legend("topleft", legend = colnames(f), pch = 21, pt.bg = cols,
                 bty = "n", cex = 0.8, ncol = 2, title = vy)
        },

        "hist" = {
          vals <- as.numeric(f[!is.na(f)])
          hist(vals, breaks = 20, col = "#eaf0f7", border = "white",
               xlab = "Claim frequency (%)", ylab = "Number of cells",
               main = paste("Histogram of cell frequencies -", vx, "x", vy, title_suffix))
          abline(v = overall_freq * 100, col = "#1b7f3b", lty = 2, lwd = 2)
          text(overall_freq * 100, par("usr")[4] * 0.9,
               paste0("Overall  ", round(100*overall_freq, 1), "%"),
               pos = 4, col = "#1b7f3b", cex = 0.9)
        }
      )
    }

    if (!nzchar(vz)) {
      plot_one(d)
    } else {
      req(vz != vx, vz != vy)
      zlvls <- level_order(d, vz)
      zlvls <- zlvls[zlvls %in% unique(as.character(d[[vz]]))]
      n_panels <- length(zlvls); if (n_panels < 1) return()
      nc <- ceiling(sqrt(n_panels)); nr <- ceiling(n_panels / nc)
      op <- par(mfrow = c(nr, nc), mar = c(4.5, 4.5, 2, 1)); on.exit(par(op))
      for (lv in zlvls) {
        d_sub <- d[as.character(d[[vz]]) == lv, ]
        if (nrow(d_sub) > 0) plot_one(d_sub, title_suffix = paste0("  |  ", vz, " = ", lv))
      }
    }
  })

  # ---- Hover info panel (translates hover coords -> cell lookup) ---------
  output$bv_inter_hover_info <- renderUI({
    h <- input$bv_inter_hover
    if (is.null(h)) {
      return(tags$span(class = "text-muted",
        "Hover over the chart to see exact frequency, exposure and claim count for that cell. Every bar also shows its frequency label on top."))
    }
    tab <- inter_table(); f <- tab$f; e <- tab$e; n <- tab$n
    vx <- tab$vx; vy <- tab$vy
    n_r <- nrow(f); n_c <- ncol(f)

    ct <- input$bv_inter_type
    xi <- NA_integer_; yi <- NA_integer_

    if (ct %in% c("lines", "bubble")) {
      xi <- round(h$x)
      if (xi >= 1 && xi <= n_r) {
        diffs <- abs(f[xi, ] - h$y); yi <- which.min(diffs)
      }
    } else if (ct == "grouped") {
      # bars are centred at group j with spacing of 1 within the group; each
      # group spans n_c units plus a gap
      total_w <- n_c + 1
      xi <- ceiling(h$x / total_w)
      if (xi >= 1 && xi <= n_r) {
        within <- h$x - (xi - 1) * total_w - 0.5
        yi <- max(1, min(n_c, round(within)))
      }
    } else if (ct == "stacked") {
      total_w <- 1.2
      xi <- max(1, min(n_r, round(h$x / total_w)))
      yi <- NA_integer_
    } else if (ct == "heat") {
      # x axis = y levels, y axis = x levels (top-down)
      yi <- round(h$x); xi <- n_r - round(h$y) + 1
    } else if (ct == "hist") {
      return(tags$span(class = "text-muted",
        "Histogram shows the distribution of cell frequencies - pick a non-histogram chart for cell-by-cell values."))
    }

    if (is.na(xi) || xi < 1 || xi > n_r) {
      return(tags$span(class = "text-muted", "(outside chart)"))
    }

    xlevel <- rownames(f)[xi]
    if (!is.na(yi) && yi >= 1 && yi <= n_c) {
      ylevel <- colnames(f)[yi]
      freq <- f[xi, yi]; expo <- e[xi, yi]; cls <- n[xi, yi]
      HTML(sprintf(
        "<b>%s</b> = <span style='color:#1b365d'>%s</span> &nbsp;|&nbsp; <b>%s</b> = <span style='color:#1b365d'>%s</span><br>Frequency <b style='color:#b02a37'>%s%%</b> &nbsp;|&nbsp; Exposure <b>%s</b> yrs &nbsp;|&nbsp; Claims <b>%s</b>",
        vx, xlevel, vy, ylevel,
        ifelse(is.na(freq), "n/a", formatC(freq, format = "f", digits = 1)),
        formatC(expo, format = "d", big.mark = ","),
        formatC(cls, format = "d", big.mark = ",")))
    } else {
      totE <- sum(e[xi, ], na.rm = TRUE); totC <- sum(n[xi, ], na.rm = TRUE)
      totF <- if (totE > 0) 100 * totC / totE else NA
      HTML(sprintf(
        "<b>%s</b> = <span style='color:#1b365d'>%s</span> (total across %s)<br>Frequency <b style='color:#b02a37'>%s%%</b> &nbsp;|&nbsp; Exposure <b>%s</b> yrs &nbsp;|&nbsp; Claims <b>%s</b>",
        vx, xlevel, vy,
        ifelse(is.na(totF), "n/a", formatC(totF, format = "f", digits = 1)),
        formatC(totE, format = "d", big.mark = ","),
        formatC(totC, format = "d", big.mark = ",")))
    }
  })

  # =========================================================================
  # Step 3 - Feature engineering
  # =========================================================================
  output$fe_header <- renderText(paste0("Before / after - ", input$fe_var))

  # Before chart ------------------------------------------------------------
  output$fe_before <- renderPlot({
    v  <- input$fe_var; ba <- F3$before_after[[v]]; req(ba)
    op <- par(mar = c(4.5, 4.5, 2, 1)); on.exit(par(op))
    if (ba$kind %in% c("numeric_to_factor", "cap_and_factor", "log_transform")) {
      x <- ba$before
      hist(x, breaks = 40, col = "#eaf0f7", border = "white",
           main = paste(v, "(raw)"), xlab = v, ylab = "Number of policies",
           freq = TRUE)
    } else {
      tab <- ba$before_table
      bp <- barplot(tab$Freq, names.arg = tab$Var1, las = 2,
        col = "#1d5fa8", border = "white",
        ylab = "Number of policies",
        main = paste(v, "(raw levels)"),
        ylim = c(0, max(tab$Freq) * 1.15))
      text(bp, tab$Freq, labels = formatC(tab$Freq, format="d", big.mark=","),
           pos = 3, cex = 0.7, xpd = TRUE)
    }
  })

  # After chart -------------------------------------------------------------
  output$fe_after <- renderPlot({
    v  <- input$fe_var; ba <- F3$before_after[[v]]; req(ba)
    op <- par(mar = c(4.5, 4.5, 2, 1)); on.exit(par(op))
    if (ba$kind == "log_transform") {
      hist(ba$after, breaks = 40, col = "#dfeedd", border = "white",
           main = paste("log(", v, ")", sep = ""),
           xlab = paste0("log(", v, ")"), ylab = "Number of policies", freq = TRUE)
    } else if (ba$kind == "dropped") {
      plot.new()
      title(main = paste(v, "- dropped"), col.main = "#b26a00")
      text(0.5, 0.5, "Variable removed.\nSame signal in log(Density).",
           cex = 1.3, col = "#b26a00")
    } else {
      tab <- ba$after_table
      bp <- barplot(tab$Freq, names.arg = tab$Var1, las = 2,
        col = "#1b7f3b", border = "white",
        ylab = "Number of policies",
        main = paste(v, "- after transformation"),
        ylim = c(0, max(tab$Freq) * 1.15))
      text(bp, tab$Freq, labels = formatC(tab$Freq, format="d", big.mark=","),
           pos = 3, cex = 0.7, xpd = TRUE)
    }
  })

  # Mentor box per variable -------------------------------------------------
  output$fe_mentor <- renderUI({
    v <- input$fe_var; m <- F3$mentor[[v]]; if (is.null(m)) return(NULL)
    mentor_box(title = paste("What we did with", v), level = m$level,
      lines = list(
        list(lab = "What",  txt = m$what),
        list(lab = "Why",   txt = m$why),
        list(lab = "Cost",  txt = m$cost),
        list(lab = "Alternative", txt = m$alt)),
      definition = m$definition)
  })

  # Train/test split table --------------------------------------------------
  output$fe_split_table <- renderDT({
    s <- F3$split_check
    tbl <- data.frame(
      Set       = s$Set,
      Policies  = format(s$Policies, big.mark = ","),
      Exposure  = formatC(s$Exposure, format = "d", big.mark = ","),
      Claims    = format(s$Claims, big.mark = ","),
      Frequency = paste0(round(100 * s$Frequency, 2), "%")
    )
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE))
  })

  # Train/test split plot ---------------------------------------------------
  output$fe_split_plot <- renderPlot({
    s <- F3$split_check
    op <- par(mar = c(4.5, 4.5, 2, 1)); on.exit(par(op))
    bp <- barplot(100 * s$Frequency, names.arg = s$Set,
      col = c("#1d5fa8", "#b26a00"), border = "white",
      ylab = "Claim frequency (%)",
      main = "Train vs test frequency",
      ylim = c(0, max(100 * s$Frequency) * 1.25))
    text(bp, 100 * s$Frequency,
         labels = paste0(round(100 * s$Frequency, 2), "%"),
         pos = 3, cex = 0.9, xpd = TRUE)
  })

  # Full feature summary table ---------------------------------------------
  output$fe_summary_table <- renderDT({
    fs <- F3$feature_summary
    datatable(fs, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", pageLength = 10, ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 3)))) |>
      formatStyle("Parameters", fontWeight = "bold",
        color = styleInterval(c(0.5, 4), c("#6c757d", "#1b365d", "#b02a37")))
  })

  # =========================================================================
  # Step 4 - Basic GLM
  # =========================================================================
  m4_ok <- reactive({
    validate(need(has_step4,
      "Run R scripts/05_basic_glm.R first, then relaunch the dashboard."))
    TRUE
  })

  # ---- Family comparison cards -------------------------------------------
  fam_card <- function(name, aic, disp, theta, color, note) {
    div(class = "p-4 rounded border bg-white",
        style = paste0("box-shadow: 0 1px 2px rgba(0,0,0,0.04); min-height:180px; border-top:3px solid ", color, ";"),
        div(class = "small text-muted mb-2", style="letter-spacing:.03em;", name),
        div(style = "font-size:1.6rem; font-weight:300; line-height:1.2;",
            if (is.na(aic))  "AIC n/a" else paste0("AIC ", format(aic, big.mark=","))),
        tags$div(class = "small text-muted mt-2",
          if (!is.na(disp))  tags$div(paste0("Pearson dispersion: ", round(disp, 3))),
          if (!is.na(theta)) tags$div(paste0("theta: ", round(theta, 3)))),
        div(class = "small mt-2", style = paste0("color:", color, ";"), note))
  }

  output$m4_fam_card_pois <- renderUI({
    m4_ok(); fs <- M4$family_summary; r <- fs[fs$Family == "Poisson", ]
    fam_card("Poisson", r$AIC, r$`Pearson disp`, NA, "#1d5fa8",
             "Canonical base. Dispersion > 1 flags overdispersion.")
  })
  output$m4_fam_card_qp <- renderUI({
    m4_ok(); fs <- M4$family_summary; r <- fs[fs$Family == "Quasi-Poisson", ]
    fam_card("Quasi-Poisson", NA, r$`Pearson disp`, NA, "#b26a00",
             "No likelihood; inflates SEs by sqrt(dispersion).")
  })
  output$m4_fam_card_nb <- renderUI({
    m4_ok(); fs <- M4$family_summary; r <- fs[fs$Family == "Negative Binomial", ]
    fam_card("Negative Binomial", r$AIC, NA, r$`theta (NB)`, "#1b7f3b",
             "Variance = mean + mean^2/theta. Proper likelihood.")
  })

  output$m4_fam_table <- renderDT({
    m4_ok()
    datatable(M4$family_summary, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:6))))
  })

  # ---- Coefficients view -------------------------------------------------
  output$m4_coef_header <- renderText({
    nm <- c("Pois" = "Poisson", "QP" = "Quasi-Poisson", "NB" = "Negative Binomial")
    paste0("Coefficients - ", nm[[input$m4_family]], " model")
  })

  output$m4_coef_table <- renderDT({
    m4_ok()
    ct <- switch(input$m4_family,
      "Pois" = M4$coef_pois, "QP" = M4$coef_qp, "NB" = M4$coef_nb)
    tbl <- data.frame(
      Term       = ct$Term,
      Estimate   = ct$Estimate,
      SE         = ct$SE,
      `z / t`    = ct$z_or_t,
      `p-value`  = ct$p_value,
      Relativity = ct$Relativity,
      `Change`   = ifelse(ct$Term == "(Intercept)", "-",
                     paste0(ifelse(ct$Relativity >= 1, "+", ""),
                            round(100 * (ct$Relativity - 1), 1), "%")),
      check.names = FALSE, stringsAsFactors = FALSE)
    dt <- datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 25, dom = "tp", ordering = TRUE,
        columnDefs = list(list(className = "dt-right", targets = 1:6))))
    if (isTRUE(input$m4_show_sig)) {
      dt <- dt |>
        formatStyle("p-value", fontWeight = "bold",
          color = styleInterval(c(0.01, 0.05), c("#1b7f3b", "#b26a00", "#6c757d"))) |>
        formatStyle("Relativity", fontWeight = "bold",
          color = styleInterval(c(0.95, 1.05), c("#1b7f3b", "#5a5a5a", "#b02a37")))
    }
    dt
  })

  # ---- Interpretation table ---------------------------------------------
  output$m4_interp_table <- renderDT({
    m4_ok()
    it <- M4$interpretation
    tbl <- data.frame(
      Term       = it$Term,
      Relativity = it$Relativity,
      Meaning    = it$Meaning,
      stringsAsFactors = FALSE)
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 25, dom = "tp", ordering = FALSE,
        columnDefs = list(list(width = "150px", targets = 0),
                          list(width = "100px", className = "dt-right", targets = 1)))) |>
      formatStyle("Relativity", fontWeight = "bold",
        color = styleInterval(c(0.95, 1.05), c("#1b7f3b", "#5a5a5a", "#b02a37")))
  })

  # ---- Formula and fit stats --------------------------------------------
  output$m4_formula <- renderText({
    m4_ok(); M4$formula_text
  })

  output$m4_fit_stats <- renderUI({
    m4_ok()
    fs   <- M4$family_summary
    pois <- fs[fs$Family == "Poisson", ]
    nd   <- pois$`Null deviance`
    rd   <- pois$`Residual dev.`
    df   <- pois$`df residual`
    pct  <- round(100 * (nd - rd) / nd, 2)

    div(class = "p-4 rounded border bg-white",
        style = "box-shadow: 0 1px 2px rgba(0,0,0,0.04); min-height:220px;",
        div(class = "small text-muted mb-2",
            style = "letter-spacing:.03em;", "POISSON FIT (base model)"),
        tags$table(class = "table table-sm small mb-0",
          tags$tbody(
            tags$tr(tags$td("Null deviance"),
                    tags$td(style="text-align:right;", format(nd, big.mark=","))),
            tags$tr(tags$td("Residual deviance"),
                    tags$td(style="text-align:right;", format(rd, big.mark=","))),
            tags$tr(tags$td("df residual"),
                    tags$td(style="text-align:right;", format(df, big.mark=","))),
            tags$tr(tags$td("% deviance explained"),
                    tags$td(style="text-align:right; font-weight:600; color:#1b7f3b;",
                            paste0(pct, "%"))),
            tags$tr(tags$td("Pearson dispersion"),
                    tags$td(style="text-align:right;", round(M4$pearson_disp, 3))))))
  })

  # =========================================================================
  # Step 5 - Feature selection
  # =========================================================================
  m5_ok <- reactive({
    validate(need(has_step5,
      "Run R scripts/06_feature_selection.R first, then relaunch the dashboard."))
    TRUE
  })

  # ---- Summary cards (Method summary view) -------------------------------
  # Shows "N features + intercept" in big text, and k (total params) below
  method_card <- function(name, k_total, aic_or_cv, note, color) {
    n_features <- max(0L, as.integer(k_total) - 1L)  # subtract intercept
    div(class = "p-4 rounded border bg-white",
        style = paste0("box-shadow: 0 1px 2px rgba(0,0,0,0.04); min-height:190px; border-top:3px solid ", color, ";"),
        div(class = "small text-muted mb-2", style="letter-spacing:.03em;", name),
        div(style = "font-size:1.35rem; font-weight:300; line-height:1.2;",
            paste0(n_features, " features")),
        div(class = "small text-muted", style="margin-top:2px;",
            paste0("+ intercept  =  k = ", k_total, " parameters")),
        div(class = "small text-muted mt-2", aic_or_cv),
        div(class = "small mt-2", style = paste0("color:", color, ";"), note))
  }

  output$m5_card_full <- renderUI({
    m5_ok(); ss <- M5$step_summary
    method_card("Full (Step 4)", ss$`k (params)`[1],
                paste0("AIC ", format(ss$AIC[1], big.mark=",")),
                "Baseline - every feature kept.", "#1d5fa8")
  })
  output$m5_card_step <- renderUI({
    m5_ok(); ss <- M5$step_summary
    method_card("AIC stepwise", ss$`k (params)`[2],
                paste0("AIC ", format(ss$AIC[2], big.mark=",")),
                paste0("Dropped ", length(M5$dropped_terms), " term(s)."), "#1b7f3b")
  })
  output$m5_card_lasso <- renderUI({
    m5_ok(); kc <- M5$kept_counts
    method_card("Lasso",
                as.integer(kc[["Lasso"]]),
                paste0("lambda.1se = ", signif(M5$cv_lasso$lambda.1se, 3)),
                "L1 - zeroes out weakest terms.", "#b26a00")
  })
  output$m5_card_enet <- renderUI({
    m5_ok(); kc <- M5$kept_counts
    method_card("Elastic Net",
                as.integer(kc[["ElasticNet"]]),
                paste0("lambda.1se = ", signif(M5$cv_enet$lambda.1se, 3)),
                "L1 + L2 mix (alpha = 0.5).", "#b02a37")
  })

  output$m5_lambda_table <- renderDT({
    m5_ok()
    datatable(M5$lambda_tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:2))))
  })

  # ---- AIC stepwise view --------------------------------------------------
  output$m5_step_table <- renderDT({
    m5_ok()
    datatable(M5$step_summary, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:4))))
  })

  output$m5_kept_list <- renderUI({
    m5_ok()
    terms <- M5$kept_terms
    if (length(terms) == 0) return(tags$em("(none)"))
    tags$ul(class = "list-unstyled small mb-0",
      lapply(terms, function(t)
        tags$li(class="mb-1",
          tags$span(style="color:#1b7f3b;font-weight:600;", "✓"),
          tags$span(style="margin-left:6px;", t))))
  })

  output$m5_dropped_list <- renderUI({
    m5_ok()
    terms <- M5$dropped_terms
    if (length(terms) == 0)
      return(tags$em(class="text-muted", "(none - stepwise kept every term)"))
    tags$ul(class = "list-unstyled small mb-0",
      lapply(terms, function(t)
        tags$li(class="mb-1",
          tags$span(style="color:#b02a37;font-weight:600;", "✗"),
          tags$span(style="margin-left:6px;", t))))
  })

  # ---- CV curves ---------------------------------------------------------
  output$m5_cv_header <- renderText({
    nm <- c("Lasso" = "Lasso (alpha = 1)",
            "Ridge" = "Ridge (alpha = 0)",
            "ElasticNet" = "Elastic Net (alpha = 0.5)")
    paste0("CV deviance curve - ", nm[[input$m5_cv_method]])
  })

  output$m5_cv_plot <- renderPlot({
    m5_ok()
    cv_fit <- switch(input$m5_cv_method,
      "Lasso" = M5$cv_lasso, "Ridge" = M5$cv_ridge, "ElasticNet" = M5$cv_enet)

    # ---- extract CV data ----
    log_lambda <- log(cv_fit$lambda)
    cvm        <- cv_fit$cvm
    cvup       <- cv_fit$cvup
    cvlo       <- cv_fit$cvlo
    nzero      <- cv_fit$nzero
    log_lmin   <- log(cv_fit$lambda.min)
    log_l1se   <- log(cv_fit$lambda.1se)
    min_cvm    <- min(cvm)
    se_at_min  <- cv_fit$cvsd[which.min(cvm)]
    upper_1se  <- min_cvm + se_at_min
    nz_min     <- nzero[which(cv_fit$lambda == cv_fit$lambda.min)]
    nz_1se     <- nzero[which(cv_fit$lambda == cv_fit$lambda.1se)]

    # ---- plot area with generous margins ----
    # bottom 13 lines (for x-axis values, x-label, legend),
    # top 8.5 lines (for feature counts, 2-line lambda labels, title)
    op <- par(mar = c(13, 6, 8.5, 3.5), bg = "white"); on.exit(par(op))

    # Base canvas, no title, no x-label (we'll add manually)
    plot(log_lambda, cvm, type = "n",
         xlab = "", ylab = "",
         main = "", xaxs = "r", yaxs = "r",
         xlim = range(log_lambda),
         ylim = c(min(cvlo) * 0.998, max(cvup) * 1.002),
         cex.axis = 0.95)

    # ---- shaded tied-with-best zone ----
    rect(par("usr")[1], min_cvm, par("usr")[2], upper_1se,
         col = adjustcolor("#fff3cd", 0.55), border = NA)
    abline(h = min_cvm,   col = "#1b7f3b", lty = 3, lwd = 1.5)
    abline(h = upper_1se, col = "#b26a00", lty = 3, lwd = 1.5)

    # Horizontal zone labels (placed on the LEFT side, italics, inside plot)
    text(par("usr")[1], upper_1se, "top of tied-with-best zone  ",
         pos = 4, offset = 0.3, cex = 0.9, col = "#b26a00", font = 3)
    text(par("usr")[1], min_cvm, "BEST (lowest error)  ",
         pos = 4, offset = 0.3, cex = 0.9, col = "#1b7f3b", font = 3)

    # ---- error bars ----
    segments(log_lambda, cvlo, log_lambda, cvup, col = "grey65", lwd = 1)

    # ---- the curve ----
    lines(log_lambda, cvm, col = "#b02a37", lwd = 2)
    points(log_lambda, cvm, pch = 19, col = "#b02a37", cex = 1)

    # ---- vertical lines ----
    abline(v = log_lmin, col = "#b02a37", lty = 2, lwd = 3)
    abline(v = log_l1se, col = "#1d5fa8", lty = 2, lwd = 3)

    # ---- Y-axis label, custom placement ----
    mtext("Prediction error on unseen data  (lower = better)",
          side = 2, line = 3.8, cex = 1.05)

    # ---- Feature counts along the TOP ----
    axis(3, at = log_lambda, labels = nzero, cex.axis = 0.72,
         col.axis = "grey35", tick = FALSE, line = -0.7)
    mtext("# features kept at each lambda", side = 3, line = 1.1,
          cex = 0.85, col = "grey40", font = 3)

    # ---- Lambda labels at the TOP (2-line format, compact) ----
    # Smart adj so labels never get cut off at plot edges
    x_rng     <- diff(range(log_lambda))
    left_th   <- min(log_lambda) + 0.25 * x_rng
    right_th  <- max(log_lambda) - 0.25 * x_rng
    adj_min   <- if (log_lmin < left_th) 0 else if (log_lmin > right_th) 1 else 0.5
    adj_1se   <- if (log_l1se < left_th) 0 else if (log_l1se > right_th) 1 else 0.5

    # Top line: short bold name
    mtext("lambda.min", side = 3, at = log_lmin, line = 4.4,
          cex = 1.1, col = "#b02a37", font = 2, adj = adj_min)
    mtext("lambda.1se", side = 3, at = log_l1se, line = 4.4,
          cex = 1.1, col = "#1d5fa8", font = 2, adj = adj_1se)
    # Second line: compact detail
    mtext(sprintf("%d features (k=%d)", nz_min, nz_min + 1),
          side = 3, at = log_lmin, line = 3.3, cex = 0.9,
          col = "#b02a37", adj = adj_min)
    mtext(sprintf("%d features (k=%d)", nz_1se, nz_1se + 1),
          side = 3, at = log_l1se, line = 3.3, cex = 0.9,
          col = "#1d5fa8", adj = adj_1se)

    # ---- Chart title (very top) ----
    mtext("How well does each 'simplicity level' predict new data?",
          side = 3, line = 6.2, cex = 1.35, font = 1)

    # ---- X-axis caption below plot ----
    mtext("LEFT = lots of features kept        RIGHT = few features kept",
          side = 1, line = 3, cex = 1.05, font = 2)

    # ---- Legend placed well below x-axis values and x-label ----
    par(xpd = TRUE)
    legend("bottom", inset = c(0, -0.45),
      bty = "o", box.col = "grey85", bg = "white",
      cex = 0.9, ncol = 3, y.intersp = 1.3, x.intersp = 0.7,
      legend = c(
        "Red dots = CV error at each lambda",
        "Grey bars = measurement uncertainty (error bars)",
        "Yellow band = tied-with-best zone (within 1 SE)",
        "Red dashed = lambda.min (best CV fit)",
        "Blue dashed = lambda.1se (simplest tied)",
        "Green/orange horizontal = best / 1-SE ceiling"),
      col = c("#b02a37", "grey65", NA, "#b02a37", "#1d5fa8", "#1b7f3b"),
      lty = c(1, 1, NA, 2, 2, 3),
      pch = c(19, NA, 15, NA, NA, NA),
      lwd = c(2, 1, NA, 3, 3, 1.5),
      pt.cex = c(1.1, NA, 2.3, NA, NA, NA),
      pt.bg = c(NA, NA, "#fff3cd", NA, NA, NA),
      text.col = "grey25")
    par(xpd = FALSE)
  })

  # ---- Shrinkage path view ----------------------------------------------
  output$m5_shrink_header <- renderText({
    nm <- c("Lasso" = "Lasso (alpha = 1)",
            "Ridge" = "Ridge (alpha = 0)",
            "ElasticNet" = "Elastic Net (alpha = 0.5)")
    paste0("Coefficient shrinkage path - ", nm[[input$m5_shrink_method]])
  })

  output$m5_shrink_plot <- renderPlot({
    m5_ok()
    cv_fit <- switch(input$m5_shrink_method,
      "Lasso" = M5$cv_lasso, "Ridge" = M5$cv_ridge, "ElasticNet" = M5$cv_enet)
    fit <- cv_fit$glmnet.fit

    op <- par(mar = c(5, 5, 4, 2), bg = "white"); on.exit(par(op))
    plot(fit, xvar = "lambda",
         xlab = "log(lambda)   LEFT = light shrinkage,  RIGHT = heavy shrinkage",
         ylab = "Coefficient value (beta)",
         main = sprintf("How each coefficient changes as lambda grows - %s",
                        input$m5_shrink_method))
    abline(v = log(cv_fit$lambda.min), col = "#b02a37", lty = 2, lwd = 2)
    abline(v = log(cv_fit$lambda.1se), col = "#1d5fa8", lty = 2, lwd = 2)
    abline(h = 0, col = "grey40", lty = 3)
    legend("topright", bty = "o", bg = "white", box.col = "grey80", cex = 0.95,
      legend = c(sprintf("lambda.min = %.5f", cv_fit$lambda.min),
                 sprintf("lambda.1se = %.5f", cv_fit$lambda.1se),
                 "zero line"),
      col = c("#b02a37", "#1d5fa8", "grey40"),
      lty = c(2, 2, 3), lwd = c(2, 2, 1))
  })

  output$m5_shrink_table <- renderDT({
    m5_ok()
    cv_fit <- switch(input$m5_shrink_method,
      "Lasso" = M5$cv_lasso, "Ridge" = M5$cv_ridge, "ElasticNet" = M5$cv_enet)
    fit <- cv_fit$glmnet.fit

    # Four lambda milestones
    lam_small <- min(fit$lambda)
    lam_min   <- cv_fit$lambda.min
    lam_1se   <- cv_fit$lambda.1se
    lam_large <- max(fit$lambda)

    # Coefficients at each
    co_small <- as.matrix(coef(fit, s = lam_small))[, 1]
    co_min   <- as.matrix(coef(fit, s = lam_min))[, 1]
    co_1se   <- as.matrix(coef(fit, s = lam_1se))[, 1]
    co_large <- as.matrix(coef(fit, s = lam_large))[, 1]

    tbl <- data.frame(
      Term = names(co_small),
      `No shrinkage (min lambda)` = round(co_small, 4),
      `lambda.min (best fit)`      = round(co_min,   4),
      `lambda.1se (simplest tied)` = round(co_1se,   4),
      `Max shrinkage (max lambda)` = round(co_large, 4),
      check.names = FALSE,
      stringsAsFactors = FALSE)

    # Also show relativity = exp(beta) for the main columns
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      caption = htmltools::tags$caption(style =
        "caption-side: bottom; text-align: left; font-size: 12px; color: #6c757d;",
        sprintf("Lambdas: min = %.5f | lambda.min = %.5f | lambda.1se = %.5f | max = %.5f",
                lam_small, lam_min, lam_1se, lam_large)),
      options = list(pageLength = 25, dom = "tp", ordering = TRUE,
        columnDefs = list(list(className = "dt-right", targets = 1:4)))) |>
      formatStyle(c("No shrinkage (min lambda)",
                    "lambda.min (best fit)",
                    "lambda.1se (simplest tied)",
                    "Max shrinkage (max lambda)"),
        fontWeight = "bold",
        color = styleInterval(c(-0.001, 0.001), c("#b02a37", "#6c757d", "#1b7f3b")))
  })

  # ---- Coefficient comparison --------------------------------------------
  output$m5_coef_table <- renderDT({
    m5_ok()
    tbl <- if (isTRUE(input$m5_show_rel)) M5$compare_rel else M5$compare_coef
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 25, dom = "tp", ordering = TRUE,
        columnDefs = list(list(className = "dt-right", targets = 1:5)))) |>
      formatStyle(c("Lasso", "ElasticNet"),
        fontWeight = "bold",
        color = styleEqual(c(0, "0"), c("#b02a37", "#b02a37")))
  })

  # ---- Features kept side-by-side ----------------------------------------
  output$m5_kept_table <- renderDT({
    m5_ok()
    kt <- M5$kept_tbl
    display <- data.frame(
      Term       = kt$Term,
      Full       = ifelse(kt$Full,       "✓", "✗"),
      Stepwise   = ifelse(kt$Stepwise,   "✓", "✗"),
      Lasso      = ifelse(kt$Lasso,      "✓", "✗"),
      Ridge      = ifelse(kt$Ridge,      "✓", "✗"),
      ElasticNet = ifelse(kt$ElasticNet, "✓", "✗"),
      stringsAsFactors = FALSE)
    datatable(display, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 25, dom = "tp", ordering = FALSE,
        columnDefs = list(list(className = "dt-center", targets = 1:5)))) |>
      formatStyle(c("Full", "Stepwise", "Lasso", "Ridge", "ElasticNet"),
        color = styleEqual(c("✓", "✗"), c("#1b7f3b", "#b02a37")),
        fontWeight = "bold")
  })

  # =========================================================================
  # Step 7 - Final Frequency GLM
  # =========================================================================
  m7_ok <- reactive({
    validate(need(has_step7,
      "Run R scripts/08_final_frequency_glm.R first, then relaunch the dashboard."))
    TRUE
  })

  # ---- Model evolution table --------------------------------------------
  output$m7_evo_table <- renderDT({
    m7_ok()
    tbl <- M7$model_comparison
    # Highlight whether final is better on test deviance
    test_improved <- tbl$`Test deviance`[2] < tbl$`Test deviance`[1]
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:6)))) |>
      formatStyle("Test deviance",
        fontWeight = "bold",
        color = styleRow(if (test_improved) 2 else 1,
                         if (test_improved) "#1b7f3b" else "#b02a37"))
  })

  # ---- Coefficient & relativity table -----------------------------------
  output$m7_coef_table <- renderDT({
    m7_ok()
    tbl <- M7$coef_table
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 30, dom = "tp", ordering = TRUE,
        columnDefs = list(list(className = "dt-right", targets = 1:6)))) |>
      formatStyle("p_value",
        fontWeight = "bold",
        color = styleInterval(c(0.01, 0.05),
                              c("#1b7f3b", "#b26a00", "#6c757d"))) |>
      formatStyle("Relativity",
        fontWeight = "bold",
        color = styleInterval(c(0.95, 1.05),
                              c("#1b7f3b", "#5a5a5a", "#b02a37")))
  })

  # ---- Interaction plot (multi-type) ---------------------------------
  m7_inter_mat <- reactive({
    grid <- M7$interaction_grid
    age_bands <- levels(grid$DrivAgeBand)
    bm_vals   <- sort(unique(grid$BonusMalus))
    mat <- matrix(NA, nrow = length(age_bands), ncol = length(bm_vals),
                  dimnames = list(age_bands, as.character(bm_vals)))
    for (i in seq_len(nrow(grid))) {
      mat[as.character(grid$DrivAgeBand[i]),
          as.character(grid$BonusMalus[i])] <- grid$pred_freq[i]
    }
    list(mat = mat, age_bands = age_bands, bm_vals = bm_vals)
  })

  output$m7_inter_plot <- renderPlot({
    m7_ok()
    dat <- m7_inter_mat()
    mat <- dat$mat; age_bands <- dat$age_bands; bm_vals <- dat$bm_vals
    n_age <- length(age_bands); n_bm <- length(bm_vals)
    cols <- colorRampPalette(c("#1d5fa8", "#1b7f3b", "#b26a00",
                                "#b02a37", "#6a1b9a"))(n_age)

    chart <- input$m7_inter_chart %||% "lines"
    if (chart == "lines") {
      op <- par(mar = c(5, 5, 4, 2), bg = "white"); on.exit(par(op))
      y_rng <- c(0, max(mat, na.rm = TRUE) * 1.05)
      plot(NA, xlim = range(bm_vals), ylim = y_rng,
           xlab = "BonusMalus", ylab = "Predicted claim frequency",
           main = "Interaction plot: predicted frequency vs BM, by age band",
           cex.lab = 1.1)
      for (i in seq_len(n_age)) {
        lines(bm_vals, mat[i, ], col = cols[i], lwd = 2.5)
        points(bm_vals, mat[i, ], col = cols[i], pch = 19, cex = 0.8)
      }
      legend("topleft", legend = age_bands, col = cols, lwd = 2.5, pch = 19,
             bty = "o", bg = "white", box.col = "grey85", cex = 0.95,
             title = "DrivAgeBand")

    } else if (chart == "heat") {
      op <- par(mar = c(5, 6, 4, 2), bg = "white"); on.exit(par(op))
      pal <- colorRampPalette(c("#1d5fa8", "#ffffcc", "#fd8d3c", "#b02a37"))(60)
      image(x = seq_along(bm_vals), y = seq_along(age_bands),
            z = t(mat), col = pal, axes = FALSE, xlab = "BonusMalus",
            ylab = "", main = "Heatmap: predicted frequency by age band and BM")
      axis(1, at = seq_along(bm_vals), labels = bm_vals, cex.axis = 0.85)
      axis(2, at = seq_along(age_bands), labels = age_bands, las = 2, cex.axis = 0.95)
      mtext("DrivAgeBand", side = 2, line = 5, cex = 1)
      for (i in seq_along(age_bands)) for (j in seq_along(bm_vals)) {
        v <- mat[i, j]
        if (!is.na(v) && j %% 2 == 1) {
          cc <- if (v > max(mat, na.rm = TRUE) * 0.5) "white" else "black"
          text(j, i, sprintf("%.2f", v), cex = 0.7, col = cc)
        }
      }

    } else if (chart == "bars") {
      # Pick every 4th BM level to avoid overcrowding
      keep <- seq(1, n_bm, by = max(1, floor(n_bm / 6)))
      sub  <- mat[, keep, drop = FALSE]
      op <- par(mar = c(5, 5, 4, 2), bg = "white"); on.exit(par(op))
      bp <- barplot(sub, beside = TRUE, col = cols, border = "white",
        las = 1, ylab = "Predicted claim frequency",
        xlab = "BonusMalus", main = "Grouped bars by age band",
        ylim = c(0, max(sub, na.rm = TRUE) * 1.2))
      legend("topleft", legend = age_bands, fill = cols, border = NA,
             bty = "o", bg = "white", box.col = "grey85", cex = 0.95,
             ncol = 2, title = "DrivAgeBand")
    }
  })

  output$m7_inter_hover_info <- renderUI({
    h <- input$m7_inter_hover
    if (is.null(h)) return(tags$span(class = "text-muted",
      "Hover over the chart for exact predicted frequency for each age band and BM."))
    dat <- m7_inter_mat()
    chart <- input$m7_inter_chart %||% "lines"
    if (chart == "lines") {
      bm_target <- h$x; age_i <- NA
      # Find closest band's line value at bm_target
      col_idx <- which.min(abs(dat$bm_vals - bm_target))
      if (length(col_idx) == 0) return(NULL)
      col_bm <- dat$bm_vals[col_idx]
      diffs  <- abs(dat$mat[, col_idx] - h$y)
      age_i  <- which.min(diffs)
      HTML(sprintf("<b>DrivAgeBand:</b> <span style='color:#1b365d'>%s</span> &nbsp;|&nbsp; <b>BM ≈</b> %d &nbsp;|&nbsp; <b>Predicted freq:</b> <span style='color:#b02a37'>%.3f</span>",
        dat$age_bands[age_i], col_bm, dat$mat[age_i, col_idx]))
    } else {
      tags$span(class = "text-muted", "(hover info available on line plot only)")
    }
  })

  # ---- Diagnostic server ---------------------------------------------
  output$m7_diag_header <- renderText({
    nm <- c("calib" = "Calibration (predicted vs observed by decile)",
            "lift"  = "Lift chart (decile bars)",
            "resid" = "Residual vs predicted",
            "feature" = sprintf("Observed vs predicted by %s",
              input$m7_diag_feat %||% "feature"))
    nm[[input$m7_diag_chart %||% "calib"]]
  })

  output$m7_diag_plot <- renderPlot({
    m7_ok()
    chart <- input$m7_diag_chart %||% "calib"
    op <- par(mar = c(5, 5, 4, 2), bg = "white"); on.exit(par(op))

    if (chart == "calib") {
      par(mfrow = c(1, 2))
      for (nm in c("Train", "Test")) {
        dfc <- if (nm == "Train") M7$calib_train else M7$calib_test
        rng <- range(c(dfc$observed_freq, dfc$predicted_freq), na.rm = TRUE)
        plot(dfc$predicted_freq, dfc$observed_freq, xlim = rng, ylim = rng,
             xlab = "Predicted frequency", ylab = "Observed frequency",
             main = paste(nm, "calibration"),
             pch = 19, col = "#1d5fa8", cex = 1.6)
        abline(0, 1, col = "#b02a37", lty = 2, lwd = 1.5)
        text(dfc$predicted_freq, dfc$observed_freq,
             labels = dfc$decile, pos = 3, cex = 0.85, col = "#6c757d")
      }

    } else if (chart == "lift") {
      dfc <- M7$calib_test
      bp <- barplot(dfc$observed_freq, names.arg = dfc$decile, border = "white",
        col = "#1d5fa8", ylab = "Observed frequency", xlab = "Decile (predicted risk)",
        main = "Lift chart - observed frequency by decile of predicted risk",
        ylim = c(0, max(dfc$observed_freq) * 1.2))
      lines(bp, dfc$predicted_freq, col = "#b02a37", lwd = 2, type = "b", pch = 19)
      text(bp, dfc$observed_freq, labels = sprintf("%.3f", dfc$observed_freq),
           pos = 3, cex = 0.75, col = "#333")
      legend("topleft", legend = c("Observed", "Predicted"),
             col = c("#1d5fa8", "#b02a37"), lty = c(NA, 1), pch = c(15, 19),
             pt.cex = c(2, 1), lwd = c(NA, 2), bty = "o", bg = "white", box.col = "grey85")

    } else if (chart == "resid") {
      pr <- M7$test_predictions
      pr <- pr[is.finite(pr$pred_final) & pr$pred_final > 0, ]
      # Sample up to 4000 points for speed
      if (nrow(pr) > 4000) pr <- pr[sample(nrow(pr), 4000), ]
      resid <- (pr$ClaimNb - pr$pred_final) / sqrt(pr$pred_final)
      plot(pr$pred_final, resid, pch = 19, col = adjustcolor("#1d5fa8", 0.4),
           xlab = "Predicted claim count",
           ylab = "Pearson residual (y - mu) / sqrt(mu)",
           main = "Residuals vs predicted (test set)", cex = 0.6)
      abline(h = 0, col = "#b02a37", lty = 2, lwd = 1.5)

    } else if (chart == "feature") {
      feat <- input$m7_diag_feat %||% "DrivAgeBand"
      # Use TRAIN predictions (we have features). Fall back to idf if needed.
      F3 <- readRDS("../outputs/04_feature_engineering.rds")
      te <- F3$test
      pr <- M7$test_predictions
      te$pred <- pr$pred_final[seq_len(nrow(te))]
      te$y    <- te$ClaimNb
      te$exp  <- te$Exposure
      if (!feat %in% names(te)) {
        plot.new(); text(0.5, 0.5, paste("Feature not found:", feat))
        return()
      }
      x <- te[[feat]]
      if (is.numeric(x)) {
        # Bin numeric
        cuts <- unique(quantile(x, probs = seq(0, 1, length.out = 11), na.rm = TRUE))
        grp  <- cut(x, breaks = cuts, include.lowest = TRUE)
      } else {
        grp <- factor(x)
      }
      agg <- aggregate(cbind(y = te$y, exp = te$exp, pred = te$pred),
                       by = list(level = grp), FUN = sum)
      agg$obs_freq  <- agg$y / pmax(agg$exp, 1e-10)
      agg$pred_freq <- agg$pred / pmax(agg$exp, 1e-10)
      bp <- barplot(agg$obs_freq, names.arg = agg$level, las = 2,
                    border = "white", col = "#1d5fa8",
                    ylab = "Frequency", main = paste("Observed vs predicted by", feat),
                    ylim = c(0, max(c(agg$obs_freq, agg$pred_freq)) * 1.2))
      lines(bp, agg$pred_freq, col = "#b02a37", lwd = 2, type = "b", pch = 19)
      legend("topleft", legend = c("Observed", "Predicted"),
             col = c("#1d5fa8", "#b02a37"), lty = c(NA, 1), pch = c(15, 19),
             pt.cex = c(2, 1), lwd = c(NA, 2), bty = "o", bg = "white", box.col = "grey85")
    }
  })

  output$m7_diag_hover_info <- renderUI({
    h <- input$m7_diag_hover
    if (is.null(h)) return(tags$span(class = "text-muted",
      "Hover over the chart for exact values."))
    chart <- input$m7_diag_chart %||% "calib"
    if (chart == "lift") {
      dec <- round(h$x)
      dfc <- M7$calib_test
      if (dec >= 1 && dec <= nrow(dfc)) {
        HTML(sprintf("<b>Decile:</b> %d &nbsp;|&nbsp; <b>Observed:</b> <span style='color:#1b365d'>%.4f</span> &nbsp;|&nbsp; <b>Predicted:</b> <span style='color:#b02a37'>%.4f</span>",
          dec, dfc$observed_freq[dec], dfc$predicted_freq[dec]))
      } else NULL
    } else {
      tags$span(class = "text-muted",
        sprintf("Position: x = %.4f, y = %.4f", h$x, h$y))
    }
  })

  output$m7_calib_table <- renderDT({
    m7_ok()
    tbl <- M7$calib_test[, c("decile","observed_freq","predicted_freq")]
    names(tbl) <- c("Decile", "Observed frequency", "Predicted frequency")
    tbl$`Observed frequency`  <- round(tbl$`Observed frequency`, 4)
    tbl$`Predicted frequency` <- round(tbl$`Predicted frequency`, 4)
    tbl$`Diff %` <- paste0(round(100 * (tbl$`Observed frequency` -
                                          tbl$`Predicted frequency`) /
                                        pmax(tbl$`Predicted frequency`, 1e-10), 1), "%")
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:3))))
  })

  # ===========================================================
  # Step 8 - Severity GLM
  # ===========================================================
  m8_ok <- reactive({
    validate(need(has_step8, "Run R scripts/09_severity_glm.R first."))
  })

  # ---- Data overview ----
  output$m8_data_summary <- renderDT({
    m8_ok()
    s <- M8$summary
    df <- data.frame(
      Metric = c("Train policies (all)", "Test policies (all)",
                 "Train with claims (fit set)", "Test with claims (eval set)",
                 "Mean severity (EUR)", "Median severity (EUR)",
                 "SD severity (EUR)", "Coefficient of variation",
                 "Skewness (0 = symmetric)"),
      Value  = c(format(s$n_train_all, big.mark = ","),
                 format(s$n_test_all,  big.mark = ","),
                 format(s$n_train_pos, big.mark = ","),
                 format(s$n_test_pos,  big.mark = ","),
                 round(s$mean,   1),
                 round(s$median, 1),
                 round(s$sd,     1),
                 round(s$cv,     3),
                 round(s$skew,   2))
    )
    datatable(df, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1))))
  })

  output$m8_data_hist <- renderPlot({
    m8_ok()
    scl <- input$m8_data_scale %||% "linear"
    h <- if (scl == "log") M8$sev_hist$log else M8$sev_hist$linear
    xlab <- if (scl == "log") "log(AvgSeverity)" else "AvgSeverity (EUR)"
    par(mar = c(4.5, 4.5, 2, 1))
    barplot(h$counts, names.arg = round(h$mids, 1),
            col = "#5B8DEF", border = "white",
            xlab = xlab, ylab = "Number of policies",
            main = paste0("Distribution of average severity (train, positive claims)"),
            las = 2, cex.names = 0.7)
    abline(h = 0, col = "gray70")
  })

  # ---- Family comparison ----
  output$m8_fam_table <- renderDT({
    m8_ok()
    tbl <- M8$family_compare
    tbl$AIC        <- round(tbl$AIC, 1)
    tbl$Dispersion <- round(tbl$Dispersion, 4)
    tbl$Test_RMSE  <- round(tbl$Test_RMSE, 1)
    tbl$Test_MAE   <- round(tbl$Test_MAE, 1)
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      caption = htmltools::tags$caption(
        style = "caption-side: bottom; text-align: left; padding-top: 8px; color: #555;",
        "We fit the main-effects formula under three families. Final model (used for the next tabs) = Gamma."),
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:4)))) |>
      formatStyle("Family",
        backgroundColor = styleEqual(M8$final_family, "#FFF3CD"),
        fontWeight      = styleEqual(M8$final_family, "bold"))
  })

  # ---- Coefficient table ----
  output$m8_coef_table <- renderDT({
    m8_ok()
    ct <- M8$coef_table
    ct$Estimate    <- round(ct$Estimate,   4)
    ct$StdError    <- round(ct$StdError,   4)
    ct$tValue      <- round(ct$tValue,     2)
    ct$pValue      <- signif(ct$pValue,    3)
    ct$Relativity  <- round(ct$Relativity, 3)
    ct$`Change %`  <- paste0(round(100 * (ct$Relativity - 1), 1), "%")
    datatable(ct, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 20, dom = "tp",
        columnDefs = list(list(className = "dt-right", targets = 1:6)))) |>
      formatStyle("pValue",
        backgroundColor = styleInterval(c(0.01, 0.05),
          c("#D4EDDA", "#FFF3CD", "#F8D7DA")))
  })

  # ---- Diagnostics header ----
  output$m8_diag_header <- renderText({
    nm <- c(calib   = "Calibration by decile (test)",
            scatter = "Predicted vs Observed severity (test sample)",
            resid   = "Deviance residual vs predicted (train sample)",
            feature = sprintf("Observed vs Predicted by %s (test)",
              input$m8_diag_feat %||% "feature"))
    nm[[input$m8_diag_chart %||% "calib"]]
  })

  # ---- Diagnostic plot ----
  output$m8_diag_plot <- renderPlot({
    m8_ok()
    chart <- input$m8_diag_chart %||% "calib"
    par(mar = c(4.5, 4.5, 2, 1))

    if (chart == "calib") {
      d <- M8$decile_cal
      rng <- range(c(d$mean_pred, d$mean_obs), na.rm = TRUE)
      plot(d$mean_pred, d$mean_obs, pch = 19, col = "#2C7BE5", cex = 1.4,
           xlim = rng, ylim = rng,
           xlab = "Mean predicted severity (EUR)",
           ylab = "Mean observed severity (EUR)",
           main = "Calibration by decile - test set")
      abline(0, 1, col = "gray50", lty = 2, lwd = 1.5)
      text(d$mean_pred, d$mean_obs, labels = d$decile, pos = 3, cex = 0.8, col = "#555")
      legend("topleft", legend = c("Decile point", "y = x (perfect)"),
             pch = c(19, NA), lty = c(NA, 2),
             col = c("#2C7BE5", "gray50"), bty = "n")
    } else if (chart == "scatter") {
      d <- M8$pred_vs_obs
      rng <- range(c(d$pred, d$obs), na.rm = TRUE)
      plot(d$pred, d$obs, pch = 19, col = adjustcolor("#2C7BE5", 0.4), cex = 0.6,
           log = "xy",
           xlab = "Predicted severity (EUR, log scale)",
           ylab = "Observed severity (EUR, log scale)",
           main = "Predicted vs Observed (test sample, log-log)")
      abline(0, 1, col = "gray50", lty = 2, lwd = 1.5)
      legend("topleft", legend = c("Policy", "y = x"),
             pch = c(19, NA), lty = c(NA, 2),
             col = c("#2C7BE5", "gray50"), bty = "n")
    } else if (chart == "resid") {
      d <- M8$resid_sample
      plot(d$pred, d$dev_resid,
           pch = 19, col = adjustcolor("#2C7BE5", 0.4), cex = 0.6,
           xlab = "Predicted severity (EUR)",
           ylab = "Deviance residual",
           main = "Deviance residual vs predicted (train sample)")
      abline(h = 0, col = "gray50", lty = 2, lwd = 1.5)
    } else if (chart == "feature") {
      feat <- input$m8_diag_feat %||% "DrivAgeBand"
      fc <- M8$feature_cal[[feat]]
      if (is.null(fc)) {
        plot.new(); title(paste("No data for", feat)); return()
      }
      # Grouped bars: observed (dark) vs predicted (light)
      mat <- rbind(Observed = fc$mean_obs, Predicted = fc$mean_pred)
      colnames(mat) <- fc$level
      bp <- barplot(mat, beside = TRUE,
                    col = c("#2C7BE5", "#A3C7F2"),
                    border = "white",
                    ylim = c(0, max(mat, na.rm = TRUE) * 1.15),
                    main = paste("Observed vs Predicted severity by", feat),
                    ylab = "Mean severity (EUR)",
                    cex.names = 0.8, las = 2)
      legend("topright", legend = c("Observed", "Predicted"),
             fill = c("#2C7BE5", "#A3C7F2"), border = NA, bty = "n")
    }
  })

  # ---- Calibration table ----
  output$m8_calib_table <- renderDT({
    m8_ok()
    tbl <- M8$decile_cal
    tbl$mean_pred <- round(tbl$mean_pred, 1)
    tbl$mean_obs  <- round(tbl$mean_obs,  1)
    tbl$lift      <- round(tbl$lift,      3)
    names(tbl) <- c("Decile", "N", "Mean predicted (EUR)", "Mean observed (EUR)", "Lift (obs / pred)")
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:4))))
  })

  # ===========================================================
  # Step 9 - Pure premium
  # ===========================================================
  m9_ok <- reactive({
    validate(need(has_step9, "Run R scripts/10_pure_premium.R first."))
  })

  output$m9_overview <- renderDT({
    m9_ok()
    s <- M9$overall
    df <- data.frame(
      Metric = c("Test policies", "Total exposure (policy-years)",
                 "Total claims", "Total claim amount (EUR)",
                 "Mean observed PP (EUR / policy-year)",
                 "Mean predicted PP - Two-stage (EUR)",
                 "Mean predicted PP - Tweedie (EUR)",
                 "Model used for rating plan"),
      Value  = c(format(s$n_test, big.mark=","),
                 round(s$total_exp, 1),
                 format(s$total_claims, big.mark=","),
                 format(round(s$total_amount, 0), big.mark=","),
                 round(s$mean_obs_pp, 2),
                 round(s$mean_pred_pp_2stage, 2),
                 ifelse(is.na(s$mean_pred_pp_tweedie),
                        "n/a", round(s$mean_pred_pp_tweedie, 2)),
                 M9$model_used)
    )
    datatable(df, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE))
  })

  output$m9_compare <- renderDT({
    m9_ok()
    tbl <- M9$compare_df
    tbl$Test_Mean <- round(tbl$Test_Mean, 2)
    tbl$Test_RMSE <- round(tbl$Test_RMSE, 2)
    tbl$Test_MAE  <- round(tbl$Test_MAE,  2)
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:3))))
  })

  output$m9_calib_table <- renderDT({
    m9_ok()
    tbl <- M9$decile_pp
    tbl$mean_pred <- round(tbl$mean_pred, 2)
    tbl$mean_obs  <- round(tbl$mean_obs,  2)
    tbl$ae_ratio  <- round(tbl$ae_ratio,  3)
    tbl$exposure  <- round(tbl$exposure,  0)
    names(tbl) <- c("Decile","N","Exposure","Mean predicted PP","Mean observed PP","A/E ratio")
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:5))))
  })

  output$m9_calib_plot <- renderPlot({
    m9_ok()
    d <- M9$decile_pp
    par(mar = c(4.5, 4.5, 2, 1))
    rng <- range(c(d$mean_pred, d$mean_obs), na.rm = TRUE)
    plot(d$mean_pred, d$mean_obs, pch = 19, col = "#2C7BE5", cex = 1.6,
         xlim = rng, ylim = rng,
         xlab = "Mean predicted PP (EUR)",
         ylab = "Mean observed PP (EUR)",
         main = "PP calibration by decile (test set)")
    abline(0, 1, col = "gray50", lty = 2, lwd = 1.5)
    text(d$mean_pred, d$mean_obs, labels = d$pp_dec, pos = 3, cex = 0.8, col = "#555")
    legend("topleft", legend = c("Decile", "y = x"),
           pch = c(19, NA), lty = c(NA, 2),
           col = c("#2C7BE5", "gray50"), bty = "n")
  })

  # ===========================================================
  # Step 10 - Rating plan & validation
  # ===========================================================
  m10_ok <- reactive({
    validate(need(has_step10, "Run R scripts/11_rating_plan.R first."))
  })

  # Baseline box
  output$m10_baseline_box <- renderUI({
    m10_ok()
    b <- M10$baseline
    tagList(
      tags$div(class = "row g-3",
        tags$div(class = "col-4",
          tags$div(class = "p-3 border rounded bg-light",
            tags$div(class = "small text-muted", "Baseline frequency"),
            tags$div(class = "fs-4 fw-bold text-primary",
                     paste0(round(b$freq, 4), " / policy-year")))),
        tags$div(class = "col-4",
          tags$div(class = "p-3 border rounded bg-light",
            tags$div(class = "small text-muted", "Baseline severity"),
            tags$div(class = "fs-4 fw-bold text-primary",
                     paste0(round(b$sev, 0), " EUR / claim")))),
        tags$div(class = "col-4",
          tags$div(class = "p-3 border rounded bg-light",
            tags$div(class = "small text-muted", "Baseline pure premium"),
            tags$div(class = "fs-4 fw-bold text-success",
                     paste0(round(b$pp, 1), " EUR / year"))))
      ))
  })

  output$m10_rel_freq <- renderDT({
    m10_ok()
    datatable(M10$rel_freq, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 15, dom = "tp",
        columnDefs = list(list(className = "dt-right", targets = 2:4))))
  })

  output$m10_rel_sev <- renderDT({
    m10_ok()
    datatable(M10$rel_sev, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 15, dom = "tp",
        columnDefs = list(list(className = "dt-right", targets = 2:4))))
  })

  output$m10_ae_overall <- renderUI({
    m10_ok()
    ts <- M10$test_summary
    ae <- M10$ae_overall
    tagList(
      tags$div(class = "row g-3",
        tags$div(class = "col-3",
          tags$div(class = "p-3 border rounded bg-light",
            tags$div(class = "small text-muted", "Total actual"),
            tags$div(class = "fs-5 fw-bold",
                     paste0(format(round(ts$total_actual, 0), big.mark = ","), " EUR")))),
        tags$div(class = "col-3",
          tags$div(class = "p-3 border rounded bg-light",
            tags$div(class = "small text-muted", "Total expected"),
            tags$div(class = "fs-5 fw-bold",
                     paste0(format(round(ts$total_pred, 0), big.mark = ","), " EUR")))),
        tags$div(class = "col-3",
          tags$div(class = "p-3 border rounded bg-light",
            tags$div(class = "small text-muted", "Total exposure"),
            tags$div(class = "fs-5 fw-bold",
                     paste0(round(ts$total_exp, 0), " pol-yr")))),
        tags$div(class = "col-3",
          tags$div(class = "p-3 border rounded bg-light",
            tags$div(class = "small text-muted", "A / E ratio"),
            tags$div(class = ifelse(abs(ae - 1) < 0.05,
                                    "fs-4 fw-bold text-success",
                                    "fs-4 fw-bold text-warning"),
                     round(ae, 3))))
      ))
  })

  output$m10_ae_decile <- renderDT({
    m10_ok()
    tbl <- M10$ae_decile
    tbl$exposure     <- round(tbl$exposure, 0)
    tbl$actual       <- round(tbl$actual, 0)
    tbl$expected     <- round(tbl$expected, 0)
    tbl$ae_ratio     <- round(tbl$ae_ratio, 3)
    tbl$mean_pred_pp <- round(tbl$mean_pred_pp, 2)
    tbl$mean_obs_pp  <- round(tbl$mean_obs_pp, 2)
    names(tbl) <- c("Decile","N","Exposure","Actual","Expected","A/E","Mean pred PP","Mean obs PP")
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(dom = "t", ordering = FALSE,
        columnDefs = list(list(className = "dt-right", targets = 1:7)))) |>
      formatStyle("A/E",
        backgroundColor = styleInterval(c(0.85, 1.15),
          c("#F8D7DA", "#D4EDDA", "#F8D7DA")))
  })

  output$m10_gini_box <- renderUI({
    m10_ok()
    g <- M10$gini
    interp <- if (g < 0.15) "Weak"
              else if (g < 0.25) "Moderate"
              else if (g < 0.35) "Good"
              else "Strong"
    col <- if (g < 0.15) "danger"
           else if (g < 0.25) "warning"
           else "success"
    tagList(
      tags$div(class = "row g-3",
        tags$div(class = "col-6",
          tags$div(class = "p-4 border rounded bg-light text-center",
            tags$div(class = "small text-muted", "GINI COEFFICIENT"),
            tags$div(class = paste0("display-4 fw-bold text-", col),
                     round(g, 3)),
            tags$div(class = "small text-muted",
                     paste0("(0 = random, 1 = perfect)")))),
        tags$div(class = "col-6",
          tags$div(class = "p-4 border rounded bg-light",
            tags$div(class = "small text-muted", "INTERPRETATION"),
            tags$div(class = paste0("fs-5 fw-bold text-", col), interp),
            tags$div(class = "small mt-2",
                     "Motor PP models typically achieve Gini 0.20 - 0.35."))))
    )
  })

  output$m10_lorenz <- renderPlot({
    m10_ok()
    # Reconstruct Lorenz curve from decile data (approximate)
    d <- M10$ae_decile
    d <- d[order(d$mean_pred_pp), ]
    cum_exp <- c(0, cumsum(d$exposure) / sum(d$exposure))
    cum_act <- c(0, cumsum(d$actual)   / sum(d$actual))
    par(mar = c(4.5, 4.5, 2, 1))
    plot(cum_exp, cum_act, type = "o", pch = 19, col = "#2C7BE5", lwd = 2,
         xlim = c(0, 1), ylim = c(0, 1),
         xlab = "Cumulative exposure (sorted by predicted PP)",
         ylab = "Cumulative actual losses",
         main = paste0("Lorenz curve - Gini = ", round(M10$gini, 3)))
    abline(0, 1, col = "gray50", lty = 2, lwd = 1.5)
    polygon(c(cum_exp, rev(cum_exp)),
            c(cum_act, rev(cum_exp)),
            col = adjustcolor("#2C7BE5", 0.15), border = NA)
    legend("topleft", legend = c("Lorenz curve", "Random (y = x)"),
           lty = c(1, 2), lwd = c(2, 1.5),
           col = c("#2C7BE5", "gray50"), pch = c(19, NA), bty = "n")
  })

  output$m10_quote_table <- renderDT({
    m10_ok()
    tbl <- M10$sample_quote
    datatable(tbl, rownames = FALSE, selection = "none",
      class = "stripe hover",
      options = list(pageLength = 10, dom = "tp"))
  })
}

# Null-coalescing operator for Shiny inputs
`%||%` <- function(a, b) if (is.null(a)) b else a


shinyApp(ui, server)
