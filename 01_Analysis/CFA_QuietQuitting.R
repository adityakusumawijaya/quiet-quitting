# Analysis: Confirmatory Factor Analysis (CFA)
# Data: Google Sheets (Hasil QQBI, k=17)

# Working Directory
getwd()

# Packages
library(googlesheets4)
library(lavaan)
library(psych)
library(semPlot)
library(semTools)

# Load Data
gs4_deauth()
url.gsheet <- "https://docs.google.com/spreadsheets/d/1owZbvX0AYNeMMVgqO0SRjN7sjvEBI0ZUCrD6eFLTsOA/edit?usp=sharing"

live.data <- as.data.frame(read_sheet(url.gsheet))
items.all <- live.data[, 9:25]
colnames(items.all) <- paste0("Item.", 1:17)
item.names <- colnames(items.all)

# Save Data
write.csv(items.all,
          "02_Working_Data/QuietQuitting_Scale.csv",
          row.names = FALSE)

items_all <- items.all
item_names <- item.names
blueprint_data <- read.csv("02_Working_Data/QuietQuitting_Blueprint.csv",
                           nrows = 17)

# Theoretical Dimension 
d1_items <- paste0("Item.", c(1, 4, 8, 11, 13, 16))
d2_items <- paste0("Item.", c(2, 6, 7, 9, 12, 15, 17))
d3_items <- paste0("Item.", c(3, 5, 10, 14))

# Descriptive Statistics
desc_stats <- describe(items_all)
round(desc_stats[, c("mean", "sd", "median", "min", "max", "skew", "kurtosis")], 3)

# Multivariate Normality Test (Mardia)
mardia(items_all,
       plot = FALSE)

# Pearson Correlation Matrix
cor_mat <- cor(items_all)
round(cor_mat, 2)

# Model 
# M1: First Order Unidimensional Model
m1_syntax <- paste("QuietQuitting =~", paste(item_names, collapse = " + "))

# M2: First Order Three-Factor Model
m2_syntax <- paste(
  "Pembatasan.Peran =~", paste(d1_items, collapse = " + "), "\n",
  "Pelepasan.Keterikatan =~", paste(d2_items, collapse = " + "), "\n",
  "Ketidaksepadanan.Imbalan =~", paste(d3_items, collapse = " + ")
)

# M3: Second-Order / Higher-Order CFA Model
m3_syntax <- paste(
  m2_syntax, "\n",
  "QuietQuitting =~ Pembatasan.Peran + Pelepasan.Keterikatan + Ketidaksepadanan.Imbalan\n",
  "Pelepasan.Keterikatan ~~ 0*Pelepasan.Keterikatan"
)

# Estimate Models
# M1: First Order Unidimensional Model (Standard ML)
fit_m1_ml <- cfa(m1_syntax,
                 data = items_all,
                 estimator = "ML",
                 std.lv = TRUE)
summary(fit_m1_ml,
        fit.measures = TRUE,
        standardized = TRUE)

# M1: First Order Unidimensional Model Unidimensional Model (Robust MLM - Satorra-Bentler)
fit_m1_mlm <- cfa(m1_syntax,
                  data = items_all,
                  estimator = "MLM",
                  std.lv = TRUE)
summary(fit_m1_mlm,
        fit.measures = TRUE,
        standardized = TRUE)

# M2: First Order Three-Factor Model Model (Robust MLM)
fit_m2_mlm <- cfa(m2_syntax,
                  data = items_all,
                  estimator = "MLM",
                  std.lv = TRUE)
summary(fit_m2_mlm,
        fit.measures = TRUE,
        standardized = TRUE)

# M3: Second-Order CFA Model (Robust MLM - Satorra-Bentler)
fit_m3_mlm <- cfa(m3_syntax,
                  data = items_all,
                  estimator = "MLM")
summary(fit_m3_mlm,
        fit.measures = TRUE,
        standardized = TRUE)

# Latent Factor Correlation Matrix (M2)
lavInspect(fit_m2_mlm, "cor.lv")

# Master Model Comparison Table
extract_fit <- function(fit, label, estimator_type) {
  fm <- fitMeasures(fit)
  chisq_val <- if (!is.na(fm["chisq.scaled"])) unname(fm["chisq.scaled"]) else unname(fm["chisq"])
  df_val    <- if (!is.na(fm["df.scaled"])) as.integer(unname(fm["df.scaled"])) else as.integer(unname(fm["df"]))
  p_val     <- if (!is.na(fm["pvalue.scaled"])) unname(fm["pvalue.scaled"]) else unname(fm["pvalue"])
  cfi_val   <- if (!is.na(fm["cfi.scaled"])) unname(fm["cfi.scaled"]) else unname(fm["cfi"])
  tli_val   <- if (!is.na(fm["tli.scaled"])) unname(fm["tli.scaled"]) else unname(fm["tli"])
  rmsea_val <- if (!is.na(fm["rmsea.scaled"])) unname(fm["rmsea.scaled"]) else unname(fm["rmsea"])
  rmsea_low <- if (!is.na(fm["rmsea.ci.lower.scaled"])) unname(fm["rmsea.ci.lower.scaled"]) else unname(fm["rmsea.ci.lower"])
  rmsea_upp <- if (!is.na(fm["rmsea.ci.upper.scaled"])) unname(fm["rmsea.ci.upper.scaled"]) else unname(fm["rmsea.ci.upper"])
  srmr_val  <- unname(fm["srmr"])
  aic_val   <- if (!is.na(fm["aic"])) unname(fm["aic"]) else NA
  bic_val   <- if (!is.na(fm["bic"])) unname(fm["bic"]) else NA
  
  data.frame(
    Model          = label,
    Estimator      = estimator_type,
    ChiSq          = round(chisq_val, 3),
    df             = df_val,
    p_value        = round(p_val, 4),
    ChiSq_df       = round(chisq_val / df_val, 2),
    CFI            = round(cfi_val, 3),
    TLI            = round(tli_val, 3),
    RMSEA          = round(rmsea_val, 3),
    RMSEA_90_Lower = round(rmsea_low, 3),
    RMSEA_90_Upper = round(rmsea_upp, 3),
    SRMR           = round(srmr_val, 3),
    AIC            = round(aic_val, 1),
    BIC            = round(bic_val, 1),
    stringsAsFactors = FALSE
  )
}

fit_comp_table <- rbind(
  extract_fit(fit_m1_ml, "M1: Unidimensional (Standard ML)", "ML"),
  extract_fit(fit_m1_mlm, "M1: Unidimensional (Robust MLM)", "MLM"),
  extract_fit(fit_m2_mlm, "M2: Three-Factor Correlated (Robust MLM)", "MLM"),
  extract_fit(fit_m3_mlm, "M3: Second-Order CFA (Robust MLM)", "MLM")
)

print(fit_comp_table)
write.csv(fit_comp_table,
          "04_Drafts&Outputs/QuietQuitting-Model_Comparison.csv",
          row.names = FALSE)

# Higher-Order Standardized Solution (M3 Model)
std_sol_m3 <- standardizedSolution(fit_m3_mlm)
ho_loadings <- subset(std_sol_m3, op == "=~" & lhs == "QuietQuitting")
print(ho_loadings[, c("lhs", "op", "rhs", "est.std", "se", "z", "pvalue")])
write.csv(std_sol_m3,
          "04_Drafts&Outputs/QuietQuitting-HigherOrder_Standardized_Solution.csv",
          row.names = FALSE)

# Second-Order / Higher-Order CFA Model
std_sol_m2 <- standardizedSolution(fit_m2_mlm)
loadings_m2 <- subset(std_sol_m2, op == "=~")

match_bp <- match(loadings_m2$rhs, paste0("Item.", blueprint_data$No..Item))

loadings_table <- data.frame(
  Item           = loadings_m2$rhs,
  Dimension_JASP = loadings_m2$lhs,
  Indicator_BP   = blueprint_data$Indikator.perilaku[match_bp],
  Item_Text      = blueprint_data$Bunyi.item[match_bp],
  Loading_Std    = round(loadings_m2$est.std, 3),
  SE_Rob         = round(loadings_m2$se, 3),
  z_val          = round(loadings_m2$z, 3),
  p_val          = round(loadings_m2$pvalue, 4),
  CI_Lower_95    = round(loadings_m2$ci.lower, 3),
  CI_Upper_95    = round(loadings_m2$ci.upper, 3),
  R2_Explained   = round(loadings_m2$est.std^2, 3),
  Residual_Var   = round(1 - loadings_m2$est.std^2, 3),
  stringsAsFactors = FALSE
)

print(loadings_table[, c("Item", "Dimension_JASP", "Loading_Std", "SE_Rob", "p_val", "R2_Explained")])
write.csv(loadings_table,
          "04_Drafts&Outputs/QuietQuitting-Factor_Loadings.csv",
          row.names = FALSE)

# Modification Indices
mi_m2 <- modificationIndices(fit_m2_mlm,
                             sort. = TRUE,
                             minimum.value = 4)

mi_res_cov <- subset(mi_m2, op == "~~" & lhs != rhs)
print(head(mi_res_cov[, c("lhs", "op", "rhs", "mi", "epc", "sepc.all")], 10))

mi_cross_load <- subset(mi_m2, op == "=~")
print(head(mi_cross_load[, c("lhs", "op", "rhs", "mi", "epc", "sepc.all")], 10))

write.csv(mi_m2,
          "04_Drafts&Outputs/QuietQuitting-MI_Diagnostics.csv",
          row.names = FALSE)

# Scale Reliability Analysis
# Cronbach Alpha
a_d1 <- psych::alpha(items_all[, d1_items])$total$raw_alpha
a_d2 <- psych::alpha(items_all[, d2_items])$total$raw_alpha
a_d3 <- psych::alpha(items_all[, d3_items])$total$raw_alpha
a_tot <- psych::alpha(items_all)$total$raw_alpha

# McDonald's Omega
omega_m2 <- as.numeric(compRelSEM(fit_m2_mlm))
om_d1 <- omega_m2[1]
om_d2 <- omega_m2[2]
om_d3 <- omega_m2[3]

fit_m1_for_omega <- cfa(m1_syntax,
                        data = items_all,
                        estimator = "MLM",
                        std.lv = TRUE)
om_tot <- as.numeric(compRelSEM(fit_m1_for_omega))

rel_table <- data.frame(
  Dimension          = c("Pembatasan Peran",
                         "Pelepasan Keterikatan",
                         "Ketidaksepadanan Imbalan",
                         "Total Scale (Unidimensional)"),
  k_Items            = c(length(d1_items),
                         length(d2_items),
                         length(d3_items),
                         17),
  Cronbach_Alpha     = round(c(a_d1, a_d2, a_d3, a_tot), 3),
  McDonald_Omega     = round(c(om_d1, om_d2, om_d3, om_tot), 3),
  stringsAsFactors = FALSE
)

print(rel_table)
write.csv(rel_table,
          "04_Drafts&Outputs/QuietQuitting-Reliability_Analysis.csv",
          row.names = FALSE)

# Path Diagram Model 1 - Unidimensional CFA (Clean & Pure Aesthetics)
node_labels_m1 <- c(
  paste0("Item ", 1:17),
  "Quiet Quitting\n(Unidimensional)"
)

png("03_Visuals/QuietQuitting-Path_Diagram_M1.png",
    width = 4000,
    height = 2600,
    res = 300)
semPaths(fit_m1_mlm,
         what = "std",
         whatLabels = "std",
         layout = "tree2",
         rotation = 2,
         residuals = TRUE,
         nodeLabels = node_labels_m1,
         nDigits = 2,
         sizeMan = 8,
         sizeMan2 = 2.2,
         sizeLat = 13,
         sizeLat2 = 7.5,
         mar = c(2.5, 5.0, 2.5, 3.0),
         label.cex = 1.1,
         label.color = "#1C2833",
         border.color = "#1C2833",
         border.width = 1.8,
         edge.label.cex = 1.0,
         edge.label.color = "#1C2833",
         edge.label.bg = TRUE,
         edge.color = "#1C2833",
         color = list(lat = "white", man = "white"),
         asize = 2.2,
         title = FALSE)
dev.off()




# Path Diagram Model 2 - Three-Factor CFA Fit Model (Clean & Pure Aesthetics)
png("03_Visuals/QuietQuitting-Path_Diagram_M2.png",
    width = 4000,
    height = 2600,
    res = 300)
semPaths(fit_m2_mlm,
         what = "std",
         whatLabels = "std",
         layout = "tree2",
         rotation = 2,
         residuals = TRUE,
         nodeLabels = node_labels_m2,
         nDigits = 2,
         sizeMan = 8,
         sizeMan2 = 2.2,
         sizeLat = 13,
         sizeLat2 = 7.5,
         mar = c(2.5, 5.0, 2.5, 3.0),
         label.cex = 1.1,
         label.color = "#1C2833",
         border.color = "#1C2833",
         border.width = 1.8,
         edge.label.cex = 1.0,
         edge.label.color = "#1C2833",
         edge.label.bg = TRUE,
         edge.color = "#1C2833",
         color = list(lat = "white", man = "white"),
         asize = 2.2,
         title = FALSE)
dev.off()

# Path Diagram Model 3 - Second-Order CFA (Clean & Pure Aesthetics)
node_labels_m3 <- c(
  paste0("Item ", c(1, 4, 8, 11, 13, 16)),
  paste0("Item ", c(2, 6, 7, 9, 12, 15, 17)),
  paste0("Item ", c(3, 5, 10, 14)),
  "Pembatasan\nPeran",
  "Pelepasan\nKeterikatan",
  "Ketidaksepadanan\nImbalan",
  "Quiet\nQuitting"
)

png("03_Visuals/QuietQuitting-Path_Diagram_HigherOrder.png",
    width = 4400,
    height = 2800,
    res = 300)
semPaths(fit_m3_mlm,
         what = "std",
         whatLabels = "std",
         layout = "tree3",
         rotation = 2,
         residuals = TRUE,
         nodeLabels = node_labels_m3,
         nDigits = 2,
         sizeMan = 7.5,
         sizeMan2 = 2.0,
         sizeLat = 12,
         sizeLat2 = 6.8,
         mar = c(2.5, 4.0, 2.5, 3.0),
         label.cex = 1.05,
         label.color = "#1C2833",
         border.color = "#1C2833",
         border.width = 1.8,
         edge.label.cex = 0.95,
         edge.label.color = "#1C2833",
         edge.label.bg = TRUE,
         edge.color = "#1C2833",
         color = list(lat = "white", man = "white"),
         asize = 2.0,
         title = FALSE)
dev.off()