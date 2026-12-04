# Analysis: Confirmatory Factor Analysis (CFA)
# Data: QQBI.csv (N = 407, k = 17, 3 Dimensions)

# Working Directory
getwd()

# Packages
library(lavaan)
library(semTools)
library(psych)
library(semPlot)
library(ragg)
library(dplyr)
library(tibble)

# Confirmatory Factor Analysis
# Model 1 (Unidimensional MLM)
model1 <- "
  QQ =~ Item.1 + Item.2 + Item.3 + Item.4 + Item.5 + Item.6 + Item.7 + Item.8 + Item.9 + Item.10 + Item.11 + Item.12 + Item.13 + Item.14 + Item.15 + Item.16 + Item.17
"
fit_model1 <- cfa(
  model = model1,
  data = QQBI_Items,
  estimator = "MLM",
  std.lv = TRUE
)
summary(fit_model1,
        fit.measures = TRUE,
        standardized = TRUE)

agg_png("03_Visuals/QQBI-Path_Diagram_Model1.png",
        width = 8000,
        height = 8000,
        res = 800,
        bitsize = 16)
semPaths(fit_model1,
         what = "path",
         whatLabels = "std",
         style = "lisrel",
         layout = "tree2",
         rotation = 2,
         residuals = TRUE,
         nCharNodes = 0,
         edge.color = "black",
         sizeMan = 7,
         sizeMan2 = 2.6,
         sizeLat = 12,
         sizeLat2 = 8,
         edge.label.cex = 0.85,
         mar = c(2, 5, 2, 5))
dev.off()

head(modificationIndices(fit_model1, sort. = TRUE), 10)

# Model 1 Modifikasi
model1mod <- "
  QQ =~ Item.1 + Item.2 + Item.3 + Item.4 + Item.5 + Item.6 + Item.7 + Item.8 + Item.9 + Item.10 + Item.11 + Item.12 + Item.13 + Item.14 + Item.15 + Item.16 + Item.17
  Item.15 ~~ Item.16
  Item.1 ~~ Item.2
  Item.12 ~~ Item.17
"
fit_model1_mod <- cfa(
  model = model1mod,
  data = QQBI_Items,
  estimator = "MLM",
  std.lv = TRUE
)
summary(fit_model1_mod,
        fit.measures = TRUE,
        standardized = TRUE)
semPaths(fit_model1_mod,
         what = "path",
         whatLabels = "std",
         style = "lisrel",
         layout = "tree2",
         rotation = 2,
         residuals = TRUE,
         nCharNodes = 0,
         edge.color = "black",
         sizeMan = 7,
         sizeMan2 = 2.6,
         sizeLat = 12,
         sizeLat2 = 8,
         edge.label.cex = 0.85,
         mar = c(2, 5, 2, 5))

# Model 2 (Three Correlated Factors MLM - 17 Items)
model2 <- "
  D1 =~ Item.1 + Item.4 + Item.8 + Item.11 + Item.13 + Item.16
  D2 =~ Item.2 + Item.6 + Item.7 + Item.9 + Item.12 + Item.15 + Item.17
  D3 =~ Item.3 + Item.5 + Item.10 + Item.14
"
fit_model2 <- cfa(
  model = model2,
  data = QQBI_Items,
  estimator = "MLM",
  std.lv = TRUE
)
summary(fit_model2,
        fit.measures = TRUE,
        standardized = TRUE)

agg_png("03_Visuals/QQBI-Path_Diagram_Model2.png",
        width = 8000,
        height = 8000,
        res = 800,
        bitsize = 16)
semPaths(fit_model2,
         what = "path",
         whatLabels = "std",
         style = "lisrel",
         layout = "tree2",
         rotation = 2,
         residuals = TRUE,
         nCharNodes = 0,
         edge.color = "black",
         sizeMan = 7,
         sizeMan2 = 2.6,
         sizeLat = 11,
         sizeLat2 = 8,
         edge.label.cex = 0.85,
         curve = 2.2,
         mar = c(2, 7, 2, 5))
dev.off()

# CFA Model Comparison and Modification Indices (Model 1 vs Model 2)
lavTestLRT(fit_model1, fit_model2)
head(modificationIndices(fit_model2, sort. = TRUE), 10)

# Model 3 (15 Items, Excl. Item.1 and Item.15)
model3 <- "
  D1 =~ Item.4 + Item.8 + Item.11 + Item.13 + Item.16
  D2 =~ Item.2 + Item.6 + Item.7 + Item.9 + Item.12 + Item.17
  D3 =~ Item.3 + Item.5 + Item.10 + Item.14
"
fit_model3 <- cfa(
  model = model3,
  data = QQBI_Items,
  estimator = "MLM",
  std.lv = TRUE
)
summary(fit_model3,
        fit.measures = TRUE,
        standardized = TRUE)

agg_png("03_Visuals/QQBI-Path_Diagram_Model3.png",
        width = 8000,
        height = 8000,
        res = 800,
        bitsize = 16)
semPaths(fit_model3,
         what = "path",
         whatLabels = "std",
         style = "lisrel",
         layout = "tree2",
         rotation = 2,
         residuals = TRUE,
         nCharNodes = 0,
         edge.color = "black",
         sizeMan = 7,
         sizeMan2 = 2.6,
         sizeLat = 11,
         sizeLat2 = 8,
         edge.label.cex = 0.85,
         curve = 2.2,
         mar = c(2, 7, 2, 5))
dev.off()

# Reliability (Alpha, Omega / CR) and Convergent Validity (AVE) - 17 Items
reliability_table <- data.frame(
  Scale = c("Total (Model 1)", "D1 (Pembatasan Peran)", "D2 (Pelepasan Keterikatan)", "D3 (Ketidaksepadanan)"),
  Alpha = round(c(
    psych::alpha(QQBI_Items)$total$raw_alpha,
    psych::alpha(QQBI_Items[, Dimensi.1])$total$raw_alpha,
    psych::alpha(QQBI_Items[, Dimensi.2])$total$raw_alpha,
    psych::alpha(QQBI_Items[, Dimensi.3])$total$raw_alpha
  ), 3),
  Omega_CR = round(c(as.numeric(compRelSEM(fit_model1)), as.numeric(compRelSEM(fit_model2))), 3)
)
print(reliability_table)

# Reliability (Omega / CR)
reliability_model3 <- data.frame(
  Scale = c("D1 (Excl. Item.1)", "D2 (Excl. Item.15)", "D3 (Ketidaksepadanan)"),
  Omega_CR = round(as.numeric(compRelSEM(fit_model3)), 3)
)
print(reliability_model3)

extract_fit <- function(fit_obj, model_name) {
  fm <- fitMeasures(fit_obj, c(
    "chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.scaled", "tli.scaled",
    "rmsea.scaled", "rmsea.ci.lower.scaled", "rmsea.ci.upper.scaled",
    "srmr", "aic", "bic"
  ))

  tibble(
    Model   = model_name,
    Items   = length(lavNames(fit_obj, type = "ov")),
    Chisq   = round(fm["chisq.scaled"], 3),
    df      = fm["df.scaled"],
    p_val   = round(fm["pvalue.scaled"], 3),
    CFI     = round(fm["cfi.scaled"], 3),
    TLI     = round(fm["tli.scaled"], 3),
    RMSEA   = sprintf("%.3f [%.3f, %.3f]",
                      fm["rmsea.scaled"],
                      fm["rmsea.ci.lower.scaled"],
                      fm["rmsea.ci.upper.scaled"]),
    SRMR    = round(fm["srmr"], 3),
    AIC     = round(fm["aic"], 2),
    BIC     = round(fm["bic"], 2)
  )
}

tabel_perbandingan <- bind_rows(
  extract_fit(fit_model1, "Model 1: Unidimensional (17 item)"),
  extract_fit(fit_model2, "Model 2: 3-Factor Correlated (17 item)"),
  extract_fit(fit_model3, "Model 3: 3-Factor Correlated (15 item)"),
)

print(tabel_perbandingan, width = Inf)

# Factor Scores
factor_scores <- lavPredict(fit_model3, type = "lv", method = "regression")

factor_scores_df <- as.data.frame(factor_scores) %>%
  rename(
    FS_D1_PembatasanPeran = D1,
    FS_D2_PelepasanKeterikatan = D2,
    FS_D3_Ketidaksepadanan = D3
  )

QQBI_with_scores <- bind_cols(QQBI_Items, factor_scores_df)

write.csv(QQBI_with_scores, 
          "04_Drafts&Outputs/QQBI_Factor_Scores_Model3.csv", 
          row.names = FALSE)

