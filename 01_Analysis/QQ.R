# Analysis:
# 1. Demographic and Item Descriptives
# 2. Confirmatory Factor Analysis
# 3. Unidimensional Partial Credit Model
# 4. Scale-Aligned Multidimensional Partial Credit Model
# Data: QQBI.csv (N = 407, k = 17, 3 Dimensions)

# Working Directory
getwd()

# Packages
library(lavaan)
library(semTools)
library(psych)
library(TAM)
library(scaleAlign)
library(WrightMap)

# Load Data
QQBI <- read.csv("02_Working_Data/QQBI.csv")

# Demographic Descriptive
# Gender/Jenis Kelamin
Jenis.Kelamin <- table(QQBI$Jenis.Kelamin)
Tabel.Jenis.Kelamin <- data.frame(
  JenisKelamin = names(Jenis.Kelamin),
  n = as.integer(Jenis.Kelamin),
  Persentase = round(as.numeric(prop.table(Jenis.Kelamin)) * 100, 2)
)
print(Tabel.Jenis.Kelamin)

# Ages/Rentang Usia
Rentang.Usia <- table(QQBI$Rentang.Usia)
Tabel.Rentang.Usia <- data.frame(
  RentangUsia = names(Rentang.Usia),
  n = as.integer(Rentang.Usia),
  Persentase = round(as.numeric(prop.table(Rentang.Usia)) * 100, 2)
)
print(Tabel.Rentang.Usia)

# Sector/Sektor Industri
Sektor.Industri <- table(QQBI$Sektor.Industri...Lapangan.Usaha)
Tabel.Sektor.Industri <- data.frame(
  SektorIndustri = names(Sektor.Industri),
  n = as.integer(Sektor.Industri),
  Persentase = round(as.numeric(prop.table(Sektor.Industri)) * 100, 2)
)
print(Tabel.Sektor.Industri)

# Employment Status/Status Kepegawaian
Status.Kepegawaian <- table(QQBI$Status.Kepegawaian)
Tabel.Status.Kepegawaian <- data.frame(
  StatusKepegawaian = names(Status.Kepegawaian),
  n = as.integer(Status.Kepegawaian),
  Persentase = round(as.numeric(prop.table(Status.Kepegawaian)) * 100, 2)
)
print(Tabel.Status.Kepegawaian)

# Tenure/Masa Kerja
Masa.Kerja <- table(QQBI$Masa.Kerja.di.Perusahaan.Instansi.Saat.Ini)
Tabel.Masa.Kerja <- data.frame(
  MasaKerja = names(Masa.Kerja),
  n = as.integer(Masa.Kerja),
  Persentase = round(as.numeric(prop.table(Masa.Kerja)) * 100, 2)
)
print(Tabel.Masa.Kerja)

# Select Item Columns (Item.1 - Item.17)
QQBI_items <- QQBI[, paste0("Item.", 1:17)]

Dimensi.1 <- c("Item.1", "Item.4", "Item.8", "Item.11", "Item.13", "Item.16")
Dimensi.2 <- c("Item.2", "Item.6", "Item.7", "Item.9", "Item.12", "Item.15", "Item.17")
Dimensi.3 <- c("Item.3", "Item.5", "Item.10", "Item.14")

# Item Descriptive Statistics
total_score <- rowSums(QQBI_items)
rit <- sapply(1:ncol(QQBI_items), function(i) cor(QQBI_items[, i], total_score - QQBI_items[, i]))

desc_table <- data.frame(
  Item = colnames(QQBI_items),
  Mean = round(colMeans(QQBI_items), 3),
  SD = round(apply(QQBI_items, 2, sd), 3),
  Median = apply(QQBI_items, 2, median),
  Min = apply(QQBI_items, 2, min),
  Max = apply(QQBI_items, 2, max),
  Skewness = round(apply(QQBI_items, 2, psych::skew), 3),
  Kurtosis = round(apply(QQBI_items, 2, psych::kurtosi), 3),
  r_it = round(rit, 3)
)
print(desc_table)

# Composite and Dimension Scores
d1_score <- rowSums(QQBI[, Dimensi.1])
d2_score <- rowSums(QQBI[, Dimensi.2])
d3_score <- rowSums(QQBI[, Dimensi.3])

summary_scores <- data.frame(
  Scale = c("D1 (Pembatasan Peran)", "D2 (Pelepasan Keterikatan)", "D3 (Ketidaksepadanan)", "Total Scale"),
  Items = c(6, 7, 4, 17),
  Mean_Total = round(c(mean(d1_score), mean(d2_score), mean(d3_score), mean(total_score)), 3),
  SD_Total = round(c(sd(d1_score), sd(d2_score), sd(d3_score), sd(total_score)), 3),
  Mean_Item = round(c(mean(d1_score) / 6, mean(d2_score) / 7, mean(d3_score) / 4, mean(total_score) / 17), 3),
  SD_Item = round(c(sd(d1_score / 6), sd(d2_score / 7), sd(d3_score / 4), sd(total_score / 17)), 3),
  Skewness = round(c(psych::skew(d1_score), psych::skew(d2_score), psych::skew(d3_score), psych::skew(total_score)), 3),
  Kurtosis = round(c(psych::kurtosi(d1_score), psych::kurtosi(d2_score), psych::kurtosi(d3_score), psych::kurtosi(total_score)), 3)
)
print(summary_scores)

# Multivariate Normality (Mardia Test)
psych::mardia(QQBI_items, plot = FALSE)

# Confirmatory Factor Analysis - Model 1 (Unidimensional MLM)
model1_syntax <- "
  QQ =~ Item.1 + Item.2 + Item.3 + Item.4 + Item.5 + Item.6 + Item.7 + Item.8 + Item.9 + Item.10 + Item.11 + Item.12 + Item.13 + Item.14 + Item.15 + Item.16 + Item.17
"
fit_model1 <- cfa(
  model = model1_syntax,
  data = QQBI,
  estimator = "MLM",
  std.lv = TRUE
)
summary(fit_model1, fit.measures = TRUE, standardized = TRUE)

# Confirmatory Factor Analysis - Model 2 (Three Correlated Factors MLM)
model2_syntax <- "
  D1 =~ Item.1 + Item.4 + Item.8 + Item.11 + Item.13 + Item.16
  D2 =~ Item.2 + Item.6 + Item.7 + Item.9 + Item.12 + Item.15 + Item.17
  D3 =~ Item.3 + Item.5 + Item.10 + Item.14
"
fit_model2 <- cfa(
  model = model2_syntax,
  data = QQBI,
  estimator = "MLM",
  std.lv = TRUE
)
summary(fit_model2, fit.measures = TRUE, standardized = TRUE)

# CFA Model Comparison and Modification Indices (Model 1 vs Model 2)
lavTestLRT(fit_model1, fit_model2)
head(modificationIndices(fit_model2, sort. = TRUE), 10)

# Confirmatory Factor Analysis - Model 3 (Purified 15 Items, Excl. Item.1 and Item.15)
model3_syntax <- "
  D1 =~ Item.4 + Item.8 + Item.11 + Item.13 + Item.16
  D2 =~ Item.2 + Item.6 + Item.7 + Item.9 + Item.12 + Item.17
  D3 =~ Item.3 + Item.5 + Item.10 + Item.14
"
fit_model3 <- cfa(
  model = model3_syntax,
  data = QQBI,
  estimator = "MLM",
  std.lv = TRUE
)
summary(fit_model3, fit.measures = TRUE, standardized = TRUE)

# Reliability (Alpha, Omega / CR) and Convergent Validity (AVE) - 17 Items
reliability_table <- data.frame(
  Scale = c("Total (Model 1)", "D1 (Pembatasan Peran)", "D2 (Pelepasan Keterikatan)", "D3 (Ketidaksepadanan)"),
  Alpha = round(c(
    psych::alpha(QQBI_items)$total$raw_alpha,
    psych::alpha(QQBI[, Dimensi.1])$total$raw_alpha,
    psych::alpha(QQBI[, Dimensi.2])$total$raw_alpha,
    psych::alpha(QQBI[, Dimensi.3])$total$raw_alpha
  ), 3),
  Omega_CR = round(c(as.numeric(compRelSEM(fit_model1)), as.numeric(compRelSEM(fit_model2))), 3),
  AVE = round(c(as.numeric(AVE(fit_model1)), as.numeric(AVE(fit_model2))), 3)
)
print(reliability_table)

# Reliability (Omega / CR) and Convergent Validity (AVE) - Model 3 (15 Items)
reliability_model3 <- data.frame(
  Scale = c("D1 (Excl. Item.1)", "D2 (Excl. Item.15)", "D3 (Ketidaksepadanan)"),
  Omega_CR = round(as.numeric(compRelSEM(fit_model3)), 3),
  AVE = round(as.numeric(AVE(fit_model3)), 3)
)
print(reliability_model3)

# Prepare 0-Indexed Data for TAM
QQBI_0 <- QQBI_items - 1

# Q-Matrix for Multidimensional IRT
Q_Matrix <- matrix(c(
  1, 0, 0, # Item 1 (D1)
  0, 1, 0, # Item 2 (D2)
  0, 0, 1, # Item 3 (D3)
  1, 0, 0, # Item 4 (D1)
  0, 0, 1, # Item 5 (D3)
  0, 1, 0, # Item 6 (D2)
  0, 1, 0, # Item 7 (D2)
  1, 0, 0, # Item 8 (D1)
  0, 1, 0, # Item 9 (D2)
  0, 0, 1, # Item 10 (D3)
  1, 0, 0, # Item 11 (D1)
  0, 1, 0, # Item 12 (D2)
  1, 0, 0, # Item 13 (D1)
  0, 0, 1, # Item 14 (D3)
  0, 1, 0, # Item 15 (D2)
  1, 0, 0, # Item 16 (D1)
  0, 1, 0  # Item 17 (D2)
),
nrow = 17, ncol = 3, byrow = TRUE)
rownames(Q_Matrix) <- colnames(QQBI_items)
colnames(Q_Matrix) <- c("D1_Pembatasan", "D2_Pelepasan", "D3_Imbalan")

# Estimate Unidimensional Partial Credit Model (UPCM)
mod_upcm <- tam.mml(
  resp = QQBI_0,
  irtmodel = "PCM",
  verbose = FALSE
)
summary(mod_upcm)

# Item difficulty and thresholds (UPCM)
ax_upcm <- as.matrix(mod_upcm$item[, paste0("AXsi_.Cat", 1:4)])
tau_upcm <- t(apply(cbind(0, ax_upcm), 1, diff))
colnames(tau_upcm) <- paste0("tau", 1:4)
thresh_upcm <- tam.threshold(mod_upcm)

print(data.frame(Item = colnames(QQBI_items), Delta = round(mod_upcm$item$xsi.item, 3), round(tau_upcm, 3)))
print(round(thresh_upcm, 3))

# Person parameters (UPCM)
wle_upcm <- tam.wle(mod_upcm, progress = FALSE)
print(data.frame(
  Mean_EAP = round(mean(mod_upcm$person$EAP), 3),
  SD_EAP = round(sd(mod_upcm$person$EAP), 3),
  EAP_Rel = round(mod_upcm$EAP.rel, 3),
  WLE_Rel = round(wle_upcm$WLE.rel, 3)
))

# Item fit (UPCM)
fit_upcm <- msq.itemfit(mod_upcm)$itemfit
print(data.frame(
  Item = fit_upcm$item,
  Delta = round(mod_upcm$item$xsi.item, 3),
  Infit = round(fit_upcm$Infit, 3),
  Infit_t = round(fit_upcm$Infit_t, 2),
  Outfit = round(fit_upcm$Outfit, 3),
  Outfit_t = round(fit_upcm$Outfit_t, 2)
))

# Person fit (UPCM)
pfit_upcm <- tam.personfit(mod_upcm)
summary(pfit_upcm[, c("infitPerson", "outfitPerson")])

# Local Independence (Q3) and Test Information Function (UPCM)
tam.modelfit(mod_upcm, progress = FALSE)$Q3_summary
info_upcm <- IRT.informationCurves(mod_upcm, theta = seq(-4, 4, length = 201))

# Estimate Multidimensional Partial Credit Model (MPCM)
mod_mpcm <- tam.mml(
  resp = QQBI_0,
  Q = Q_Matrix,
  irtmodel = "PCM",
  control = list(nodes = seq(-4, 4, length = 11)),
  verbose = FALSE
)
summary(mod_mpcm)

# Model Comparison (UPCM vs MPCM)
anova(mod_upcm, mod_mpcm)

# Scale Alignment (MPCM)
mod_mpcm_aligned <- align(mod_mpcm, method = "best", refdim = 1)
print(data.frame(
  Method = mod_mpcm_aligned$method,
  Kendall_Before = round(mod_mpcm_aligned$cor_before, 4),
  Kendall_After = round(mod_mpcm_aligned$cor_after, 4)
))

# Aligned Item difficulty and thresholds (MPCM)
dim_idx <- as.numeric(Q_Matrix %*% 1:3)
alpha_aligned <- (1 / as.numeric(mod_mpcm_aligned$rhat))[dim_idx]
ax_mpcm <- as.matrix(mod_mpcm_aligned$item[, paste0("AXsi_.Cat", 1:4)])
tau_mpcm_aligned <- t(apply(cbind(0, ax_mpcm), 1, diff)) / alpha_aligned
colnames(tau_mpcm_aligned) <- paste0("tau", 1:4)
delta_mpcm_aligned <- rowMeans(tau_mpcm_aligned)
thresh_mpcm_aligned <- tam.threshold(mod_mpcm_aligned)

print(data.frame(
  Item = colnames(QQBI_items),
  Dim = dim_idx,
  Delta_Aligned = round(delta_mpcm_aligned, 3),
  round(tau_mpcm_aligned, 3)
))
print(round(thresh_mpcm_aligned, 3))

# Aligned Person parameters and latent correlations (MPCM)
print(data.frame(
  Dimension = colnames(Q_Matrix),
  rhat = round(as.numeric(mod_mpcm_aligned$rhat), 4),
  shat = round(as.numeric(mod_mpcm_aligned$shat), 4),
  Alpha_Aligned = round(1 / as.numeric(mod_mpcm_aligned$rhat), 4),
  SD_Aligned = round(sqrt(diag(mod_mpcm_aligned$variance)), 3),
  EAP_Rel = round(as.numeric(mod_mpcm_aligned$EAP.rel), 3)
))
print(round(cov2cor(mod_mpcm_aligned$variance), 3))

# Item fit (MPCM)
fit_mpcm <- msq.itemfit(mod_mpcm_aligned)$itemfit
print(data.frame(
  Item = fit_mpcm$item,
  Delta_Aligned = round(delta_mpcm_aligned, 3),
  Infit = round(fit_mpcm$Infit, 3),
  Infit_t = round(fit_mpcm$Infit_t, 2),
  Outfit = round(fit_mpcm$Outfit, 3),
  Outfit_t = round(fit_mpcm$Outfit_t, 2)
))

# Person fit (MPCM)
pfit_d1 <- tam.personfit(tam.mml(resp = QQBI_0[, Dimensi.1], irtmodel = "PCM", verbose = FALSE))
pfit_d2 <- tam.personfit(tam.mml(resp = QQBI_0[, Dimensi.2], irtmodel = "PCM", verbose = FALSE))
pfit_d3 <- tam.personfit(tam.mml(resp = QQBI_0[, Dimensi.3], irtmodel = "PCM", verbose = FALSE))
print(data.frame(
  Dimension = colnames(Q_Matrix),
  Mean_Infit = round(c(mean(pfit_d1$infitPerson, na.rm = TRUE), mean(pfit_d2$infitPerson, na.rm = TRUE), mean(pfit_d3$infitPerson, na.rm = TRUE)), 3),
  Mean_Outfit = round(c(mean(pfit_d1$outfitPerson, na.rm = TRUE), mean(pfit_d2$outfitPerson, na.rm = TRUE), mean(pfit_d3$outfitPerson, na.rm = TRUE)), 3)
))

# Diagnostic plots
png("03_Visuals/QuietQuitting-WrightMap-Unidimensional.png",
    width = 3840,
    height = 2160,
    res = 300)
IRT.WrightMap(mod_upcm)
dev.off()

png("03_Visuals/QuietQuitting-TIF-UPCM.png",
    width = 3840,
    height = 2160,
    res = 300)
par(mar = c(5, 5, 4, 5))
plot(info_upcm$theta,
     info_upcm$test_info_curve,
     type = "l",
     lwd = 2.5,
     main = "Test Information Function (TIF) and Standard Error - UPCM",
     xlab = expression(paste("Trait Laten (", theta, ")")),
     ylab = "Test Information",
     las = 1)
par(new = TRUE)
plot(info_upcm$theta,
     info_upcm$se_curve,
     type = "l",
     lty = 2,
     col = "#C0392B",
     lwd = 2,
     axes = FALSE,
     xlab = "",
     ylab = "",
     ylim = c(0, max(info_upcm$se_curve, na.rm = TRUE)))
axis(4, col = "#C0392B", col.axis = "#C0392B", las = 1)
mtext("Standard Error (SE)", side = 4, line = 3.2, col = "#C0392B", font = 2)
legend("topleft",
       legend = c("Test Information (TIF)", "Standard Error (SE)"),
       col = c("black", "#C0392B"),
       lty = c(1, 2),
       lwd = 2,
       bty = "n")
dev.off()

png("03_Visuals/QuietQuitting-WrightMap-Multidimensional_Aligned.png",
    width = 3840,
    height = 2160,
    res = 300)
IRT.WrightMap(mod_mpcm_aligned)
dev.off()

# Interactive plotting (VS Code / httpgd)
if (interactive()) {
  IRT.WrightMap(mod_upcm)
  IRT.WrightMap(mod_mpcm_aligned)
}
