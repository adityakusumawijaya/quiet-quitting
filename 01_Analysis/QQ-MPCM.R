# Analysis: Scale-Aligned Multidimensional Partial Credit Model (MPCM) (QQB-I)
# Data: QQBI.csv (N = 407, k = 17, 3 Dimensions)

# Working Directory
getwd()

# Packages
library(TAM)
library(scaleAlign)
library(WrightMap)

# Load Data
QQBI <- read.csv("02_Working_Data/QQBI.csv")
QQBI_items <- QQBI[, paste0("Item.", 1:17)]

Dimensi.1 <- c("Item.1", "Item.4", "Item.8", "Item.11", "Item.13", "Item.16")
Dimensi.2 <- c("Item.2", "Item.6", "Item.7", "Item.9", "Item.12", "Item.15", "Item.17")
Dimensi.3 <- c("Item.3", "Item.5", "Item.10", "Item.14")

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

# Estimate Unidimensional
mod_upcm <- tam.mml(
  resp = QQBI_0,
  irtmodel = "PCM",
  verbose = FALSE
)

# Estimate Multidimensional Partial Credit Model (MPCM)
mod_mpcm <- tam.mml(
  resp = QQBI_0,
  Q = Q_Matrix,
  irtmodel = "PCM",
  control = list(nodes = seq(-4, 4, length = 11)),
  verbose = FALSE
)
summary(mod_mpcm)

msq.itemfit(mod_mpcm)

# Model Comparison (UPCM vs MPCM)
anova(mod_upcm, mod_mpcm)

# Local Independence (Q3) (MPCM)
q3_mpcm <- tam.modelfit(mod_mpcm, progress = FALSE)$Q3.matr
q3_mpcm_upper <- q3_mpcm
q3_mpcm_upper[lower.tri(q3_mpcm_upper, diag = TRUE)] <- NA
q3_mpcm_pairs <- which(abs(q3_mpcm_upper) > 0.30, arr.ind = TRUE)
print(data.frame(
  Item_1 = rownames(q3_mpcm_upper)[q3_mpcm_pairs[, 1]],
  Item_2 = colnames(q3_mpcm_upper)[q3_mpcm_pairs[, 2]],
  Q3 = round(q3_mpcm_upper[q3_mpcm_pairs], 3)
))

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
  round(tau_mpcm_aligned, 3),
  Disordered = apply(tau_mpcm_aligned, 1, function(x) any(diff(x) < 0))
))
print(round(thresh_mpcm_aligned, 3))

# Aligned Person parameters (WLE & EAP) and latent correlations (MPCM)
wle_mpcm <- tam.wle(mod_mpcm, progress = FALSE)
d_per_xsi <- rep(dim_idx, each = 4)
item_sep_mpcm <- sapply(1:3, function(d) {
  idx <- which(d_per_xsi == d)
  v <- var(mod_mpcm$xsi$xsi[idx])
  mse <- mean(mod_mpcm$xsi$se.xsi[idx]^2)
  rel <- (v - mse) / v
  sep <- sqrt((v - mse) / mse)
  c(Item_Rel = rel, Item_Sep = sep, Item_Strata = (4 * sep + 1) / 3)
})

print(data.frame(
  Dimension = colnames(Q_Matrix),
  WLE_Mean = round(sapply(1:3, function(d) mean(wle_mpcm[[paste0("theta.Dim0", d)]])), 3),
  WLE_SD = round(sapply(1:3, function(d) sd(wle_mpcm[[paste0("theta.Dim0", d)]])), 3),
  WLE_Min = round(sapply(1:3, function(d) min(wle_mpcm[[paste0("theta.Dim0", d)]])), 3),
  WLE_Max = round(sapply(1:3, function(d) max(wle_mpcm[[paste0("theta.Dim0", d)]])), 3),
  WLE_Rel = round(sapply(1:3, function(d) wle_mpcm[[paste0("WLE.rel.Dim0", d)]][1]), 3),
  EAP_Rel = round(as.numeric(mod_mpcm_aligned$EAP.rel), 3),
  Item_Rel = round(item_sep_mpcm["Item_Rel", ], 3),
  Item_Sep = round(item_sep_mpcm["Item_Sep", ], 3),
  Item_Strata = round(item_sep_mpcm["Item_Strata", ], 3)
))
print(data.frame(
  Dimension = colnames(Q_Matrix),
  rhat = round(as.numeric(mod_mpcm_aligned$rhat), 4),
  shat = round(as.numeric(mod_mpcm_aligned$shat), 4),
  Alpha_Aligned = round(1 / as.numeric(mod_mpcm_aligned$rhat), 4),
  SD_Aligned = round(sqrt(diag(mod_mpcm_aligned$variance)), 3)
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
png("03_Visuals/QuietQuitting-WrightMap-Multidimensional_Aligned.png",
    width = 3840,
    height = 2160,
    res = 300)
IRT.WrightMap(mod_mpcm_aligned)
dev.off()
