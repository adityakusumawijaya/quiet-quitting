# Analysis: Unidimensional Partial Credit Model (UPCM)
# Data: QQBI.csv (N = 407, k = 17)

# Working Directory
getwd()

# Packages
library(TAM)
library(WrightMap)
library(ragg)

# Load Data
QQBI <- read.csv("02_Working_Data/QQBI.csv")
QQBI_items <- QQBI[, paste0("Item.", 1:17)]

# Prepare 0-Indexed Data for TAM
QQBI_0 <- QQBI_items - 1

# Estimate Unidimensional Partial Credit Model (UPCM)
mod_upcm <- tam.mml(
  resp = QQBI_0,
  irtmodel = "PCM",
  verbose = FALSE
)
summary(mod_upcm)

# Local Independence (Q3)
q3_upcm <- tam.modelfit(mod_upcm, progress = FALSE)$Q3.matr
q3_upper <- q3_upcm
q3_upper[lower.tri(q3_upper, diag = TRUE)] <- NA
q3_pairs <- which(abs(q3_upper) > 0.30, arr.ind = TRUE)
print(data.frame(
  Item_1 = rownames(q3_upper)[q3_pairs[, 1]],
  Item_2 = colnames(q3_upper)[q3_pairs[, 2]],
  Q3 = round(q3_upper[q3_pairs], 3)
))

# Unidimensionality (PCAR)
res_upcm <- IRT.residuals(mod_upcm)
std_res  <- res_upcm$stand_residuals

pca_res <- psych::principal(
  r        = cor(std_res, use = "pairwise.complete.obs"),
  nfactors = 5,
  rotate   = "none"
)

print(data.frame(
  Contrast = paste0("PC", 1:5),
  Eigenvalue = round(pca_res$values[1:5], 3),
  Pct_Variance = round(pca_res$values[1:5] / ncol(QQBI_0) * 100, 2)
))
print(round(pca_res$loadings[, 1:2], 3))

# Item difficulty and thresholds (UPCM)
ax_upcm <- as.matrix(mod_upcm$item[, paste0("AXsi_.Cat", 1:4)])
tau_upcm <- t(apply(cbind(0, ax_upcm), 1, diff))
colnames(tau_upcm) <- paste0("tau", 1:4)
thresh_upcm <- tam.threshold(mod_upcm)

print(data.frame(
  Item = colnames(QQBI_items),
  Delta = round(mod_upcm$item$xsi.item, 3),
  round(tau_upcm, 3),
  Disordered = apply(tau_upcm, 1, function(x) any(diff(x) < 0))
))
print(round(thresh_upcm, 3))

# Person parameters and item separation (UPCM)
wle_upcm <- tam.wle(mod_upcm, progress = FALSE)
item_se_upcm <- mod_upcm$xsi$se.xsi
item_var_upcm <- var(mod_upcm$xsi$xsi)
item_mse_upcm <- mean(item_se_upcm^2)
item_rel_upcm <- (item_var_upcm - item_mse_upcm) / item_var_upcm
item_sep_upcm <- sqrt((item_var_upcm - item_mse_upcm) / item_mse_upcm)
item_strata_upcm <- (4 * item_sep_upcm + 1) / 3

print(data.frame(
  WLE_Min = round(min(wle_upcm$theta), 3),
  WLE_Max = round(max(wle_upcm$theta), 3),
  Mean_EAP = round(mean(mod_upcm$person$EAP), 3),
  SD_EAP = round(sd(mod_upcm$person$EAP), 3),
  EAP_Rel = round(mod_upcm$EAP.rel, 3),
  WLE_Rel = round(wle_upcm$WLE.rel[1], 3),
  Item_Rel = round(item_rel_upcm, 3),
  Item_Sep = round(item_sep_upcm, 3),
  Item_Strata = round(item_strata_upcm, 3)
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

pfit_cat_upcm <- c(
  Fit = sum(pfit_upcm$outfitPerson >= 0.50 & pfit_upcm$outfitPerson <= 1.50),
  Overfit = sum(pfit_upcm$outfitPerson < 0.50),
  Underfit = sum(pfit_upcm$outfitPerson > 1.50)
)
print(data.frame(
  Status = names(pfit_cat_upcm),
  n = as.integer(pfit_cat_upcm),
  Persentase = round(as.numeric(pfit_cat_upcm) / nrow(pfit_upcm) * 100, 2)
))

# Test Information Function (UPCM)
info_upcm <- IRT.informationCurves(mod_upcm, theta = seq(-4, 4, length = 801))
tif_peak_idx <- which.max(info_upcm$test_info_curve)
print(data.frame(
  TIF_Max = round(info_upcm$test_info_curve[tif_peak_idx], 2),
  Theta_Peak = round(info_upcm$theta[tif_peak_idx], 2),
  SE_Min = round(info_upcm$se_curve[tif_peak_idx], 3)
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
     main = "Test Information Function and Standard Error",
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


