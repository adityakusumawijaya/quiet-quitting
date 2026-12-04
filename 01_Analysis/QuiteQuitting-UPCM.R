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
tam.modelfit(mod_upcm, progress = FALSE)$Q3.matr

# Unidimensionality
res_upcm <- IRT.residuals(mod_upcm)
std_res  <- res_upcm$stand_residuals

pca_res <- psych::principal(
  r        = cor(std_res, use = "pairwise.complete.obs"),
  nfactors = 5,
  rotate   = "none"
)

# Lihat Eigenvalue Kontras ke-1 s.d. ke-5 (Kriteria baku: Kontras ke-1 < 2.00)
round(pca_res$values[1:5], 3)

# Lihat loading butir pada Kontras ke-1 & ke-2 (cek klaster polarisasi + vs -)
print(round(pca_res$loadings[, 1:2], 3))

# Item difficulty and thresholds (UPCM)
# ax_upcm <- as.matrix(mod_upcm$item[, paste0("AXsi_.Cat", 1:4)])
# tau_upcm <- t(apply(cbind(0, ax_upcm), 1, diff))
# colnames(tau_upcm) <- paste0("tau", 1:4)
# thresh_upcm <- tam.threshold(mod_upcm)
#
# print(data.frame(Delta = round(mod_upcm$item$xsi.item, 3), round(tau_upcm, 3)))
# print(round(thresh_upcm, 3))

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

# Test Information FUnction
info_upcm <- IRT.informationCurves(mod_upcm, theta = seq(-4, 4, length = 201))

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


