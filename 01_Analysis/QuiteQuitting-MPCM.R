# Analysis: Scale-Aligned Multidimensional Partial Credit Model (MPCM) (QQB-I)
# Data: QQBI.csv (N = 407, k = 17, 3 Dimensions)

# Working Directory
getwd()

# Packages
library(TAM)
library(scaleAlign)
library(WrightMap)

# Prepare 0-Indexed Data for TAM
QQBI_0 <- QQBI_Items - 1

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

rownames(Q_Matrix) <- colnames(QQBI_Items)
colnames(Q_Matrix) <- c("D1_Pembatasan", "D2_Pelepasan", "D3_Imbalan")

# Estimate Multidimensional Partial Credit Model (MPCM)
mod_mpcm <- tam.mml(
  resp = QQBI_0,
  Q = Q_Matrix,
  irtmodel = "PCM",
  control = list(nodes = seq(-4, 4, length = 11)),
  verbose = FALSE
)
summary(mod_mpcm)

# Local Independence (Q3)
tam.modelfit(mod_mpcm, progress = FALSE)$Q3.matr
round((tam.modelfit(mod_mpcm, progress = FALSE)$Q3.matr),3)

msq.itemfit(mod_mpcm)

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
png("03_Visuals/QQBI-WrightMap-Multidimensional_Aligned.png",
    width = 3840,
    height = 2160,
    res = 300)
IRT.WrightMap(mod_mpcm_aligned)
dev.off()

eap_raw <- mod_mpcm_aligned$person

eap_scores_df <- data.frame(
  EAP_D1_Pembatasan = eap_raw$EAP.Dim1,
  SE_D1_Pembatasan  = eap_raw$SD.EAP.Dim1,
  EAP_D2_Pelepasan  = eap_raw$EAP.Dim2,
  SE_D2_Pelepasan   = eap_raw$SD.EAP.Dim2,
  EAP_D3_Imbalan    = eap_raw$EAP.Dim3,
  SE_D3_Imbalan     = eap_raw$SD.EAP.Dim3
)

# Combine with original item dataset (QQBI_Items)
QQBI_with_EAP <- cbind(QQBI_Items, eap_scores_df)

# Save to CSV
write.csv(QQBI_with_EAP, 
          "04_Drafts&Outputs/QQBI_EAP_Scores_MPCM_Aligned.csv", 
          row.names = FALSE)

# Palet 17 warna kontras tinggi
cols_17 <- grDevices::hcl.colors(nrow(iif_mat), palette = "Dark 3")

png("03_Visuals/QQBI-IIF-UPCM.png",
    width = 3840,
    height = 2160,
    res = 300)
par(mar = c(5, 5, 4, 10), xpd = TRUE) # Margin kanan diperlebar untuk legenda

matplot(
  x = theta_grid,
  y = t(iif_mat), # Transpose agar menjadi 201 x 17
  type = "l",
  lty = rep(1:3, length.out = nrow(iif_mat)),
  lwd = 2.2,
  col = cols_17,
  main = "Item Information Functions (IIF) - UPCM QQBI",
  xlab = expression(paste("Trait Laten (", theta, ")")),
  ylab = "Item Information",
  las = 1
)

# Tandai butir dengan informasi puncak tertinggi di konsol
peak_iif <- apply(iif_mat, 1, max)
peak_theta <- theta_grid[apply(iif_mat, 1, which.max)]
print(data.frame(
  Item = rownames(iif_mat),
  Peak_Info = round(peak_iif, 3),
  Peak_Theta = round(peak_theta, 2)
))

legend("topright",
       inset = c(-0.18, 0),
       legend = rownames(iif_mat),
       col = cols_17,
       lty = rep(1:3, length.out = nrow(iif_mat)),
       lwd = 2,
       cex = 0.85,
       bty = "n",
       title = "Butir")
dev.off()

# Ekstrak probabilitas respons kategori langsung dari mod_upcm
irf_upcm   <- IRT.irfprob(mod_upcm)
theta_irf  <- as.numeric(attr(irf_upcm, "theta")) # Mengambil titik theta internal (21 titik)

n_items  <- dim(irf_upcm)[1]
n_cats   <- dim(irf_upcm)[2]
cat_cols <- c("#2C3E50", "#2980B9", "#27AE60", "#F39C12", "#C0392B")[1:n_cats]

png("03_Visuals/QQBI-ICC-UPCM.png",
    width = 4800,
    height = 3600,
    res = 300)

par(mfrow = c(4, 5), mar = c(3.2, 3.2, 2.5, 1), oma = c(2, 2, 3, 1))

for (i in 1:n_items) {
  matplot(
    x = theta_irf,
    y = t(irf_upcm[i, , ]),
    type = "l",
    lty = 1,
    lwd = 2,
    col = cat_cols,
    xlim = c(-4, 4), # Fokus rentang tampilan di -4 s.d. 4
    ylim = c(0, 1),
    main = dimnames(irf_upcm)[[1]][i],
    xlab = "",
    ylab = "",
    las = 1
  )
}

# Panel ke-18 khusus untuk legenda kategori
plot.new()
legend("center",
       legend = paste("Kategori", 0:(n_cats - 1)),
       col = cat_cols,
       lty = 1,
       lwd = 2.5,
       cex = 1.2,
       bty = "n",
       title = "Skor Respons")

mtext("Item Characteristic Curves (Category Probabilities) - UPCM QQBI",
      outer = TRUE, cex = 1.4, font = 2, line = 1)
mtext(expression(paste("Trait Laten (", theta, ")")),
      outer = TRUE, side = 1, line = 0.5, cex = 1.1)
mtext("Probabilitas Respons P(X = k | theta)",
      outer = TRUE, side = 2, line = 0.5, cex = 1.1)

dev.off()

# Test Information Function
info_mpcm <- IRT.informationCurves(mod_mpcm, theta = seq(-4, 4, length = 201))

# Item difficulty and thresholds (UPCM)
ax_mpcm <- as.matrix(mod_mpcm$item[, paste0("AXsi_.Cat", 1:4)])
tau_mpcm <- t(apply(cbind(0, ax_mpcm), 1, diff))
colnames(tau_mpcm) <- paste0("tau", 1:4)
thresh_mpcm <- tam.threshold(mod_mpcm)

print(data.frame(Delta = round(mod_mpcm$item$xsi.item, 3), round(tau_mpcm, 3)))
print(round(thresh_mpcm, 3))
