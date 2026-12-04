# Analysis: Unidimensional Partial Credit Model (UPCM)
# Data: QQBI.csv (N = 407, k = 17)

# Working Directory
getwd()

# Packages
library(TAM)
library(WrightMap)
library(ragg)

# Prepare 0-Indexed Data for TAM
QQBI_0 <- QQBI_Items - 1

# Estimate Unidimensional Partial Credit Model (UPCM)
mod_upcm <- tam.mml(
  resp = QQBI_0,
  irtmodel = "PCM",
  verbose = FALSE
)
summary(mod_upcm)

# Local Independence (Q3)
tam.modelfit(mod_upcm, progress = FALSE)$Q3.matr
round((tam.modelfit(mod_upcm, progress = FALSE)$Q3.matr),3)

# Unidimensionality
res_upcm <- IRT.residuals(mod_upcm)
std_res  <- res_upcm$stand_residuals

pca_res <- psych::principal(
  r        = cor(std_res, use = "pairwise.complete.obs"),
  nfactors = 5,
  rotate   = "none"
)

psych::scree(res_upcm, 
             factors = FALSE)

# Lihat Eigenvalue Kontras ke-1 s.d. ke-5
round(pca_res$values[1:5], 3)

# Lihat loading
print(round(pca_res$loadings[, 1:2], 3))

# Item difficulty and thresholds (UPCM)
ax_upcm <- as.matrix(mod_upcm$item[, paste0("AXsi_.Cat", 1:4)])
tau_upcm <- t(apply(cbind(0, ax_upcm), 1, diff))
colnames(tau_upcm) <- paste0("tau", 1:4)
thresh_upcm <- tam.threshold(mod_upcm)

print(data.frame(Delta = round(mod_upcm$item$xsi.item, 3), round(tau_upcm, 3)))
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
View(pfit_upcm)
summary(pfit_upcm[, c("infitPerson", "outfitPerson")])

# Item Information Function
iif_mat <- info_upcm$info_curves_item # Dimensi: 17 butir x 201 titik theta
theta_grid <- info_upcm$theta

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
info_upcm <- IRT.informationCurves(mod_upcm, theta = seq(-4, 4, length = 201))

idx_max <- which.max(info_upcm$test_info_curve)

data.frame(
  Theta_Optimal = info_upcm$theta[idx_max, 1],
  Max_TIF       = round(info_upcm$test_info_curve[idx_max], 3),
  Min_SEM       = round(info_upcm$se_curve[idx_max], 3)
)

# Diagnostic plots
png("03_Visuals/QQBI-WrightMap-Unidimensional.png",
    width = 3840,
    height = 2160,
    res = 300)
IRT.WrightMap(mod_upcm)
dev.off()

png("03_Visuals/QQBI-TIF-UPCM.png",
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


