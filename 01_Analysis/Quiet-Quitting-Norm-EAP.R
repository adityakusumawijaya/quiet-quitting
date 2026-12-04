# Analysis: Psychometric Norming and Score Conversion Based on Aligned EAP (QQB-I)
# Data: QQBI.csv (N = 407, k = 17, 3 Dimensions - Scale-Aligned MPCM)

# Working Directory
getwd()

# Packages
library(ragg)

# Extract Aligned EAP Scores and Posterior SDs (SE)
eap_raw <- mod_mpcm_aligned$person
EAP_Scores <- data.frame(
  D1_Pembatasan = eap_raw$EAP.Dim1,
  D2_Pelepasan  = eap_raw$EAP.Dim2,
  D3_Imbalan    = eap_raw$EAP.Dim3
)
SE_Scores <- data.frame(
  SE_D1 = eap_raw$SD.EAP.Dim1,
  SE_D2 = eap_raw$SD.EAP.Dim2,
  SE_D3 = eap_raw$SD.EAP.Dim3
)

dim_names <- c("D1_Pembatasan", "D2_Pelepasan", "D3_Imbalan")
dim_labels <- c(
  "D1_Pembatasan" = "D1 (Pembatasan Peran)",
  "D2_Pelepasan"  = "D2 (Pelepasan Keterikatan)",
  "D3_Imbalan"    = "D3 (Ketidaksepadanan Imbalan)"
)

# Empirical EAP Parameters per Dimension (N = 407)
Parameter.Norma.EAP <- do.call(rbind, lapply(dim_names, function(d) {
  x <- EAP_Scores[[d]]
  data.frame(
    Dimensi      = dim_labels[[d]],
    N            = length(x),
    Observed_Min = round(min(x, na.rm = TRUE), 3),
    Observed_Max = round(max(x, na.rm = TRUE), 3),
    Mean_EAP     = round(mean(x, na.rm = TRUE), 3),
    SD_EAP       = round(sd(x, na.rm = TRUE), 3),
    Latent_SD    = round(sqrt(diag(mod_mpcm_aligned$variance))[match(d, dim_names)], 3),
    EAP_Rel      = round(as.numeric(mod_mpcm_aligned$EAP.rel)[match(d, dim_names)], 3),
    row.names    = NULL
  )
}))
print(Parameter.Norma.EAP)

# Score Transformation Helper Function (EAP Logit to Standard Norms)
compute_eap_norms <- function(theta_x, mean_ref, sd_ref, obs_theta) {
  z <- (theta_x - mean_ref) / sd_ref
  round_half_up <- function(v) as.integer(floor(v + 0.5))
  
  pct_emp <- sapply(theta_x, function(x) {
    (sum(obs_theta < x) + 0.5 * sum(obs_theta == x)) / length(obs_theta) * 100
  })
  
  kategori <- ifelse(
    z <= -1.5, "Sangat Rendah",
    ifelse(
      z <= -0.5, "Rendah",
      ifelse(
        z <= 0.5, "Sedang",
        ifelse(z <= 1.5, "Tinggi", "Sangat Tinggi")
      )
    )
  )
  
  data.frame(
    EAP_Logit      = round(theta_x, 3),
    Z              = round(z, 3),
    T              = round(50 + 10 * z, 2),
    CEEB           = round_half_up(500 + 100 * z),
    Standard       = round(100 + 10 * z, 2),
    Scaled         = pmin(19L, pmax(1L, round_half_up(10 + 3 * z))),
    Stanine        = pmin(9L, pmax(1L, round_half_up(5 + 2 * z))),
    Sten           = pmin(10L, pmax(1L, round_half_up(5.5 + 2 * z))),
    Percentile     = round(pnorm(z) * 100, 2),
    Percentile_Emp = round(pct_emp, 2),
    Kategori       = kategori,
    stringsAsFactors = FALSE
  )
}

# Master Logit-to-Standard Score Conversion Lookup Table (Logit -3.0 to +3.0, step 0.25)
logit_grid <- seq(-3.00, 3.00, by = 0.25)

List.Konversi.EAP <- lapply(dim_names, function(d) {
  obs <- EAP_Scores[[d]]
  tbl <- compute_eap_norms(logit_grid, mean(obs), sd(obs), obs)
  cbind(Dimensi = dim_labels[[d]], tbl)
})
names(List.Konversi.EAP) <- dim_names
Tabel.Konversi.EAP <- do.call(rbind, List.Konversi.EAP)
rownames(Tabel.Konversi.EAP) <- NULL
print(head(Tabel.Konversi.EAP, 25), row.names = FALSE)

# Respondent-Level Normed EAP Scores (N = 407)
List.Responden.EAP <- lapply(dim_names, function(d) {
  obs <- EAP_Scores[[d]]
  df_norm <- compute_eap_norms(obs, mean(obs), sd(obs), obs)
  colnames(df_norm) <- paste0(d, "_", colnames(df_norm))
  df_norm
})

Tabel.Norma.Responden.EAP <- cbind(
  ID = seq_len(nrow(EAP_Scores)),
  SE_Scores,
  do.call(cbind, List.Responden.EAP)
)
print(head(Tabel.Norma.Responden.EAP, 10), row.names = FALSE)

# 5-Category Norm Summary per Dimension (Azwar, 2012: M +/- 0.5 SD and M +/- 1.5 SD)
urutan_kat <- c("Sangat Rendah", "Rendah", "Sedang", "Tinggi", "Sangat Tinggi")

List.Kategori.EAP <- lapply(dim_names, function(d) {
  obs <- EAP_Scores[[d]]
  m_ref <- mean(obs)
  sd_ref <- sd(obs)
  
  cut_m15 <- m_ref - 1.5 * sd_ref
  cut_m05 <- m_ref - 0.5 * sd_ref
  cut_p05 <- m_ref + 0.5 * sd_ref
  cut_p15 <- m_ref + 1.5 * sd_ref
  
  kat_col <- Tabel.Norma.Responden.EAP[[paste0(d, "_Kategori")]]
  freq_kat <- sapply(urutan_kat, function(k) sum(kat_col == k))
  
  data.frame(
    Dimensi = dim_labels[[d]],
    Kategori = urutan_kat,
    Kriteria_Z = c(
      "Z <= -1.5",
      "-1.5 < Z <= -0.5",
      "-0.5 < Z <= +0.5",
      "+0.5 < Z <= +1.5",
      "Z > +1.5"
    ),
    Rentang_EAP_Logit = c(
      sprintf("Theta <= %.3f", cut_m15),
      sprintf("%.3f < Theta <= %.3f", cut_m15, cut_m05),
      sprintf("%.3f < Theta <= %.3f", cut_m05, cut_p05),
      sprintf("%.3f < Theta <= %.3f", cut_p05, cut_p15),
      sprintf("Theta > %.3f", cut_p15)
    ),
    n = as.integer(freq_kat),
    Persentase = round(as.numeric(freq_kat) / nrow(EAP_Scores) * 100, 2),
    row.names = NULL
  )
})

Tabel.Kategori.Norma.EAP <- do.call(rbind, List.Kategori.EAP)
print(Tabel.Kategori.Norma.EAP, row.names = FALSE)

# Save CSV Outputs
write.csv(
  Parameter.Norma.EAP,
  "04_Drafts&Outputs/QQBI-Parameter_Norma_EAP.csv",
  row.names = FALSE
)
write.csv(
  Tabel.Konversi.EAP,
  "04_Drafts&Outputs/QQBI-Tabel_Konversi_Norma_EAP.csv",
  row.names = FALSE
)
write.csv(
  Tabel.Norma.Responden.EAP,
  "04_Drafts&Outputs/QQBI-Norma_Responden_EAP_N407.csv",
  row.names = FALSE
)
write.csv(
  Tabel.Kategori.Norma.EAP,
  "04_Drafts&Outputs/QQBI-Kategori_Norma_EAP_5Level.csv",
  row.names = FALSE
)

# Normal Curve and Multi-Scale EAP Score Continuum Plot
plot_norm_continuum_eap <- function(mean_ref, sd_ref, dim_title = "") {
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  
  par(mar = c(1, 1, 2.5, 1), bg = "white")
  plot(NA, xlim = c(-5.7, 3.7), ylim = c(-0.56, 0.44), axes = FALSE, xlab = "", ylab = "")
  title(main = dim_title, font.main = 2, cex.main = 1.15)
  
  # Bell curve and vertical SD segments (-3 to +3)
  z_seq <- seq(-3.5, 3.5, length.out = 400)
  lines(z_seq, dnorm(z_seq), lwd = 2.5, col = "black")
  segments(-3.5, 0, 3.5, 0, lwd = 2.0, col = "black")
  
  z_pts <- -3:3
  segments(z_pts, 0, z_pts, dnorm(z_pts), lwd = 1.4, col = "black")
  segments(z_pts, -0.012, z_pts, 0, lwd = 1.4, col = "black")
  
  # Area percentages under the normal curve
  text(c(-1.46, -0.50, 0.50, 1.46),
       c(0.082, 0.190, 0.190, 0.082),
       labels = c("13.6%", "34.1%", "34.1%", "13.6%"),
       cex = 0.92, col = "black")
  text(c(-2.45, 2.45), c(0.055, 0.055), labels = c("2.1%", "2.1%"), cex = 0.86, col = "black")
  segments(c(-2.45, 2.45), c(0.040, 0.040), c(-2.32, 2.32), c(0.012, 0.012), lwd = 1.0)
  text(c(-3.25, 3.25), c(0.042, 0.042), labels = c("0.1%", "0.1%"), cex = 0.85, col = "black")
  segments(c(-3.25, 3.25), c(0.027, 0.027), c(-3.12, 3.12), c(0.002, 0.002), lwd = 1.0)
  
  # Aligned score conversion rows below baseline
  rows <- list(
    "EAP Score (Logit):"       = sprintf("%.2f", mean_ref + z_pts * sd_ref),
    "Z-Score:"                 = c("-3", "-2", "-1", "0", "+1", "+2", "+3"),
    "T-Score (50,10):"         = as.character(50 + 10 * z_pts),
    "CEEB (500,100):"          = as.character(500 + 100 * z_pts),
    "Standard Score (100,10):" = as.character(100 + 10 * z_pts),
    "Scaled Score (10,3):"     = as.character(10 + 3 * z_pts),
    "Stanine:"                 = as.character(pmin(9, pmax(1, 5 + 2 * z_pts))),
    "Sten:"                    = as.character(pmin(10, pmax(1, floor(5.5 + 2 * z_pts + 0.5)))),
    "Percentile (%):"          = c("0.1%", "2.3%", "15.9%", "50.0%", "84.1%", "97.7%", "99.9%")
  )
  
  y_rows <- seq(-0.05, by = -0.05, length.out = length(rows))
  for (i in seq_along(rows)) {
    text(-3.65, y_rows[i], labels = names(rows)[i], adj = c(1, 0.5), font = 2, cex = 0.92)
    text(z_pts, y_rows[i], labels = rows[[i]], cex = 0.92)
  }
}

# Diagnostic Plots for All 3 Aligned Dimensions
for (d in dim_names) {
  obs <- EAP_Scores[[d]]
  file_out <- sprintf("03_Visuals/QQBI-Norma_Kontinum_EAP_%s.png", d)
  agg_png(file_out, width = 4800, height = 3600, res = 450)
  plot_norm_continuum_eap(mean(obs), sd(obs), dim_title = paste("Norma Kontinum EAP -", dim_labels[[d]]))
  dev.off()
}

# Interactive plotting (VS Code / httpgd)
if (interactive()) {
  for (d in dim_names) {
    obs <- EAP_Scores[[d]]
    plot_norm_continuum_eap(mean(obs), sd(obs), dim_title = paste("Norma Kontinum EAP -", dim_labels[[d]]))
  }
}