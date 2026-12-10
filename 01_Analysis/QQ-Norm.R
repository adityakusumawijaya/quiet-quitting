# Analysis: Psychometric Norming and Score Conversion Table (QQB-I)
# Data: QQBI.csv (N = 407, k = 17, Total Score Range = 17-85)

# Working Directory
getwd()

# Packages
library(ragg)
library(TAM)

# Load Data
QQBI <- read.csv("02_Working_Data/QQBI.csv")
QQBI_items <- QQBI[, paste0("Item.", 1:17)]

# Norm Metric Labels
Norm.Metrics <- c(
  "Z-Score"                 = "Z",
  "T-Score (50,10)"         = "T",
  "IQ Metric (100,15)"      = "IQ",
  "CEEB (500,100)"          = "CEEB",
  "Standard Score (100,10)" = "Standard",
  "Scaled Score (10,3)"     = "Scaled",
  "Stanine"                 = "Stanine",
  "Sten"                    = "Sten",
  "Percentile"              = "Percentile"
)

# Empirical Total Score Parameters
Total.Score <- rowSums(QQBI_items)
M_Total <- mean(Total.Score)
SD_Total <- sd(Total.Score)
N_Resp <- length(Total.Score)

Parameter.Norma <- data.frame(
  N = N_Resp,
  Items = ncol(QQBI_items),
  Theoretical_Min = 17,
  Theoretical_Max = 85,
  Observed_Min = min(Total.Score),
  Observed_Max = max(Total.Score),
  Mean = round(M_Total, 3),
  SD = round(SD_Total, 3)
)
print(Parameter.Norma)

# Score Transformation Helper Function
compute_norm_scores <- function(raw_x, mean_ref, sd_ref, obs_scores) {
  z <- (raw_x - mean_ref) / sd_ref
  round_half_up <- function(v) as.integer(floor(v + 0.5))

  pct_emp <- sapply(raw_x, function(x) {
    (sum(obs_scores < x) + 0.5 * sum(obs_scores == x)) / length(obs_scores) * 100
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
    Total_Score    = as.integer(raw_x),
    Z              = round(z, 3),
    T              = round(50 + 10 * z, 2),
    IQ             = round(100 + 15 * z, 1),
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

# Master Raw-to-Standard Score Conversion Lookup Table (Raw Score 17 to 85)
raw_grid <- 17:85
Tabel.Konversi.Norma <- compute_norm_scores(raw_grid, M_Total, SD_Total, Total.Score)
Tabel.Konversi.Norma$Freq_Emp <- as.integer(sapply(raw_grid, function(x) sum(Total.Score == x)))
print(Tabel.Konversi.Norma, row.names = FALSE)

# Respondent-Level Normed Scores (N = 407)
Tabel.Norma.Responden <- cbind(
  ID = seq_len(N_Resp),
  QQBI[, 1:5],
  compute_norm_scores(Total.Score, M_Total, SD_Total, Total.Score)
)
print(head(Tabel.Norma.Responden, 15), row.names = FALSE)

# 5-Category Norm Summary (Azwar, 2012: M +/- 0.5 SD and M +/- 1.5 SD)
cut_m15 <- M_Total - 1.5 * SD_Total
cut_m05 <- M_Total - 0.5 * SD_Total
cut_p05 <- M_Total + 0.5 * SD_Total
cut_p15 <- M_Total + 1.5 * SD_Total

urutan_kat <- c("Sangat Rendah", "Rendah", "Sedang", "Tinggi", "Sangat Tinggi")
freq_kat <- sapply(urutan_kat, function(k) sum(Tabel.Norma.Responden$Kategori == k))

Tabel.Kategori.Norma <- data.frame(
  Kategori = urutan_kat,
  Kriteria_Z = c(
    "Z <= -1.5",
    "-1.5 < Z <= -0.5",
    "-0.5 < Z <= +0.5",
    "+0.5 < Z <= +1.5",
    "Z > +1.5"
  ),
  Rentang_Skor_Teoretis = c(
    sprintf("X <= %.2f", cut_m15),
    sprintf("%.2f < X <= %.2f", cut_m15, cut_m05),
    sprintf("%.2f < X <= %.2f", cut_m05, cut_p05),
    sprintf("%.2f < X <= %.2f", cut_p05, cut_p15),
    sprintf("X > %.2f", cut_p15)
  ),
  Rentang_Skor_Bulat = c(
    sprintf("17 - %d", floor(cut_m15)),
    sprintf("%d - %d", floor(cut_m15) + 1L, floor(cut_m05)),
    sprintf("%d - %d", floor(cut_m05) + 1L, floor(cut_p05)),
    sprintf("%d - %d", floor(cut_p05) + 1L, floor(cut_p15)),
    sprintf("%d - 85", floor(cut_p15) + 1L)
  ),
  n = as.integer(freq_kat),
  Persentase = round(as.numeric(freq_kat) / N_Resp * 100, 2),
  row.names = NULL
)
print(Tabel.Kategori.Norma)

# MPCM Latent EAP Dimension Norm Parameters (Tabel 26)
Q_Matrix <- matrix(c(
  1, 0, 0,
  0, 1, 0,
  0, 0, 1,
  1, 0, 0,
  0, 0, 1,
  0, 1, 0,
  0, 1, 0,
  1, 0, 0,
  0, 1, 0,
  0, 0, 1,
  1, 0, 0,
  0, 1, 0,
  1, 0, 0,
  0, 0, 1,
  0, 1, 0,
  1, 0, 0,
  0, 1, 0
),
nrow = 17, ncol = 3, byrow = TRUE)

mod_mpcm_norm <- tam.mml(
  resp = QQBI_items - 1,
  Q = Q_Matrix,
  irtmodel = "PCM",
  control = list(nodes = seq(-4, 4, length = 11)),
  verbose = FALSE
)

eap_dims <- mod_mpcm_norm$person[, c("EAP.Dim1", "EAP.Dim2", "EAP.Dim3")]
Tabel.Norma.EAP <- data.frame(
  Dimensi = c("D1 (Pembatasan Peran)", "D2 (Pelepasan Keterikatan)", "D3 (Persepsi Ketidaksepadanan)"),
  Mean_EAP = round(colMeans(eap_dims), 3),
  SD_EAP = round(apply(eap_dims, 2, sd), 3),
  Min = round(apply(eap_dims, 2, min), 3),
  Maks = round(apply(eap_dims, 2, max), 3),
  row.names = NULL
)
print(Tabel.Norma.EAP)

# Save CSV Outputs
write.csv(
  Tabel.Konversi.Norma,
  "04_Drafts&Outputs/QQBI-Tabel_Konversi_Norma.csv",
  row.names = FALSE
)
write.csv(
  Tabel.Norma.Responden,
  "04_Drafts&Outputs/QQBI-Norma_Responden_N407.csv",
  row.names = FALSE
)
write.csv(
  Tabel.Kategori.Norma,
  "04_Drafts&Outputs/QQBI-Kategori_Norma_5Level.csv",
  row.names = FALSE
)

# Simple Normal Curve and Multi-Scale Score Continuum Plot
plot_norm_continuum <- function(mean_ref, sd_ref) {
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))

  par(mar = c(1, 1, 1, 1), bg = "white")
  plot(NA, xlim = c(-5.7, 3.7), ylim = c(-0.56, 0.44), axes = FALSE, xlab = "", ylab = "")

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
    "Total Score:"             = sprintf("%.1f", mean_ref + z_pts * sd_ref),
    "Z-Score:"                 = c("-3", "-2", "-1", "0", "+1", "+2", "+3"),
    "T-Score (50,10):"         = as.character(50 + 10 * z_pts),
    "IQ Metric (100,15):"      = as.character(100 + 15 * z_pts),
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

# Diagnostic plots
agg_png("03_Visuals/QQBI-Norma_Kontinum_Skor.png",
        width = 4800,
        height = 3600,
        res = 450)
plot_norm_continuum(M_Total, SD_Total)
dev.off()

# Interactive plotting (VS Code / httpgd)
if (interactive()) {
  plot_norm_continuum(M_Total, SD_Total)
}
