# Analysis: Demographic and Item Descriptive Statistics (QQB-I)
# Data: QQBI.csv (N = 407, k = 17, 3 Dimensions)
# Packages: psych

# Working Directory
getwd()

# Packages
library(psych)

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
  Scale = c("D1 (Pembatasan Peran)", "D2 (Pelepasan Keterikatan)", "D3 (Persepsi Ketidaksepadanan)", "Total Scale"),
  Items = c(6, 7, 4, 17),
  Mean_Total = round(c(mean(d1_score), mean(d2_score), mean(d3_score), mean(total_score)), 3),
  SD_Total = round(c(sd(d1_score), sd(d2_score), sd(d3_score), sd(total_score)), 3),
  Median = c(median(d1_score), median(d2_score), median(d3_score), median(total_score)),
  Min = c(min(d1_score), min(d2_score), min(d3_score), min(total_score)),
  Max = c(max(d1_score), max(d2_score), max(d3_score), max(total_score)),
  Mean_Item = round(c(mean(d1_score) / 6, mean(d2_score) / 7, mean(d3_score) / 4, mean(total_score) / 17), 3),
  SD_Item = round(c(sd(d1_score / 6), sd(d2_score / 7), sd(d3_score / 4), sd(total_score / 17)), 3),
  Skewness = round(c(psych::skew(d1_score), psych::skew(d2_score), psych::skew(d3_score), psych::skew(total_score)), 3),
  Kurtosis = round(c(psych::kurtosi(d1_score), psych::kurtosi(d2_score), psych::kurtosi(d3_score), psych::kurtosi(total_score)), 3)
)
print(summary_scores)

# Multivariate Normality (Mardia Test)
psych::mardia(QQBI_items, plot = FALSE)
