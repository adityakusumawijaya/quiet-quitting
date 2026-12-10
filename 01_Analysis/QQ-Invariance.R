# Analysis: Multigroup CFA Measurement Invariance by Gender (Configural, Metric, Scalar, Strict)
# Data: QQBI.csv (N = 407, k = 17, Group = Jenis.Kelamin: Laki-laki vs Perempuan)

# Working Directory
getwd()

# Packages
library(dplyr)
library(corrplot)
library(lavaan)
library(semTools)

# Load Data
QQBI <- read.csv("02_Working_Data/QQBI.csv")

Jenis.Kelamin <- table(QQBI$Jenis.Kelamin)
Tabel.Jenis.Kelamin <- data.frame(
  JenisKelamin = names(Jenis.Kelamin),
  n = as.integer(Jenis.Kelamin),
  Persentase = round(as.numeric(prop.table(Jenis.Kelamin)) * 100, 2)
)
print(Tabel.Jenis.Kelamin)

# Correlation Matrix of Items
cormat <- QQBI %>%
  select(starts_with("Item.")) %>%
  cor()

# Three-Factor CFA Model (QQB-I)
model <- "
  D1 =~ Item.1 + Item.4 + Item.8 + Item.11 + Item.13 + Item.16
  D2 =~ Item.2 + Item.6 + Item.7 + Item.9 + Item.12 + Item.15 + Item.17
  D3 =~ Item.3 + Item.5 + Item.10 + Item.14
  D1 ~~ D2
  D1 ~~ D3
  D2 ~~ D3
"

# Configural Invariance
cfa.config <- cfa(
  model = model,
  data = QQBI,
  estimator = "MLM",
  group = "Jenis.Kelamin"
)
summary(cfa.config,
        fit.measures = TRUE,
        standardized = TRUE)

# Metric Invariance
cfa.metric <- cfa(
  model = model,
  data = QQBI,
  estimator = "MLM",
  group = "Jenis.Kelamin",
  group.equal = "loadings"
)
summary(compareFit(cfa.config, cfa.metric))

# Scalar Invariance
cfa.scalar <- cfa(
  model = model,
  data = QQBI,
  estimator = "MLM",
  group = "Jenis.Kelamin",
  group.equal = c("loadings", "intercepts")
)
summary(compareFit(cfa.metric, cfa.scalar))

# Score Test Diagnostics for Scalar Constraints (Okan Bulut Workflow)
lavTestScore(cfa.scalar)

# Strict Invariance
cfa.strict <- cfa(
  model = model,
  data = QQBI,
  estimator = "MLM",
  group = "Jenis.Kelamin",
  group.equal = c("loadings", "intercepts", "residuals")
)
summary(compareFit(cfa.scalar, cfa.strict))

# Full Hierarchy Model Comparison (Configural -> Metric -> Scalar -> Strict)
fit.comp <- compareFit(cfa.config, cfa.metric, cfa.scalar, cfa.strict)
summary(fit.comp)

# Extract Clean Invariance Summary Table
extract_mi_row <- function(fit_obj, step_label) {
  fm <- fitMeasures(fit_obj, c(
    "chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr", "aic", "bic"
  ))
  data.frame(
    Model = step_label,
    Chisq_SB = round(unname(fm["chisq.scaled"]), 3),
    df = as.integer(fm["df.scaled"]),
    p_val = round(unname(fm["pvalue.scaled"]), 4),
    CFI_Robust = round(unname(fm["cfi.robust"]), 3),
    TLI_Robust = round(unname(fm["tli.robust"]), 3),
    RMSEA_Robust = round(unname(fm["rmsea.robust"]), 3),
    SRMR = round(unname(fm["srmr"]), 3),
    AIC = round(unname(fm["aic"]), 2),
    BIC = round(unname(fm["bic"]), 2),
    stringsAsFactors = FALSE
  )
}

lrt_tab <- lavTestLRT(cfa.config, cfa.metric, cfa.scalar, cfa.strict)

Tabel.Invariansi.Gender <- rbind(
  extract_mi_row(cfa.config, "1. Configural"),
  extract_mi_row(cfa.metric, "2. Metric (Loadings)"),
  extract_mi_row(cfa.scalar, "3. Scalar (+ Intercepts)"),
  extract_mi_row(cfa.strict, "4. Strict (+ Residuals)")
)
Tabel.Invariansi.Gender$Delta_Chisq_SB <- c(NA, round(lrt_tab$`Chisq diff`[-1], 3))
Tabel.Invariansi.Gender$Delta_df <- c(NA, as.integer(lrt_tab$`Df diff`[-1]))
Tabel.Invariansi.Gender$p_Delta_Chisq <- c(NA, round(lrt_tab$`Pr(>Chisq)`[-1], 3))
Tabel.Invariansi.Gender$Delta_CFI <- c(NA, round(diff(Tabel.Invariansi.Gender$CFI_Robust), 3))
Tabel.Invariansi.Gender$Delta_RMSEA <- c(NA, round(diff(Tabel.Invariansi.Gender$RMSEA_Robust), 3))

print(Tabel.Invariansi.Gender, row.names = FALSE)

write.csv(
  Tabel.Invariansi.Gender,
  "04_Drafts&Outputs/QQBI-Measurement_Invariance_Gender.csv",
  row.names = FALSE
)
