eet# Analysis: Multidimensional Partial Credit Model (MPCM)
# Data: Google Sheets (Hasil QQBI, k = 17)

# Working Directory
getwd()

# Packages
library(googlesheets4)
library(TAM)
library(WrightMap)

# Load Data
gs4_deauth()
url_gsheet <- "https://docs.google.com/spreadsheets/d/1owZbvX0AYNeMMVgqO0SRjN7sjvEBI0ZUCrD6eFLTsOA/edit?usp=sharing"
live_data <- as.data.frame(read_sheet(url_gsheet))
df <- as.data.frame(live_data[, 9:25])
colnames(df) <- paste0("Item.", 1:17)

# Save snapshot to 02_Working_Data
write.csv(df, "02_Working_Data/QuietQuitting_Scale.csv", row.names = FALSE)

items <- df - 1
item_names <- colnames(items)
n_total <- nrow(items)
k_items <- ncol(items)

# Item Dimensions
d1_items <- c("Item.1", "Item.4", "Item.8", "Item.11", "Item.13", "Item.16")
d2_items <- c("Item.2", "Item.6", "Item.7", "Item.9", "Item.12", "Item.15", "Item.17")
d3_items <- c("Item.3", "Item.5", "Item.10", "Item.14")

# Specify Q-Matrix for Multidimensional Structure
Q <- matrix(0, nrow = k_items, ncol = 3)
rownames(Q) <- item_names
colnames(Q) <- c("Pembatasan.Peran", "Pelepasan.Keterikatan", "Ketidaksepadanan.Imbalan")
Q[d1_items, "Pembatasan.Peran"] <- 1
Q[d2_items, "Pelepasan.Keterikatan"] <- 1
Q[d3_items, "Ketidaksepadanan.Imbalan"] <- 1
print(Q)

# Estimate Multidimensional Partial Credit Model (MPCM)
mod_mpcm <- tam.mml(
  resp = items,
  Q = Q,
  irtmodel = "PCM",
  control = list(nodes = seq(-3.5, 3.5, len = 11)),
  verbose = FALSE
)
summary(mod_mpcm)

# Multidimensional variance-covariance matrix and correlations
var_cov <- mod_mpcm$variance
rownames(var_cov) <- colnames(Q)
colnames(var_cov) <- colnames(Q)
print(round(var_cov, 3))

lat_cor <- cov2cor(var_cov)
print(round(lat_cor, 3))

# Item difficulty parameters (Delta)
item_diff <- mod_mpcm$item$xsi.item
names(item_diff) <- item_names
item_params <- data.frame(
  Item = item_names,
  Dimension = ifelse(item_names %in% d1_items, "D1 (Pembatasan Peran)",
              ifelse(item_names %in% d2_items, "D2 (Pelepasan Keterikatan)", "D3 (Ketidaksepadanan Imbalan)")),
  Delta = round(item_diff, 3)
)
print(item_params)

# Thurstonian thresholds
thresh_mpcm <- tam.threshold(mod_mpcm)
print(round(thresh_mpcm, 3))

# Person parameters (WLE and EAP per dimension)
wle_mpcm <- tam.wle(mod_mpcm)
thetas_mpcm <- as.data.frame(unclass(wle_mpcm[, c("theta.Dim01", "theta.Dim02", "theta.Dim03")]))
colnames(thetas_mpcm) <- c("Pembatasan.Peran", "Pelepasan.Keterikatan", "Ketidaksepadanan.Imbalan")
print(head(round(thetas_mpcm, 3), 10))

reliability_table <- data.frame(
  Dimension = c("D1 (Pembatasan Peran)", "D2 (Pelepasan Keterikatan)", "D3 (Ketidaksepadanan Imbalan)"),
  WLE_Reliability = c(round(wle_mpcm$WLE.rel.Dim01[1], 3), round(wle_mpcm$WLE.rel.Dim02[1], 3), round(wle_mpcm$WLE.rel.Dim03[1], 3)),
  EAP_Reliability = c(round(mod_mpcm$EAP.rel[1], 3), round(mod_mpcm$EAP.rel[2], 3), round(mod_mpcm$EAP.rel[3], 3))
)
print(reliability_table)

# Item fit
fit_item <- msq.itemfit(mod_mpcm)$itemfit
item_fit_table <- data.frame(
  Item = fit_item$item,
  Infit = round(fit_item$Infit, 3),
  Infit_t = round(fit_item$Infit_t, 2),
  Outfit = round(fit_item$Outfit, 3),
  Outfit_t = round(fit_item$Outfit_t, 2)
)
print(item_fit_table)

# Person fit
person_fit_d1 <- tam.personfit(tam.mml(resp = items[, d1_items], irtmodel = "PCM", verbose = FALSE))
person_fit_d2 <- tam.personfit(tam.mml(resp = items[, d2_items], irtmodel = "PCM", verbose = FALSE))
person_fit_d3 <- tam.personfit(tam.mml(resp = items[, d3_items], irtmodel = "PCM", verbose = FALSE))

person_fit_summary <- data.frame(
  Dimension = c("D1 (Pembatasan Peran)", "D2 (Pelepasan Keterikatan)", "D3 (Ketidaksepadanan Imbalan)"),
  Mean_Infit = round(c(mean(person_fit_d1$infitPerson, na.rm = TRUE), mean(person_fit_d2$infitPerson, na.rm = TRUE), mean(person_fit_d3$infitPerson, na.rm = TRUE)), 3),
  Mean_Outfit = round(c(mean(person_fit_d1$outfitPerson, na.rm = TRUE), mean(person_fit_d2$outfitPerson, na.rm = TRUE), mean(person_fit_d3$outfitPerson, na.rm = TRUE)), 3)
)
print(person_fit_summary)

# Diagnostic plots
# 1. Custom presentation-optimized item side (Bold, High Contrast, No Legend)
itemSidePresentationMPCM <- function(thr, yRange = NULL, axis.items = "Butir Skala QQB-I", 
                                     axis.logits = "Logit Trait (Theta)", show.axis.logits = "R", 
                                     axis.logits.cex = 1.05, oma = c(2.5, 0, 0, 3.5), 
                                     label.items = NULL, label.items.cex = 0.95, ...) {
  thr <- as.matrix(thr)
  nI <- nrow(thr)
  nL <- ncol(thr)
  if (is.null(yRange)) yRange <- range(c(thr, item_diff), na.rm = TRUE)
  if (is.null(label.items)) label.items <- rownames(thr)
  
  par(oma = oma, mgp = c(2.2, 1, 0))
  plot(seq_len(nI), rep(0, nI), type = "n", axes = FALSE, xlab = "", 
       ylab = "", ylim = yRange, xlim = c(0.5, nI + 0.5), font.lab = 2)
  box(bty = "o", col = "gray30", lwd = 1.5)
  abline(h = 0, col = "gray70", lty = 2, lwd = 1.2)
  
  if (show.axis.logits %in% c("R", TRUE)) {
    axis(4, las = 1, cex.axis = axis.logits.cex, font.axis = 2, col = "gray30", lwd = 1.2)
    mtext(axis.logits, side = 4, line = 2.4, cex = axis.logits.cex, font = 2)
  }
  
  # Vertical backbone line per item
  for (i in 1:nI) {
    y_vals <- c(thr[i, !is.na(thr[i, ])], item_diff[i])
    if (length(y_vals) > 0) {
      lines(c(i, i), range(y_vals), col = "gray55", lwd = 2.4, lty = 1)
    }
  }
  
  # Horizontal threshold lines per category (T1: Red, T2: Orange, T3: Green, T4: Blue)
  cat_cols <- c("#C0392B", "#E67E22", "#27AE60", "#2980B9")
  for (i in 1:nI) {
    for (k in 1:nL) {
      val <- thr[i, k]
      if (!is.na(val)) {
        lines(c(i - 0.32, i + 0.32), c(val, val), col = cat_cols[k], lwd = 3.4)
        text(i + 0.35, val, labels = paste0("T", k), col = cat_cols[k], cex = 0.78, font = 2, adj = c(0, 0.5))
      }
    }
  }
  
  # Item Difficulty Points (Delta_i) - Solid Orange Circle with Dark Border
  for (i in 1:nI) {
    diff_val <- item_diff[i]
    points(i, diff_val, pch = 21, bg = "#F39C12", col = "#1C2833", cex = 2.4, lwd = 2.4)
  }
  
  # Bottom Item Labels
  text(seq_len(nI), y = par("usr")[3] - 0.16, labels = label.items, 
       srt = 45, adj = c(1, 1), xpd = TRUE, cex = label.items.cex, font = 2)
  axis(1, at = seq_len(nI), labels = FALSE, line = NA, tcl = -0.35, col = "gray30", lwd = 1.2)
  mtext(axis.items, side = 1, line = 3.6, cex = 1.15, font = 2)
}

# Custom presentation-optimized person side (3 Colored Dimension Panels)
personSidePresentation3Panels <- function(thetas, yRange = NULL, ...) {
  thetas <- as.matrix(thetas)
  nD <- ncol(thetas)
  if (is.null(yRange)) yRange <- range(thetas, na.rm = TRUE)
  
  op <- par("mar", "oma")
  on.exit(par(op))
  
  old.screens <- split.screen()
  split.screen(c(1, nD))
  
  bar_cols <- c("#FADBD8", "#D4E6F1", "#D5F5E3")
  border_cols <- c("#C0392B", "#2980B9", "#27AE60")
  
  dim_names_l1 <- c("Dim 1", "Dim 2", "Dim 3")
  dim_names_l2 <- c("(Peran)", "(Keterikatan)", "(Imbalan)")
  
  for (i in 1:nD) {
    par(mar = c(op$mar[1], 0.2, op$mar[3], 0.1))
    
    vals <- thetas[, i]
    b_min <- min(c(yRange[1], vals)) - 0.1
    b_max <- max(c(yRange[2], vals)) + 0.1
    brks <- seq(b_min, b_max, length.out = 24)
    h <- hist(vals, breaks = brks, plot = FALSE)
    
    plot(c(0, max(h$counts) * 1.15), yRange, type = "n", axes = FALSE, xlab = "", ylab = "", xlim = c(max(h$counts) * 1.15, 0))
    box(bty = "c", col = "gray30", lwd = 1.5)
    abline(h = 0, col = "gray70", lty = 2, lwd = 1.2)
    
    for (j in 1:length(h$mids)) {
      ybot <- h$breaks[j]
      ytop <- h$breaks[j + 1]
      xright <- h$counts[j]
      rect(xright, ybot, 0, ytop, col = bar_cols[i], border = border_cols[i], lwd = 1.4)
    }
    
    mtext(dim_names_l1[i], side = 1, line = 1.3, cex = 0.85, font = 2)
    mtext(dim_names_l2[i], side = 1, line = 2.4, cex = 0.72, font = 1)
    
    if (i == 1) mtext("Frekuensi Partisipan", side = 2, line = 1.6, cex = 1.0, font = 3)
    if (i < nD) screen(screen() + 1)
  }
  
  curr.screens <- split.screen()
  new.screens <- curr.screens[!(curr.screens %in% old.screens)]
  close.screen(new.screens)
}

# Diagnostic plots (16:9 Presentation 4K UHD, 3840 x 2160, res = 300)
png("03_Visuals/QuietQuitting-MPCM_Wright_Map.png",
    width = 3840,
    height = 2160,
    res = 300)
wrightMap(
  thetas_mpcm,
  thresh_mpcm,
  item.side = itemSidePresentationMPCM,
  person.side = personSidePresentation3Panels,
  main.title = "Multidimensional Wright Map: Three Dimensions of Quiet Quitting (MPCM)",
  show.thr.lab = FALSE,
  show.thr.sym = FALSE
)
dev.off()

# Interactive plotting (VS Code / httpgd)
if (interactive()) {
  wrightMap(
    thetas_mpcm,
    thresh_mpcm,
    item.side = itemSidePresentationMPCM,
    person.side = personSidePresentation3Panels,
    main.title = "Multidimensional Wright Map: Three Dimensions of Quiet Quitting (MPCM)",
    show.thr.lab = FALSE,
    show.thr.sym = FALSE
  )
}
