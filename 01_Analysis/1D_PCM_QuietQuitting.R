# Analysis: Unidimensional Partial Credit Model (1D-PCM)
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

# Estimate Unidimensional Partial Credit Model (1D-PCM)
mod_uni <- tam.mml(
  resp = items,
  irtmodel = "PCM",
  verbose = FALSE
)
summary(mod_uni)

# Item difficulty parameters (Delta)
item_diff <- mod_uni$item$xsi.item
names(item_diff) <- item_names
item_params <- data.frame(
  Item = item_names,
  Delta = round(item_diff, 3)
)
print(item_params)

# Thurstonian thresholds
thresh_uni <- tam.threshold(mod_uni)
print(round(thresh_uni, 3))

# Person parameters (WLE and EAP)
wle_uni <- tam.wle(mod_uni)
wle_scores <- wle_uni$theta
reliability_table <- data.frame(
  Metric = c("WLE Reliability", "EAP Reliability"),
  Value = c(round(wle_uni$WLE.rel[1], 3), round(mod_uni$EAP.rel, 3))
)
print(reliability_table)

# Item fit
fit_item <- msq.itemfit(mod_uni)$itemfit
item_fit_table <- data.frame(
  Item = fit_item$item,
  Infit = round(fit_item$Infit, 3),
  Infit_t = round(fit_item$Infit_t, 2),
  Outfit = round(fit_item$Outfit, 3),
  Outfit_t = round(fit_item$Outfit_t, 2)
)
print(item_fit_table)

# Person fit
fit_person <- tam.personfit(mod_uni)
print(head(fit_person, 10))

# Diagnostic plots
itemSideCustom1D <- function(thr, yRange = NULL, axis.items = "Butir Skala QQB-I", 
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
  abline(h = seq(floor(yRange[1]), ceiling(yRange[2]), by = 1), 
         col = "grey88", lty = "dotted", lwd = 1.0)
  abline(h = 0, col = "grey65", lty = "dashed", lwd = 1.2)
  
  pal_thr <- c("#C0392B", "#E67E22", "#27AE60", "#2980B9")
  
  for (i in seq_len(nI)) {
    vals <- thr[i, ]
    vals <- vals[!is.na(vals)]
    if (length(vals) > 0) {
      lines(c(i, i), range(c(vals, item_diff[i])), col = "grey55", lwd = 1.8)
      for (k in seq_along(vals)) {
        val <- vals[k]
        col_k <- pal_thr[((k - 1) %% length(pal_thr)) + 1]
        lines(c(i - 0.28, i + 0.28), c(val, val), col = col_k, lwd = 3.0)
        text(i + 0.32, val, labels = paste0("T", k), adj = c(0, 0.5), 
             cex = 0.65, font = 2, col = col_k)
      }
    }
    points(i, item_diff[i], pch = 21, bg = "#F39C12", col = "black", 
           cex = 2.2, lwd = 1.5)
  }
  
  axis(1, at = seq_len(nI), labels = FALSE, tick = TRUE)
  text(seq_len(nI), par("usr")[3] - 0.28 * diff(par("usr")[3:4]), 
       labels = label.items, srt = 45, adj = c(1, 0.5), xpd = NA, 
       cex = label.items.cex, font = 2)
  mtext(axis.items, side = 1, line = 3.6, font = 2, cex = 1.0)
  
  if (show.axis.logits == "R") {
    axis(4, font = 2, las = 1)
    mtext(axis.logits, side = 4, line = 2.4, font = 2, cex = axis.logits.cex)
  }
  box()
}

png("03_Visuals/QuietQuitting-1D_PCM_Wright_Map.png",
    width = 3840,
    height = 2160,
    res = 300)
wrightMap(
  thetas = wle_scores,
  thresholds = thresh_uni,
  item.side = itemSideCustom1D,
  main.title = "Unidimensional Wright Map: Quiet Quitting Scale (1D-PCM)",
  axis.persons = "Responden",
  dim.names = "Quiet Quitting",
  p.cex = 0.85
)
dev.off()