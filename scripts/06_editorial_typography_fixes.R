# Windows Türkçe ayarına rağmen tarih eksenlerini İngilizce basmak için yerel ayarı geçici olarak İngilizce yapalım
Sys.setlocale("LC_TIME", "C")

df <- read.csv("data/processed/panel_vpn_verisi.csv", stringsAsFactors = FALSE)
df$tarih <- as.Date(df$tarih)

tarihler <- sort(unique(df$tarih))
genis <- data.frame(tarih = tarihler)
for (u in c("GB", "DE", "FR", "IE")) {
  alt <- subset(df, ulke == u)
  genis[[u]] <- alt$vpn_ilgi[match(genis$tarih, alt$tarih)]
}

oncesi <- subset(genis, tarih < as.Date("2025-07-01"))
sc_model <- lm(GB ~ DE + FR + IE, data = oncesi)
genis$Synthetic_GB <- predict(sc_model, newdata = genis)

# --- GRAFİK 1: ANA SENTETİK KONTROL GRAFİĞİ ---
png("visuals/01_uk_vpn_editorial_main.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

plot(genis$tarih, genis$GB, type = "n", ylim = c(20, 108), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(20, 100, by = 20), col = "#E6DFD9", lty = 1, lwd = 1)
rect(as.Date("2025-07-01"), 20, max(genis$tarih), 108, col = rgb(0.85, 0.2, 0.2, 0.06), border = NA)

lines(genis$tarih, genis$Synthetic_GB, col = "#4A6FE3", lwd = 2.8, lty = 2)
lines(genis$tarih, genis$GB, col = "#D33F49", lwd = 3.5, lty = 1)
points(genis$tarih, genis$GB, col = "#D33F49", pch = 16, cex = 0.9)

axis.Date(1, at = seq(min(genis$tarih), max(genis$tarih), by = "3 months"), format = "%b %Y", col = "#8C827A", col.axis = "#333333", cex.axis = 0.95)
axis(2, at = seq(20, 100, by = 20), las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Google Search Interest Index (0-100)", side = 2, line = 3, col = "#333333", cex = 0.95)

abline(v = as.Date("2025-07-01"), col = "#B22222", lty = 3, lwd = 2)
text(as.Date("2025-07-01"), 95, labels = "  UK Online Safety Act\n  Age Checks Enforced\n  (July 2025)", adj = 0, col = "#B22222", font = 2, cex = 0.88)

mtext("VPN Searches Surged in the UK After Online Safety Rules Took Effect", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.25, col = "#1A1A1A")
mtext("Monthly search interest in the UK vs. Synthetic Control counterfactual (weighted DE, FR, IE)", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: Google Trends (2024-2026) | Causal DiD: +7.43 pts (p = 0.017) | Note: Feb 2026 spike reflects EU-wide shock.", side = 1, line = 3.6, adj = 0, cex = 0.78, col = "#666666")

legend("bottomleft", legend = c("United Kingdom (Observed)", "Synthetic UK (Counterfactual)"),
       col = c("#D33F49", "#4A6FE3"), lty = c(1, 2), lwd = c(3.5, 2.8), bty = "n", cex = 0.95)
dev.off()

# --- GRAFİK 2: OLAY ÇALIŞMASI (EVENT STUDY) ---
df$mudahale_grubu <- ifelse(df$ulke == "GB", 1, 0)
df$ay_farki <- round(as.numeric(difftime(df$tarih, as.Date("2025-07-01"), units = "days")) / 30.44)
df$ay_faktor <- relevel(factor(df$ay_farki), ref = "-1")

es_model <- lm(vpn_ilgi ~ mudahale_grubu:ay_faktor + factor(ulke) + factor(tarih), data = df)
katsayilar <- summary(es_model)$coefficients
es_satirlar <- katsayilar[grep("mudahale_grubu:ay_faktor", rownames(katsayilar)), ]

aylar <- as.numeric(gsub("mudahale_grubu:ay_faktor", "", rownames(es_satirlar)))
sirali <- order(aylar)
aylar <- aylar[sirali]
tahmin <- es_satirlar[sirali, "Estimate"]
hata <- es_satirlar[sirali, "Std. Error"]

png("visuals/02_uk_vpn_editorial_event_study.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

y_min <- min(tahmin - 2*hata) - 3
y_max <- max(tahmin + 2*hata) + 5

plot(aylar, tahmin, type = "n", ylim = c(y_min, y_max), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(-20, 40, by = 10), col = "#E6DFD9", lty = 1, lwd = 1)
abline(h = 0, col = "#333333", lty = 1, lwd = 1.2)

arrows(aylar, tahmin - 1.96*hata, aylar, tahmin + 1.96*hata, length = 0.04, angle = 90, code = 3, col = "#2A9D8F", lwd = 1.8)
lines(aylar, tahmin, col = "#264653", lwd = 2.5)
points(aylar, tahmin, pch = 19, col = "#264653", cex = 1.1)

abline(v = -0.5, col = "#B22222", lty = 3, lwd = 2)
text(-0.3, y_max - 3, labels = "Enforcement Begins (Month 0)", adj = 0, col = "#B22222", font = 2, cex = 0.9)

axis(1, at = seq(min(aylar), max(aylar), by = 2), col = "#8C827A", col.axis = "#333333", cex.axis = 0.95)
axis(2, las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Months Relative to July 2025 Enforcement (Ref = -1)", side = 1, line = 2.7, col = "#333333", cex = 0.95)
mtext("Estimated Causal Effect (Index Points)", side = 2, line = 3, col = "#333333", cex = 0.95)

mtext("Dynamic Treatment Effect: Immediate Spike Followed by Sustained Elevation", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.2, col = "#1A1A1A")
mtext("Monthly DiD point estimates with 95% confidence intervals; pre-trends hover near zero", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: Author's Two-Way Fixed Effects Event Study model using Google Trends panel data.", side = 1, line = 3.9, adj = 0, cex = 0.78, col = "#666666")
dev.off()

# --- GRAFİK 3: ÜLKE BAZLI KÜÇÜK ÇOKLULAR ---
ulkeler_meta <- list(
  GB = list(ad = "United Kingdom (Treatment)", renk = "#D33F49", kalinlik = 3.2),
  IE = list(ad = "Ireland (Control)", renk = "#4A6FE3", kalinlik = 2.4),
  DE = list(ad = "Germany (Control)", renk = "#4A6FE3", kalinlik = 2.4),
  FR = list(ad = "France (Control)", renk = "#4A6FE3", kalinlik = 2.4)
)

png("visuals/03_country_small_multiples.png", width = 1350, height = 850, res = 150)
par(mfrow = c(2, 2), bg = "#FFF9F5", mar = c(3.5, 3.8, 3.5, 1.5), oma = c(2.5, 1, 4.5, 1), family = "sans")

for (kod in names(ulkeler_meta)) {
  alt <- subset(df, ulke == kod)
  alt <- alt[order(alt$tarih), ]
  bilgi <- ulkeler_meta[[kod]]
  
  plot(alt$tarih, alt$vpn_ilgi, type = "n", ylim = c(15, 105), axes = FALSE, xlab = "", ylab = "")
  abline(h = seq(20, 100, by = 20), col = "#E6DFD9", lwd = 1)
  rect(as.Date("2025-07-01"), 15, max(alt$tarih), 105, col = rgb(0.5, 0.5, 0.5, 0.06), border = NA)
  
  lines(alt$tarih, alt$vpn_ilgi, col = bilgi$renk, lwd = bilgi$kalinlik)
  points(alt$tarih, alt$vpn_ilgi, col = bilgi$renk, pch = 16, cex = 0.75)
  abline(v = as.Date("2025-07-01"), col = "#B22222", lty = 3, lwd = 1.6)
  
  axis.Date(1, at = seq(min(alt$tarih), max(alt$tarih), by = "6 months"), format = "%b %y", col = "#8C827A", cex.axis = 0.85)
  axis(2, at = seq(20, 100, by = 20), las = 1, col = NA, cex.axis = 0.85)
  title(main = bilgi$ad, adj = 0, cex.main = 1.05, col.main = ifelse(kod == "GB", "#D33F49", "#222222"))
}

mtext("Country-by-Country Comparison: Only the UK Experienced a July 2025 Shock", outer = TRUE, side = 3, line = 2.2, adj = 0, font = 2, cex = 1.22, col = "#1A1A1A")
mtext("Monthly Google search interest for 'VPN' across treatment and control countries (dashed red line: July 2025)", outer = TRUE, side = 3, line = 0.7, adj = 0, cex = 0.93, col = "#555555")
mtext("Source: Google Trends (2024-2026) | Note: Simultaneous spike in early 2026 reflects broader European digital policy developments.", outer = TRUE, side = 1, line = 1, adj = 0, cex = 0.78, col = "#666666")
dev.off()

print("Tum grafikler sifir kesilme ve tam Ingilizce tarihlerle guncellendi!")
 