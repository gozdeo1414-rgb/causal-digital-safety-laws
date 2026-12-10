# 3. EDİTÖRYEL GRAFİK 3: 4 Ülke Küçük Çoklular (Small Multiples) Karşılaştırması
df <- read.csv("data/processed/panel_vpn_verisi.csv", stringsAsFactors = FALSE)
df$tarih <- as.Date(df$tarih)

ulkeler_meta <- list(
  GB = list(ad = "United Kingdom (Treatment)", renk = "#D33F49", kalinlik = 3.2),
  IE = list(ad = "Ireland (Control)", renk = "#4A6FE3", kalinlik = 2.4),
  DE = list(ad = "Germany (Control)", renk = "#4A6FE3", kalinlik = 2.4),
  FR = list(ad = "France (Control)", renk = "#4A6FE3", kalinlik = 2.4)
)

png("visuals/03_country_small_multiples.png", width = 1200, height = 800, res = 150)
par(mfrow = c(2, 2), bg = "#FFF9F5", mar = c(3.5, 3.8, 3.5, 1.5), oma = c(2.5, 1, 4.5, 1), family = "sans")

for (kod in names(ulkeler_meta)) {
  alt <- subset(df, ulke == kod)
  alt <- alt[order(alt$tarih), ]
  bilgi <- ulkeler_meta[[kod]]
  
  plot(alt$tarih, alt$vpn_ilgi, type = "n", ylim = c(15, 105), axes = FALSE, xlab = "", ylab = "")
  abline(h = seq(20, 100, by = 20), col = "#E6DFD9", lwd = 1)
  
  # Müdahale sonrası dönemi gölgelendir
  rect(as.Date("2025-07-01"), 15, max(alt$tarih), 105, col = rgb(0.5, 0.5, 0.5, 0.06), border = NA)
  
  lines(alt$tarih, alt$vpn_ilgi, col = bilgi$renk, lwd = bilgi$kalinlik)
  points(alt$tarih, alt$vpn_ilgi, col = bilgi$renk, pch = 16, cex = 0.75)
  abline(v = as.Date("2025-07-01"), col = "#B22222", lty = 3, lwd = 1.6)
  
  axis.Date(1, at = seq(min(alt$tarih), max(alt$tarih), by = "6 months"), format = "%b %y", col = "#8C827A", cex.axis = 0.85)
  axis(2, at = seq(20, 100, by = 20), las = 1, col = NA, cex.axis = 0.85)
  title(main = bilgi$ad, adj = 0, cex.main = 1.05, col.main = ifelse(kod == "GB", "#D33F49", "#222222"))
}

# Ana Üst Başlık ve Alt Kaynak
mtext("Country-by-Country Comparison: Only the UK Experienced a July 2025 Shock", outer = TRUE, side = 3, line = 2.2, adj = 0, font = 2, cex = 1.35, col = "#1A1A1A")
mtext("Monthly Google search interest for 'VPN' across treatment and control countries (dashed red line: July 2025)", outer = TRUE, side = 3, line = 0.7, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: Google Trends (2024–2026) | Note: Simultaneous spike in early 2026 reflects broader European digital policy developments.", outer = TRUE, side = 1, line = 1, adj = 0, cex = 0.8, col = "#666666")

dev.off()
print("3. grafik (Small Multiples) basariyla olusturuldu!")
 