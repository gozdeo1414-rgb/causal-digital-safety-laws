# 1. Veriyi oku
df <- read.csv("data/processed/panel_vpn_verisi.csv", stringsAsFactors = FALSE)
df$tarih <- as.Date(df$tarih)
df$mudahale_grubu <- ifelse(df$ulke == "GB", 1, 0)

# 2. PLASEBO TESTİ (Sahte Müdahale Tarihi: 2025-01-01, sadece yasa öncesi dönem verisiyle)
df_plasebo <- subset(df, tarih < as.Date("2025-07-01"))
df_plasebo$sahte_sonrasi <- ifelse(df_plasebo$tarih >= as.Date("2025-01-01"), 1, 0)
df_plasebo$plasebo_did <- df_plasebo$mudahale_grubu * df_plasebo$sahte_sonrasi

plasebo_model <- lm(vpn_ilgi ~ plasebo_did + factor(ulke) + factor(tarih), data = df_plasebo)
print("--- PLASEBO TESTİ SONUCU (p > 0.05 olması modelin güvenilir olduğunu gösterir) ---")
print(summary(plasebo_model)$coefficients["plasebo_did", ])

# 3. OLAY ÇALIŞMASI (EVENT STUDY) GRAFİĞİ: Aylık Farkların Değişimi
# Referans ayı olarak yasadan bir önceki ay olan Haziran 2025'i (2025-06-01) alıyoruz
df$ay_farki <- round(as.numeric(difftime(df$tarih, as.Date("2025-07-01"), units = "days")) / 30.44)
df$ay_faktor <- relevel(factor(df$ay_farki), ref = "-1")

es_model <- lm(vpn_ilgi ~ mudahale_grubu:ay_faktor + factor(ulke) + factor(tarih), data = df)
katsayilar <- summary(es_model)$coefficients
es_satirlar <- katsayilar[grep("mudahale_grubu:ay_faktor", rownames(katsayilar)), ]

# Ayları ve tahminleri düzenle
aylar <- as.numeric(gsub("mudahale_grubu:ay_faktor", "", rownames(es_satirlar)))
sirali <- order(aylar)
aylar <- aylar[sirali]
tahmin <- es_satirlar[sirali, "Estimate"]
hata <- es_satirlar[sirali, "Std. Error"]

# Event Study Grafiğini Çiz ve Kaydet
png("visuals/uk_vpn_event_study.png", width = 1000, height = 600, res = 130)
plot(aylar, tahmin, type = "b", pch = 19, col = "#1b9e77", lwd = 2.5,
     ylim = c(min(tahmin - 2*hata) - 5, max(tahmin + 2*hata) + 5),
     xlab = "Yasaya Göre Ay (0 = Temmuz 2025, Referans = -1 / Haziran 2025)",
     ylab = "Tahmini Nedensel Etki (Puan Farkı)",
     main = "Olay Çalışması (Event Study): Yasa Öncesi ve Sonrası Aylık Etki",
     sub = "Dik çizgiler %95 güven aralığını gösterir. 0 öncesi çizgilerin 0'a yakın olması paralel eğilimi doğrular.")

# %95 Güven Aralıkları
arrows(aylar, tahmin - 1.96*hata, aylar, tahmin + 1.96*hata, length = 0.05, angle = 90, code = 3, col = "#1b9e77")
abline(h = 0, col = "black", lty = 2)
abline(v = -0.5, col = "red", lty = 3, lwd = 2)
dev.off()

print("Event Study grafiği visuals/uk_vpn_event_study.png olarak kaydedildi!")
 