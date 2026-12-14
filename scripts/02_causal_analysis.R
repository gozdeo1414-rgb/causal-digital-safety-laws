# 1. Temizlenmiş panel veriyi oku
df <- read.csv("data/processed/panel_vpn_verisi.csv", stringsAsFactors = FALSE)
df$tarih <- as.Date(df$tarih)

# 2. Nedensel Çıkarım (Difference-in-Differences) Değişkenlerini Oluştur
# Müdahale Grubu: Birleşik Krallık (GB = 1, Diğerleri = 0)
df$mudahale_grubu <- ifelse(df$ulke == "GB", 1, 0)

# Müdahale Dönemi: Temmuz 2025 ve sonrası (2025-07-01 ve sonrası = 1, Öncesi = 0)
df$yasa_sonrasi <- ifelse(df$tarih >= as.Date("2025-07-01"), 1, 0)

# Etkileşim Terimi (DiD Katsayısı): Hem GB hem de Yasa Sonrası olan gözlemler
df$did_etkisi <- df$mudahale_grubu * df$yasa_sonrasi

# 3. İki Yönlü Sabit Etkili (Two-Way Fixed Effects) Farkların Farkı Regresyonu
# Ülke sabit etkileri (factor(ulke)) ve zaman sabit etkileri (factor(tarih)) kontrol ediliyor
did_model <- lm(vpn_ilgi ~ did_etkisi + factor(ulke) + factor(tarih), data = df)

# Sonuç özetini terminalde yazdır (Özellikle 'did_etkisi' satırına bakacağız!)
print(summary(did_model)$coefficients["did_etkisi", ])

# 4. Haber Grafiği Çizimi ve visuals/ Klasörüne Kaydetme (PNG)
png("visuals/uk_vpn_did_grafigi.png", width = 1000, height = 600, res = 130)

# Kontrol ülkelerinin aylık ortalamasını hesapla
kontrol_ort <- aggregate(vpn_ilgi ~ tarih, data = subset(df, ulke != "GB"), FUN = mean)
gb_veri <- subset(df, ulke == "GB")

# Grafik çerçevesini çiz
plot(gb_veri$tarih, gb_veri$vpn_ilgi, type = "l", col = "#d95f02", lwd = 3,
     ylim = c(0, 105), xlab = "Tarih", ylab = "Google Arama İlgisi (0-100)",
     main = "Birleşik Krallık Çevrimiçi Güvenlik Yasası Sonrası VPN Aramaları Sıçradı mı?",
     sub = "Kaynak: Google Trends | Kırmızı çizgi: Temmuz 2025 Yaş Doğrulama Kuralları")

# Kontrol ülkeleri ortalamasını ekle
lines(kontrol_ort$tarih, kontrol_ort$vpn_ilgi, col = "#7570b3", lwd = 2.5, lty = 2)

# Yasa yürürlük tarihine dikey kesik çizgi ekle
abline(v = as.Date("2025-07-01"), col = "red", lty = 3, lwd = 2)

# Lejant (Açıklama kutusu) ekle
legend("topleft", legend = c("Birleşik Krallık (Müdahale)", "Kontrol Grubu Ort. (DE, FR, IE)", "Yasa Yürürlük Tarihi (Tem 2025)"),
       col = c("#d95f02", "#7570b3", "red"), lty = c(1, 2, 3), lwd = c(3, 2.5, 2), bty = "n")

dev.off()
print("Grafik başarıyla visuals/uk_vpn_did_grafigi.png olarak kaydedildi!")
 