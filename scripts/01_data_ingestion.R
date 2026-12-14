# 4 ülkenin ham CSV dosyalarını okuma ve tek bir panel veri setinde birleştirme

dosyalar <- list(
  GB = "data/raw/uk_vpn.csv",
  IE = "data/raw/ie_vpn.csv",
  DE = "data/raw/de_vpn.csv",
  FR = "data/raw/fr_vpn.csv"
)

# Google Trends CSV dosyalarının yapısına göre veriyi otomatik temizleyen fonksiyon
veri_listesi <- lapply(names(dosyalar), function(ulke) {
  # İlk satırlardaki başlık metinlerini atlamak için 'Time' veya 'Hafta'/'Ay' satırını bulalım
  satirlar <- readLines(dosyalar[[ulke]], warn = FALSE)
  baslangic <- grep("^(Time|Hafta|Ay|Week|Month)", satirlar)[1]
  if (is.na(baslangic)) baslangic <- 3
  
  df <- read.csv(dosyalar[[ulke]], skip = baslangic - 1, stringsAsFactors = FALSE)
  colnames(df) <- c("tarih", "vpn_ilgi")
  df <- df[df$tarih != "" & !is.na(df$tarih), ]
  df$ulke <- ulke
  df$vpn_ilgi <- as.numeric(gsub("<1", "0.5", df$vpn_ilgi))
  return(df)
})

# Tüm ülkeleri alt alta birleştir
panel_veri <- do.call(rbind, veri_listesi)

# Temizlenmiş veriyi data/processed klasörüne kaydet
write.csv(panel_veri, "data/processed/panel_vpn_verisi.csv", row.names = FALSE)

# Kontrol çıktıları
print(head(panel_veri, 10))
print(table(panel_veri$ulke))
