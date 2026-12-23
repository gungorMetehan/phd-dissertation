# Tezdeki Şekil 3'ün Çizdirilmesi
library(ggplot2) # gerekli paketin çalıştırılması

# 1. Kart Verileri (Doğru ve Yanlış Tahminlenen Sınıflar)
row_step <- 0.78
kartlar <- data.frame(
  id = paste0("K", 1:12),
  col = rep(1:3, times = 4),
  row = rep(4:1, each = 3),
  etiket = c(
    "K1: SA (%5)\nSeçkisiz Kayıp",
    "K2: SA (%10)\nSeçkisiz Kayıp",
    "K3: SA (%20)\nSeçkisiz Kayıp",
    "K4: OA (%5)\nSeçkisiz Kayıp",
    "K5: OA (%10)\nSeçkisiz Kayıp",
    "K6: OA (%20)\nSeçkisiz Kayıp",
    "K7: RA (%5)\nSeçkisiz Kayıp",
    "K8: RA (%10)\nSeçkisiz Kayıp",
    "K9: RA (%20)\nSeçkisiz Kayıp",
    "K10: ÇDA (%5)\nTamamen Seçkisiz\nKayıp",
    "K11: ÇDA (%10)\nTamamen Seçkisiz\nKayıp",
    "K12: ÇDA (%20)\nSeçkisiz Olmayan\nKayıp"
  ),
  sinif = c(rep("SK", 9), "TSK", "TSK", "SOK"),
  hatali = c(rep(FALSE, 9), TRUE, TRUE, TRUE),
  stringsAsFactors = FALSE
)

kartlar$cx <- kartlar$col
kartlar$cy <- kartlar$row * row_step
kartlar$sinif <- factor(kartlar$sinif, levels = c("TSK", "SK", "SOK"))
kartlar$yazi_rengi <- ifelse(kartlar$sinif == "SOK", "#17354A", "white")
kartlar$durum <- factor(
  ifelse(kartlar$hatali, "Hatalı Sınıflandırılan", "Doğru Sınıflandırılan"),
  levels = c("Doğru Sınıflandırılan", "Hatalı Sınıflandırılan")
)

# 2. Yuvarlatılmış Köşeli Dikdörtgen Üretecek Olan Fonksiyon
yuvarlak_kutu <- function(cx, cy, w = 0.93, h = 0.70, r = 0.13, n = 20) {
  a1 <- seq(0, pi / 2, length.out = n)
  a2 <- seq(pi / 2, pi, length.out = n)
  a3 <- seq(pi, 3 * pi / 2, length.out = n)
  a4 <- seq(3 * pi / 2, 2 * pi, length.out = n)
  data.frame(
    x = c(
      cx + w / 2 - r + r * cos(a1),
      cx - w / 2 + r + r * cos(a2),
      cx - w / 2 + r + r * cos(a3),
      cx + w / 2 - r + r * cos(a4)
    ),
    y = c(
      cy + h / 2 - r + r * sin(a1),
      cy + h / 2 - r + r * sin(a2),
      cy - h / 2 + r + r * sin(a3),
      cy - h / 2 + r + r * sin(a4)
    )
  )
}

poly_list <- lapply(seq_len(nrow(kartlar)), function(i) {
  d <- yuvarlak_kutu(kartlar$cx[i], kartlar$cy[i])
  d$id <- kartlar$id[i]
  d$sinif <- kartlar$sinif[i]
  d$durum <- kartlar$durum[i]
  d
})
poly_df <- do.call(rbind, poly_list)

hatali_df <- subset(kartlar, hatali == TRUE)
hatali_df$bx <- hatali_df$cx + 0.34
hatali_df$by <- hatali_df$cy + 0.23

# 3. Grafiği Çizdirme
sekil3 <- ggplot() +
  geom_polygon(
    data = poly_df,
    aes(
      x = x, y = y, group = id,
      fill = sinif,
      linetype = durum,
      linewidth = durum
    ),
    colour = "#111111"
  ) +
  geom_text(
    data = kartlar,
    aes(x = cx, y = cy, label = etiket, colour = I(yazi_rengi)),
    family = "AvantGarde",
    fontface = "bold",
    size = 4.25,
    lineheight = 1.15
  ) +
  # Kırmızı daire içinde beyaz X işareti
  geom_point(
    data = hatali_df,
    aes(x = bx, y = by),
    shape = 21,
    fill = "#D62828",
    colour = "white",
    size = 6.2,
    stroke = 1.0
  ) +
  geom_text(
    data = hatali_df,
    aes(x = bx, y = by, label = "X"),
    family = "AvantGarde",
    fontface = "bold",
    colour = "white",
    size = 2.8
  ) +
  scale_fill_manual(
    values = c(
      "TSK" = rgb(23, 53, 74, maxColorValue = 255),   # #17354A
      "SK"  = rgb(149, 78, 155, maxColorValue = 255), # #954E9B
      "SOK" = rgb(255, 166, 0, maxColorValue = 255)   # #FFA600
    )
  ) +
  scale_linetype_manual(
    values = c(
      "Doğru Sınıflandırılan"  = "solid",
      "Hatalı Sınıflandırılan" = "dashed"
    )
  ) +
  scale_linewidth_manual(
    values = c(
      "Doğru Sınıflandırılan"  = 0.7,
      "Hatalı Sınıflandırılan" = 1.2
    )
  ) +
  coord_equal(expand = FALSE, clip = "off") +
  theme_void(base_family = "AvantGarde") +
  theme(
    plot.margin = margin(14, 18, 14, 18),
    legend.position = "none"
  )

print(sekil3)
