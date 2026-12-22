# EK 1. Araştırma Sürecinin Akış Şeması

library(ggplot2)
library(grid)

# 1. Renk Paleti
renk_lacivert <- rgb(23, 53, 74, maxColorValue = 255)    # #17354A
renk_mor      <- rgb(149, 78, 155, maxColorValue = 255)  # #954E9B
renk_sari     <- rgb(255, 166, 0, maxColorValue = 255)   # #FFA600

# 2. Yuvarlatılmış Köşeli Kutu Üretici Fonksiyon
yuvarlak_kutu <- function(cx, cy, w, h, r = 0.08, n = 16) {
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

# 3. Izgara Koordinatları
x_sutun <- c(1.5, 3.85, 6.2, 8.55, 10.9)
y_satir <- c(5.3, 3.9, 2.5, 1.0, -0.4) # Satır 1-3: Çalışma 1, Satır 4-5: Çalışma 2
w_kutu  <- 2.02
h_kutu  <- 1.08

# 4. Kutucuk Verileri
kutular <- data.frame(
  id = 1:19,
  calisma = c(rep("C1", 12), rep("C2", 7)),
  cx = c(
    # Çalışma 1 - Satır 1 (soldan sağa)
    x_sutun[1], x_sutun[2], x_sutun[3], x_sutun[4], x_sutun[5],
    # Çalışma 1 - Satır 2 (sağdan sola)
    x_sutun[5], x_sutun[4], x_sutun[3], x_sutun[2], x_sutun[1],
    # Çalışma 1 - Satır 3 (soldan sağa)
    x_sutun[1], x_sutun[2],
    # Çalışma 2 - Satır 4 (soldan sağa)
    x_sutun[1], x_sutun[2], x_sutun[3], x_sutun[4], x_sutun[5],
    # Çalışma 2 - Satır 5 (sağdan sola)
    x_sutun[5], x_sutun[4]
  ),
  cy = c(
    rep(y_satir[1], 5),
    rep(y_satir[2], 5),
    rep(y_satir[3], 2),
    rep(y_satir[4], 5),
    rep(y_satir[5], 2)
  ),
  metin = c(
    # Çalışma 1
    "Simülasyon Verilerinin\nÜretilmesi",
    "Üretilen Veri Setlerinin\nMTK'ya Uygunluğunun Kontrol\nEdilmesi",
    "TSK, SK ve SOK Mekanizmalarına\nUygun Eksiklerin Oluşturulması\n(100 Replikasyon)",
    "Elde Edilen Eksik Veri Setlerinin\nİlgili Mekanizmalara\nUygunluğunun Değerlendirilmesi",
    "4 Farklı Yöntem ile Kayıp Veri\nAtamasının Yapılması",
    "Kayıp Veri Atamanın Doğru\nŞekilde Yapılıp Yapılmadığının\nİncelenmesi",
    "Tüm Veri Setlerinde 4 Farklı\nDMF Belirleme Yöntemiyle DMF\nAnalizinin Gerçekleştirilmesi",
    "Elde Edilen Analiz Sonuçlarının\nElektronik Tabloya İşlenmesi ve\nKontrol Edilmesi",
    "Kayıp Veri Mekanizmalarını\nTahminlemek İçin Karar Ağacı\nModeli Kurulması\n(Görsel İnceleme)",
    "Karar Ağacı Modeli'nin\nPerformansının Değerlendirilmesi",
    "DMF İstatistiklerinin Bağımsız,\nKayıp Veri Mekanizmalarının\nBağımlı Değişken Olduğu\nRastgele Orman Modeli'nin\nKurulması",
    "Rastgele Orman Modeli'nin\nPerformansının Değerlendirilmesi",
    # Çalışma 2
    "SK Mekanizmasına Sahip Gerçek\nVeri Setinin Elde Edilmesi",
    "Gerçek Veri Seti Üzerinden\n%5, %10 ve %20 Oranında Kayıp\nVerilere Sahip Eksik Veri Setlerinin\nOluşturulması",
    "4 Farklı Yöntem ile Kayıp Veri\nAtamasının Yapılması",
    "Kayıp Veri Atamanın Doğru\nŞekilde Yapılıp Yapılmadığının\nİncelenmesi",
    "Tüm Veri Setlerinde 4 Farklı\nDMF Belirleme Yöntemiyle DMF\nAnalizinin Gerçekleştirilmesi",
    "Elde Edilen Analiz Sonuçlarının\nElektronik Tabloya İşlenmesi ve\nKontrol Edilmesi",
    "Simülasyonda Kurulan Rastgele\nOrman Modeli'nin Performansının\nGerçek Veri Üzerinde\nDeğerlendirilmesi"
  ),
  dolgu = c(
    rep("white", 11), "#EFE8F1", # Çalışma 1 son kutu hafif mor vurgu
    rep("white", 6), "#FFF6E5"   # Çalışma 2 son kutu hafif sarı vurgu
  ),
  kenar = c(
    rep(renk_mor, 11), renk_lacivert,
    rep(renk_sari, 7)
  ),
  stringsAsFactors = FALSE
)

# Poligon veri çerçevesi
kutu_poly <- do.call(rbind, lapply(seq_len(nrow(kutular)), function(i) {
  d <- yuvarlak_kutu(kutular$cx[i], kutular$cy[i], w = w_kutu, h = h_kutu, r = 0.09)
  d$id <- kutular$id[i]
  d$dolgu <- kutular$dolgu[i]
  d$kenar <- kutular$kenar[i]
  d
}))

# 5. Sol Yan Şeritler (ÇALIŞMA 1 ve ÇALIŞMA 2)
bar_c1 <- yuvarlak_kutu(cx = 0.0, cy = mean(c(y_satir[1], y_satir[3])), w = 0.56, h = 3.88, r = 0.07)
bar_c2 <- yuvarlak_kutu(cx = 0.0, cy = mean(c(y_satir[4], y_satir[5])), w = 0.56, h = 2.48, r = 0.07)

# 6. Bağlantı Okları
ok_sag <- function(i, j, y, renk) {
  data.frame(x = x_sutun[i] + w_kutu / 2 + 0.03, xend = x_sutun[j] - w_kutu / 2 - 0.03,
             y = y, yend = y, renk = renk)
}
ok_sol <- function(i, j, y, renk) {
  data.frame(x = x_sutun[i] - w_kutu / 2 - 0.03, xend = x_sutun[j] + w_kutu / 2 + 0.03,
             y = y, yend = y, renk = renk)
}
ok_asagi <- function(i, y_ust, y_alt, renk) {
  data.frame(x = x_sutun[i], xend = x_sutun[i],
             y = y_ust - h_kutu / 2 - 0.03, yend = y_alt + h_kutu / 2 + 0.03, renk = renk)
}

oklar <- rbind(
  # Çalışma 1 - Satır 1
  ok_sag(1, 2, y_satir[1], renk_mor), ok_sag(2, 3, y_satir[1], renk_mor),
  ok_sag(3, 4, y_satir[1], renk_mor), ok_sag(4, 5, y_satir[1], renk_mor),
  ok_asagi(5, y_satir[1], y_satir[2], renk_mor),
  # Çalışma 1 - Satır 2
  ok_sol(5, 4, y_satir[2], renk_mor), ok_sol(4, 3, y_satir[2], renk_mor),
  ok_sol(3, 2, y_satir[2], renk_mor), ok_sol(2, 1, y_satir[2], renk_mor),
  ok_asagi(1, y_satir[2], y_satir[3], renk_mor),
  # Çalışma 1 - Satır 3
  ok_sag(1, 2, y_satir[3], renk_mor),
  # Çalışma 2 - Satır 4
  ok_sag(1, 2, y_satir[4], renk_sari), ok_sag(2, 3, y_satir[4], renk_sari),
  ok_sag(3, 4, y_satir[4], renk_sari), ok_sag(4, 5, y_satir[4], renk_sari),
  ok_asagi(5, y_satir[4], y_satir[5], renk_sari),
  # Çalışma 2 - Satır 5
  ok_sol(5, 4, y_satir[5], renk_sari)
)

# 7. Grafiği Çizdirme
p_akis <- ggplot() +
  # Ayırıcı yatay çizgi
  geom_segment(
    aes(x = -0.35, xend = 11.98, y = 1.75, yend = 1.75),
    colour = "grey82", linewidth = 0.8
  ) +
  # Yan başlık sütunları
  geom_polygon(data = bar_c1, aes(x = x, y = y), fill = renk_lacivert, colour = NA) +
  geom_polygon(data = bar_c2, aes(x = x, y = y), fill = renk_sari, colour = NA) +
  annotate(
    "text", x = 0.0, y = mean(c(y_satir[1], y_satir[3])),
    label = "ÇALIŞMA 1", angle = 90,
    family = "AvantGarde", fontface = "bold", colour = "white", size = 5.4
  ) +
  annotate(
    "text", x = 0.0, y = mean(c(y_satir[4], y_satir[5])),
    label = "ÇALIŞMA 2", angle = 90,
    family = "AvantGarde", fontface = "bold", colour = "white", size = 5.4
  ) +
  # Bağlantı okları
  geom_segment(
    data = oklar,
    aes(x = x, y = y, xend = xend, yend = yend, colour = I(renk)),
    linewidth = 0.9,
    arrow = arrow(type = "closed", length = unit(0.18, "cm"), angle = 22)
  ) +
  # Akış kutuları
  geom_polygon(
    data = kutu_poly,
    aes(x = x, y = y, group = id, fill = I(dolgu), colour = I(kenar)),
    linewidth = 0.9
  ) +
  # Kutu içi metinler
  geom_text(
    data = kutular,
    aes(x = cx, y = cy, label = metin),
    family = "AvantGarde",
    colour = "#1E293B",
    size = 3.8,       # 2.65 -> 3.8
    lineheight = 1.15 # 1.2 -> 1.15 (uzun kutuların taşmaması için)
  ) +
  coord_equal(expand = FALSE, clip = "off") +
  theme_void(base_family = "AvantGarde") +
  theme(
    plot.margin = margin(16, 16, 16, 16),
    plot.background = element_rect(fill = "white", colour = NA)
  )

print(p_akis)