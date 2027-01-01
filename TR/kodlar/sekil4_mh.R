# Tezdeki Şekil 4'ün Çizdirilmesi (Mantel-Haenszel DMF Yöntemi)

library(ggplot2)
library(grid)

# 1. Renk Paleti
renk_lacivert <- "#003F5C"
renk_mercan   <- "#FF6B59"
renk_altin    <- "#FFA600"

# 2. Yuvarlatılmış Köşeli Kutu Üretecek Olan Fonksiyon
yuvarlak_kutu <- function(cx, cy, w = 1.24, h = 0.96, r = 0.13, n = 20) {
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

# 3. Adım Verileri (1 → 2 → 3 → [4 üstte / 5 altta paralel] → 6)
x_konum <- c(1.00, 2.60, 4.20, 5.90, 7.60)
y_ust   <- 1.56
y_orta  <- 0.78
y_alt   <- 0.00
w_kutu  <- 1.24
h_kutu  <- 0.96

adimlar <- data.frame(
  no = 1:6,
  cx = c(x_konum[1], x_konum[2], x_konum[3], x_konum[4], x_konum[4], x_konum[5]),
  cy = c(y_orta,     y_orta,     y_orta,     y_ust,      y_alt,      y_orta),
  metin = c(
    "Karşılaştırılacak odak\nve referans\ngruplarını belirle",
    "Katılımcıları eşleştirmek\niçin kullanılacak ölçütü\n(genellikle toplam test\npuanını) seç",
    "Her puan düzeyi için\niki grubun doğru ve yanlış\nyanıt sayılarını içeren\n2\u00D72 tablolar oluştur",
    "İstatistiksel anlamlılığı\nsınamak için MH ki-kare\nistatistiğini ve p değerini\nhesapla:",
    "Etki büyüklüğü için ortak\nolasılıklar oranını ve\nETS dönüşümünü hesapla:",
    "Anlamlılık testi ve etki\nbüyüklüğüne göre maddeyi\nDMF düzeyi açısından\nsınıflandır:"
  ),
  y_ofset = c(-0.02, -0.02, -0.02, 0.08, 0.11, 0.08),
  stringsAsFactors = FALSE
)

# Tüm kutular ve gölgeler
kutu_list <- lapply(seq_len(nrow(adimlar)), function(i) {
  d <- yuvarlak_kutu(adimlar$cx[i], adimlar$cy[i], w = w_kutu, h = h_kutu)
  d$no <- adimlar$no[i]
  d
})
kutu_df <- do.call(rbind, kutu_list)

golge_list <- lapply(seq_len(nrow(adimlar)), function(i) {
  d <- yuvarlak_kutu(adimlar$cx[i] + 0.035, adimlar$cy[i] - 0.04, w = w_kutu, h = h_kutu)
  d$no <- adimlar$no[i]
  d
})
golge_df <- do.call(rbind, golge_list)

# 4. Bağlantı Okları
x_ayrim  <- (x_konum[3] + x_konum[4]) / 2 # 3 → (4, 5) dallanma çizgisi (5.05)
x_birles <- (x_konum[4] + x_konum[5]) / 2 # (4, 5) → 6 birleşme çizgisi (6.75)

# Düz oklar (1→2, 2→3)
ok_duz <- data.frame(
  x    = c(x_konum[1] + w_kutu / 2 + 0.04, x_konum[2] + w_kutu / 2 + 0.04),
  y    = c(y_orta, y_orta),
  xend = c(x_konum[2] - w_kutu / 2 - 0.04, x_konum[3] - w_kutu / 2 - 0.04),
  yend = c(y_orta, y_orta)
)

# 3 → (4, 5) çıkış gövdesi (ok uçsuz)
ok_3_govde <- data.frame(
  x = c(x_konum[3] + w_kutu / 2 + 0.04, x_ayrim),
  y = c(y_orta, y_orta)
)

# 3 → 4 ve 3 → 5 dallanma kolları (ok uçlu)
ok_3_4 <- data.frame(
  x = c(x_ayrim, x_ayrim, x_konum[4] - w_kutu / 2 - 0.04),
  y = c(y_orta,  y_ust,   y_ust)
)
ok_3_5 <- data.frame(
  x = c(x_ayrim, x_ayrim, x_konum[4] - w_kutu / 2 - 0.04),
  y = c(y_orta,  y_alt,   y_alt)
)

# 4 → birleşme ve 5 → birleşme (ok uçsuz)
ok_4_birles <- data.frame(
  x = c(x_konum[4] + w_kutu / 2 + 0.04, x_birles, x_birles),
  y = c(y_ust, y_ust, y_orta)
)
ok_5_birles <- data.frame(
  x = c(x_konum[4] + w_kutu / 2 + 0.04, x_birles, x_birles),
  y = c(y_alt, y_alt, y_orta)
)

# Birleşme → 6 giriş oku (ok uçlu)
ok_birles_6 <- data.frame(
  x = x_birles,
  y = y_orta,
  xend = x_konum[5] - w_kutu / 2 - 0.04,
  yend = y_orta
)

# 5. Diyagramı Çizdirme
sekil4_mh <- ggplot() +
  # Gölge
  geom_polygon(
    data = golge_df,
    aes(x = x, y = y, group = no),
    fill = renk_lacivert,
    alpha = 0.12
  ) +
  # Düz oklar (1→2, 2→3)
  geom_segment(
    data = ok_duz,
    aes(x = x, y = y, xend = xend, yend = yend),
    colour = renk_altin,
    linewidth = 1.7,
    lineend = "round",
    arrow = arrow(type = "closed", length = unit(0.24, "cm"), angle = 24)
  ) +
  # Dallanma gövdesi (3 → ayrım noktası)
  geom_path(
    data = ok_3_govde,
    aes(x = x, y = y),
    colour = renk_altin,
    linewidth = 1.7,
    lineend = "round"
  ) +
  # Paralel dallar (ayrım → 4 ve ayrım → 5)
  geom_path(
    data = ok_3_4,
    aes(x = x, y = y),
    colour = renk_altin,
    linewidth = 1.7,
    lineend = "round",
    linejoin = "round",
    arrow = arrow(type = "closed", length = unit(0.24, "cm"), angle = 24)
  ) +
  geom_path(
    data = ok_3_5,
    aes(x = x, y = y),
    colour = renk_altin,
    linewidth = 1.7,
    lineend = "round",
    linejoin = "round",
    arrow = arrow(type = "closed", length = unit(0.24, "cm"), angle = 24)
  ) +
  # Birleşme kolları (4 → birleşme ve 5 → birleşme)
  geom_path(
    data = ok_4_birles,
    aes(x = x, y = y),
    colour = renk_altin,
    linewidth = 1.7,
    lineend = "round",
    linejoin = "round"
  ) +
  geom_path(
    data = ok_5_birles,
    aes(x = x, y = y),
    colour = renk_altin,
    linewidth = 1.7,
    lineend = "round",
    linejoin = "round"
  ) +
  # Birleşme → 6 giriş oku
  geom_segment(
    data = ok_birles_6,
    aes(x = x, y = y, xend = xend, yend = yend),
    colour = renk_altin,
    linewidth = 1.7,
    lineend = "round",
    arrow = arrow(type = "closed", length = unit(0.24, "cm"), angle = 24)
  ) +
  # Kutular
  geom_polygon(
    data = kutu_df,
    aes(x = x, y = y, group = no),
    fill = renk_lacivert,
    colour = "white",
    linewidth = 1.0
  ) +
  # Kart içi metinler
  geom_text(
    data = adimlar,
    aes(x = cx, y = cy + y_ofset, label = metin),
    family = "AvantGarde",
    colour = "white",
    fontface = "bold",
    size = 2.7,
    lineheight = 1.15
  ) +
  # 4. kutudaki sembol: χ²_MH
  geom_text(
    data = adimlar[4, ],
    aes(x = cx, y = cy - 0.27),
    label = "bold(chi[MH]^2)",
    parse = TRUE,
    colour = renk_altin,
    size = 3.9
  ) +
  # 5. kutudaki eşitlik: Δ_MH = -2,35 · ln(α̂_MH)
  geom_text(
    data = adimlar[5, ],
    aes(x = cx, y = cy - 0.23),
    label = "paste(bold(Delta[MH]), ' = -2,35 \u00B7 ln(', bold(hat(alpha)[MH]), ')')",
    parse = TRUE,
    colour = renk_altin,
    size = 2.6
  ) +
  # 6. kutudaki semboller: χ²_MH ve Δ_MH : A / B / C
  geom_text(
    data = adimlar[6, ],
    aes(x = cx, y = cy - 0.27),
    label = "paste(bold(chi[MH]^2), ' ve ', bold(Delta[MH]), ' :  A / B / C')",
    parse = TRUE,
    colour = renk_altin,
    size = 2.8
  ) +
  # Üst orta numara rozetleri (1–6)
  geom_point(
    data = adimlar,
    aes(x = cx, y = cy + h_kutu / 2),
    shape = 21,
    fill = renk_mercan,
    colour = "white",
    size = 7.0,
    stroke = 1.3
  ) +
  geom_text(
    data = adimlar,
    aes(x = cx, y = cy + h_kutu / 2, label = no),
    family = "AvantGarde",
    colour = "white",
    fontface = "bold",
    size = 3.0
  ) +
  coord_equal(expand = FALSE, clip = "off") +
  theme_void(base_family = "AvantGarde") +
  theme(
    plot.margin = margin(24, 24, 20, 24),
    plot.background = element_rect(fill = "white", colour = NA)
  )

print(sekil4_mh) #800x600
