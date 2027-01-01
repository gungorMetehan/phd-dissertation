# Tezdeki Şekil 3'ün Çizdirilmesi (Lojistik Regresyon ile DMF)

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

# 3. Adım Verileri (1 → 2 → 3 ↓ 4 ← 5)
x_konum <- c(1.00, 2.60, 4.20)
y_ust   <- 1.55
y_alt   <- 0.00
w_kutu  <- 1.24
h_kutu  <- 0.96

adimlar <- data.frame(
  no = 1:5,
  cx = c(x_konum[1], x_konum[2], x_konum[3], x_konum[3], x_konum[2]),
  cy = c(y_ust, y_ust, y_ust, y_alt, y_alt),
  metin = c(
    "Eşleştirme ölçütünü (\u03B8)\nve grup üyeliğini (g:\nodak grup ve referans\ngrup) belirle",
    "Üç iç içe lojistik\nmodeli kur:",
    "Modelleri \u03C7\u00B2 testiyle\nkarşılaştırıp grup ve\netkileşim etkisini sına",
    "Anlamlı fark varsa\n(p < \u03B1), maddeyi DMF\ntürüne göre işaretle",
    "Etki büyüklüğünü (\u0394R\u00B2)\nhesapla; DMF düzeyini\nA, B veya C olarak sınıfla"
  ),
  y_ofset = c(-0.03, 0.23, -0.03, -0.03, -0.03),
  stringsAsFactors = FALSE
)

# 2. kutudaki üç iç içe model eşitliği
modeller_df <- data.frame(
  x = x_konum[2],
  y = c(y_ust + 0.01, y_ust - 0.14, y_ust - 0.29),
  label = c(
    "bold('M1:' ~ tau[0] + tau[1] * theta)",
    "bold('M2:' ~ tau[0] + tau[1] * theta + tau[2] * italic(g))",
    "bold('M3:' ~ tau[0] + tau[1] * theta + tau[2] * italic(g) + tau[3] * (theta * italic(g)))"
  ),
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

# 4. Bağlantı Okları (1 → 2, 2 → 3, 3 ↓ 4, 4 ← 5)
oklar <- data.frame(
  x    = c(x_konum[1] + w_kutu / 2 + 0.04,
           x_konum[2] + w_kutu / 2 + 0.04,
           x_konum[3],
           x_konum[3] - w_kutu / 2 - 0.04),
  y    = c(y_ust,
           y_ust,
           y_ust - h_kutu / 2 - 0.06,
           y_alt),
  xend = c(x_konum[2] - w_kutu / 2 - 0.04,
           x_konum[3] - w_kutu / 2 - 0.04,
           x_konum[3],
           x_konum[2] + w_kutu / 2 + 0.04),
  yend = c(y_ust,
           y_ust,
           y_alt + h_kutu / 2 + 0.14,
           y_alt)
)

# 5. Diyagramı Çizdirme
sekil3_lr <- ggplot() +
  # Gölge
  geom_polygon(
    data = golge_df,
    aes(x = x, y = y, group = no),
    fill = renk_lacivert,
    alpha = 0.12
  ) +
  # Bağlantı okları
  geom_segment(
    data = oklar,
    aes(x = x, y = y, xend = xend, yend = yend),
    colour = renk_altin,
    linewidth = 2.0,
    lineend = "round",
    arrow = arrow(type = "closed", length = unit(0.28, "cm"), angle = 24)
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
    size = 3.9,
    lineheight = 1.2
  ) +
  # 2. kutudaki matematiksel eşitlikler (M1, M2, M3)
  geom_text(
    data = modeller_df,
    aes(x = x, y = y, label = label),
    parse = TRUE,
    colour = renk_altin,
    size = 3.55
  ) +
  # Üst orta numara rozetleri (1–5)
  geom_point(
    data = adimlar,
    aes(x = cx, y = cy + h_kutu / 2),
    shape = 21,
    fill = renk_mercan,
    colour = "white",
    size = 9.5,
    stroke = 1.5
  ) +
  geom_text(
    data = adimlar,
    aes(x = cx, y = cy + h_kutu / 2, label = no),
    family = "AvantGarde",
    colour = "white",
    fontface = "bold",
    size = 4.0
  ) +
  coord_equal(expand = FALSE, clip = "off") +
  theme_void(base_family = "AvantGarde") +
  theme(
    plot.margin = margin(24, 24, 20, 24),
    plot.background = element_rect(fill = "white", colour = NA)
  )

print(sekil3_lr) # 800x600
