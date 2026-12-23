# Tezdeki Şekil 1'in Çizdirilmesi

library(ggplot2)
library(grid)

# 1. Renk Paleti
renk_lacivert <- rgb(23, 53, 74, maxColorValue = 255)   # #17354A
renk_mercan   <- rgb(255, 107, 89, maxColorValue = 255) # #FF6B59
renk_altin    <- rgb(255, 166, 0, maxColorValue = 255)  # #FFA600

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

# 3. Adım Verileri (1 → 2 → 3 → ↓ → 4 ← 5 ← 6)
x_konum <- c(1.00, 2.60, 4.20)
y_ust   <- 1.55
y_alt   <- 0.00
w_kutu  <- 1.24
h_kutu  <- 0.96

adimlar <- data.frame(
  no = 1:6,
  cx = c(x_konum[1], x_konum[2], x_konum[3], x_konum[3], x_konum[2], x_konum[1]),
  cy = c(y_ust, y_ust, y_ust, y_alt, y_alt, y_alt),
  metin = c(
    "İlgilenilen madde için\nodak ve referans\ngrubundaki madde\ngüçlüklerini hesapla",
    "Madde güçlük indekslerini\nters kümülatif normal\ndağılım dönüşümüyle\n(probit) z-puanlarına\ndönüştür",
    "Elde edilen z-puanlarını\nstandartlaştırılmış değerlere\ndönüştür:",
    "İki grup için elde edilen\n\u0394 değerleri için bir\nsaçılım grafiği oluştur",
    "\u0394 değerlerini temsil\neden bir doğru (ana\neksen) çiz",
    "\u0394 değerlerinin ana eksene\ndik uzaklıklarını hesapla ve\nbu uzaklık belirli bir sınırı\naşıyorsa maddeyi DMF'li\nolarak işaretle"
  ),
  y_ofset = c(-0.03, -0.03, 0.09, -0.03, -0.03, -0.03),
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
oklar <- data.frame(
  x    = c(x_konum[1] + w_kutu / 2 + 0.04,
           x_konum[2] + w_kutu / 2 + 0.04,
           x_konum[3],
           x_konum[3] - w_kutu / 2 - 0.04,
           x_konum[2] - w_kutu / 2 - 0.04),
  y    = c(y_ust,
           y_ust,
           y_ust - h_kutu / 2 - 0.06,
           y_alt,
           y_alt),
  xend = c(x_konum[2] - w_kutu / 2 - 0.04,
           x_konum[3] - w_kutu / 2 - 0.04,
           x_konum[3],
           x_konum[2] + w_kutu / 2 + 0.04,
           x_konum[1] + w_kutu / 2 + 0.04),
  yend = c(y_ust,
           y_ust,
           y_alt + h_kutu / 2 + 0.14,
           y_alt,
           y_alt)
)

# 5. Diyagramı Çizdirme
p_sekil1 <- ggplot() +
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
  # 3. kutudaki matematiksel eşitlik: Δ = 4z + 13
  geom_text(
    data = adimlar[3, ],
    aes(x = cx, y = cy - 0.24),
    label = "bold(Delta == 4 * italic(z) + 13)",
    parse = TRUE,
    colour = renk_altin,
    size = 5.0
  ) +
  # Üst orta numara rozetleri (1–6)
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

print(p_sekil1)
