library(ggplot2)

# Renk paleti
renk_koyu   <- "#003f5c"  # Tüm düğümler, ortak oklar ve düğüm etiketleri
renk_pembe  <- "#dd4d88"  # SK'ye geçiş: X -> R_Y oku
renk_mercan <- "#ff6b59"  # SOK'ye geçiş: Y -> R_Y kıvrımlı oku
renk_gri    <- "#e5e5e5"  # Panel başlık şeridi ve çerçeve

# Panel sırası (Türkçe kısaltmalarla)
paneller <- c("(a) TSK", "(b) SK", "(c) SOK")

# Düğüm koordinatları
nodes <- expand.grid(
  var   = c("X", "Y", "Ystar", "RY"),
  panel = paneller,
  stringsAsFactors = FALSE
)
nodes$panel <- factor(nodes$panel, levels = paneller)

nodes$x <- ifelse(nodes$var == "X", 0, 1)
nodes$y <- ifelse(nodes$var %in% c("X", "Y"), 1,
                  ifelse(nodes$var == "Ystar", 0, -1))

# Etiketler (R plotmath formatında)
nodes$label <- ifelse(nodes$var == "X", "X",
                      ifelse(nodes$var == "Y", "Y",
                             ifelse(nodes$var == "Ystar", "Y^'*'", "R[Y]")))

# Etiket konumları
nodes$lx <- ifelse(nodes$var == "Ystar", 1.22, nodes$x)
nodes$ly <- ifelse(nodes$var %in% c("X", "Y"), 1.22,
                   ifelse(nodes$var == "RY", -1.24, 0))

# Ortak düz oklar (üç panelde de aynı, #003f5c)
base_edges <- data.frame(
  x    = c(0.09, 1.00, 1.00),
  y    = c(1.00, 0.90, -0.90),
  xend = c(0.90, 1.00, 1.00),
  yend = c(1.00, 0.12, -0.12),
  col  = c(renk_koyu, renk_koyu, renk_koyu),
  stringsAsFactors = FALSE
)

edges <- do.call(rbind, lapply(paneller, function(p) {
  d <- base_edges
  d$panel <- p
  d
}))

# SK ve SOK için eklenen çapraz X -> R_Y oku (#dd4d88)
sk_edge <- data.frame(
  x     = c(0.04, 0.04),
  y     = c(0.92, 0.92),
  xend  = c(0.955, 0.955),
  yend  = c(-0.91, -0.91),
  col   = c(renk_pembe, renk_pembe),
  panel = c("(b) SK", "(c) SOK"),
  stringsAsFactors = FALSE
)

edges <- rbind(edges, sk_edge)
edges$panel <- factor(edges$panel, levels = paneller)

# SOK için eklenen sağdan kıvrımlı Y -> R_Y oku (#ff6b59)
sok_curve <- data.frame(
  x     = 1.07,
  y     = 0.94,
  xend  = 1.07,
  yend  = -0.94,
  panel = factor("(c) SOK", levels = paneller)
)

# Grafik
p <- ggplot() +
  # Düz oklar
  geom_segment(
    data = edges,
    aes(x = x, y = y, xend = xend, yend = yend, colour = col),
    linewidth = 0.85,
    arrow = arrow(length = unit(2.6, "mm"), type = "closed", angle = 24),
    show.legend = FALSE
  ) +
  # SOK kıvrımlı ok (negatif curvature sağa doğru kavis verir)
  geom_curve(
    data = sok_curve,
    aes(x = x, y = y, xend = xend, yend = yend),
    colour = renk_mercan,
    curvature = -0.48,
    ncp = 25,
    linewidth = 0.85,
    arrow = arrow(length = unit(2.6, "mm"), type = "closed", angle = 24)
  ) +
  # X ve R_Y düğümleri (dolu daire)
  geom_point(
    data = subset(nodes, var %in% c("X", "RY")),
    aes(x = x, y = y),
    shape = 16, size = 4.5, colour = renk_koyu
  ) +
  # Y düğümü (içi beyaz, dışı çerçeveli daire)
  geom_point(
    data = subset(nodes, var == "Y"),
    aes(x = x, y = y),
    shape = 21, size = 4.5, stroke = 1.15,
    fill = "white", colour = renk_koyu
  ) +
  # Y* düğümü (çift / iç içe daire)
  geom_point(
    data = subset(nodes, var == "Ystar"),
    aes(x = x, y = y),
    shape = 21, size = 5.4, stroke = 1.15,
    fill = "white", colour = renk_koyu
  ) +
  geom_point(
    data = subset(nodes, var == "Ystar"),
    aes(x = x, y = y),
    shape = 16, size = 2.1, colour = renk_koyu
  ) +
  # Düğüm etiketleri
  geom_text(
    data = nodes,
    aes(x = lx, y = ly, label = label),
    parse = TRUE,
    family = "AvantGarde",
    size = 4.3,
    colour = renk_koyu
  ) +
  scale_colour_identity() +
  facet_wrap(~ panel, nrow = 1) +
  coord_fixed(ratio = 1, xlim = c(-0.32, 1.78), ylim = c(-1.45, 1.45)) +
  theme_void(base_family = "AvantGarde") +
  theme(
    strip.text = element_text(
      family = "AvantGarde",
      size = 12,
      face = "bold",
      colour = "black",
      margin = margin(t = 6, b = 6)
    ),
    strip.background = element_rect(fill = renk_gri, colour = renk_gri),
    panel.border = element_rect(fill = NA, colour = renk_gri, linewidth = 0.6),
    panel.spacing = unit(0.9, "lines"),
    plot.margin = margin(10, 12, 10, 12)
  )

print(p)