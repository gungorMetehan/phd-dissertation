# Maddenin DMF'li İşaretlenme Oranlarının Görselleştirilmesi
## Tezde Grafik 1 - 7 olarak isimlendirilmiştir.

# Gerekli paketlerin çalıştırılması
library(dplyr)
library(ggplot2)

# Veri hazırlama
## results_data 180 satırdan oluşan, tüm simülasyon koşullarından elde edilen sonuçlarını içeren, Makine Öğrenmesi modelinin geliştirilmesinde kullanılan veri setidir.
orneklem_buyuklukleri <- c(250, 500, 1000, 2000, 2500)

veri <- results_data %>%
  mutate(
    sample_size = as.numeric(as.character(sample_size)),
    mechanism = factor(
      mechanism,
      levels = c("MCAR", "MAR", "MNAR"),
      labels = c("TSK", "SK", "SOK")
    ),
    
    missing_rate = factor(
      missing_rate,
      levels = c(5, 10, 20),
      labels = c("%5", "%10", "%20")
    ),
    
    Yontem = factor(
      imputation_method,
      levels = c("multiple_imp", "median_imp", "reg_imp", "zero_imp"),
      labels = c("ÇDA", "OA", "RA", "SA")
    )
  )

str(veri)

# Yedi grafik için ortak şablon hazırlanması
isaretlenme_grafigi <- function(oran, y_basligi) {
  
  ggplot(
    veri,
    aes(
      x = sample_size,
      y = {{ oran }},
      colour = Yontem,
      linetype = Yontem,
      shape = Yontem,
      group = Yontem
    )
  ) +
    
    # Çizgiler ve noktalar
    geom_line(
      linewidth = 1.25,
      alpha = 1
    ) +
    
    geom_point(
      size = 2.5,
      alpha = 1
    ) +
    
    # Panel düzeni
    facet_grid(missing_rate ~ mechanism) +
    
    # X ekseni
    scale_x_continuous(
      breaks = orneklem_buyuklukleri
    ) +
    
    # Y ekseni
    scale_y_continuous(
      limits = c(0, 100),
      breaks = seq(0, 100, 20),
      expand = expansion(mult = 0.03)
    ) +
    
    # Renk paleti
    scale_colour_manual(
      name = "Atama Yöntemi",
      values = c(
        "ÇDA" = "#003F5C",
        "OA"  = "#954E9B",
        "RA"  = "#FF6B59",
        "SA"  = "#FFA600"
      )
    ) +
    
    # Çizgi tipleri
    scale_linetype_manual(
      name = "Atama Yöntemi",
      values = c(
        "ÇDA" = "solid",
        "OA"  = "dotdash",
        "RA"  = "twodash",
        "SA"  = "longdash"
      )
    ) +
    
    # Nokta şekilleri
    scale_shape_manual(
      name = "Atama Yöntemi",
      values = c(
        "ÇDA" = 15,
        "OA"  = 16,
        "RA"  = 15,
        "SA"  = 16
      )
    ) +
    
    # Eksen başlıkları
    labs(
      x = "Örneklem Büyüklüğü",
      y = y_basligi
    ) +
    
    # Genel tema
    theme_bw(
      base_size = 13,
      base_family = "AvantGarde"
    ) +
    
    theme(
      
      # Izgara çizgileri
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      
      panel.grid.major.y = element_line(
        colour = "#E5E5E5",
        linewidth = 0.3
      ),
      
      # Panel çerçeveleri
      panel.border = element_rect(
        colour = "black",
        linewidth = 0.6
      ),
      
      # Eksen başlıkları
      axis.title.x = element_text(
        face = "bold",
        margin = margin(t = 10)
      ),
      
      axis.title.y = element_text(
        face = "bold",
        margin = margin(r = 10)
      ),
      
      # Eksen değerleri
      axis.text.x = element_text(
        size = 8,
        colour = "black"
      ),
      
      axis.text.y = element_text(
        size = 9,
        colour = "black"
      ),
      
      # Panel başlıklarının arka planı
      strip.background = element_rect(
        fill = "#E5E5E5",
        colour = "black"
      ),
      
      # Panel başlıklarının yazı biçimi
      strip.text = element_text(
        face = "bold",
        size = 11,
        colour = "black"
      ),
      
      # Paneller arasındaki boşluk
      panel.spacing = grid::unit(0.8, "lines"),
      
      # Lejant düzeni
      legend.position = "bottom",
      legend.direction = "horizontal",
      
      legend.title = element_text(
        face = "bold",
        size = 11
      ),
      
      legend.text = element_text(
        size = 10,
        colour = "black"
      ),
      
      legend.key.width = grid::unit(1.5, "cm"),
      legend.key.height = grid::unit(0.5, "cm"),
      legend.margin = margin(t = 3)
    )
}


# Y ekseni başlıklarının hazırlanması
baslik_dmf <- "Maddenin DMF’li İşaretlenme Oranı (%)"
baslik_c <- "Maddenin C Düzeyinde DMF’li İşaretlenme Oranı (%)"
baslik_bc <- "Maddenin B veya C Düzeyinde DMF’li İşaretlenme Oranı (%)"


# 1. Angoff'un DMG Yöntemi — TID (Grafik 1)
grafik_angoff <- isaretlenme_grafigi(TID, baslik_dmf)

print(grafik_angoff)

# 2. Lojistik Regresyon Yöntemi — B veya C Düzeyinde DMF (Grafik 2)
grafik_lr_bc <- isaretlenme_grafigi(LR_BC, baslik_bc)

print(grafik_lr_bc)

# 3. Lojistik Regresyon Yöntemi — C Düzeyi DMF (Grafik 3)
grafik_lr_c <- isaretlenme_grafigi(LR_C, baslik_c)

print(grafik_lr_c)

# 4. Mantel-Haenszel Yöntemi — B veya C Düzeyinde DMF (Grafik 4)
grafik_mh_bc <- isaretlenme_grafigi(MH_BC, baslik_bc)

print(grafik_mh_bc)

# 5. Mantel-Haenszel Yöntemi — C Düzeyi DMF (Grafik 5)
grafik_mh_c <- isaretlenme_grafigi(MH_C, baslik_c)

print(grafik_mh_c)

# 6. Lord’un Ki-Karesi Yöntemi — B veya C Düzeyinde DMF (Grafik 6)
grafik_lord_bc <- isaretlenme_grafigi(Lord_BC, baslik_bc)

print(grafik_lord_bc)

# 7. Lord’un Ki-Karesi Yöntemi — C Düzeyi DMF (Grafik 7)
grafik_lord_c <- isaretlenme_grafigi(Lord_C, baslik_c)

print(grafik_lord_c)


# DMF İstatistiklerinin Görselleştirilmesi
## Tezde Grafik 8 - 13 olarak isimlendirilmiştir.

# Gerekli paketlerin çalıştırılması
library(dplyr)
library(ggplot2)

# Veri hazırlama
## results_data 180 satırdan oluşan, tüm simülasyon koşullarından elde edilen sonuçlarını içeren, Makine Öğrenmesi modelinin geliştirilmesinde kullanılan veri setidir.
orneklem_buyuklukleri <- c(250, 500, 1000, 2000, 2500)

veri <- results_data %>%
  mutate(
    sample_size = as.numeric(as.character(sample_size)),
    mechanism = factor(
      mechanism,
      levels = c("MCAR", "MAR", "MNAR"),
      labels = c("TSK", "SK", "SOK")
    ),
    
    missing_rate = factor(
      missing_rate,
      levels = c(5, 10, 20),
      labels = c("%5", "%10", "%20")
    ),
    
    Yontem = factor(
      imputation_method,
      levels = c("multiple_imp", "median_imp", "reg_imp", "zero_imp"),
      labels = c("ÇDA", "OA", "RA", "SA")
    )
  )


# Altı grafik için ortak şablon hazırlanması
istatistik_grafigi <- function(istatistik, y_basligi) {
  
  ggplot(
    veri,
    aes(
      x = sample_size,
      y = {{ istatistik }},
      colour = Yontem,
      linetype = Yontem,
      shape = Yontem,
      group = Yontem
    )
  ) +
    
    # Çizgiler ve noktalar
    geom_line(
      linewidth = 1.25,
      alpha = 1
    ) +
    
    geom_point(
      size = 2.5,
      alpha = 1
    ) +
    
    # Panel düzeni
    facet_grid(missing_rate ~ mechanism) +
    
    # X ekseni
    scale_x_continuous(
      breaks = orneklem_buyuklukleri
    ) +
    
    # Y ekseni
    scale_y_continuous(
      expand = expansion(mult = 0.03)
    ) +
    
    # Renk paleti
    scale_colour_manual(
      name = "Atama Yöntemi",
      values = c(
        "ÇDA" = "#003F5C",
        "OA"  = "#954E9B",
        "RA"  = "#FF6B59",
        "SA"  = "#FFA600"
      )
    ) +
    
    # Çizgi tipleri
    scale_linetype_manual(
      name = "Atama Yöntemi",
      values = c(
        "ÇDA" = "solid",
        "OA"  = "dotdash",
        "RA"  = "twodash",
        "SA"  = "longdash"
      )
    ) +
    
    # Nokta şekilleri
    scale_shape_manual(
      name = "Atama Yöntemi",
      values = c(
        "ÇDA" = 15,
        "OA"  = 16,
        "RA"  = 15,
        "SA"  = 16
      )
    ) +
    
    # Eksen başlıkları
    labs(
      x = "Örneklem Büyüklüğü",
      y = y_basligi
    ) +
    
    # Genel tema
    theme_bw(
      base_size = 13,
      base_family = "AvantGarde"
    ) +
    
    theme(
      
      # Izgara çizgileri
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      
      panel.grid.major.y = element_line(
        colour = "#E5E5E5",
        linewidth = 0.3
      ),
      
      # Panel çerçeveleri
      panel.border = element_rect(
        colour = "black",
        linewidth = 0.6
      ),
      
      # Eksen başlıkları
      axis.title.x = element_text(
        face = "bold",
        margin = margin(t = 10)
      ),
      
      axis.title.y = element_text(
        face = "bold",
        margin = margin(r = 10)
      ),
      
      # Eksen değerleri
      axis.text.x = element_text(
        size = 8,
        colour = "black"
      ),
      
      axis.text.y = element_text(
        size = 9,
        colour = "black"
      ),
      
      # Panel başlıklarının arka planı
      strip.background = element_rect(
        fill = "#E5E5E5",
        colour = "black"
      ),
      
      # Panel başlıklarının yazı biçimi
      strip.text = element_text(
        face = "bold",
        size = 11,
        colour = "black"
      ),
      
      # Paneller arasındaki boşluk
      panel.spacing = grid::unit(0.8, "lines"),
      
      # Lejant düzeni
      legend.position = "bottom",
      legend.direction = "horizontal",
      
      legend.title = element_text(
        face = "bold",
        size = 11
      ),
      
      legend.text = element_text(
        size = 10,
        colour = "black"
      ),
      
      legend.key.width = grid::unit(1.5, "cm"),
      legend.key.height = grid::unit(0.5, "cm"),
      legend.margin = margin(t = 3)
    )
}


# 8. Angoff'un DMG Yöntemi — TID_meanDist (Grafik 8)
grafik_angoff_uzaklik <- istatistik_grafigi(
  TID_meanDist,
  "Ortalama Angoff Uzaklık Değerleri"
)

print(grafik_angoff_uzaklik)

# 9. Lojistik Regresyon Yöntemi — LR_meanLogistik (Grafik 9)
grafik_lr_logistik <- istatistik_grafigi(
  LR_meanLogistik,
  "Ortalama Logistik Değerleri"
)

print(grafik_lr_logistik)

# 10. Lojistik Regresyon Yöntemi — LR_meanDeltaR2 (Grafik 10)
grafik_lr_delta_r2 <- istatistik_grafigi(
  LR_meanDeltaR2,
  "Ortalama ΔR² Değerleri"
)

print(grafik_lr_delta_r2)

# 11. Mantel-Haenszel Yöntemi — MH_meanMH (Grafik 11)
grafik_mh_ortalama <- istatistik_grafigi(
  MH_meanMH,
  "Ortalama MH Değerleri"
)

print(grafik_mh_ortalama)

# 12. Lord’un Ki-Karesi Yöntemi — Lord_meanLordChi (Grafik 12)
grafik_lord_ki_kare <- istatistik_grafigi(
  Lord_meanLordChi,
  "Ortalama Ki-Kare Değerleri"
)

print(grafik_lord_ki_kare)

# 13. Lord’un Ki-Karesi Yöntemi — Lord_meanDeltaLord (Grafik 13)
grafik_lord_delta <- istatistik_grafigi(
  Lord_meanDeltaLord,
  "Ortalama Delta Lord Değerleri"
)

print(grafik_lord_delta)
