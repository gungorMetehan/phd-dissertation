# MTK Varsayımlarının İncelenmesi

## 250 x 20 Veri Seti

### 0. Veri Uretimi
# install.packages("psych")
library(psych) # 2PL veri üretimi, AFA
set.seed(12345)

#### 250 satır 20 maddelik veri seti üretilmesi
data_250x20 <- sim.irt(
  nvar = 20, n = 250, low = -2, high = 2,
  a = runif(20, 0.8, 2.5),
  c = 0, z = 1, d = NULL, mu = 0, sd = 1,
  mod = "logistic", theta = NULL
)

df1 <- as.data.frame(data_250x20$items)
df1

### 1. Boyutluluk (Tek Boyutluluk)
fa.parallel(df1, fa = "fa", n.iter = 100) # Paralel Analiz
fa_result1 <- fa(df1, nfactors = 1, fm = "ml", rotate = "none")
print(fa_result1)

########################################
# Tezdeki Grafik
########################################

library(psych)
library(ggplot2)
library(tidyr)

# 1. Veri Üretimi
set.seed(12345)
data_250x20 <- sim.irt(
  nvar = 20, n = 250, low = -2, high = 2,
  a = runif(20, 0.8, 2.5),
  c = 0, z = 1, d = NULL, mu = 0, sd = 1,
  mod = "logistic", theta = NULL
)
df1 <- as.data.frame(data_250x20$items)

# 2. Paralel Analiz
set.seed(12345)
pa_result <- fa.parallel(df1, fa = "fa", n.iter = 100, plot = FALSE)

# 3. Veri Çerçevesi
pa_df <- data.frame(
  Faktor = seq_along(pa_result$fa.values),
  "Gerçek Veri" = pa_result$fa.values,
  "Simüle Edilmiş Veri" = pa_result$fa.sim,
  "Yeniden Örneklenmiş Veri" = pa_result$fa.simr,
  check.names = FALSE
) |>
  pivot_longer(
    cols = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri"),
    names_to = "Veri_Turu",
    values_to = "Ozdeger"
  )

pa_df$Veri_Turu <- factor(
  pa_df$Veri_Turu,
  levels = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri")
)

# 4. Grafik Fonksiyonu
parallel_scree_plot <- function(plot_data) {
  ggplot(
    plot_data,
    aes(
      x = Faktor,
      y = Ozdeger,
      colour = Veri_Turu,
      linetype = Veri_Turu,
      group = Veri_Turu
    )
  ) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2.2) +
    scale_x_continuous(
      breaks = c(5, 10, 15, 20),
      expand = expansion(mult = 0.02)
    ) +
    scale_y_continuous(
      breaks = seq(-1, ceiling(max(plot_data$Ozdeger)), by = 1),
      expand = expansion(mult = 0.04)
    ) +
    scale_colour_manual(
      name = "Veri Türü",
      values = c(
        "Gerçek Veri" = "#003F5C",
        "Simüle Edilmiş Veri" = "#FFA600",
        "Yeniden Örneklenmiş Veri" = "#954E9B"
      )
    ) +
    scale_linetype_manual(
      name = "Veri Türü",
      values = c(
        "Gerçek Veri" = "solid",
        "Simüle Edilmiş Veri" = "dashed",
        "Yeniden Örneklenmiş Veri" = "dotted"
      )
    ) +
    guides(
      colour = guide_legend(
        override.aes = list(shape = NA, linewidth = 1.2)
      )
    ) +
    labs(
      x = "Faktör Sayısı",
      y = "Temel Faktörlerin Özdeğerleri"
    ) +
    theme_bw(base_size = 13, base_family = "AvantGarde") +
    theme(
      panel.grid.major = element_line(colour = "#E5E5E5", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      panel.border = element_blank(),
      axis.line = element_line(colour = "#E5E5E5", linewidth = 0.5),
      axis.ticks = element_line(colour = "#E5E5E5"),
      axis.title.x = element_text(face = "bold", margin = margin(t = 10)),
      axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
      axis.text.x = element_text(size = 7.5),
      axis.text.y = element_text(size = 7.5),
      strip.background = element_rect(fill = "#E5E5E5", colour = "#E5E5E5"),
      strip.text = element_text(face = "bold", size = 11),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.title = element_text(face = "bold", size = 11),
      legend.text = element_text(size = 10),
      legend.key.width = unit(1.8, "cm"),
      legend.key.height = unit(0.6, "cm"),
      legend.spacing.x = unit(0.4, "cm")
    )
}

# 5. Grafiği Çizdirme
p1 <- parallel_scree_plot(pa_df)
print(p1)
########################################

#### Mokken Ölçekleme (H katsayısı 0.30'dan yüksek mi?)
library(mokken)
mokken_result1 <- mokken::check.monotonicity(df1)
summary(mokken_result1)
mokken_result1$H
table(mokken_result1$H < 0.30)

### 2. Yerel Bağımsızlık

#### Yerel Bağımsızlık (Q3 > 0.20 olan durum var mı?)
library(mirt)
model2pl_1 <- mirt(df1, 1, itemtype = "2PL")
resid_result1 <- residuals(model2pl_1, type = "Q3")
print(resid_result1)

#### Q3 matrisi
Q3_1 <- residuals(model2pl_1, type = "Q3")
which(Q3_1 > 0.20, arr.ind = TRUE)

m1 <- Q3_1
diag(m1) <- NA

#### En yüksek Q3 değeri (1 değeri haricinde)
max_val1 <- max(m1, na.rm = TRUE)

#### O değerin olduğu satır ve sütun(lar)
pos1 <- which(m1 == max_val1, arr.ind = TRUE)

#### Sonuçları yazdır
max_val1
pos1

### 3. Model-Veri Uyumu

#### RMSEA < .06, SRMSR < .08, TLI > .90
M2(model2pl_1)

#### 1PL ile 2PL karşılaştırma
model1pl_1 <- mirt(df1, 1, itemtype = "Rasch")
anova(model1pl_1, model2pl_1)

#### Madde düzeyinde uyum
itemfit(model2pl_1)
fit1 <- itemfit(model2pl_1)
#### Uyum problemi olan maddeler
bad_items1 <- subset(fit1, p.S_X2 <= 0.05)
bad_items1

## 500 x 20 Veri Seti

### 0. Veri Uretimi

set.seed(12345)

#### 500 satır 20 maddelik veri seti üretilmesi
data_500x20 <- sim.irt(nvar = 20, n = 500, low = -2, high = 2,
                       a = runif(20, 0.8, 2.5),
                       c = 0, z = 1, d = NULL, mu = 0, sd = 1,
                       mod = "logistic", theta = NULL)

df2 <- as.data.frame(data_500x20$items)
df2

### 1. Boyutluluk (Tek Boyutluluk)

fa.parallel(df2, fa = "fa", n.iter = 100) # Paralel Analiz
fa_result2 <- fa(df2, nfactors = 1, fm = "ml", rotate = "none")
print(fa_result2)

########################################
# Tezdeki Grafik
########################################

# 1. Veri Üretimi (500 x 20)
set.seed(12345)
data_500x20 <- sim.irt(
  nvar = 20, n = 500, low = -2, high = 2,
  a = runif(20, 0.8, 2.5),
  c = 0, z = 1, d = NULL, mu = 0, sd = 1,
  mod = "logistic", theta = NULL
)
df2 <- as.data.frame(data_500x20$items)

# 2. Paralel Analiz
set.seed(12345)
pa_result2 <- fa.parallel(df2, fa = "fa", n.iter = 100, plot = FALSE)

# 3. Veri Çerçevesi
pa_df2 <- data.frame(
  Faktor = seq_along(pa_result2$fa.values),
  "Gerçek Veri" = pa_result2$fa.values,
  "Simüle Edilmiş Veri" = pa_result2$fa.sim,
  "Yeniden Örneklenmiş Veri" = pa_result2$fa.simr,
  check.names = FALSE
) |>
  pivot_longer(
    cols = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri"),
    names_to = "Veri_Turu",
    values_to = "Ozdeger"
  )

pa_df2$Veri_Turu <- factor(
  pa_df2$Veri_Turu,
  levels = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri")
)

# 4. Grafiği Çizdirme ve p2 Olarak Kaydetme
p2 <- parallel_scree_plot(pa_df2)
print(p2)
########################################

#### Mokken Ölçekleme (H katsayısı 0.30'dan yüksek mi?)
library(mokken)
mokken_result2 <- mokken::check.monotonicity(df2)
summary(mokken_result2)
mokken_result2$H
table(mokken_result2$H < 0.30)

### 2. Yerel Bağımsızlık

#### Yerel Bağımsızlık (Q3 > 0.20 olan durum var mı?)
library(mirt)
model2pl_2 <- mirt(df2, 1, itemtype = "2PL")
resid_result2 <- residuals(model2pl_2, type = "Q3")
print(resid_result2)
#### Q3 matrisi
Q3_2 <- residuals(model2pl_2, type = "Q3")
Q3_2
which(Q3_2 > 0.20, arr.ind = TRUE)

m2 <- Q3_2
diag(m2) <- NA

#### En yüksek Q3 değeri (1 değeri haricinde)
max_val2 <- max(m2, na.rm = TRUE)

#### O değerin olduğu satır ve sütun(lar)
pos2 <- which(m2 == max_val2, arr.ind = TRUE)

#### Sonuçları yazdır
max_val2
pos2

### 3. Model-Veri Uyumu

#### RMSEA < .06, SRMSR < .08, TLI > .90
M2(model2pl_2)

#### 1PL ile 2PL karşılaştırma
model1pl_2 <- mirt(df2, 1, itemtype = "Rasch")
anova(model1pl_2, model2pl_2)

#### Madde düzeyinde uyum
itemfit(model2pl_2)
fit2 <- itemfit(model2pl_2)
#### Uyum problemi olan maddeler
bad_items2 <- subset(fit2, p.S_X2 <= 0.05)
bad_items2


## 1000 x 20 Veri Seti

### 0. Veri Uretimi

set.seed(12345)

#### 1000 satır 20 maddelik veri seti üretilmesi
data_1000x20 <- sim.irt(nvar = 20, n = 1000, low = -2, high = 2,
                        a = runif(20, 0.8, 2.5),
                        c = 0, z = 1, d = NULL, mu = 0, sd = 1,
                        mod = "logistic", theta = NULL)

df3 <- as.data.frame(data_1000x20$items)
df3

### 1. Boyutluluk (Tek Boyutluluk)

fa.parallel(df3, fa = "fa", n.iter = 100) # Paralel Analiz
fa_result3 <- fa(df3, nfactors = 1, fm = "ml", rotate = "none")
print(fa_result3)

########################################
# Tezdeki Grafik
########################################

# 1. Veri Üretimi (1000 x 20)
set.seed(12345)
data_1000x20 <- sim.irt(
  nvar = 20, n = 1000, low = -2, high = 2,
  a = runif(20, 0.8, 2.5),
  c = 0, z = 1, d = NULL, mu = 0, sd = 1,
  mod = "logistic", theta = NULL
)
df3 <- as.data.frame(data_1000x20$items)

# 2. Paralel Analiz
set.seed(12345)
pa_result3 <- fa.parallel(df3, fa = "fa", n.iter = 100, plot = FALSE)

# 3. Veri Çerçevesi
pa_df3 <- data.frame(
  Faktor = seq_along(pa_result3$fa.values),
  "Gerçek Veri" = pa_result3$fa.values,
  "Simüle Edilmiş Veri" = pa_result3$fa.sim,
  "Yeniden Örneklenmiş Veri" = pa_result3$fa.simr,
  check.names = FALSE
) |>
  pivot_longer(
    cols = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri"),
    names_to = "Veri_Turu",
    values_to = "Ozdeger"
  )

pa_df3$Veri_Turu <- factor(
  pa_df3$Veri_Turu,
  levels = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri")
)

# 4. Grafiği Çizdirme ve p3 Olarak Kaydetme
p3 <- parallel_scree_plot(pa_df3)
print(p3)
########################################

#### Mokken Ölçekleme (H katsayısı 0.30'dan yüksek mi?)
library(mokken)
mokken_result3 <- mokken::check.monotonicity(df3)
summary(mokken_result3)
mokken_result3$H
table(mokken_result3$H < 0.30)

### 2. Yerel Bağımsızlık

#### Yerel Bağımsızlık (Q3 > 0.20 olan durum var mı?)
library(mirt)
model2pl_3 <- mirt(df3, 1, itemtype = "2PL")
resid_result3 <- residuals(model2pl_3, type = "Q3")
print(resid_result3)
#### Q3 matrisi
Q3_3 <- residuals(model2pl_3, type = "Q3")
which(Q3_3 > 0.20, arr.ind = TRUE)

m3 <- Q3_3
diag(m3) <- NA

#### En yüksek Q3 değeri (1 değeri haricinde)
max_val3 <- max(m3, na.rm = TRUE)

#### O değerin olduğu satır ve sütun(lar)
pos3 <- which(m3 == max_val3, arr.ind = TRUE)

#### Sonuçları yazdır
max_val3
pos3

### 3. Model-Veri Uyumu

#### RMSEA < .06, SRMSR < .08, TLI > .90
M2(model2pl_3)

#### 1PL ile 2PL karşılaştırma
model1pl_3 <- mirt(df3, 1, itemtype = "Rasch")
anova(model1pl_3, model2pl_3)

#### Madde düzeyinde uyum
itemfit(model2pl_3)
fit3 <- itemfit(model2pl_3)
#### Uyum problemi olan maddeler
bad_items3 <- subset(fit3, p.S_X2 <= 0.05)
bad_items3


## 2000 x 20 Veri Seti

### 0. Veri Uretimi

set.seed(12345)

#### 2000 satır 20 maddelik veri seti üretilmesi
data_2000x20 <- sim.irt(nvar = 20, n = 2000, low = -2, high = 2,
                        a = runif(20, 0.8, 2.5),
                        c = 0, z = 1, d = NULL, mu = 0, sd = 1,
                        mod = "logistic", theta = NULL)

df4 <- as.data.frame(data_2000x20$items)
df4

### 1. Boyutluluk (Tek Boyutluluk)

fa.parallel(df4, fa = "fa", n.iter = 100) # Paralel Analiz
fa_result4 <- fa(df4, nfactors = 1, fm = "ml", rotate = "none")
print(fa_result4)

########################################
# Tezdeki grafik
########################################

# 1. Veri Üretimi (2000 x 20)
set.seed(12345)
data_2000x20 <- sim.irt(
  nvar = 20, n = 2000, low = -2, high = 2,
  a = runif(20, 0.8, 2.5),
  c = 0, z = 1, d = NULL, mu = 0, sd = 1,
  mod = "logistic", theta = NULL
)
df4 <- as.data.frame(data_2000x20$items)

# 2. Paralel Analiz
set.seed(12345)
pa_result4 <- fa.parallel(df4, fa = "fa", n.iter = 100, plot = FALSE)

# 3. Veri Çerçevesi
pa_df4 <- data.frame(
  Faktor = seq_along(pa_result4$fa.values),
  "Gerçek Veri" = pa_result4$fa.values,
  "Simüle Edilmiş Veri" = pa_result4$fa.sim,
  "Yeniden Örneklenmiş Veri" = pa_result4$fa.simr,
  check.names = FALSE
) |>
  pivot_longer(
    cols = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri"),
    names_to = "Veri_Turu",
    values_to = "Ozdeger"
  )

pa_df4$Veri_Turu <- factor(
  pa_df4$Veri_Turu,
  levels = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri")
)

# 4. Grafiği Çizdirme ve p4 Olarak Kaydetme
p4 <- parallel_scree_plot(pa_df4)
print(p4)
########################################

#### Mokken Ölçekleme (H katsayısı 0.30'dan yüksek mi?)
library(mokken)
mokken_result4 <- mokken::check.monotonicity(df4)
summary(mokken_result4)
mokken_result4$H
table(mokken_result4$H < 0.30)

### 2. Yerel Bağımsızlık

#### Yerel Bağımsızlık (Q3 > 0.20 olan durum var mı?)
library(mirt)
model2pl_4 <- mirt(df4, 1, itemtype = "2PL")
resid_result4 <- residuals(model2pl_4, type = "Q3")
print(resid_result4)
#### Q3 matrisi
Q3_4 <- residuals(model2pl_4, type = "Q3")
which(Q3_4 > 0.20, arr.ind = TRUE)

m4 <- Q3_4
diag(m4) <- NA

#### En yüksek Q3 değeri (1 değeri haricinde)
max_val4 <- max(m4, na.rm = TRUE)

#### O değerin olduğu satır ve sütun(lar)
pos4 <- which(m4 == max_val4, arr.ind = TRUE)

#### Sonuçları yazdır
max_val4
pos4

### 3. Model-Veri Uyumu

#### RMSEA < .06, SRMSR < .08, TLI > .90
M2(model2pl_4)

#### 1PL ile 2PL karşılaştırma
model1pl_4 <- mirt(df4, 1, itemtype = "Rasch")
anova(model1pl_4, model2pl_4)

#### Madde düzeyinde uyum
itemfit(model2pl_4)
fit4 <- itemfit(model2pl_4)
#### Uyum problemi olan maddeler
bad_items4 <- subset(fit4, p.S_X2 <= 0.05)
bad_items4


## 2500 x 20 Veri Seti

### 0. Veri Uretimi

set.seed(12345)

#### 2500 satır 20 maddelik veri seti üretilmesi

data_2500x20 <- sim.irt(nvar = 20, n = 2500, low = -2, high = 2,
                        a = runif(20, 0.8, 2.5),
                        c = 0, z = 1, d = NULL, mu = 0, sd = 1,
                        mod = "logistic", theta = NULL)
df5 <- as.data.frame(data_2500x20$items)
df5

### 1. Boyutluluk (Tek Boyutluluk)

fa.parallel(df5, fa = "fa", n.iter = 100) # Paralel Analiz
fa_result5 <- fa(df5, nfactors = 1, fm = "ml", rotate = "none")
print(fa_result5)

########################################
# Tezdeki Grafik
########################################

# 1. Veri Üretimi (2500 x 20)
set.seed(12345)
data_2500x20 <- sim.irt(
  nvar = 20, n = 2500, low = -2, high = 2,
  a = runif(20, 0.8, 2.5),
  c = 0, z = 1, d = NULL, mu = 0, sd = 1,
  mod = "logistic", theta = NULL
)
df5 <- as.data.frame(data_2500x20$items)

# 2. Paralel Analiz
set.seed(12345)
pa_result5 <- fa.parallel(df5, fa = "fa", n.iter = 100, plot = FALSE)

# 3. Veri Çerçevesi
pa_df5 <- data.frame(
  Faktor = seq_along(pa_result5$fa.values),
  "Gerçek Veri" = pa_result5$fa.values,
  "Simüle Edilmiş Veri" = pa_result5$fa.sim,
  "Yeniden Örneklenmiş Veri" = pa_result5$fa.simr,
  check.names = FALSE
) |>
  pivot_longer(
    cols = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri"),
    names_to = "Veri_Turu",
    values_to = "Ozdeger"
  )

pa_df5$Veri_Turu <- factor(
  pa_df5$Veri_Turu,
  levels = c("Gerçek Veri", "Simüle Edilmiş Veri", "Yeniden Örneklenmiş Veri")
)

# 4. Grafiği Çizdirme ve p5 Olarak Kaydetme
p5 <- parallel_scree_plot(pa_df5)
print(p5)
########################################

#### Mokken Ölçekleme (H katsayısı 0.30'dan yüksek mi?)
library(mokken)
mokken_result5 <- mokken::check.monotonicity(df5)
summary(mokken_result5)
mokken_result5$H
table(mokken_result5$H < 0.30)

### 2. Yerel Bağımsızlık

#### Yerel Bağımsızlık (Q3 > 0.20 olan durum var mı?)
library(mirt)
model2pl_5 <- mirt(df5, 1, itemtype = "2PL")
resid_result5 <- residuals(model2pl_5, type = "Q3")
print(resid_result5)
#### Q3 matrisi
Q3_5 <- residuals(model2pl_5, type = "Q3")
which(Q3_5 > 0.20, arr.ind = TRUE)

m5 <- Q3_5
diag(m5) <- NA

#### En yüksek Q3 değeri (1 değeri haricinde)
max_val5 <- max(m5, na.rm = TRUE)

#### O değerin olduğu satır ve sütun(lar)
pos5 <- which(m5 == max_val5, arr.ind = TRUE)

#### Sonuçları yazdır
max_val5
pos5

### 3. Model-Veri Uyumu

#### RMSEA < .06, SRMSR < .08, TLI > .90
M2(model2pl_5)

#### 1PL ile 2PL karşılaştırma
model1pl_5 <- mirt(df5, 1, itemtype = "Rasch")
anova(model1pl_5, model2pl_5)

#### Madde düzeyinde uyum
itemfit(model2pl_5)
fit5 <- itemfit(model2pl_5)
#### Uyum problemi olan maddeler
bad_items5 <- subset(fit5, p.S_X2 <= 0.05)
bad_items5

##### Not. Tüm grafikler 800x600 boyutlarında dışa aktarılmıştır.
