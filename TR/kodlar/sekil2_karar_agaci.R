# Şekil 2 - Karar Ağacı Diyagramının Çizimi

## simülasyon çıktılarının df nesnesine kaydedilmesi
df <- results_data

library(dplyr) # gerekli paketlerin çalıştırılması

## hedef değişken
df$mechanism <- as.factor(df$mechanism)

## özellikle (ilgili sütunlar / bağımsız değişkenler)
df_model <- df |>
  select(mechanism, 5:20)

set.seed(12345)

library(caret) # gerekli paketlerin çalıştırılması

## train - test ayrımı
train_index <- createDataPartition(
  df_model$mechanism,
  p = 0.80,
  list = FALSE
)

train_data <- df_model[train_index, ]
test_data  <- df_model[-train_index, ]

library(rpart)

## hiperparametre ızgarası
param_grid <- expand.grid(
  cp = c(0.001, 0.005, 0.01),
  minsplit = c(10, 20, 30),
  minbucket = c(5, 7),
  maxdepth = c(3, 4, 5)
)

param_grid$Accuracy <- NA

## çapraz doğrulama
ctrl <- trainControl(
  method = "cv",
  number = 10
)

## ızgarada arama
for(i in 1:nrow(param_grid)) {
  
  model <- train(
    mechanism ~ .,
    data = train_data,
    method = "rpart",
    trControl = ctrl,
    tuneGrid = data.frame(cp = param_grid$cp[i]),
    control = rpart.control(
      minsplit = param_grid$minsplit[i],
      minbucket = param_grid$minbucket[i],
      maxdepth = param_grid$maxdepth[i]
    )
  )
  
  param_grid$Accuracy[i] <- max(model$results$Accuracy)
}

## en iyi parametreler
best_params <- param_grid |>
  arrange(desc(Accuracy)) |>
  slice(1)

print(best_params)

## nihai model
tree_model <- rpart(
  mechanism ~ .,
  data = train_data,
  method = "class",
  control = rpart.control(
    cp = best_params$cp,
    minsplit = best_params$minsplit,
    minbucket = best_params$minbucket,
    maxdepth = best_params$maxdepth
  )
)


## ggplot2 ile karar ağacı görselleştirmesi

library(ggplot2)
library(ggforce)
library(rpart.plot)
library(grid)

# --------------------------------------------------
# 1. MODEL BİLGİLERİNİN ALINMASI
# --------------------------------------------------

tree_tr <- tree_model
fr <- tree_tr$frame

node_id <- as.numeric(rownames(fr))

class_levels <- attr(tree_tr, "ylevels")

label_map <- c(
  "MCAR" = "TSK",
  "MAR"  = "SK",
  "MNAR" = "SOK"
)

class_levels <- ifelse(
  class_levels %in% names(label_map),
  label_map[class_levels],
  class_levels
)

color_map <- c(
  "SK"  = "#003F5C",
  "TSK" = "#954E9B",
  "SOK" = "#FFA600"
)

## tahmin edilen sınıf ve frekans bilgileri
predicted <- fr$yval

class_count <- fr$yval2[
  cbind(seq_len(nrow(fr)), predicted + 1)
]

nodes <- data.frame(
  id       = node_id,
  depth    = floor(log2(node_id)),
  class    = class_levels[predicted],
  count    = class_count,
  total    = fr$n,
  percent  = round(100 * fr$n / fr$n[1]),
  leaf     = fr$var == "<leaf>"
)

nodes$label <- paste0(
  nodes$class, "\n",
  nodes$count, " / ", nodes$total, "\n",
  nodes$percent, "%"
)

nodes$class <- factor(
  nodes$class,
  levels = c("SK", "TSK", "SOK")
)


# --------------------------------------------------
# 2. DÜĞÜMLERİN KONUMLARININ HESAPLANMASI
# --------------------------------------------------

## yaprak düğümlerine soldan sağa konum verilir.
## üst düğümler iki alt düğümün ortasına yerleştirilir.

positions <- new.env()
leaf_counter <- 0

assign_position <- function(id) {
  
  i <- match(id, nodes$id)
  
  if (nodes$leaf[i]) {
    
    leaf_counter <<- leaf_counter + 1
    xpos <- leaf_counter
    
  } else {
    
    left_x  <- assign_position(2 * id)
    right_x <- assign_position(2 * id + 1)
    
    xpos <- (left_x + right_x) / 2
  }
  
  assign(as.character(id), xpos, envir = positions)
  
  return(xpos)
}

assign_position(1)

nodes$x <- vapply(
  as.character(nodes$id),
  function(id) get(id, envir = positions),
  numeric(1)
)

nodes$y <- -nodes$depth * 1.65


# --------------------------------------------------
# 3. KARAR KOŞULLARININ ALINMASI
# --------------------------------------------------

split_labels <- rpart.plot::rpart.rules(
  tree_tr,
  roundint = FALSE,
  digits = 2
)

## karar koşullarını modelin birincil bölmelerinden al.
splits <- tree_tr$splits

nodes$split <- NA_character_

split_index <- 1

for (i in seq_len(nrow(fr))) {
  
  if (fr$var[i] != "<leaf>") {
    
    s <- splits[split_index, ]
    
    operator <- if (s["ncat"] < 0) "<" else ">="
    
    threshold <- format(
      signif(s["index"], 2),
      scientific = FALSE,
      trim = TRUE
    )
    
    nodes$split[i] <- paste(
      fr$var[i],
      operator,
      threshold
    )
    
    split_index <- split_index +
      1 + fr$ncompete[i] + fr$nsurrogate[i]
  }
}

## değişken isimlerini kısalt (ilk halinde daha uzundu).
nodes$split <- gsub(
  "TID_meanDist", "TID_dist",
  nodes$split, fixed = TRUE
)

nodes$split <- gsub(
  "MH_meanMH", "MH_mean",
  nodes$split, fixed = TRUE
)

nodes$split <- gsub(
  "Lord_meanDeltaLord", "dLord",
  nodes$split, fixed = TRUE
)

nodes$split <- gsub(
  "Lord_meanLordChi", "dChi",
  nodes$split, fixed = TRUE
)


# --------------------------------------------------
# 4. TASARIM PARAMETRELERİ
# --------------------------------------------------

box_width    <- 0.74
box_height   <- 0.92

split_offset <- 0.72

node_text    <- 4.2
split_text   <- 4.0
legend_text  <- 12

line_width   <- 0.65

font_name    <- "AvantGarde"

nodes$xmin <- nodes$x - box_width / 2
nodes$xmax <- nodes$x + box_width / 2
nodes$ymin <- nodes$y - box_height / 2
nodes$ymax <- nodes$y + box_height / 2

## yuvarlatılmış kutuların köşe koordinatları
rect_data <- do.call(
  rbind,
  lapply(seq_len(nrow(nodes)), function(i) {
    
    data.frame(
      id = nodes$id[i],
      class = nodes$class[i],
      x = c(
        nodes$xmin[i], nodes$xmax[i],
        nodes$xmax[i], nodes$xmin[i]
      ),
      y = c(
        nodes$ymin[i], nodes$ymin[i],
        nodes$ymax[i], nodes$ymax[i]
      )
    )
  })
)

## karar koşullarının konumları
decisions <- nodes[!nodes$leaf, ]

decisions$split_y <- decisions$y - split_offset


# --------------------------------------------------
# 5. BAĞLANTI ÇİZGİLERİ
# --------------------------------------------------

edges <- nodes[nodes$id != 1, ]

parent_index <- match(
  floor(edges$id / 2),
  nodes$id
)

edges$x_start <- nodes$x[parent_index]

edges$y_start <- nodes$y[parent_index] -
  split_offset

edges$x_end <- edges$x

edges$y_end <- edges$y +
  box_height / 2


# --------------------------------------------------
# 6. GGPLOT2 İLE ÇİZİM
# --------------------------------------------------

sekil2 <- ggplot() +
  
  # bağlantı çizgileri
  geom_segment(
    data = edges,
    aes(
      x = x_start,
      y = y_start,
      xend = x_end,
      yend = y_end
    ),
    colour = "#404040",
    linewidth = line_width,
    lineend = "round"
  ) +
  
  # yuvarlatılmış renkli düğüm kutuları
  ggforce::geom_shape(
    data = rect_data,
    aes(
      x = x,
      y = y,
      group = id,
      fill = class
    ),
    radius = unit(3, "mm"),
    expand = unit(0, "mm"),
    colour = "#555555",
    linewidth = 0.25
  ) +
  
  # düğüm yazıları
  geom_text(
    data = nodes,
    aes(
      x = x,
      y = y,
      label = label
    ),
    family = font_name,
    fontface = "bold",
    colour = "white",
    size = node_text,
    lineheight = 0.95
  ) +
  
  # karar koşulları
  geom_label(
    data = decisions,
    aes(
      x = x,
      y = split_y,
      label = split
    ),
    family = font_name,
    fontface = "bold",
    size = split_text,
    colour = "#0F172A",
    fill = "#F8FAFC",
    linewidth = 0.25,
    label.padding = unit(0.15, "lines"),
    label.r = unit(0, "lines")
  ) +
  
  # sınıf renkleri
  scale_fill_manual(
    values = color_map,
    breaks = c("SK", "TSK", "SOK"),
    drop = FALSE,
    name = NULL
  ) +
  
  # grafik sınırları
  scale_x_continuous(
    expand = expansion(add = 0.6)
  ) +
  
  scale_y_continuous(
    expand = expansion(add = 0.8)
  ) +
  
  coord_cartesian(clip = "off") +
  
  # genel görünüm
  theme_void(base_family = font_name) +
  
  theme(
    text = element_text(
      family = font_name
    ),
    
    legend.position = "inside",
    legend.position.inside = c(0.025, 0.97),
    legend.justification = c(0, 1),
    
    legend.direction = "vertical",
    
    legend.text = element_text(
      family = font_name,
      size = legend_text,
      colour = "black"
    ),
    
    legend.key.size = unit(4, "mm"),
    legend.spacing.y = unit(1, "mm"),
    
    legend.background = element_blank(),
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.margin = margin(15, 15, 15, 15)
  )

## grafiği göster (1280 x 720 uygun genişlik ve yüksekliktir)
print(sekil2)
