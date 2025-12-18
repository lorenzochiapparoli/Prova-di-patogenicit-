library(plotly)

# 1) PCA sulle variabili numeriche
X_num <- Df[, sapply(Df, is.numeric)]
pca <- prcomp(X_num, scale. = TRUE)

scores <- as.data.frame(pca$x[, 1:2])
names(scores) <- c("PC1", "PC2")

# 2) Variabile per colore (scegline una colonna categorica, NON per forza Sample_ID_pato)
colore_gruppo <- as.factor(Df$Sample_ID_pato)  # oppure Df$qualcosaltro
sample_id <- Df$Sample_ID_pato

# 3) Loadings (frecce)
load <- as.data.frame(pca$rotation[, 1:2])
names(load) <- c("PC1", "PC2")
load$var <- rownames(load)

# scala per far stare bene le frecce rispetto ai punti
mult <- min(
  (max(scores$PC1) - min(scores$PC1)) / (max(load$PC1) - min(load$PC1)),
  (max(scores$PC2) - min(scores$PC2)) / (max(load$PC2) - min(load$PC2))
) * 0.7

load$PC1s <- load$PC1 * mult
load$PC2s <- load$PC2 * mult

# 4) Hover personalizzato
hover_txt <- paste0(
  "Sample_ID_pato: ", sample_id,
  "<br>Gruppo: ", colore_gruppo,
  "<br>PC1: ", round(scores$PC1, 3),
  "<br>PC2: ", round(scores$PC2, 3)
)

# 5) Plot interattivo
fig <- plot_ly() |>
  add_markers(
    data = scores,
    x = ~PC1, y = ~PC2,
    color = colore_gruppo,
    colors = "Set1",
    marker = list(size = 8, opacity = 0.9),
    text = hover_txt,
    hoverinfo = "text",
    name = "Campioni"
  ) |>
  add_segments(
    data = load,
    x = 0, y = 0, xend = ~PC1s, yend = ~PC2s,
    line = list(color = "black", width = 2),
    hoverinfo = "none",
    showlegend = FALSE
  ) |>
  add_text(
    data = load,
    x = ~PC1s, y = ~PC2s,
    text = ~var,
    textposition = "top center",
    hoverinfo = "none",
    showlegend = FALSE
  ) |>
  layout(
    xaxis = list(title = "PC1"),
    yaxis = list(title = "PC2"),
    title = "PCA biplot interattivo",
    showlegend = TRUE
  )

fig
