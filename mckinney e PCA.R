library(tidyr)
library(dplyr)
library(broom)  # per tidy() dei risultati dei test
library(readxl)
library(writexl)
library(ggplot2)
library(bestNormalize)
library(agricolae)  # per LSD test
library(ggrepel)
library(pheatmap)
library(relaimpo) 
library(gt)
library(htmltools)
library(stringr)
library(plotly)
library(FactoMineR)
library(factoextra)
library(ggnewscale)
#install.packages("ggnewscale")

Df<- read_excel("Marciume_acido_fedele_enz.xlsx", sheet = 2)

Df <- Df %>%
  mutate(across(c(Citric, Tartaric, Malic, Succinic, Gluconic, Acetic, EtOH), as.numeric))%>%
  dplyr::select(!c(Sample_ID_eno, Trial))

Df$Group <- factor(Df$Group,  levels = c("C. zemplinina", "M. pulcherrima", "H. uvarum",
                                         "P. terricola", "Z. hellenicus", "P. occidentalis",
                                         "Z. bailii", "S. vinii", "T. delbrueckii",
                                         "Gluconobacter oxidans", "Acetobacter syzygii",
                                         "Gluconobacter oxidans + Acetobacter syzygii",
                                         "NT Y", "NT AAB", "NT"))

Df_long <- Df %>%
  pivot_longer(
    cols = -c(Sample_ID_pato, Group, Combination),
    names_to = "Parametro",
    values_to = "Valore"
  )

Df_long <- Df_long %>%
  mutate(Sample_ID_pato = as.character(Sample_ID_pato)) %>%
  mutate(
    Sample_ID_pato = Sample_ID_pato %>%
      str_replace_all(regex("NT\\s*\\+\\s*brodo di coltura dei lieviti", ignore_case = TRUE), "NT Y") %>%
      str_replace_all(regex("NT\\s*\\+\\s*brodo di coltura dei batteri", ignore_case = TRUE), "NT AAB") %>%
      str_replace_all(regex("NT\\s*\\(\\s*bacche non ferite\\s*\\)", ignore_case = TRUE), "NT") %>%
      str_squish()  # rimuove spazi multipli
  )

Df_2 <-  read_excel("dati_marciume_completo.xlsx", sheet = 3)
Df_ridotto <- Df_2 %>% dplyr:: select(!c(day4, day7)) %>% arrange(Tesi, Micro)

Df_ridotto$Micro <- as.factor(Df_ridotto$Micro)
levels(Df_ridotto$Micro)[levels(Df_ridotto$Micro) == "10"] <- "G. oxidans"
levels(Df_ridotto$Micro)[levels(Df_ridotto$Micro) == "11"] <- "A. syzygii"
levels(Df_ridotto$Micro)[levels(Df_ridotto$Micro) == "10+11"] <- "G. oxidans + A. syzygii"

Df_ridotto <- Df_ridotto %>%
  mutate(
    Micro = factor(Micro),
    Combination = case_when(
      grepl("\\+10\\+11", Micro) ~ "yeast + Acetobacter + Gluconobacter",
      grepl("\\+10", Micro) ~ "yeast + Gluconobacter",
      grepl("\\+11", Micro) ~ "yeast + Acetobacter",
      grepl("NT", Micro) ~ "NT",
      grepl("oxidans|syzygii", Micro) ~ "bacteria alone",
      TRUE ~ "yeasts alone"
    )
  )

Df_ridotto <- Df_ridotto %>%
  rename(
    Sample_ID_pato = Micro,
    Valore = day10
  ) %>%
  mutate(
    Parametro = "Severity"
  ) %>% dplyr::select(!(Tesi))
Df_ridotto <- Df_ridotto %>%
  mutate( Sample_ID_pato = Sample_ID_pato %>%
            str_replace_all("\\b10\\b", "G. oxidans") %>% # sostituisce solo 10 "isolato"
            str_replace_all("\\b1\\b", "C. zemplinina") %>% # sostituisce solo 1 "isolato"
            str_replace_all("\\b11\\b", "A. syzigii") %>%
            str_replace_all("\\b2\\b", "M. pulcherrima") %>%
            str_replace_all("\\b2\\b", "M. pulcherrima") %>%
            str_replace_all("\\b3\\b", "H. uvarum") %>%
            str_replace_all("\\b4\\b", "P. terricola") %>%
            str_replace_all("\\b5\\b", "Z. hellenicus") %>%
            str_replace_all("\\b6\\b", "P. occidentalis") %>%
            str_replace_all("\\b7\\b", "Z. bailii") %>%
            str_replace_all("\\b8\\b", "S. vini") %>%
            str_replace_all("\\b9\\b", "T. delbrueckii") %>%
            str_replace_all("\\+", " + ") # aggiunge spazi attorno al + )
  )

Df_ridotto$Sample_ID_pato <- factor(Df_ridotto$Sample_ID_pato, levels =  unique(Df_ridotto$Sample_ID_pato) )

mckinney <- function(x, vmax = 4) {
  sum(x, na.rm = TRUE) / (length(x[!is.na(x)]) * vmax) * 100
}
Df_ridotto$Sample_ID_pato <- as.factor(Df_ridotto$Sample_ID_pato)


mck_replica <- Df_ridotto %>%
  group_by(Trial, Sample_ID_pato, Replica) %>%
  summarise(
    McKinney = mckinney(Valore),
    .groups = "drop"
  ) %>% 
  arrange(Sample_ID_pato)

#write_xlsx(mck_replica, "Dati gravità McKinney.xlsx")


####################################################################################################################

Df_ridotto_medie <- Df_ridotto %>%
  group_by(Trial ,Sample_ID_pato,Replica) %>%
  summarise(
    sev  = mean(Valore, na.rm = TRUE)
  )
Df$sev <- Df_ridotto_medie$sev

Df <- Df %>% 
  dplyr::select(!c("Citric", "Tartaric", "Malic", "Succinic")) %>% 
  drop_na()

Df_solo_numerico <- Df %>% 
  dplyr::select(!c("Sample_ID_pato", "Group", "Combination")) 


pca <- prcomp(Df_solo_numerico, scale. = TRUE)

Df_pca <- data.frame(pca$x, Sample_ID_pato = Df$Sample_ID_pato)
p <- ggplot(Df_pca, aes(PC1, PC2,PC3, PC4, PC5, PC6, PC7, color = Sample_ID_pato)) +
  geom_point() +
  theme_minimal()



# 2) PCA
quali <- which(!sapply(Df, is.numeric))   # le 3 categoriche (e altre non numeriche)
res.pca <- PCA(Df, quali.sup = quali, scale.unit = TRUE, graph = FALSE)

# 3) Grafico variabili con frecce + cerchio + contributo
fviz_pca_var(res.pca,
             col.var = "contrib",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE) +
  ggtitle("Variables - PCA")

grp  <- as.factor(Df$Combination)
keep <- grp %in% names(which(table(grp) >= 3))

# plot individui (punti colorati + ellissi)
p_ind <- fviz_pca_ind(
  res.pca,
  geom = "point",
  habillage = grp,      # colore per gruppo
  pointshape = 16,      # ● pieno
  pointsize = 3,
  alpha = 0.9,
  addEllipses = TRUE
) +
  theme_minimal()

# plot variabili (frecce)
p_var <- fviz_pca_var(
  res.pca,
  col.var = "gray30",
  repel = TRUE
)

p_ind + p_var + theme_minimal()
