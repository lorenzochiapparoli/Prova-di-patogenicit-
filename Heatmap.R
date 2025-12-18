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
#install.packages("plotly")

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

Df_ridotto_medie <- Df_ridotto %>%
  group_by(Trial ,Sample_ID_pato,Replica) %>%
  summarise(
    sev  = mean(Valore, na.rm = TRUE)
  )
Df$sev <- Df_ridotto_medie$sev

#########################################################################################################################



#model <- lm(sev ~ Acetic, data = Df)
#summary(model)
#shapiro.test(residuals(model))

#sev_bn <- bestNormalize(Df$sev, standardize = TRUE)
#acetic_bn <- bestNormalize(Df$Acetic, standardize = TRUE)

# Df <- Df %>% 
#  mutate(sev_norm = predict(sev_bn),
#        acetic_norm = predict(acetic_bn))
#
# model_norm <- lm(sev_norm ~ acetic_norm, data = Df)
# summary(model_norm)


#Df_adj <- Df %>%
#  mutate(
#    sev_adj = sev + 0.0001,
#    Acetic_adj = Acetic + 0.0001
#  )
#
#model_glm <- glm(sev_adj ~ Acetic_adj, data = Df_adj, family = Gamma(link = "log"))
#summary(model_glm)


library(ggplot2)
library(plotly)

#Df_filtr <- Df %>% 
#  filter(!(Group %in% c("P. occidentalis", "Z. bailii", "S. vinii")))

#p <- ggplot(Df_filtr, aes(x = sev, y = Acetic, text = Sample_ID_pato)) +
#  geom_point() +
#  theme_minimal()

#ggplotly(p, tooltip = c("text", "x", "y"))

##############################################################################################


Df_avg <- Df %>%
  group_by(Sample_ID_pato) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

Df_num <- Df_avg[, sapply(Df_avg, is.numeric)]

# Applica bestNormalize solo a quelle
Df_bn <- as.data.frame(lapply(Df_num, function(x) {
  bn_obj <- bestNormalize(x)
  predict(bn_obj)
}))

distanza <- dist(Df_bn, method = "euclidean")
cluster_ger <- hclust(distanza, method = "ward.D2")
#install.packages("factoextra")
library(factoextra)



#Df_bn <- cbind(Df[, !sapply(Df, is.numeric)], Df_bn)
#write_xlsx(Df_bn, "Df_wide_colonne_normalizzate.xlsx")

Df_bn <- Df_bn %>% 
  dplyr::select(!(c(Citric, Malic, Tartaric, Succinic, pH, "G.F", EtOH, Gluconic, Acidità_titolabile)))

Df_avg <- Df_avg %>% 
  dplyr::select(!(c(Citric, Malic, Tartaric, Succinic, pH, "G+F", EtOH, Gluconic, Acidità_titolabile)))



# ---- Pacchetti ----
#install.packages(c("dplyr","pheatmap"))
library(dplyr)
library(pheatmap)


Df_bn[Df_bn == Inf | Df_bn == -Inf] <- NA
Df_bn <- na.omit(Df_bn)

Df_bn_num <- Df_bn %>% select(where(is.numeric))

# Sostituisci infiniti con NA e rimuovi eventuali righe con NA

# Allinea l’etichetta delle righe con Sample_ID_pato
# (elimino le righe corrispondenti agli NA)
# Assegna questi nomi come rownames

rownames(Df_bn_num) <- Df_avg$Sample_ID_pato

# ---- 2) Calcola la distanza e clustering ----
dist_rows <- dist(Df_bn_num, method = "euclidean")
hc_rows <- hclust(dist_rows, method = "ward.D2")

# Clustering delle colonne (per pattern tra variabili)
dist_cols <- dist(t(Df_bn_num), method = "euclidean")
hc_cols <- hclust(dist_cols, method = "ward.D2")

# Aggiungere MEDIE ORIGINALI
mat_real <- as.matrix(Df_avg %>% select(where(is.numeric)))
rownames(mat_real) <- Df_avg$Sample_ID_pato



# ---- 3) Crea la heatmap ----
pheatmap(
  as.matrix(Df_bn_num),
  display_numbers = round(mat_real, 2), 
  number_color = "black",
  cluster_rows = hc_rows,
  cluster_cols = hc_cols,
  clustering_distance_rows = "euclidean",
  clustering_distance_cols = "euclidean",
  clustering_method = "ward.D2",
  show_rownames = TRUE,
  fontsize_row = 8,                # 🔸 più piccolo → meno sovrapposizione
  angle_col = 45,                  # 🔸 ruota le etichette delle colonne
  main = "Heatmap Clustering (Ward.D2 - Euclidean)",
  color = colorRampPalette(c("navy", "white", "firebrick3"))(100),
  treeheight_row = 40,             # 🔸 più spazio per il dendrogramma
  legend = TRUE,
  border_color = NA
)










