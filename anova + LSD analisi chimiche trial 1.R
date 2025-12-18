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
library(relaimpo)  # relative importance
#install.packages("multcomp")
#install.packages("pheatmap")
#install.packages("relaimpo")


# 1. Leggi il file Excel
Df <- read_excel("Marciume_acido_fedele_enz.xlsx", sheet = 2)


Df <- Df %>%  
  mutate(across(c(Citric, Tartaric, Malic, Succinic, Gluconic, Acetic, EtOH), as.numeric))


Df$Group <- factor(Df$Group,  levels = c("C. zemplinina", "M. pulcherrima", "H. uvarum",
                                                           "P. terricola", "Z. hellenicus", "P. occidentalis",
                                                           "Z. bailii", "S. vinii", "T. delbrueckii",
                                                           "Gluconobacter oxidans", "Acetobacter syzygii",
                                                           "Gluconobacter oxidans + Acetobacter syzygii",
                                                           "NT Y", "NT AAB", "NT"))
Df_long <- Df %>%
  pivot_longer(
    cols = -c(Sample_ID_eno,Sample_ID_pato, Group, Combination, Trial),
    names_to = "Parametro",
    values_to = "Valore"
  )


##### T-TEST PER VEDERE DIFFERENZE TRA I 2 TRIAL ########################################################################


risultati_trial <- Df_long %>%
  group_by(Parametro, Sample_ID_pato) %>%
  do({
    df_sub <- .
    
    # Conta quante osservazioni ha ciascun Trial
    counts <- table(df_sub$Trial)
    
    # Esegui il test solo se hai almeno 1 valore per ciascun Trial
    if (length(counts) == 2 && all(counts >= 1)) {
      tryCatch(
        tidy(t.test(Valore ~ Trial, data = df_sub)),
        error = function(e) tibble(statistic = NA, p.value = NA)
      )
    } else {
      tibble(statistic = NA, p.value = NA)
    }
  }) %>%
  ungroup()

risultati_significativi <- risultati_trial %>%
  filter(!is.na(p.value), p.value < 0.05) %>%
  arrange(Parametro, p.value)


############# ANALISI TRIAL 1 ################################################################################################


Df_long_trial1 <- Df_long %>% 
  filter(Trial == "Trial 1")


########### Test normalità ###########

mod <- aov(Valore ~ Sample_ID_pato, data = Df_long_trial1)
qqnorm(residuals(mod))
qqline(residuals(mod))
shapiro.test(residuals(mod))

# Calcola la trasformazione ottimale per tutta la colonna 'Valore'
bn <- bestNormalize(Df_long_trial1$Valore, standardize = TRUE)

# Applica la trasformazione al dataframe
Df_long_trial1 <- Df_long_trial1 %>%
  mutate(Valore_norm = predict(bn))
mod_norm <- aov(Valore_norm ~ Sample_ID_pato, data = Df_long_trial1)
qqnorm(residuals(mod_norm))
qqline(residuals(mod_norm))
shapiro.test(residuals(mod_norm))


risultati_parametro <- data.frame()

# ciclo per ogni Parametro
for(param in unique(Df_long_trial1$Parametro)) {
  
  df_sub <- Df_long_trial1 %>%
    filter(Parametro == param)
  
  # ANOVA
  mod <- aov(Valore_norm ~ Sample_ID_pato, data = df_sub)
  sum_mod <- summary(mod)[[1]][["Pr(>F)"]][1]
  
  cat("\nParametro:", param, "- p-value ANOVA:", sum_mod, "\n")
  
  # LSD test (anche se ANOVA non significativa, opzionale)
  lsd_res <- LSD.test(mod, "Sample_ID_pato", alpha = 0.05, group = TRUE)
  
  # aggiungi risultati in dataframe
  df_lsd <- lsd_res$groups
  df_lsd$Sample_ID_pato <- rownames(df_lsd)
  df_lsd$Parametro <- param
  df_lsd$p.value.aov <- sum_mod
  risultati_parametro <- rbind(risultati_parametro, df_lsd)
}

ord <- unique(Df_long_trial1$Sample_ID_pato) 
ord_par <- unique(risultati_parametro$Parametro)
risultati_parametro$Sample_ID_pato <- factor(risultati_parametro$Sample_ID_pato, levels = ord)
risultati_parametro <- risultati_parametro %>% 
  arrange(factor(Sample_ID_pato, levels = ord))


########################### BARPLOTS TRIAL 1 #######################################################


medie_parametro <- Df_long_trial1 %>%
  group_by(Parametro, Sample_ID_pato) %>%
  summarise(media_Valore = mean(Valore, na.rm = TRUE),
            SD = sd(Valore, na.rm = TRUE),
            n = sum(!is.na(Valore)),
            SE = SD / sqrt(n)
  ) %>%
  ungroup()%>%
  arrange(factor(Parametro, levels = ord_par)) %>%
  arrange(factor(Sample_ID_pato, levels = ord)) 

info_sample <- Df_long_trial1 %>%
  dplyr :: select(Sample_ID_pato, Group, Combination) %>%
  distinct()



medie_sample_info <- medie_parametro %>%
  left_join(info_sample, by = "Sample_ID_pato")
medie_sample_info$lettere <- risultati_parametro$groups



parametri <- unique(Df_long_trial1$Parametro)

# Lista vuota per salvare i grafici
boxplots <- list()

# Ciclo for
for (i in parametri) {
  
  # Filtra il data frame per il composto corrente
  df_sub <- medie_sample_info %>% filter(Parametro == i)
  
  # Crea il boxplot
  p <- ggplot(df_sub, aes(x = Group, y = media_Valore, group = Sample_ID_pato, fill = Combination)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
    geom_errorbar(aes(ymin = media_Valore - SE, ymax = media_Valore + SE),
                  position = position_dodge(width = 0.8), width = 0.3) +
    geom_text_repel(aes(label = lettere, y = media_Valore + (SE+0.5)),
                    position = position_dodge(width = 0.7), size = 3.9, direction = "y") +
    labs(title = paste("TRIAL 1 ", i), y = "Concetration (g/L)", x = "") +
    theme_minimal() +
    theme(
          axis.title.x = element_text(margin = margin(t = 15)),  # push X title down by 15 pts
          axis.title.y = element_text(margin = margin(r = 15)),  # push Y title left by 15 pts
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, margin = margin(t = 10)))+
    scale_fill_brewer(palette = "Set1")
  
  # Salva il grafico nella lista
  boxplots[[i]] <- p
}

# Mostrare grafici
boxplots$Acidità_titolabile <- boxplots$Acidità_titolabile + 
  labs(title = paste("TRIAL 1 Acidità titolabile"), y = "Acidità titolabile", x = "")
boxplots$`G+F`$layers <- boxplots$`G+F`$layers[!sapply(p$layers, function(x) inherits(x$geom, "GeomText"))]
boxplots$`G+F` <- boxplots$`G+F`  +
  geom_text_repel(aes(label = lettere, y = media_Valore + (SE+12)),
            position = position_dodge(width = 0.8), size = 4.1, direction = "y")
boxplots$pH$layers <- boxplots$pH$layers[!sapply(p$layers, function(x) inherits(x$geom, "GeomText"))]

boxplots

################## Heatmap #####################################

Df_long_wide <- medie_sample_info %>%
  group_by(Sample_ID_pato, Parametro) %>%
  mutate(replica = row_number()) %>%  # crea 1,2,3 per le repliche
  ungroup()

Df_wide <- Df_long_wide %>%
  pivot_wider(
    id_cols = c(Sample_ID_pato, replica),  # chiavi per identificare le repliche
    names_from = Parametro,                 # nuovi nomi di colonna
    values_from = lettere     
    
  ) %>% 
  dplyr::select(!(replica))

# Mappa lettere singole a numeri base
valori_lettere <- setNames(1:26, letters)

# Funzione per convertire combinazioni LSD in valori numerici progressivi
converti_lettera <- function(x) {
  sapply(x, function(l) {
    lettere <- unlist(strsplit(l, ""))
    base <- valori_lettere[lettere[1]]           # prima lettera
    incremento <- (length(lettere) - 1) * 0.1    # 0.1 per ogni lettera aggiuntiva
    base + incremento
  })
}

df_num <- Df_wide
df_num[ , -1] <- lapply(Df_wide[ , -1], converti_lettera)

df_num


# Usa solo la parte numerica
matrice <- as.matrix(df_num[ , -1])
rownames(matrice) <- df_num$Sample_ID_pato

pheatmap(matrice,
         color = colorRampPalette(c("blue", "white", "red"))(100),
         main = "Heatmap da lettere LSD",
         cluster_rows = TRUE,
         cluster_cols = TRUE,
         display_numbers = TRUE)
####################################################################################






