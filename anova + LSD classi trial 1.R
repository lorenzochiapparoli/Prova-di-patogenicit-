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
library(tibble)
#install.packages("multcomp")
#install.packages("pheatmap")
#install.packages("ggrepel")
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

for (param in unique(Df_long_trial1$Parametro)) {
  
  df_sub <- Df_long_trial1 %>%
    filter(Parametro == param) %>%
    mutate(
      Sample_ID_pato = factor(Sample_ID_pato),
      Combination = factor(Combination)
    )
  
  # 🔹 ANOVA a 2 fattori (senza interazione)
  mod <- aov(Valore_norm ~ Sample_ID_pato + Combination, data = df_sub)
  
  # 🔹 LSD test solo per Combination
  lsd_res <- LSD.test(mod, "Combination", alpha = 0.05, group = TRUE)
  
  df_lsd <- data.frame(
    Combination = rownames(lsd_res$groups),
    lsd_res$groups,
    Parametro = param
  )
  
  risultati_parametro <- bind_rows(risultati_parametro, df_lsd)
}

ord <- factor(
  c("yeast + Gluconobacter",
    "yeast + Acetobacter",
    "yeast + Gluconobacter + Acetobacter",
    "yeast alone",
    "bacteria alone",
    "NT"),
  levels = c("yeast + Gluconobacter",
             "yeast + Acetobacter",
             "yeast + Gluconobacter + Acetobacter",
             "yeast alone",
             "bacteria alone",
             "NT"))
ord_par <- unique(risultati_parametro$Parametro)
risultati_parametro$Combination <- factor(risultati_parametro$Combination, levels = ord)
risultati_parametro$Parametro <- factor(risultati_parametro$Parametro, levels = ord_par)

risultati_parametro <- risultati_parametro %>% 
  arrange(factor(Combination, levels = ord))

risultati_parametro <- risultati_parametro %>% 
  arrange(factor(Parametro, levels = ord_par))
########################### BARPLOTS TRIAL 1 #######################################################


medie_parametro <- Df_long_trial1 %>%
  group_by(Parametro, Combination) %>%
  summarise(media_Valore = mean(Valore, na.rm = TRUE),
            SD = sd(Valore, na.rm = TRUE),
            n = sum(!is.na(Valore)),
            SE = SD / sqrt(n)
  ) %>%
  ungroup()%>%
 arrange(factor(Combination, levels = ord))   %>%
  arrange(factor(Parametro, levels = ord_par))

medie_parametro$lettere <- risultati_parametro$groups

parametri <- unique(Df_long_trial1$Parametro)

# Lista vuota per salvare i grafici
boxplots <- list()

# Ciclo for
for (i in parametri) {
  
  # Filtra il data frame per il composto corrente
  df_sub <- medie_parametro %>% filter(Parametro == i)
  
  # Crea il boxplot
  p <- ggplot(df_sub, aes(x = Combination, y = media_Valore, fill = Combination)) +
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
      axis.text.x = element_text(angle = 30, vjust = 0.9, hjust = 1, margin = margin(t = 10)))+
    scale_fill_brewer(palette = "Set1")
  # Salva il grafico nella lista
  boxplots[[i]] <- p
}

boxplots

