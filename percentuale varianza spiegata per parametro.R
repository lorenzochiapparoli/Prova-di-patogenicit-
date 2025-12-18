library(tidyr)
library(dplyr)
library(broom)  # per tidy() dei risultati dei test
library(readxl)
library(writexl)
library(ggplot2)
library(bestNormalize)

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

bn <- bestNormalize(Df_long$Valore, standardize = TRUE)
Df_long <- Df_long %>%
  mutate(Valore_norm = predict(bn))

df_clean <- Df_long %>%
  filter(is.finite(Valore)) %>%   # elimina NA o Inf in Valore
  droplevels()                     # elimina eventuali livelli fattore non usati


df_clean$Trial <- as.factor(df_clean$Trial)
df_clean$Parametro <- as.factor(df_clean$Parametro)
df_clean$Combination <- as.factor(df_clean$Combination)




# Estrai i livelli del fattore Parametro
livelli_parametro <- levels(df_clean$Parametro)

# Loop sugli ANOVA
for (p in livelli_parametro) {
  cat("\n==============================\n")
  cat("Parametro:", p, "\n")
  cat("==============================\n")
  
  # Sottoinsieme dei dati
  sub <- subset(df_clean, Parametro == p)
  
  # Modello ANOVA
  mod <- aov(Valore_norm ~ Trial * Combination, data = sub)
  mod_sum <- summary(mod)[[1]]
  
  # Calcolo percentuali di SS
  mod_sum$Perc_SS <- mod_sum[["Sum Sq"]] / sum(mod_sum[["Sum Sq"]], na.rm = TRUE) * 100
  
  # Stampa risultati
  print(mod_sum)
}
