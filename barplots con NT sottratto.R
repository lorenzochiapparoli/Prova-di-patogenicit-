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
library(gridExtra)
library(patchwork)
#install.packages("gridExtra")
#install.packages("pheatmap")
#install.packages("relaimpo")


# 1. Leggi il file Excel
Df<- read_excel("Marciume_acido_fedele_enz.xlsx", sheet = 3)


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


Df_long_trial1 <- Df_long 

bn <- bestNormalize(Df_long_trial1$Valore, standardize = TRUE)

# Applica la trasformazione al dataframe
Df_long_trial1 <- Df_long_trial1 %>%
  mutate(Valore_norm = predict(bn))

Df_senza_nt <- Df_long_trial1 %>% 
  filter(!(Combination == "NT"))

risultati_parametro <- data.frame()

# ciclo per ogni Parametro
# Loop su ogni parametro
for (param in unique(Df_senza_nt$Parametro)) {
  
  df_sub <- Df_senza_nt %>%
    filter(Parametro == param)
  
  # Loop su ogni gruppo
  for (g in unique(df_sub$Group)) {
    
    df_group <- df_sub %>% filter(Group == g)
    
    # Controllo: serve almeno 2 livelli di Sample_ID_pato
    if (length(unique(df_group$Sample_ID_pato)) < 2) {
      cat("\nParametro:", param, "- Group:", g, "- Non abbastanza livelli per ANOVA\n")
      next
    }
    
    # ANOVA
    mod <- aov(Valore_norm ~ Sample_ID_pato, data = df_group)
    sum_mod <- summary(mod)[[1]][["Pr(>F)"]][1]
    
    cat("\nParametro:", param, "- Group:", g, "- p-value ANOVA:", sum_mod, "\n")
    
    # LSD test
    lsd_res <- LSD.test(mod, "Sample_ID_pato", alpha = 0.05, group = TRUE)
    
    # Salva risultati
    df_lsd <- lsd_res$groups %>%
      mutate(
        Sample_ID_pato = rownames(lsd_res$groups),
        Parametro = param,
        Group = g,
        p.value.aov = sum_mod
      )
    
    comb_info <- df_group %>%
      distinct(Sample_ID_pato, Combination)
    
    df_lsd <- df_lsd %>%
      left_join(comb_info, by = "Sample_ID_pato")
    
    risultati_parametro <- bind_rows(risultati_parametro, df_lsd)
  }
}

ord <- unique(Df_senza_nt$Sample_ID_pato) 
ord_par <- unique(risultati_parametro$Parametro)
risultati_parametro$Sample_ID_pato <- factor(risultati_parametro$Sample_ID_pato, levels = ord)
risultati_parametro <- risultati_parametro %>% 
  arrange(factor(Sample_ID_pato, levels = ord))

############################################################################################################


medie_parametro <- Df_long_trial1 %>%
  group_by(Parametro, Sample_ID_pato, Group) %>%
  summarise(media_Valore = mean(Valore, na.rm = TRUE),
            SD = sd(Valore, na.rm = TRUE),
            n = sum(!is.na(Valore)),
            SE = SD / sqrt(n)
  ) %>%
  ungroup()%>%
  arrange(factor(Parametro, levels = ord_par)) %>%
  arrange(factor(Sample_ID_pato, levels = ord)) 



media_comb <- medie_parametro %>%
  filter(Sample_ID_pato %in% c("NT + brodo di coltura dei lieviti", "NT + brodo di coltura dei batteri")) %>%
  group_by( Parametro) %>%
  summarise(
    media_Valore = mean(media_Valore, na.rm = TRUE),
    SD = mean(SD, na.rm = TRUE),
    SE = mean(SE, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Group = "Media NT Y + NT AAB", 
         Sample_ID_pato = "NT + 2 brodi")


df_con_medie <- bind_rows(medie_parametro, media_comb) %>%
  relocate(Sample_ID_pato, Group, .before = Parametro)


# === 4) MEDIA per-sample di "NT + brodo di coltura dei batteri" ===
means_nt_brodo_batteri <- df_con_medie %>%
  filter(Sample_ID_pato == "NT + brodo di coltura dei batteri") %>%
  group_by(Parametro) %>%
  summarise(
    media_Valore = mean(media_Valore, na.rm = TRUE),
    SD = mean(SD, na.rm = TRUE),
    SE = mean(SE, na.rm = TRUE),
    Sample_ID_pato = "NT + brodo di coltura dei batteri",
    .groups = "drop"
  )
# === 5) MEDIA GLOBALE di "NT + 2 brodi" ===
means_nt_2_brodi <- df_con_medie %>%
  filter(Sample_ID_pato == "NT + 2 brodi") %>%
  group_by(Parametro) %>%
  summarise(
    media_Valore = mean(media_Valore, na.rm = TRUE),
    SD = mean(SD, na.rm = TRUE),
    SE = mean(SE, na.rm = TRUE),
    Sample_ID_pato = "NT + 2 brodi",
    .groups = "drop"
  )

means_nt_brodo_lieviti <- df_con_medie %>%
  filter(Sample_ID_pato == "NT + brodo di coltura dei lieviti") %>%
  group_by(Parametro) %>%
  summarise(
    media_Valore = mean(media_Valore, na.rm = TRUE),
    SD = mean(SD, na.rm = TRUE),
    SE = mean(SE, na.rm = TRUE),
    Sample_ID_pato = "NT + brodo di coltura dei lieviti",
    .groups = "drop"
  )

df_con_medie <- df_con_medie %>%
  filter(!(grepl("NT", Sample_ID_pato))) %>% 
  bind_rows(means_nt_brodo_batteri,means_nt_2_brodi, means_nt_brodo_lieviti )%>%
  relocate(Sample_ID_pato, Group, .before = Parametro)


  
df_sottratto <- read_excel("df_con_medie2.xlsx")
df_sottratto <- df_sottratto %>% 
  filter(!(grepl("NT", Sample_ID_pato)))%>%
  arrange(factor(Parametro, levels = ord_par)) %>%
  arrange(factor(Sample_ID_pato, levels = ord)) 
  
df_sottratto$lettere <- risultati_parametro$groups
df_sottratto$Combination <- risultati_parametro$Combination

df_sottratto <- df_sottratto %>%
  mutate(
    Group_b = case_when(
      grepl("G\\. oxidans", Sample_ID_pato) & grepl("A\\. syzygii", Sample_ID_pato) ~ "G. oxidans + A. syzygii",
      grepl("G\\. oxidans", Sample_ID_pato) ~ "G. oxidans",
      grepl("A\\. syzygii", Sample_ID_pato) ~ "A. syzygii",
      TRUE ~ "yeast alone"
    )
  )

df_sottratto$Group_b <- factor(df_sottratto$Group_b, levels = c("yeast alone", "G. oxidans", "A. syzygii", "G. oxidans + A. syzygii") )

parametri <- unique(Df_long_trial1$Parametro)

df_sottratto$Sample_ID_pato <- factor(df_sottratto$Sample_ID_pato, levels = ord)
df_sottratto <- df_sottratto %>% 
  filter(!(Parametro %in% c("Citric", "Tartaric", "Malic", "Succinic")))  

y_limits <- df_sottratto %>%
  group_by(Parametro) %>%
  summarise(
    y_min = min(medie_sottratte - SE_s, na.rm = TRUE),
    y_max = max(medie_sottratte + SE_s, na.rm = TRUE)
  )


# Lista per salvare i grafici
boxplots_group <- list()

# Loop su ogni livello di Parametro
for (i in unique(df_sottratto$Parametro)) {
  
  df_sub <- df_sottratto %>% filter(Parametro == i)
  
  # recupera limiti per questo parametro
  ylims <- y_limits %>% filter(Parametro == i)
  
  # fallback se non esiste
  if (nrow(ylims) == 0) {
    ylims <- data.frame(y_min = 0, y_max = max(df_sottratto$medie_sottratte + df_sottratto$SE_s, na.rm = TRUE))
  }
  
  # Loop su ogni livello di Group
  for (g in unique(df_sub$Group)) {
    
    df_group <- df_sub %>% filter(Group == g)
    
    # Base plot
    p <- ggplot(df_group, aes(x = Group_b, y = medie_sottratte, group = Sample_ID_pato, fill = Combination)) +
      geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
      geom_errorbar(aes(ymin = medie_sottratte - SE_s, ymax = medie_sottratte + SE_s),
                    position = position_dodge(width = 0.8), width = 0.3) +
      labs(title = paste("Parametro:", i, "- Group:", g),
           y = "Concentration (g/L)", x = "") +
      theme_minimal() +
      theme(
        axis.title.x = element_text(margin = margin(t = 15)),
        axis.title.y = element_text(margin = margin(r = 15)),
        axis.text.x = element_text(angle = 60, vjust = 0.9, hjust = 1)
      ) +
      scale_fill_brewer(palette = "Set1") +
      expand_limits(y = 0.5) +
      coord_cartesian(ylim = c(ylims$y_min, ylims$y_max)) 
    
    # Aggiungi etichette in modo sicuro
    if (length(unique(df_group$medie_sottratte)) > 1) {
      p <- p + geom_text_repel(
        aes(label = lettere, y = medie_sottratte + (SE + 0.5)),
        position = position_dodge(width = 0.7),
        size = 3.9, direction = "y",
        max.overlaps = Inf, segment.color = NA
      )
    } else {
      p <- p + geom_text(
        aes(label = lettere, y = medie_sottratte + (SE + 0.5)),
        position = position_dodge(width = 0.7),
        size = 3.9, vjust = 0
      )
    }
    
    # Salva nella lista con chiave Parametro_Group
    boxplots_group[[paste(i, g, sep = "_")]] <- p
  }
}

# Crea lista vuota
subgroups <- list()

# Estrai tutti i nomi dei Group (es. "C.zemplinina", "C.albicans", ecc.)
all_groups <- unique(sapply(strsplit(names(boxplots_group), "_"), `[`, 2))

# Loop sui gruppi
for (g in all_groups) {
  subgroups[[g]] <- boxplots_group[grepl(g, names(boxplots_group))]
}

for (g in names(subgroups)) {
  
  # Modifica i grafici all'interno di ciascun sottogruppo
  subgroups[[g]] <- lapply(names(subgroups[[g]]), function(nm) {
    p <- subgroups[[g]][[nm]]
    
    # Se il nome del parametro NON contiene "G+F" o "Acidità_titolabile" → rimuovi legenda
    if (!grepl("G\\+F|Acidità_titolabile", nm)) {
      p <- p + theme(legend.position = "none")
    }
    
    return(p)
  })
  
  # Mantieni i nomi originali
  names(subgroups[[g]]) <- names(subgroups[[g]])
}

for (g in names(subgroups)) {
  subgroups[[g]] <- lapply(subgroups[[g]], function(p) {
    p + theme(
      text = element_text(size = 9),              # riduce tutti i testi
      axis.text = element_text(size = 8),         # assi
      axis.title = element_text(size = 9),        # titoli assi
      plot.title = element_text(size = 14, hjust = 0.5),  # titolo grafico
      legend.text = element_text(size = 8),
      legend.title = element_text(size = 8)
    )
  })
}

wrap_plots(subgroups[["C. zemplinina"]])
wrap_plots(subgroups[["M. pulcherrima"]])
wrap_plots(subgroups[["H. uvarum"]])
wrap_plots(subgroups[["P. terricola"]])
wrap_plots(subgroups[["Z. hellenicus"]])
wrap_plots(subgroups[["P. occidentalis"]])
wrap_plots(subgroups[["Z. bailii"]])
wrap_plots(subgroups[["S. vinii"]])
wrap_plots(subgroups[["T. delbrueckii"]])


######################## SUBGROUP PER PARAMETRO #######################################################

# --------------------------
# 📦 Raggruppa i plot per PARAMETRO invece che per organismo
# --------------------------

subparameters <- list()

# Estrai tutti i nomi dei parametri
all_parameters <- unique(sapply(strsplit(names(boxplots_group), "_"), `[`, 1))

# Raggruppa per parametro
for (p in all_parameters) {
  subparameters[[p]] <- boxplots_group[grepl(paste0("^", p, "_"), names(boxplots_group))]
}

# --------------------------
# 🎨 Pulizia e formattazione
# --------------------------

for (p in names(subparameters)) {
  
  # Rimuovi legenda dai parametri non selezionati
  subparameters[[p]] <- lapply(names(subparameters[[p]]), function(nm) {
    p_plot <- subparameters[[p]][[nm]]
    
    if (!grepl("G\\+F|Acidità_titolabile", nm)) {
      p_plot <- p_plot + theme(legend.position = "none")
    }
    
    return(p_plot)
  })
  
  # Mantieni i nomi originali
  names(subparameters[[p]]) <- names(subparameters[[p]])
}

# Applica uno stile uniforme ai plot
for (p in names(subparameters)) {
  subparameters[[p]] <- lapply(subparameters[[p]], function(p_plot) {
    p_plot + theme(
      text = element_text(size = 9),
      axis.text = element_text(size = 8),
      axis.title = element_text(size = 9),
      plot.title = element_text(size = 14, hjust = 0.5),
      legend.text = element_text(size = 8),
      legend.title = element_text(size = 8)
    )
  })
}

# --------------------------
# ✅ Visualizzazione
# --------------------------
# Mostra tutti i grafici per un singolo parametro, es. EtOH
wrap_plots(subparameters[["Acetic"]], ncol = 3)

