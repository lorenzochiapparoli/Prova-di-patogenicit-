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
#install.packages("openxlsx")
#install.packages("pheatmap")
#install.packages("relaimpo")


# 1. Leggi il file Excel
Df <- read_excel("Marciume_acido_fedele_enz.xlsx", sheet = 3)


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
# Loop su ogni parametro
for (param in unique(Df_long_trial1$Parametro)) {
  
  df_sub <- Df_long_trial1 %>%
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


ord <- unique(Df_long_trial1$Sample_ID_pato) 
ord_par <- unique(risultati_parametro$Parametro)
risultati_parametro$Sample_ID_pato <- factor(risultati_parametro$Sample_ID_pato, levels = ord)
risultati_parametro <- risultati_parametro %>% 
  arrange(factor(Sample_ID_pato, levels = ord))


########################### BARPLOTS TRIAL 1 #######################################################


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


medie_parametro$lettere <- risultati_parametro$groups
medie_parametro$Combination <- risultati_parametro$Combination


parametri <- unique(Df_long_trial1$Parametro)

medie_parametro$Sample_ID_pato <- factor(medie_parametro$Sample_ID_pato, levels = ord)
medie_parametro <- medie_parametro %>% 
  filter(!(Parametro %in% c("Citric", "Tartaric", "Malic", "Succinic")))

# Lista per salvare i grafici
boxplots_group <- list()

# Loop su ogni livello di Parametro
for (i in unique(medie_parametro$Parametro)) {
  
  df_sub <- medie_parametro %>% filter(Parametro == i)
  
  # Loop su ogni livello di Group
  for (g in unique(df_sub$Group)) {
    
    df_group <- df_sub %>% filter(Group == g)
    
    # Base plot
    p <- ggplot(df_group, aes(x = Sample_ID_pato, y = media_Valore, fill = Combination)) +
      geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
      geom_errorbar(aes(ymin = media_Valore - SE, ymax = media_Valore + SE),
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
      expand_limits(y = 0.5)  # evita viewport a zero dimensioni
    
    # Aggiungi etichette in modo sicuro
    if (length(unique(df_group$media_Valore)) > 1) {
      p <- p + geom_text_repel(
        aes(label = lettere, y = media_Valore + (SE + 0.5)),
        position = position_dodge(width = 0.7),
        size = 3.9, direction = "y",
        max.overlaps = Inf, segment.color = NA
      )
    } else {
      p <- p + geom_text(
        aes(label = lettere, y = media_Valore + (SE + 0.5)),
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



############################# TABELLA +  E - #########################################################################



df_tabella <- medie_parametro %>% 
  dplyr::select(!(c(media_Valore, SD, n, SE)))%>%
  arrange(factor(Parametro, levels = ord_par))  
#  dplyr::select(!(Sample_ID_pato))


#write_xlsx(df_tabella, "df_tabella_anova_separata.xlsx")

df_tabella_anova_separata <- read_excel("df_tabella_anova_separata.xlsx")%>% 
  dplyr::select(!(Sample_ID_pato))

df_wide <- df_tabella_anova_separata %>%
  pivot_wider(
    names_from = Combination,
    values_from = lettere
  ) %>% 
  dplyr::select(!c("NT + brodo di coltura dei lieviti", "NT + brodo di coltura dei batteri", "NT (bacche non ferite)"))
#dplyr::select(Parametro, Group, "yeast alone", "G. oxidans", "A. syzygii", "G. oxidans + A. syzygii" , "yeast + Gluconobacter", "yeast + Acetobacter",
#               "yeast + Gluconobacter + Acetobacter", everything())

library(dplyr)
library(stringr)
library(tibble)
library(openxlsx)

# ---- impostazioni ----
key_cols <- c("Parametro", "Group")
letter_cols <- setdiff(colnames(df_wide), key_cols)

# ---- helper: estrae lettere uniche ordinate ----
letters_set <- function(x) {
  if (is.na(x) || x == "") return(character(0))
  chars <- str_extract_all(tolower(as.character(x)), "[a-z]")[[1]]
  sort(unique(chars))
}

# ---- helper: media posizione alfabetica ----
mean_pos <- function(letters_vec) {
  if (length(letters_vec) == 0) return(NA_real_)
  mean(match(letters_vec, letters), na.rm = TRUE)
}

# ---- inizializza matrice simboli ----
sym_mat <- matrix(NA_character_, nrow = nrow(df_wide), ncol = length(letter_cols))
colnames(sym_mat) <- paste0(letter_cols, "_simbolo")

# ---- ciclo riga per riga ----
for (i in seq_len(nrow(df_wide))) {
  
  sets <- lapply(letter_cols, function(col) letters_set(df_wide[[col]][i]))
  mean_vals <- sapply(sets, mean_pos)
  
  if (!"yeast alone" %in% letter_cols) stop("Colonna 'yeast alone' non trovata in df_wide")
  ref_idx <- which(letter_cols == "yeast alone")
  ref_set <- sets[[ref_idx]]
  ref_mean <- mean_vals[ref_idx]
  
  # inizializza simboli
  row_syms <- rep(NA_character_, length(letter_cols))
  row_syms[ref_idx] <- "="
  
  # step 1: "=" per chi condivide lettere con yeast alone
  for (j in seq_along(sets)) {
    if (j != ref_idx) {
      inter <- tryCatch(length(intersect(ref_set, sets[[j]])) > 0, error = function(e) FALSE)
      if (isTRUE(inter)) row_syms[j] <- "="
    }
  }
  
  # step 2: "+" per chi non condivide e ha media < riferimento
  for (j in seq_along(sets)) {
    if (is.na(row_syms[j]) && !is.na(mean_vals[j]) && !is.na(ref_mean)) {
      inter <- tryCatch(length(intersect(ref_set, sets[[j]])) > 0, error = function(e) FALSE)
      if (!inter && mean_vals[j] < ref_mean) row_syms[j] <- "+"
    }
  }
  
  # step 3: "++" per chi non condivide con = o + e ha media < media dei "+"
  if (any(row_syms == "+", na.rm = TRUE)) {
    plus_sets <- sets[row_syms == "+"]
    plus_letters <- unique(unlist(plus_sets))
    plus_mean <- mean(mean_vals[row_syms == "+"], na.rm = TRUE)
    
    for (j in seq_along(sets)) {
      if (is.na(row_syms[j]) && !is.na(mean_vals[j])) {
        no_overlap <- tryCatch(
          length(intersect(sets[[j]], c(ref_set, plus_letters))) == 0,
          error = function(e) TRUE
        )
        if (no_overlap && mean_vals[j] < plus_mean) row_syms[j] <- "++"
      }
    }
  }
  
  # step 4: "-" per chi non condivide e ha media > riferimento
  for (j in seq_along(sets)) {
    if (is.na(row_syms[j]) && !is.na(mean_vals[j]) && !is.na(ref_mean)) {
      inter <- tryCatch(length(intersect(ref_set, sets[[j]])) > 0, error = function(e) FALSE)
      if (!inter && mean_vals[j] > ref_mean) row_syms[j] <- "-"
    }
  }
  
  sym_mat[i, ] <- row_syms
}

# ---- unisci i simboli al dataframe originale ----
df_wide_symbols <- bind_cols(df_wide, as_tibble(sym_mat))

# ---- COLORAZIONE EXCEL ----
wb <- createWorkbook()
addWorksheet(wb, "Simboli")
writeData(wb, "Simboli", df_wide_symbols)

symbol_cols <- grep("_simbolo$", names(df_wide_symbols), value = TRUE)

# Stili
style_eq   <- createStyle(fontColour = "white", fgFill = "lightblue", halign = "center")   # blu "="
style_plus <- createStyle(fontColour = "black", fgFill = "lightyellow", halign = "center")   # giallo "+"
style_plus2<- createStyle(fontColour = "black", fgFill = "sandybrown", halign = "center")   # arancione "++"
style_minus<- createStyle(fontColour = "white", fgFill = "lightcoral", halign = "center")   # rosso "-"

# Applica stili cella per cella
for (r in 1:nrow(df_wide_symbols)) {
  for (cname in symbol_cols) {
    c <- which(names(df_wide_symbols) == cname)
    val <- as.character(df_wide_symbols[r, cname])
    style <- switch(val,
                    "="  = style_eq,
                    "+"  = style_plus,
                    "++" = style_plus2,
                    "-"  = style_minus,
                    NULL)
    if (!is.null(style)) {
      addStyle(wb, "Simboli", style, rows = r + 1, cols = c, gridExpand = FALSE, stack = TRUE)
    }
  }
}

saveWorkbook(wb, "df_simboli_colorati.xlsx", overwrite = TRUE)



df_tabella_medie <- medie_parametro %>% 
  dplyr::select(!(c(lettere, SD, n, SE)))%>%
  arrange(factor(Parametro, levels = ord_par)) %>%  
  dplyr::select(!(Sample_ID_pato))

df_tabella_medie$Combination <- df_tabella_anova_separata$Combination

df_wide_medie <- df_tabella_medie %>%
  pivot_wider(
    names_from = Combination,
    values_from = media_Valore) 

write_xlsx(df_wide_medie, "df_wide_medie.xlsx")
