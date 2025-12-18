library(FSA)
library(readxl)
library(tidyr)
library(dplyr)
library(writexl)
library(ggplot2)
library(agricolae)
library(patchwork)
library(rstatix)

Df <-  read_excel("dati_marciume_completo.xlsx", sheet = 3)
Df <- Df %>% select(!(Replica)) %>% arrange(Tesi, Micro)
Df$Micro <- as.factor(Df$Micro)
levels(Df$Micro)[levels(Df$Micro) == "10"] <- "Acetobacter syzygii"
levels(Df$Micro)[levels(Df$Micro) == "11"] <- "Gluconobacter oxydans"
levels(Df$Micro)[levels(Df$Micro) == "10+11"] <- "Acetobacter syzygii + Gluconobacter oxydans"

Df <- Df %>%
  mutate(
    Group = case_when(
      grepl("^1(\\+|$)", Micro) ~ "1",
      grepl("^2(\\+|$)", Micro) ~ "2",
      grepl("^3(\\+|$)", Micro) ~ "3",
      grepl("^4(\\+|$)", Micro) ~ "4",
      grepl("^5(\\+|$)", Micro) ~ "5",
      grepl("^6(\\+|$)", Micro) ~ "6",
      grepl("^7(\\+|$)", Micro) ~ "7",
      grepl("^8(\\+|$)", Micro) ~ "8",
      grepl("^9(\\+|$)", Micro) ~ "9",
      grepl("NT", Micro) ~ "NT",
      TRUE ~ "10"
    )
  )
Df$Group <- as.factor(Df$Group)


medie_se <- Df %>%
  group_by(Tesi ,Micro) %>%
  summarise(
    Media_day4  = mean(day4, na.rm = TRUE),
    SE_day4     = sd(day4, na.rm = TRUE) / sqrt(81),
    
    Media_day7  = mean(day7, na.rm = TRUE),
    SE_day7     = sd(day7, na.rm = TRUE) / sqrt(81),
    
    Media_day10 = mean(day10, na.rm = TRUE),
    SE_day10    = sd(day10, na.rm = TRUE) / sqrt(81)
  )

medie_se <- medie_se %>%
  mutate(
    Group = case_when(
      grepl("^1(\\+|$)", Micro) ~ "1",
      grepl("^2(\\+|$)", Micro) ~ "2",
      grepl("^3(\\+|$)", Micro) ~ "3",
      grepl("^4(\\+|$)", Micro) ~ "4",
      grepl("^5(\\+|$)", Micro) ~ "5",
      grepl("^6(\\+|$)", Micro) ~ "6",
      grepl("^7(\\+|$)", Micro) ~ "7",
      grepl("^8(\\+|$)", Micro) ~ "8",
      grepl("^9(\\+|$)", Micro) ~ "9",
      grepl("NT", Micro) ~ "NT",
      TRUE ~ as.character(Micro) 
    )
  )
medie_se$Group <- as.factor(medie_se$Group)


medie_se <- medie_se %>%
  mutate(
    Micro = factor(Micro),
    AdditiveGroup = case_when(
      grepl("\\+10\\+11", Micro) ~ "yeast + Acetobacter + Gluconobacter",
      grepl("\\+10", Micro) ~ "yeast + Gluconobacter",
      grepl("\\+11", Micro) ~ "yeast + Acetobacter",
      grepl("NT", Micro) ~ "NT",
      grepl("bacter", Micro) ~ "bacteria alone",
      TRUE ~ "yeasts alone"
    )
  )

letters_vec <- c()

for (g in unique(Df$Group)) {
  sub_df <- Df[Df$Group == g, ]
  tesi_levels <- unique(sub_df$Tesi)
  sub_df$Tesi <- as.factor(sub_df$Tesi)
  
  # Check if Kruskal-Wallis is valid
  if (length(tesi_levels) >= 2 && all(table(sub_df$Tesi) > 1)) {
    result <- tryCatch({
      kruskal(sub_df$day10, sub_df$Tesi, group = TRUE)
    }, error = function(e) NULL)
    
    if (!is.null(result)) {
      group_letters <- result$groups
      for (i in seq_len(nrow(group_letters))) {
        label <- paste(g, rownames(group_letters)[i], sep = "_")
        letters_vec[label] <- group_letters$groups[i]
      }
    } else {
      for (t in levels(sub_df$Tesi)) {
        label <- paste(g, t, sep = "_")
        letters_vec[label] <- "a"
      }
    }
    
  } else {
    for (t in levels(sub_df$Tesi)) {
      label <- paste(g, t, sep = "_")
      letters_vec[label] <- "a"
    }
  }
}


# Result: named character vector
print(letters_vec)
letters_df <- as.data.frame(letters_vec)
letters_df$Micro <- c("1+10+11", "1+10", "1+11","1", "2+10", "2+10+11", "2+11","2", "3+10+11", "3+10", "3+11","3","4+10+11", "4+10", "4+11",
                      "4", "5+10+11", "5+10", "5+11","5", "6+10", "6+10+11", "6+11","6",  "7+10", "7+10+11", "7+11","7", 
                      "8+10+11", "8+10", "8+11","8","9+10", "9+10+11", "9+11","9","Acetobacter syzygii","Gluconobacter oxydans",
                      "Acetobacter syzygii + Gluconobacter oxydans", "NT Y", "NT AAB", "NT")
rownames(letters_df) <- NULL
medie_se <- medie_se %>% 
  left_join(letters_df, by = "Micro")


medie_se$AdditiveGroup <- as.factor(medie_se$AdditiveGroup)
medie_se <- medie_se %>%
  mutate(
    Group = factor(Group),
    Group = case_when(
      grepl("\\b1\\b", Group) ~ "C. zemplinina",
      grepl("2", Group) ~ "M. pulcherrima",
      grepl("3", Group) ~ "H. uvarum",
      grepl("4", Group) ~ "P. terricola",
      grepl("5", Group) ~ "Z. hellenicus",
      grepl("6", Group) ~ "P. occidentalis",
      grepl("7", Group) ~ "Z. bailii",
      grepl("8", Group) ~ "S. vini",
      grepl("9", Group) ~ "T. delbrueckii",
      TRUE ~ as.character(Micro)
    )
  )
medie_se$Group <- factor(medie_se$Group, levels = c("C. zemplinina", "M. pulcherrima", "H. uvarum",
                                                    "P. terricola", "Z. hellenicus", "P. occidentalis",
                                                    "Z. bailii", "S. vini", "T. delbrueckii",
                                                    "Acetobacter syzygii", "Gluconobacter oxydans",
                                                    "Acetobacter syzygii + Gluconobacter oxydans",
                                                    "NT Y", "NT AAB", "NT"))

p <- ggplot(medie_se, aes(x = Group, y = Media_day10, group = Micro, fill = AdditiveGroup)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = Media_day10 - SE_day10, ymax = Media_day10 + SE_day10),
                position = position_dodge(width = 0.8), width = 0.3) +
  geom_text(aes(label = medie_se$letters_vec, y = Media_day10 + 0.17),
            position = position_dodge(width = 0.8), size = 5) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  labs(x = "Microorganism combination", y = "Average disease severity at day 10")+
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),  # push X title down by 15 pts
    axis.title.y = element_text(margin = margin(r = 15)),  # push Y title left by 15 pts
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, margin = margin(t = 10)))+
  scale_fill_brewer(palette = "Set1")

p
