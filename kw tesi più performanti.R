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
Df <- Df %>% filter(Tesi %in% c("1", "3"))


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
jbc <- kruskal(Df$day10, Df$Micro, group = TRUE, alpha = 0.05)


letters_df <- as.data.frame(jbc$groups)
letters_df$Micro <- rownames(letters_df)
rownames(letters_df) <- NULL
medie_se <- medie_se %>% 
  left_join(letters_df, by = "Micro")

medie_se$AdditiveGroup <- as.factor(medie_se$AdditiveGroup)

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
      TRUE ~ "10"  
    )
  )
medie_se$Group <- as.factor(medie_se$Group)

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
  geom_text(aes(label = medie_se$groups, y = Media_day10 + 0.17),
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
 
