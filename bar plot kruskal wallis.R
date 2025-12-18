#install.packages("agricolae")
#install.packages("patchwork")
#install.packages("rstatix")
#install.packages("FSA")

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
levels(Df$Micro)[levels(Df$Micro) == "10"] <- "Gluconobacter oxydans"
levels(Df$Micro)[levels(Df$Micro) == "11"] <- "Acetobacter syzygii"
levels(Df$Micro)[levels(Df$Micro) == "10+11"] <- "Acetobacter syzygii + Gluconobacter oxydans"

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
      TRUE ~ "10"  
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


j10 <- kruskal(Df$day10, Df$Micro, group = TRUE, alpha = 0.05)
t10<- kruskal(Df$day10, Df$Tesi, group = TRUE, alpha = 0.05)


letters_df <- j10$groups
letters_df$Micro <- rownames(letters_df)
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

p <- ggplot(medie_se, aes(Group, Media_day10, fill = AdditiveGroup))+ 
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7)+
  geom_errorbar(aes(x= Group, ymin = Media_day10 - SE_day10,
                    ymax = Media_day10 + SE_day10),
                width = 0.3,  position = position_dodge(width = 0.8))+ theme_minimal()+
  geom_text( aes(x = Group, y = Media_day10+0.17), label = medie_se$groups, size = 3.9,
             position = position_dodge(width = 0.8))+
  labs(x = "Microorganism combination", y = "Average disease severity at day 10")+
  theme(
    axis.title.x = element_text(margin = margin(t = 15)),  # push X title down by 15 pts
    axis.title.y = element_text(margin = margin(r = 15)),  # push Y title left by 15 pts
    axis.text.x = element_text(angle = 30, vjust = 0.9, hjust = 1, margin = margin(t = 10)))+
  scale_fill_brewer(palette = "Set1")

p

p_values <- Df %>% dunn_test(day10 ~ Tesi, p.adjust.method = "bonferroni")

res.kruskal <- Df %>% kruskal_test(day10 ~ Tesi) 
res.kruskal


















