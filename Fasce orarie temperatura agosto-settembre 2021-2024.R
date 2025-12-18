#install.packages(c("readxl", "dplyr", "ggplot2"))
library(readxl)
library(dplyr)
library(ggplot2)

Df_temp2021 <- read_excel("C:/Users/lorenzo.chiapparoli/Downloads/dati meteo all.xlsx", sheet = 1)
Df_temp2021 <- Df_temp2021 %>% mutate(hour = format(as.POSIXct(Data, format="%Y-%m-%d %H:%M"), "%H") %>% as.numeric())

df_20_2_21 <- Df_temp2021 %>% filter(hour >= 20 | hour <= 2) %>% select(`Temperatura Oraria (°C)`) %>% unlist
df_3_7_21 <- Df_temp2021 %>% filter(hour >= 3 & hour <= 7)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_8_13_21 <- Df_temp2021 %>% filter(hour >= 8 & hour <= 13)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_14_19_21 <- Df_temp2021 %>% filter(hour >= 14 & hour <= 19)%>% select(`Temperatura Oraria (°C)`)%>% unlist

media_temp2021 <- c(mean(df_20_2_21), mean(df_3_7_21), mean(df_8_13_21), mean(df_14_19_21))

######################################################################################################################

Df_temp2022 <- read_excel("C:/Users/lorenzo.chiapparoli/Downloads/dati meteo all.xlsx", sheet = 2)
Df_temp2022 <- Df_temp2022 %>% mutate(hour = format(as.POSIXct(Data, format="%Y-%m-%d %H:%M"), "%H") %>% as.numeric())

df_20_2_22 <- Df_temp2022 %>% filter(hour >= 20 | hour <= 2) %>% select(`Temperatura Oraria (°C)`) %>% unlist
df_3_7_22 <- Df_temp2022 %>% filter(hour >= 3 & hour <= 7)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_8_13_22 <- Df_temp2022 %>% filter(hour >= 8 & hour <= 13)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_14_19_22 <- Df_temp2022 %>% filter(hour >= 14 & hour <= 19)%>% select(`Temperatura Oraria (°C)`)%>% unlist

media_temp2022 <- c(mean(df_20_2_22), mean(df_3_7_22), mean(df_8_13_22), mean(df_14_19_22))

#####################################################################################################################

Df_temp2023 <- read_excel("C:/Users/lorenzo.chiapparoli/Downloads/dati meteo all.xlsx", sheet = 3)
Df_temp2023 <- Df_temp2023 %>% mutate(hour = format(as.POSIXct(Data, format="%Y-%m-%d %H:%M"), "%H") %>% as.numeric())

df_20_2_23 <- Df_temp2023 %>% filter(hour >= 20 | hour <= 2) %>% select(`Temperatura Oraria (°C)`) %>% unlist
df_3_7_23 <- Df_temp2023 %>% filter(hour >= 3 & hour <= 7)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_8_13_23 <- Df_temp2023 %>% filter(hour >= 8 & hour <= 13)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_14_19_23 <- Df_temp2023 %>% filter(hour >= 14 & hour <= 19)%>% select(`Temperatura Oraria (°C)`)%>% unlist

media_temp2023 <- c(mean(df_20_2_23), mean(df_3_7_23), mean(df_8_13_23), mean(df_14_19_23))

#######################################################################################################################

Df_temp2024 <- read_excel("C:/Users/lorenzo.chiapparoli/Downloads/dati meteo all.xlsx", sheet = 4)
Df_temp2024 <- Df_temp2024 %>% mutate(hour = format(as.POSIXct(Data, format="%Y-%m-%d %H:%M"), "%H") %>% as.numeric())

df_20_2_24 <- Df_temp2024 %>% filter(hour >= 20 | hour <= 2) %>% select(`Temperatura Oraria (°C)`) %>% unlist
df_3_7_24 <- Df_temp2024 %>% filter(hour >= 3 & hour <= 7)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_8_13_24 <- Df_temp2024 %>% filter(hour >= 8 & hour <= 13)%>% select(`Temperatura Oraria (°C)`)%>% unlist
df_14_19_24 <- Df_temp2024 %>% filter(hour >= 14 & hour <= 19)%>% select(`Temperatura Oraria (°C)`)%>% unlist

media_temp2024 <- c(mean(df_20_2_24), mean(df_3_7_24), mean(df_8_13_24), mean(df_14_19_24))


media_final <- c()

for (i in length(media_temp2021)) {
  
  media_final[i] <- mean(c(media_temp2021[i], media_temp2022[i], media_temp2023[i], media_temp2024[i]))
  
}
