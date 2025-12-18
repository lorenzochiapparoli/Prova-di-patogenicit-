#install.packages("gtools")  
#install.packages("writexl")
library(dplyr)
library(gtools)

# Definire i numeri disponibili
numeri <- 0:10

# Generare tutte le combinazioni con ripetizione di lunghezza 5
combinazioni <- combinations(n = length(numeri), r = 5, v = numeri, repeats.allowed = TRUE)
combinazioni_df <- as.data.frame(combinazioni) %>% 
  mutate(Tesi_infette = V1 + V2 + V3 + V4 + V5) %>% 
  arrange(desc(Tesi_infette))


library(writexl)

# Esporta le combinazioni in un file Excel
write_xlsx(combinazioni_df, "calcolo campioni grappoli.xlsx")
