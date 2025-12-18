library(readxl)
library(tidyr)
library(dplyr)
library(writexl)

# 1. Leggi il file Excel
df <- read_excel("Fedele_completo.xlsx", sheet = 2)


df_sorted <- df %>%
  arrange(as.numeric(`#`))


output_sorted <- read_excel("output_sorted.xlsx", sheet = 1)

df_ordinato <- output_sorted %>%
  mutate(
    gruppo = ifelse(grepl("^fed_2_", Tesi), 1, 0),                 # 0 per fed_, 1 per fed_2_
    numero = as.numeric(sub(".*_(\\d+)$", "\\1", Tesi))            # estrai il numero finale
  ) %>%
  arrange(gruppo, numero)

df_ordinato_sorted <- df_ordinato %>%
  arrange(as.numeric(`#`))

write_xlsx(df_ordinato_sorted, "file_picchi_ordinato.xlsx")
