setwd("C:/Users/Gebruiker/Downloads/Thesis data")

Data_round1 <- read.table(
  file="Cleaned_data_round1.csv",
  header = TRUE,
  sep = ","
)

# Laad benodigde packages
library(ggplot2)
library(dplyr)

Data_round1 <- Data_round1 %>% 
  group_by(Round.Order, TABLE, ROW, COL) %>%
  mutate(PSII = (Fm_Lss - Ft_Lss) / Fm_Lss)

# Filter de data voor een specifieke round.order en phenotype
Data_lowP <- Data_round1 %>%
  filter(Round.Order == "85", TREATMENT == "LP") 
Data_lowPFvFm <- Data_round1 %>%
  filter(Round.Order == "87", TREATMENT == "LP") 

Data_C <- Data_round1 %>%
  filter(Round.Order == "85", TREATMENT == "C")

install.packages("corrplot")
library(corrplot)  

Data_lowP <- Data_lowP %>%
  select(Size, NPQ, TABLE, ROW, COL, Plant.Name, LK_ID, PSII)
Data_lowPFvFm <- Data_lowPFvFm %>%
  select(FvFm, TABLE, ROW, COL, Plant.Name, LK_ID)

combined_df <- merge(Data_lowP, Data_lowPFvFm, by = c("LK_ID", "TABLE", "ROW", "COL", "Plant.Name"))

selected <- combined_df[, c("Size", "FvFm", "NPQ", "PSII")]

selected <- selected %>%
  rename(PLA = Size)
selected <- selected %>%
  rename(ΦPSII = PSII)

# Spearman correlatie
cor_matrix <- cor(selected, method = "spearman")
corrplot(cor_matrix, method = "color", type = "upper",
         tl.col = "black", tl.srt = 45, addCoef.col = "black")

# Functie om p-waarden matrix te berekenen en om te zetten naar een dataframe
cor_pmat_df <- function(df, method = "spearman") {
  var_names <- colnames(df)
  results <- data.frame(Var1 = character(), Var2 = character(), p_value = numeric(), stringsAsFactors = FALSE)
  
  for (i in 1:(length(var_names) - 1)) {
    for (j in (i + 1):length(var_names)) {
      test <- cor.test(df[[i]], df[[j]], method = method)
      results <- rbind(results, data.frame(
        Var1 = var_names[i],
        Var2 = var_names[j],
        p_value = test$p.value
      ))
    }
  }
  return(results)
}

# Gebruik de functie op je geselecteerde data
p_values_df <- cor_pmat_df(selected)
