library(tidyverse)
library(corrplot)

set.seed(42)

countries <- paste0("Country_", 1:50)
years <- 2009:2023

data <- expand.grid(Country = countries, Year = years)

data <- data %>%
  mutate(
    Press_Freedom = runif(n(), 10, 100),
    Education_Level = runif(n(), 20, 90),
    Internet_Usage = runif(n(), 30, 99),
    Corruption_Index = runif(n(), 1, 10),
    GDP_Per_Capita = runif(n(), 2000, 60000),
    Political_Stability = runif(n(), -2.5, 2.5)
  )

data[sample(1:nrow(data), 75), "Education_Level"] <- NA
data[sample(1:nrow(data), 75), "GDP_Per_Capita"] <- NA

write.csv(data, "raw_data_media_literacy.csv", row.names = FALSE)

data_clean <- data %>%
  group_by(Country) %>%
  mutate(
    Education_Level = ifelse(is.na(Education_Level), mean(Education_Level, na.rm = TRUE), Education_Level),
    GDP_Per_Capita = ifelse(is.na(GDP_Per_Capita), mean(GDP_Per_Capita, na.rm = TRUE), GDP_Per_Capita)
  ) %>%
  ungroup()

numeric_data <- data_clean %>% select(-Country, -Year)
cor_matrix <- cor(numeric_data)

png("correlation_plot.png")
corrplot(cor_matrix, method = "circle", type = "upper", tl.col = "black")
dev.off()

normalize <- function(x) {
  return ((x - min(x)) / (max(x) - min(x)))
}

data_norm <- data_clean %>%
  mutate(
    Press_Freedom_Norm = normalize(Press_Freedom),
    Education_Norm = normalize(Education_Level),
    Internet_Norm = normalize(Internet_Usage),
    Corruption_Norm = normalize(Corruption_Index),
    GDP_Norm = normalize(GDP_Per_Capita),
    Stability_Norm = normalize(Political_Stability)
  )

data_final <- data_norm %>%
  mutate(
    Media_Literacy_Index = (Press_Freedom_Norm + 
                              Education_Norm + 
                              Internet_Norm + 
                              Corruption_Norm + 
                              GDP_Norm + 
                              Stability_Norm) / 6
  ) %>%
  arrange(desc(Media_Literacy_Index))

write.csv(data_final, "processed_data_results.csv", row.names = FALSE)

print(head(data_final))