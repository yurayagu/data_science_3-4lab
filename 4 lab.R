library(tidyverse)
library(ggplot2)

set.seed(42)

# ЧАСТИНА 1: ГЕНЕРАЦІЯ ДАНИХ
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

# Функція нормалізації
normalize <- function(x) { return ((x - min(x)) / (max(x) - min(x))) }

data_norm <- data %>%
  group_by(Country) %>%
  mutate(across(c(Press_Freedom, Education_Level, Internet_Usage, Corruption_Index, GDP_Per_Capita, Political_Stability), 
                ~ ifelse(is.na(.), mean(., na.rm=TRUE), .))) %>%
  ungroup() %>%
  mutate(
    Press_Norm = normalize(Press_Freedom),
    Edu_Norm = normalize(Education_Level),
    Net_Norm = normalize(Internet_Usage),
    Corr_Norm = normalize(Corruption_Index),
    GDP_Norm = normalize(GDP_Per_Capita),
    Stab_Norm = normalize(Political_Stability)
  )

# ЧАСТИНА 2: РОЗРАХУНОК МОДЕЛЕЙ (Чутливість)

# Модель 1: Рівні ваги (Базова)
data_final <- data_norm %>%
  mutate(
    Index_Base = (Press_Norm + Edu_Norm + Net_Norm + Corr_Norm + GDP_Norm + Stab_Norm) / 6
  )

# Модель 2: Змінені ваги (Альтернативна)
# Припустимо, що Свобода преси і Освіта важливіші (вага 0.3), а решта менш важливі (0.1)
data_final <- data_final %>%
  mutate(
    Index_Weighted = (Press_Norm * 0.3 + Edu_Norm * 0.3 + 
                        Net_Norm * 0.1 + Corr_Norm * 0.1 + 
                        GDP_Norm * 0.1 + Stab_Norm * 0.1)
  )

# ЧАСТИНА 3: АНАЛІЗ ЧУТЛИВОСТІ
# Порівнюємо ранги країн у 2023 році за двома моделями
sensitivity_check <- data_final %>%
  filter(Year == 2023) %>%
  mutate(
    Rank_Base = rank(-Index_Base),
    Rank_Weighted = rank(-Index_Weighted),
    Rank_Diff = abs(Rank_Base - Rank_Weighted)
  )

# Рахуємо кореляцію Спірмена між рангами (наскільки стійка модель)
spearman_corr <- cor(sensitivity_check$Rank_Base, sensitivity_check$Rank_Weighted, method = "spearman")
print(paste("Кореляція рангів (Стійкість моделі):", round(spearman_corr, 4)))

# Зберігаємо результати аналізу
write.csv(sensitivity_check, "sensitivity_analysis.csv", row.names = FALSE)

# ЧАСТИНА 4: ВІЗУАЛІЗАЦІЯ (ДАШБОРД)

# Графік 1: Топ-10 країн (Bar Chart)
top10 <- sensitivity_check %>% arrange(Rank_Base) %>% head(10)
p1 <- ggplot(top10, aes(x = reorder(Country, Index_Base), y = Index_Base, fill = Index_Base)) +
  geom_col() +
  coord_flip() +
  labs(title = "Топ-10 Країн за рівнем медіаграмотності (2023)", x = "Країна", y = "Індекс") +
  theme_minimal()
ggsave("dashboard_plot_1_top10.png", p1)

# Графік 2: Залежність Індексу від ВВП (Scatter Plot)
p2 <- ggplot(sensitivity_check, aes(x = GDP_Per_Capita, y = Index_Base)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Кореляція: ВВП vs Медіаграмотність", x = "ВВП на душу населення", y = "Індекс") +
  theme_minimal()
ggsave("dashboard_plot_2_scatter.png", p2)

# Графік 3: Порівняння моделей (Line Plot для топ-5)
top5_names <- top10$Country[1:5]
trends <- data_final %>% filter(Country %in% top5_names)
p3 <- ggplot(trends, aes(x = Year, y = Index_Base, color = Country)) +
  geom_line(size = 1.2) +
  labs(title = "Динаміка індексу за 15 років (Топ-5 країн)", x = "Рік", y = "Індекс") +
  theme_minimal()
ggsave("dashboard_plot_3_trends.png", p3)

print("Графіки збережено! Аналіз завершено.")