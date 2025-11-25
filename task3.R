library(WDI)
library(dplyr)
library(readr)
library(zoo)
library(corrplot)
library(factoextra)
library(ggplot2)


# STEP 1. завантаження даних
indicators_list <- c(
  gdp_per_capita = "NY.GDP.PCAP.PP.KD",
  life_expectancy = "SP.DYN.LE00.IN",
  infant_mortality = "SP.DYN.IMRT.IN",
  school_tertiary = "SE.TER.ENRR",
  unemployment = "SL.UEM.TOTL.ZS",
  homicides = "VC.IHR.PSRC.P5"
)

# завантаження даних з WDI
wdi_data <- WDI(
  country = "all", 
  indicator = indicators_list, 
  start = 2005, 
  end = 2022, 
  extra = TRUE 
)

wdi_clean <- wdi_data %>%
  filter(region != "Aggregates") %>%
  select(iso3c, country, year, 
         gdp_per_capita, life_expectancy, infant_mortality, 
         school_tertiary, unemployment, homicides)

# завантаження CO2 через ourworldindatа
co2_url <- "https://ourworldindata.org/grapher/co2-emissions-per-capita.csv?v=1&csvType=full&useColumnShortNames=true"

co2_raw <- read_csv(co2_url, show_col_types = FALSE)

co2_clean <- co2_raw %>%
  select(Code, Year, `emissions_total_per_capita`) %>%
  rename(iso3c = Code, year = Year, co2_emissions = `emissions_total_per_capita`) %>%
  filter(year >= 2005, year <= 2022)

# завантаження Освіти через ourworldindatа
edu_url <- "https://ourworldindata.org/grapher/average-years-of-schooling.csv?v=1&csvType=full&useColumnShortNames=true"

education_raw <- read_csv(edu_url, show_col_types = FALSE)

education_clean <- education_raw %>%
  select(Code, Year, mys__sex_total) %>%
  rename(iso3c = Code, year = Year, mean_years_schooling = mys__sex_total) %>%
  filter(year >= 2005, year <= 2022)

# об'єднання всіх даних
df_raw <- wdi_clean %>%
  left_join(co2_clean,      by = c("iso3c", "year")) %>%
  left_join(education_clean, by = c("iso3c", "year"))

# збереження сирих даних
write.csv(df_raw, "raw_data.csv", row.names = FALSE)


# STEP 2. обробка пропусків
indicator_vars <- c(names(indicators_list), "co2_emissions", "mean_years_schooling")

# функція інтерполяції
impute_time <- function(x, years) {
  if(sum(!is.na(x)) >= 2) na.approx(x, x=years, na.rm=FALSE) else x
}

df_imputed <- df_raw %>%
  arrange(iso3c, year) %>%
  group_by(iso3c) %>%
  mutate(across(all_of(indicator_vars), ~ impute_time(., year))) %>% # 1. по часу
  ungroup() %>%
  group_by(year) %>%
  mutate(across(all_of(indicator_vars), ~ ifelse(is.na(.), median(., na.rm=TRUE), .))) %>% # 2. медіана року
  ungroup() %>%
  filter(complete.cases(select(., all_of(indicator_vars)))) # видаляємо, якщо зовсім нічого не допомогло

write.csv(df_imputed, "imputed_data.csv", row.names = FALSE)

# STEP 3. багатовимірний аналіз
indicators_only <- df_imputed %>% select(all_of(indicator_vars))

# перевірка на викиди (Boxplot)
boxplot(scale(indicators_only),
        las  = 2,
        main = "Перевірка на викиди (стандартизовані індикатори)",
        ylab = "Z-score")

# кореляційна матриця
cor_matrix <- cor(indicators_only, use = "pairwise.complete.obs")

corrplot(cor_matrix,
         method = "color",
         type   = "upper",
         order  = "hclust",
         addCoef.col = "black",
         tl.col      = "black",
         tl.cex      = 0.8,
         number.cex  = 0.7,
         diag        = FALSE,
         title       = "Кореляційна матриця індикаторів",
         mar         = c(0,0,2,0))

# PCA
pca_res <- prcomp(indicators_only, scale. = TRUE)

fviz_eig(pca_res,
         addlabels = TRUE,
         ylim      = c(0, 60),
         main      = "Scree Plot: частка поясненої дисперсії")

fviz_pca_var(pca_res,
             col.var = "contrib",
             repel   = TRUE,
             title   = "PCA Biplot: внесок індикаторів")

# STEP 4. нормалізація та агрегація

# визначення напрямків
pos_cols <- c("gdp_per_capita", "life_expectancy", "school_tertiary", "mean_years_schooling")
neg_cols <- c("infant_mortality", "unemployment", "homicides", "co2_emissions")

# функції Min-Max
norm_pos <- function(x) { (x - min(x)) / (max(x) - min(x)) }
norm_neg <- function(x) { (max(x) - x) / (max(x) - min(x)) }

df_final <- df_imputed %>%
  # нормалізація
  mutate(across(all_of(pos_cols), norm_pos)) %>%
  mutate(across(all_of(neg_cols), norm_neg)) %>%
  # агрегація
  rowwise() %>%
  mutate(
    Index_Score = mean(c_across(all_of(indicator_vars))),
    Index_0_100 = round(Index_Score * 100, 2)
  ) %>%
  ungroup() %>%
  arrange(desc(Index_0_100))

write.csv(df_final, "final_model_data", row.names = FALSE)

# STEP 5. візуалізація результатів

# беремо останній доступний рік
latest_year <- max(df_final$year, na.rm = TRUE)

plot_data <- df_final %>% filter(year == latest_year)

# Топ-15 та Bottom-15 країн
top_bottom <- rbind(
  head(plot_data %>% arrange(desc(Index_0_100)), 15),
  tail(plot_data %>% arrange(desc(Index_0_100)), 15)
)

p_rank <- ggplot(top_bottom,
                 aes(x = reorder(country, Index_0_100),
                     y = Index_0_100,
                     fill = Index_0_100)) +
  geom_col() +
  coord_flip() +
  scale_fill_gradient(low = "red", high = "green") +
  labs(
    title    = paste("Індекс якості життя,", latest_year),
    subtitle = "Топ-15 та антитоп-15 країн",
    y        = "Індекс (0–100)",
    x        = NULL,
    fill     = "Індекс"
  ) +
  theme_minimal(base_size = 12)

print(p_rank)

cat("\nОпис результатів для", latest_year, "року\n")

cat("\n1) Загальна статистика індексу (0–100):\n")
print(summary(plot_data$Index_0_100))

cat("\n2) Топ-10 країн за індексом якості життя:\n")
print(
  plot_data %>%
    arrange(desc(Index_0_100)) %>%
    select(country, Index_0_100) %>%
    head(10)
)

cat("\n3) Антитоп-10 країн (найнижчі значення індексу):\n")
print(
  plot_data %>%
    arrange(Index_0_100) %>%
    select(country, Index_0_100) %>%
    head(10)
)

cat("\n4) Країна-лідер:\n")
leader <- plot_data %>% arrange(desc(Index_0_100)) %>% slice(1)
print(leader %>% select(country, Index_0_100))

cat("\n5) Країна-аутсайдер:\n")
loser <- plot_data %>% arrange(Index_0_100) %>% slice(1)
print(loser %>% select(country, Index_0_100))