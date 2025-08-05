library(scales)
library(tidyverse)

cleanHouseData = read_csv("Cleaned Data/cleanHousePrices.csv")


fences = cleanHouseData %>%
  group_by(County) %>%
  summarise(
    Q1 = quantile(Price, 0.25, na.rm=TRUE),
    Q3 = quantile(Price, 0.75, na.rm=TRUE),
    IQR = Q3 - Q1,
    lower_fence = Q1 - 1.5 * IQR,
    upper_fence = Q3 + 1.5 * IQR
  )

cleanHouse = cleanHouseData %>% 
  left_join(fences, by= "County") %>% 
  mutate(
    is_outlier = (Price < lower_fence) | (Price > upper_fence)
  ) %>% 
  filter(!is_outlier)



# plotting

#South Yorkshire
southHousePrice = cleanHouse %>% 
  filter(County == "SOUTH YORKSHIRE") %>% 
  group_by(District)


ggplot(southHousePrice, aes(x = reorder(District, Price), y = Price, fill = District)) +
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "House Price Distribution by District of South Yorkshire",
    x = "District",
    y = "Price"
  )  +
  scale_y_continuous(breaks = seq(0, max(southHousePrice$Price, na.rm = TRUE), by = 50000), labels = scales::comma)+
  theme_minimal() +
  coord_cartesian(ylim = c(
    quantile(southHousePrice$Price, 0.05, na.rm = TRUE),
    quantile(southHousePrice$Price, 0.95, na.rm = TRUE)
  ))


#West Yorkshire
westHousePrice = cleanHouse %>% 
  filter(County == "WEST YORKSHIRE") %>% 
  group_by(District)


ggplot(westHousePrice, aes(x = reorder(District, Price), y = Price, fill = District)) +
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "House Price Distribution by District of WEST Yorkshire",
    x = "District",
    y = "Price"
  )  +
  scale_y_continuous(breaks = seq(0, max(westHousePrice$Price, na.rm = TRUE), by = 50000), labels = scales::comma)+
  theme_minimal() +
  coord_cartesian(ylim = c(
    quantile(westHousePrice$Price, 0.05, na.rm = TRUE),
    quantile(westHousePrice$Price, 0.95, na.rm = TRUE)
  ))


yearWisePrice = cleanHouse %>% 
  group_by(County,Year, District) %>% 
  summarise(avg = mean(Price, na.rm = TRUE))

ggplot(yearWisePrice, aes(x = Year, y = avg, color = District)) + 
  geom_line(linewidth = 1.2) + 
  geom_point(size = 2, alpha = 0.7) + 
  facet_wrap(~ County, scales = "free_y") +  # separate plots for each county
  theme_minimal() + 
  labs(title = "Average House Prices by District (2021–2024)",
       x = "Year",
       y = "Average Price",
       color = "District") +
  scale_y_continuous(labels = comma)

