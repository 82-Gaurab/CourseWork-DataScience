
bandwidthData = read_csv("Cleaned Data/cleanBroadBand.csv")

#West Yorkshire
westYorkData = bandwidthData %>% 
  filter(tolower(County) == "west yorkshire") %>% 
  group_by(District)

ggplot(westYorkData, aes(x = reorder(District, -`Average download speed (Mbit/s)`), y = `Average download speed (Mbit/s)`, fill = District))+
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "Average Download Speed by District of WEST Yorkshire",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme_minimal()


#barchart

west_yorks_clean <- westYorkData %>%
  filter(!is.na(`Average download speed (Mbit/s)`), 
         is.finite(`Average download speed (Mbit/s)`))

ggplot(west_yorks_clean, aes(x = reorder(Town, `Average download speed (Mbit/s)`), y = `Average download speed (Mbit/s)`)) +
  geom_bar(stat = "identity", fill = "#1f77b4", alpha = 0.8) +
  coord_flip() +
  labs(title = "Average Download Speeds by Town of West Yorkshire",
       x = "Town",
       y = "Download Speed (Mbps)") +
  theme_minimal() +
  scale_y_continuous(labels = comma)


#South Yorkshire
southYorkData = bandwidthData %>% 
  filter(tolower(County) == "south yorkshire") %>% 
  group_by(District)

ggplot(southYorkData, aes(x = reorder(District, -`Average download speed (Mbit/s)`), y = `Average download speed (Mbit/s)`, fill = District))+
  geom_boxplot(outlier.size = 1) +
  labs(
    title = "Average Download Speed by District of SOUTH Yorkshire",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme_minimal()

#barchart

south_yorks_clean <- southYorkData %>%
  filter(!is.na(`Average download speed (Mbit/s)`), 
         is.finite(`Average download speed (Mbit/s)`))

ggplot(south_yorks_clean, aes(x = reorder(Town, `Average download speed (Mbit/s)`), y = `Average download speed (Mbit/s)`)) +
  geom_bar(stat = "identity", fill = "#1f77b4", alpha = 0.8) +
  coord_flip() +
  labs(title = "Average Download Speeds by Town of South Yorkshire",
       x = "Town",
       y = "Download Speed (Mbps)") +
  theme_minimal() +
  scale_y_continuous(labels = comma)
