
housePrice = read_csv("Cleaned Data/cleanHousePrices.csv")

schoolData = read_csv("Cleaned Data/cleanSchoolData.csv")

town = read_csv("Cleaned Data/Towns.csv")


school_to_District = schoolData %>% 
  left_join(town, by = "shortPostcode") %>% 
  drop_na()

#south
south_yorkshire_school = school_to_District %>%
  filter(toupper(County) == "SOUTH YORKSHIRE") %>% 
  group_by(District)

south_visual_data = south_yorkshire_school %>% 
  mutate(mydate = dmy(ofstedlastinsp)) %>% 
  filter(year(mydate) == 2023)


#plot
ggplot(south_visual_data, aes(x = District, y = ATT8SCR)) +
  geom_boxplot(fill = "#1f77b4") +
  labs(
    title = "Boxplot of Attainment 8 Score of 2023 – South Yorkshire",
    x = "District",
    y = "Average Attainment 8 Score"
  ) +
  coord_cartesian(ylim = c(25, 70)) + 
  theme_minimal()

#west

west_yorkshire_school = school_to_District %>%
  filter(toupper(County) == "WEST YORKSHIRE") %>% 
  group_by(District)


west_visual_data = west_yorkshire_school %>% 
  mutate(mydate = dmy(ofstedlastinsp)) %>% 
  filter(year(mydate) == 2021)

#plot
ggplot(west_visual_data, aes(x = District, y = ATT8SCR)) +
  geom_boxplot(fill = "#1f77b4") +
  labs(
    title = "Boxplot of Attainment 8 Score of 2021 – West Yorkshire",
    x = "District",
    y = "Average Attainment 8 Score"
  ) +
  coord_cartesian(ylim = c(30, 60)) + 
  theme_minimal()


library(lubridate)

school_score = school_to_District %>% 
  mutate(mydate = dmy(ofstedlastinsp)) %>% 
  mutate(myyear = year(mydate))


yearWiseScore_by_district = school_score %>%
  filter(toupper(County) == "SOUTH YORKSHIRE") %>% 
  group_by(District,myyear) %>%
  summarise(avg_score = mean(ATT8SCR, na.rm = TRUE))

yearWiseScore_by_district_west = school_score %>%
  filter(toupper(County) == "WEST YORKSHIRE") %>% 
  group_by(District,myyear) %>%
  summarise(avg_score = mean(ATT8SCR, na.rm = TRUE))


ggplot(yearWiseScore_by_district, aes(x = myyear, y = avg_score, 
                                      colour = District, alpha = 0.9)) + 
  geom_line(linewidth = 1.2) + 
  geom_point(size = 1, alpha = 0.9) + 
  theme_minimal() + 
  labs(title = "Score throughout Year by District - SOUTH YORKSHIRE", x = "Year", y = "Average Score")+
  scale_x_continuous(breaks = seq(min(yearWiseScore_by_district_west$myyear), 
                                  max(yearWiseScore_by_district_west$myyear), 
                                  by = 2))



ggplot(yearWiseScore_by_district_west, aes(x = myyear, y = avg_score, 
                                           colour = District, alpha = 0.9)) + 
  geom_line(linewidth = 1.2) + 
  geom_point(size = 1, alpha = 0.9) + 
  theme_minimal() + 
  labs(title = "Score throughout Year by District - WEST YORKSHIRE", x = "Year", y = "Average Score") +
  scale_x_continuous(breaks = seq(min(yearWiseScore_by_district_west$myyear), 
                                  max(yearWiseScore_by_district_west$myyear), 
                                  by = 2))
