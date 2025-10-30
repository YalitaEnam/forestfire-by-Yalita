rm(list = ls())

#install.packages("read.csv")

# Packages####

library("readr")
library("tidyverse")
library("ggplot2")

# 1. Load data ####
forestfires <- read.csv("C:/Users/BOSU ABRAHAM/Desktop/FIRE/forestfires.csv")
glimpse(forestfires)
unique(forestfires$month)
colSums(is.na(forestfires))

# 2. relevant data type ####
forestfires1 <- forestfires %>% mutate(month= case_when(month =="jan" ~ "January",
                         month =="feb" ~"February",
                         month == "mar" ~ "March",
                         month =="apr" ~"April",
                         month =="may" ~ "May",
                         month =="jun" ~ "June",
                         month =="jul" ~ "July", 
                         month =="aug" ~ "August", 
                         month =="sep" ~ "September", 
                         month =="oct" ~ "October",
                         month =="nov" ~ "November",
                         month =="dec" ~ "December")) %>% 
 
 
 # Turn 'month' into an ordered factor####
  mutate(month = factor(month, levels=c("January","February","March","April","May","June","July","August","September",
                                       "October","November","December")))
 
 glimpse(forestfires1) 
 colSums(is.na(forestfires1))
 levels(forestfires1$month)
 
 # Grouping By Month####
 
 fire_by_month <- forestfires1 %>%
  group_by(month) %>%
  summarise(total_fire = n())
 
 glimpse(fire_by_month)
 
  # Grouping By Day####
 
 fire_by_day <- forestfires1 %>%
  group_by(day) %>%
  summarise(total_fire = n())
 
 glimpse(fire_by_day)
 
 
                      
#3.Create bar charts to analyze fire occurrence patterns by month and day of the week####

ggplot(fire_by_month, aes(x = month, y = total_fire)) +
  geom_bar(stat = "identity", fill = "tomato") +
  labs(title = "Fire Occurrences by Month",
       x = "Month",
       y = "Number of Fires") +
  theme_minimal()


# Fire occurrences by day of the Week####

ggplot(fire_by_day, aes(x = day, y = total_fire)) +
 geom_bar(stat = "identity", fill = "skyblue") +
 labs(title = "Fire Occurrences by Day of the Week",
      x = "Day of the Week",
      y = "Number of Fires") +
 theme_minimal()

# 4.Use box plots to explore relationships between environmental factors and fire severity####

#Environmental factors → temp, RH, wind, rain
 #Fire severity → area
 
 #pivot_longer()
 
# cols = c("FFMC", "DMC", "DC", "ISI", "temp", "RH", "wind", "rain")
 #→ These are the columns you want to pivot (melt) — i.e., the ones you want to turn from wide to long form.
 
 #names_to = "data_col"
 #→ The names of those columns (FFMC, DMC, etc.) will go into a new column called data_col.
 
# values_to = "value"
# → Their corresponding numbers will go into another new column called value.
 
 forest_fires_long <- forestfires1 %>% 
  pivot_longer(
   cols = c("FFMC", "DMC", "DC", 
            "ISI", "temp", "RH", 
            "wind", "rain"),
   names_to = "data_col",
   values_to = "value"
  )
 head(forest_fires_long)
 library(ggplot2)
 
 
 
 ggplot(forest_fires_long, aes(x = data_col, y = area, fill = data_col)) +
  geom_boxplot() +
  facet_wrap(~ data_col, scales = "free_x") +
  labs(title = "Boxplots: Environmental Factors vs Fire Severity",
       x = "Environmental Factor",
       y = "Area Burned (Fire Severity)") +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())
 
 # 5.Implement scatter plots to investigate potential outliers and their impact on the analysis####
 
 # Humidity vs Fire Severity
 ggplot(forestfires1, aes(x = RH, y = area)) +
  geom_point(color = "blue") +
  labs(title = "Humidity vs Fire Severity",
       x = "Relative Humidity (%)",
       y = "Area Burned") +
  theme_minimal()
 
 # Wind vs Fire Severity
 ggplot(forestfires1, aes(x = wind, y = area)) +
  geom_point(color = "purple") +
  labs(title = "wind vs Fire Severity",
       x = "month",
       y = "Area Burned") +
  theme_minimal()
 
 # Rain vs Fire Severity
 ggplot(forestfires1, aes(x = rain, y = area)) +
  geom_point(color = "green") +
  labs(title = "Rain vs Fire Severity",
       x = "Rainfall (mm)",
       y = "Area Burned") +
  theme_minimal()
 
 # Temp vs Fire Severity
 ggplot(forestfires1, aes(x = temp, y = area)) +
  geom_point(color = "black") +
  labs(title = "temp vs Fire Severity",
       x = "temp (mm)",
       y = "Area Burned") +
  theme_minimal() 
 
 # FFMC vs Fire Severity
 ggplot(forestfires1, aes(x = FFMC, y = area)) +
  geom_point(color = "brown") +
  labs(title = "FFMC vs Fire Severity",
       x = "FFMC (mm)",
       y = "Area Burned") +
  theme_minimal()
 
 # DMC vs Fire Severity
 ggplot(forestfires1, aes(x = DMC, y = area)) +
  geom_point(color = "midnightblue") +
  labs(title = "DMC vs Fire Severity",
       x = "DMC (mm)",
       y = "Area Burned") +
  theme_minimal()

  
 # DC vs Fire Severity
 ggplot(forestfires1, aes(x = DC, y = area)) +
  geom_point(color = "darkorange") +
  labs(title = "DC vs Fire Severity",
       x = "DC (mm)",
       y = "Area Burned") +
  theme_minimal()
 
 
 # ISI vs Fire Severity
 ggplot(forestfires1, aes(x = ISI, y = area)) +
  geom_point(color = "darkcyan") +
  labs(title = "DC vs Fire Severity",
       x = "ISI (mm)",
       y = "Area Burned") +
  theme_minimal() 

 
# RH vs Fire Severity
 ggplot(forestfires1, aes(x = RH, y = area)) +
  geom_point(color = "maroon") +
  labs(title = "RH vs Fire Severity",
       x = "RH (mm)",
       y = "Area Burned") +
  theme_minimal() 


 summary(forestfires1)
 
 #6. Findings and Implications for Forest Fire Prevention####
 
 #Analysis of the forest fire data showed that temperature, humidity, wind speed, 
 #rainfall, and fire weather indices (FFMC, DMC, DC, ISI) all influenced fire severity.
 #Higher temperatures and wind speeds were linked to larger burned areas,
 #while greater humidity and rainfall reduced fire spread. Most fires occurred under dry conditions, highlighting the importance of weather monitoring.
 #Effective prevention strategies should focus on early warnings during hot, dry, and windy periods, enforcing fire bans,
 #maintaining firebreaks, and increasing public awareness, especially in the dry months of August and September.
 
 #Conclusion####
 
 #In conclusion, the study demonstrated that environmental factors play a crucial role in determining forest fire severity.
 #High temperatures, low humidity, strong winds, and dry conditions were the main drivers of large fire outbreaks. 
 #By closely monitoring these variables and applying proactive prevention strategies, forest managers and policymakers can minimize fire damage and protect forest ecosystems more effectively.
 
 
 