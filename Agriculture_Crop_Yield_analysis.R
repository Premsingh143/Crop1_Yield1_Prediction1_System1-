library(readr)
data <- read_csv("C:/Users/Administrator/Downloads/crop_yield.csv.zip")
head(data)
names(data)
#data cleaning and preprocessing

data$Region <- as.factor(data$Region)
data$Soil_Type <- as.factor(data$Soil_Type)
data$Crop <- as.factor(data$Crop)
data$Weather_Condition <- as.factor(data$Weather_Condition)
data$Fertilizer_Used <- as.factor(data$Fertilizer_Used)
data$Irrigation_Used <- as.factor(data$Irrigation_Used)

#Exploratory data analysis

library(ggplot2)
set.seed(123)
sample_data <- data[sample(nrow(data), 5000), ]  # Sample 5,000 rows for plotting

# Yield by crop
ggplot(sample_data, aes(x=Crop, y=Yield_tons_per_hectare, fill=Crop)) +
  geom_boxplot() +
  theme_minimal()

# Correlation with rainfall
ggplot(sample_data, aes(x=Rainfall_mm, y=Yield_tons_per_hectare)) +
  geom_point(alpha = 0.3) +  # Slight transparency for clarity
  geom_smooth(method = "lm") +
  theme_minimal()


# Linear regression
model <- lm(Yield_tons_per_hectare ~ ., data = data)
summary(model)

# OR: Random Forest

set.seed(123)
train_data <- data[sample(nrow(data), 10000), ]  # 10,000 rows for training

library(randomForest)
rf_model <- randomForest(Yield_tons_per_hectare ~ ., data = train_data, importance = TRUE)
print(rf_model)
ggplot(sample_data, aes(x = Crop, y = Yield_tons_per_hectare, fill = Crop)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Yield Distribution by Crop",
       y = "Yield (tons/hectare)", x = "Crop") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
library(dplyr)

weather_yield <- sample_data %>%
  group_by(Weather_Condition) %>%
  summarise(Average_Yield = mean(Yield_tons_per_hectare))

ggplot(weather_yield, aes(x = Weather_Condition, y = Average_Yield, fill = Weather_Condition)) +
  geom_col() +
  theme_minimal() +
  labs(title = "Average Yield by Weather Condition",
       y = "Avg Yield (tons/hectare)", x = "Weather") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
library(dplyr)

weather_yield <- sample_data %>%
  group_by(Weather_Condition) %>%
  summarise(Average_Yield = mean(Yield_tons_per_hectare))

ggplot(weather_yield, aes(x = Weather_Condition, y = Average_Yield, fill = Weather_Condition)) +
  geom_col() +
  theme_minimal() +
  labs(title = "Average Yield by Weather Condition",
       y = "Avg Yield (tons/hectare)", x = "Weather") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggplot(sample_data, aes(x = Rainfall_mm, y = Yield_tons_per_hectare)) +
  geom_point(alpha = 0.3, color = "darkgreen") +
  geom_smooth(method = "lm", color = "red") +
  theme_minimal() +
  labs(title = "Relationship between Rainfall and Yield",
       x = "Rainfall (mm)", y = "Yield (tons/hectare)")
ggplot(sample_data, aes(x = Temperature_Celsius, y = Yield_tons_per_hectare, color = Crop)) +
  geom_point(alpha = 0.4) +
  theme_minimal() +
  labs(title = "Yield vs Temperature across Crops",
       x = "Temperature (°C)", y = "Yield (tons/hectare)")
ggplot(sample_data, aes(x = Fertilizer_Used, y = Yield_tons_per_hectare, fill = Irrigation_Used)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Impact of Fertilizer and Irrigation on Yield",
       x = "Fertilizer Used", y = "Yield (tons/hectare)")

