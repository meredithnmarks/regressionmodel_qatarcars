# Metadata ---------------------------------------------------------------------

# Code written by: Meredith Marks
# Last Update: 2026-03-14
# Filename: sts2320-task1.R

# Purpose of this script: STS 2320 Project Task 1


## Load functions and data -----------------------------------------------------

cars <- read.csv("qatarcars.csv")

library(ggplot2)
library(dplyr)

## Creating dataset without extreme price outliers ------------------------------

cars2 <- filter(cars, price < 5000000) |>
  mutate(origin2 = case_when(origin %in% c("Italy", "Germany", "UK", "Sweden")~ "Europe", 
                           origin %in% c("Japan", "PR China", "South Korea")~ "Asia",
                           TRUE~ origin))


## Price Summary (Response Variable) -------------------------------------------

summary(cars$price) 
sd(cars$price)        
IQR(cars$price)       

# Histogram of car prices
ggplot(cars, aes(x = price)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Car Prices",
    x = "Price (USD)",
    y = "Number of Cars"
  ) +   scale_x_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = price)) +
  geom_histogram(bins = 30) +
  labs(
    title = "Distribution of Car Prices (not including >$5 million)",
    x = "Price (USD)",
    y = "Number of Cars") +
  scale_x_continuous(labels= scales::label_dollar())
  

## Origin Summary --------------------------------------------------------------

prop.table(table(cars$origin))

ggplot(cars, aes(x = origin, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Country of Origin",
    x = "Country of Origin",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = origin, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Country of Origin (not including >$5 million)",
    x = "Country of Origin",
    y = "Price (USD)" ) + 
  scale_y_continuous(labels= scales::label_dollar())


## Type Summary ----------------------------------------------------------------

prop.table(table(cars$type))

ggplot(cars, aes(x = type, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Vehicle Type",
    x = "Vehicle Type",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = type, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Vehicle Type (not including >$5 million)",
    x = "Vehicle Type",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())


## Engine Type Summary ---------------------------------------------------------

prop.table(table(cars$enginetype))

ggplot(cars, aes(x = enginetype, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Engine Type",
    x = "Engine Type",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = enginetype, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Engine Type (not including >$5 million)",
    x = "Engine Type",
    y = "Price (USD)"
  ) + scale_y_continuous(labels= scales::label_dollar())


## Seating Summary -------------------------------------------------------------
cars2$seating <- as.factor(cars2$seating)
cars$seating <- as.factor(cars$seating)
prop.table(table(cars$seating))

ggplot(cars, aes(x = seating, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Number of Seats",
    x = "Number of Seats",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = seating, y = price)) +
  geom_boxplot() +
  labs(
    title = "Car Price by Number of Seats (not including >$5 million)",
    x = "Number of Seats",
    y = "Price (USD)"
  ) + scale_y_continuous(labels= scales::label_dollar())


## Performance Summary ---------------------------------------------------------

summary(cars$performance)
sd(cars$performance)
IQR(cars$performance)

ggplot(cars, aes(x = performance, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Performance (0–100 km/h Time)",
    x = "Performance (Seconds 0–100 km/h)",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = performance, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Performance (not including >$5 million)",
    x = "Performance (Seconds 0–100 km/h)",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())


## Mass Summary ----------------------------------------------------------------

summary(cars$mass)
sd(cars$mass)
IQR(cars$mass)

ggplot(cars, aes(x = mass, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Vehicle Mass",
    x = "Vehicle Mass (kg)",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = mass, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Vehicle Mass (not including >$5 million)",
    x = "Vehicle Mass (kg)",
    y = "Price (USD)"
  )+ scale_y_continuous(labels= scales::label_dollar())


## Economy Summary -------------------------------------------------------------

summary(cars$economy)
sd(cars$economy, na.rm = TRUE)
IQR(cars$economy, na.rm = TRUE)

ggplot(cars, aes(x = economy, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Fuel Economy",
    x = "Fuel Economy",
    y = "Price (USD)"
  ) + scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = economy, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Fuel Economy (not including >$5 million)",
    x = "Fuel Economy",
    y = "Price (USD)"
  ) + scale_y_continuous(labels= scales::label_dollar())


## Horsepower Summary ----------------------------------------------------------

summary(cars$horsepower)
sd(cars$horsepower)
IQR(cars$horsepower)

ggplot(cars, aes(x = horsepower, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Horsepower",
    x = "Horsepower",
    y = "Price (USD)"
  ) + scale_y_continuous(labels= scales::label_dollar())

ggplot(cars2, aes(x = horsepower, y = price)) +
  geom_point() +
  labs(
    title = "Car Price vs Horsepower (not including >$5 million)",
    x = "Horsepower",
    y = "Price (USD)"
  ) + scale_y_continuous(labels= scales::label_dollar())

##Correlation-----------------------------------------------------------
cor(cars2$price, cars2$horsepower)
cor(cars2$price, cars2$economy, use = "complete.obs")
cor(cars2$price, cars2$mass)
cor(cars2$price, cars2$performance)
