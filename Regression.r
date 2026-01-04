
library(ggplot2)
library(car)
library(lmtest)
library(caret)


data <- data.frame(
  rainfall = c(800, 950, 1100, 1200, 1300, 1450, 1600),
  temperature = c(25, 26, 27, 28, 29, 30, 31),
  crop_yield = c(2.1, 2.5, 2.9, 3.2, 3.6, 4.0, 4.4)
)


model <- lm(crop_yield ~ rainfall + temperature, data = data)


summary(model)


shapiro.test(residuals(model))


vif(model)


bptest(model)


dwtest(model)


par(mfrow = c(2,2))
plot(model)

(
  rainfall = 1500,
  temperature = 30
)

predict(model, new_data, interval = "confidence")


set.seed(123)

train_index <- createDataPartition(data$crop_yield, p = 0.7, list = FALSE)
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

train_model <- lm(crop_yield ~ rainfall + temperature, data = train_data)
predicted <- predict(train_model, test_data)


RMSE(predicted, test_data$crop_yield)


ggplot(data, aes(rainfall, crop_yield)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(
    title = "Multiple Linear Regression: Rainfall vs Crop Yield",
    x = "Rainfall (mm)",
    y = "Crop Yield (tons/ha)"
  )
