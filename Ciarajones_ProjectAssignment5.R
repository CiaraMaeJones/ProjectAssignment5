library(dplyr)
library(ggplot2)
library(readr)

lep <- read_csv("LEPIDOPTERA_CLEANED_2026-04-05.csv")

year_counts <- lep %>%
  filter(!is.na(year)) %>%
  count(year)

set.seed(123)
train_index <- sample(1:nrow(year_counts), 0.8 * nrow(year_counts))

train <- year_counts[train_index, ]
test <- year_counts[-train_index, ]

model <- lm(n ~ year, data = train)

predictions <- predict(model, newdata = test)

model_summary <- summary(model)
print(model_summary)

rmse <- sqrt(mean((test$n - predictions)^2))
print(rmse)

ggplot(year_counts, aes(x = year, y = n)) +
  geom_point() +
  geom_smooth(method = "lm", color = "blue") +
  labs(title = "Regression of Lepidoptera Occurrences Over Time",
       x = "Year",
       y = "Count")
