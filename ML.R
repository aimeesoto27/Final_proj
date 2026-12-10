#' ---
#' title: "Machine Learning Analysis"
#' format: html
#' ---
library(dplyr)
library(rpart)
library(rpart.plot)
library(httr)
library(jsonlite)
library(dbplyr)
library(tidyverse)
library(readr)
library(caret)
library(leaflet)
library(lubridate)
library(ggplot2)

#importing the data
dataset_id <- "v6vf-nfxy"
url <- paste0(
  "https://data.cityofchicago.org/resource/",
  dataset_id,
  ".json"
)

response <- GET(
  url,
  query = list(
    "$where" = paste(
      "created_department = '311 City Services'", #Data was entered by 311 services
      "AND created_date >= '2026-01-01T00:00:00'", #Created first 6 months of 2026
      "AND created_date < '2026-06-02T00:00:00'", 
      "AND closed_date >= '2026-01-01T00:00:00'", 
      "AND closed_date < '2026-06-02T00:00:00'", #Closed first 6 months of 2026
      "AND community_area IS NOT NULL" #No null values in this column
    ),
    "$limit" = 10000
  )
)
stop_for_status(response)

data <- fromJSON(content(response, "text", encoding = "UTF-8"))

#clean data
data <- data[, !names(data) %in% c(
  "sr_short_code", #no need for this column
  "electrivity_grid", #no need for this column
  "parent_sr_number" #no need for this column
)]

clean_complaints <- data %>%
  mutate(
    created_date = as_datetime(created_date),
    completed_date = as_datetime(closed_date),
    days_to_resolve = as.numeric(
      difftime(closed_date, created_date, units = "days")
    ),
    #1 = completed within 5 days; 0 = completed after more than 5 days
    quick_resolve = if_else(days_to_resolve <= 5, 1, 0),
    ward = as.numeric(ward),
    community_area = as.numeric(community_area),
    sr_type = as.factor(sr_type),
    owner_department = as.factor(owner_department),
    quick_resolve = as.factor(quick_resolve)
  ) %>%
  filter(
    status == "Completed",
    !is.na(quick_resolve),
    !is.na(ward),
    !is.na(community_area),
    !is.na(owner_department),
    !is.na(sr_type)
  ) %>%
  select(community_area, sr_type, quick_resolve, owner_department)

#inspect outcomes
table(clean_complaints$owner_department)

table(clean_complaints$quick_resolve)

#train-test split
set.seed(123)
train_index <- createDataPartition(
  factor(clean_complaints$quick_resolve, levels = c(0, 1)),
  p = 0.80,
  list = FALSE
)

train_data <- clean_complaints[train_index, ]
test_data  <- clean_complaints[-train_index, ]

#tree control
tree_control <- rpart.control(
  maxdepth = 4,
  cp = 0.01
)


# Model 1: community area + service request type
model1 <- rpart(
  quick_resolve ~ community_area + sr_type,
  data = train_data,
  method = "class",
  control = tree_control
)

rpart.plot(
  model1, 
  main = "Model 1: Community Area + SR Type", 
  fallen.leaves = TRUE
  )

# Model 2: community area + service request type + owner department
model2 <- rpart(
  quick_resolve ~ community_area + sr_type + owner_department,
  data = train_data,
  method = "class",
  control = tree_control
)

rpart.plot(
  model2, 
  main = "Model 2: Community Area + SR Type + Owner Department",
  fallen.leaves = TRUE
  )

#model1 predictions and accuracy
pred1_test <- predict(model1, newdata = test_data, type = "class")
pred1_train <- predict(model1, newdata = train_data, type = "class")


confusion1 <- table(
  Actual = factor(test_data$quick_resolve, levels = c("0", "1")),
  Predicted = factor(pred1_test, levels = c("0", "1"))
)
print(confusion1)

# Metrics for Model 1
tp1 <- confusion1["1", "1"]
tn1 <- confusion1["0", "0"]
fp1 <- confusion1["0", "1"]
fn1 <- confusion1["1", "0"]

acc1_test <- sum(diag(confusion1)) / sum(confusion1)
acc1_train <- mean(pred1_train == train_data$quick_resolve)
sens1 <- tp1 / (tp1 + fn1)
spec1 <- tn1 / (tn1 + fp1)

cat("\nMODEL 1: Community Area + SR Type\n")
cat("Training accuracy:", round(acc1_train * 100, 1), "%\n")
cat("Test accuracy:", round(acc1_test * 100, 1), "%\n")
cat("Sensitivity:", round(sens1 * 100, 1), "%\n")
cat("Specificity:", round(spec1 * 100, 1), "%\n")

#Test accuracy (91.2%) is very close to training accuracy(91.5%). This may be because of how simple the model is; sometimes a simple model is better than a more complex one.

#model 2 predictions and accuracy
pred2_test <- predict(model2, newdata = test_data, type = "class")
pred2_train <- predict(model2, newdata = train_data, type = "class")


confusion2 <- table(
  Actual = factor(test_data$quick_resolve, levels = c("0", "1")),
  Predicted = factor(pred2_test, levels = c("0", "1"))
)
print(confusion2)

# Metrics for Model 2
tp2 <- confusion2["1", "1"]
tn2 <- confusion2["0", "0"]
fp2 <- confusion2["0", "1"]
fn2 <- confusion2["1", "0"]

acc2_test <- sum(diag(confusion2)) / sum(confusion2)
acc2_train <- mean(pred2_train == train_data$quick_resolve)
sens2 <- tp2 / (tp2 + fn2)
spec2 <- tn2 / (tn2 + fp2)

cat("\nMODEL 2: Community Area + SR Type + Owner Department\n")
cat("Training accuracy:", round(acc2_train * 100, 1), "%\n")
cat("Test accuracy:", round(acc2_test * 100, 1), "%\n")
cat("Sensitivity:", round(sens2 * 100, 1), "%\n")
cat("Specificity:", round(spec2 * 100, 1), "%\n")

rpart.rules(model1)
rpart.rules(model2)

#Here, the test accuracy (91.3%) is very close to the training accuracy (91.5%). While very similar to the first model, it is slightly better. This may be because the third predictor allows for more accurate predictions


#Model comparison: I would choose model 1 because model 2 only sees a very slight improvement (0.01%) and it is not enough to justify having a more complex model that is harder to maintain and interpret over model 1.

#Interpretation: The first and only split in both model is sr_type which is service request type. This means both models deemed it the first useful distinction for separating requests between those that were completed in less
#than 5 days and those that were completed after 5 days. For requests in model 1 requests of 311 information, aircraft noise complaint, or fire safety inspection the model predicts it will be completed within 5 days. Then 
#requests of abandoned vehicles, alley light out, or alley pothole complaint are predicted to take more than 5 days to complete. Model 2 has the same results. For requests in model 2 requests of 311 information, aircraft noise complaint, 
#or fire safety inspection the model predicts it will be completed within 5 days. Finally, requests of abandoned vehicles, alley light out, or alley pothole complaint are predicted to take more than 5 days to complete.A false positive
#in either model would mean a request in the model was predicted to be completed within 5 days but it actually took longer. This would mean residents in the city would have to wait longer for their requests to be completed and their
#voices heard. A false negative in both models would mean a request in the model was predicted to be completed after 5 days but it actually took less time and was completed within 5 days. This would most likely make residents happy.











