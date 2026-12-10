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




