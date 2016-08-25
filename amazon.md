#libraries
library(data.table)
library(caret)
library(lubridate)

#Set working directory
setwd("C:/Users/Anthony/Documents/Projects/Amazon")

unzip("Forecasting_Case_Study.zip")

train_data <- fread("Forecasting_Case_Study/train_data.csv")
test_data <- fread("Forecasting_Case_Study/test_data.csv")
pred_rslt <- fread("Forecasting_Case_Study/pred_rslt.csv")


str(train_data)
head(train_data)


inTrain <- createDataPartition(train_data$target, p=.25)[[1]]

#looks balanced
table(train_data$target)

train <- train_data[inTrain,]
test <- train_data[-inTrain,]

train$target <- factor(train$target)
train$Price <- as.numeric(train$Price)


test$target <- factor(test$target)

str(test)

fit.rpart <- train(target ~ Reason + Item + Product_Line + Has_Promo + Model + PNT, data = train, method="rpart")
fit.glm <- train(target ~ Reason + Product_Line + Model, data = train, method="glm", family="binomial")

fit.rpart$final
summary(fit.rpart)


confusionMatrix(test$target, predict(fit.rpart, newdata = test))
confusionMatrix(test$target, predict(fit.glm, newdata = test))

predict(fit.rpart, newdata = test)

