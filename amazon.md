#load libraries
library(data.table)
library(caret)
library(randomForest)
library(pROC)


#Set working directory
setwd("H:/Projects/R/Amazon")

#unzip("Forecasting_Case_Study.zip")

#read in data
train_data <- fread("train_data.csv")
test_data <- fread("test_data.csv")
pred_rslt <- fread("pred_rslt.csv")

#exploratory
str(train_data)
head(train_data)
table(train_data$target)

#prepare data
train_data$Price <- as.numeric(gsub('\\$', '', train_data$Price))
train_data$PNT <- as.numeric(train_data$PNT)
train_data$Sys_p90 <- as.numeric(train_data$Sys_p90)
train_data$Sys_p50 <- as.numeric(train_data$Sys_p50)
train_data$User_p90 <- as.numeric(train_data$User_p90)
train_data$User_p50 <- as.numeric(train_data$User_p50)
train_data$Sold <- as.numeric(train_data$Sold)
train_data$target <- factor(train_data$target)
train_data$Product_Line <- factor(train_data$Product_Line)

#create data partition to train and test model fit
inTrain <- createDataPartition(train_data$target, p=.25)[[1]]
train <- train_data[inTrain,]
test <- train_data[-inTrain,]


#various models were fit
fit.rpart <- train(target_new ~ Reason + Product_Line + Has_Promo + Model + Price + PNT + Sys_p90 + Sys_p50 + User_p90 + User_p50 + Sold,
                   data=train_new,
                   method="rpart")

fit.glm <- train(target ~ Reason + Product_Line + Has_Promo + Model + Price + PNT + Sys_p90 + Sys_p50 + User_p90 + User_p50 + Sold,
                 data=train,
                 method="glm",
                 family="binomial")

fit.rf <- train(target ~ Reason + Product_Line + Has_Promo + Model + Price + PNT + Sys_p90 + Sys_p50 + User_p90 + User_p50 + Sold,
                 data=train,
                 method="rf")

fit.rf.1 <- train(target ~ User + Reason + Product_Line + Has_Promo + Model + Price + PNT + Sys_p90 + Sys_p50 + User_p90 + User_p50 + Sold,
                data=train,
                method="rf")

test.na <- na.omit(test)

#Accuracy
confusionMatrix(test.na$target, predict(fit.rpart, newdata = test.na))
confusionMatrix(test.na$target, predict(fit.glm, newdata = test.na))
confusionMatrix(test.na$target, predict(fit.rf, newdata = test.na))
confusionMatrix(test.na$target, predict(fit.rf.1, newdata = test.na))

varImp(fit.rpart)
varImp(fit.glm)
varImp(fit.rf)


fit.rf$final
summary(fit.rf)


real <- test$target
pred <- predict(fit.rpart, newdata = test)

length(real)
length(pred)


confusionMatrix(test.$target, predict(fit.glm, newdata = test))

predict(fit.rpart, newdata = test)
