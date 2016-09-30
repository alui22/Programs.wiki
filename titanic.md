setwd("H:/Projects/R/Kaggle/titanic")

library(data.table)
library(caret)

train <- fread("train.csv")
test <- fread("test.csv")

summary(train)
head(train)
str(train)

#features
train$Title <- gsub('(.*, )|(\\..*)', '', train$Name)
table(train$Title)

test$Title <- gsub('(.*, )|(\\..*)', '', test$Name)
table(test$Title)

# Titles with very low cell counts to be combined to "rare" level
rare_title <- c('Dona', 'Lady', 'the Countess','Capt', 'Col', 'Don', 
                'Dr', 'Major', 'Rev', 'Sir', 'Jonkheer')

# Also reassign mlle, ms, and mme accordingly
train$Title[train$Title == 'Mlle']        <- 'Miss' 
train$Title[train$Title == 'Ms']          <- 'Miss'
train$Title[train$Title == 'Mme']         <- 'Mrs' 
train$Title[train$Title %in% rare_title]  <- 'Rare Title'

test$Title[test$Title == 'Mlle']        <- 'Miss' 
test$Title[test$Title == 'Ms']          <- 'Miss'
test$Title[test$Title == 'Mme']         <- 'Mrs' 
test$Title[test$Title %in% rare_title]  <- 'Rare Title'


# Show title counts by sex again
table(train$Title)
table(test$Title)


#sample
inTrain <- createDataPartition(p=.8, y=train$Survived, list=F)
table(train$Survived)

train.s <- train[inTrain,]
test.s <- train[-inTrain,]

cntrl <- trainControl(verboseIter = T)

#train sample
fit.rpart.s1 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age, data=train.s, method="rpart", trControl = cntrl)
fit.rpart.s2 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train.s, method="rpart", trControl = cntrl)

fit.rf.s1 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age, data=train.s, method="rf", trControl = cntrl)
fit.rf.s2 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train.s, method="rf", trControl = cntrl)
fit.rf.s3 <- train(factor(train.s$Survived) ~ Title + Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train.s, method="rf", trControl = cntrl)

#test sample
test.s <- test.s[complete.cases(test.s),]
confusionMatrix(test.s$Survived, predict(fit.rpart.s1, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.rpart.s2, newdata=test.s))

confusionMatrix(test.s$Survived, predict(fit.rf.s1, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.rf.s2, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.rf.s3, newdata=test.s))

#train full
fit.rpart <- train(factor(train$Survived) ~ Pclass + Sex + Age, data=train, method="rpart", trControl = cntrl)
fit.rf <- train(factor(train$Survived) ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train, method="rf", trControl = cntrl)
fit.rf1 <- train(factor(train$Survived) ~ Title + Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train, method="rf", trControl = cntrl)


#output for submission
test$Survived <- predict(fit.rpart1, newdata=test)
output.rpart <- subset(test, select=c(1,12))
write.csv(output, file="output.rpart.csv", row.names = F)

output.rf <- test
output.rf$Survived <- predict(fit.rf, newdata=test)
output.rf <- subset(output.rf, select=c(1,12))
write.csv(output.rf, file="output.rf.csv", row.names = F)

output.rf1 <- test
output.rf1$Survived <- predict(fit.rf1, newdata=test)
output.rf1 <- subset(output.rf1, select=c(1,13))
write.csv(output.rf1, file="output.rf1.csv", row.names = F)
