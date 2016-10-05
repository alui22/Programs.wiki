#


##########################
#setting up

#set working directory
setwd("H:/Projects/R/Kaggle/titanic")

#load libraries
library(data.table)
library(ggplot2)
library(caret)
library(dplyr)
library(e1071)

#read in data
train <- fread("train.csv")
test <- fread("test.csv")

summary(train)
head(train)
str(train)





#################################
#data exploration

ggplot(train)

plot1 <- train %>%
  select(Sex, Survived) %>%
  group_by(Sex, Survived) %>%
  summarise(cnt = n()) %>%
  arrange(Sex, Survived)

ggplot(plot1, aes(Sex, cnt, fill=factor(Survived))) + 
  geom_bar(position="stack", stat="identity")

plot2 <- train %>%
  select(Pclass, Survived) %>%
  group_by(Pclass, Survived) %>%
  summarise(cnt = n()) %>%
  arrange(Pclass, Survived)

ggplot(plot2, aes(Pclass, cnt, fill=factor(Survived))) + 
  geom_bar(position="stack", stat="identity")


train$Child[train$Age <= 18] <- "Child"
train$Child[train$Age > 18] <- "Adult"

plot3 <- train %>%
  select(Child, Survived) %>%
  group_by(Child, Survived) %>%
  summarise(cnt = n()) %>%
  arrange(Child, Survived)

ggplot(plot3, aes(Child, cnt, fill=factor(Survived))) + 
  geom_bar(position="stack", stat="identity")



########################
#feature extraction

df <- rbind(train, test, fill=T)

#name
df$Title <- gsub('(.*, )|(\\..*)', '', df$Name)
table(df$Title)

#titles with very low cell counts to be combined to "rare" level
rare_title <- c('Dona', 'Lady', 'the Countess','Capt', 'Col', 'Don', 
                'Dr', 'Major', 'Rev', 'Sir', 'Jonkheer')

#also reassign mlle, ms, and mme accordingly
df$Title[df$Title == 'Mlle']        <- 'Miss' 
df$Title[df$Title == 'Ms']          <- 'Miss'
df$Title[df$Title == 'Mme']         <- 'Mrs' 
df$Title[df$Title %in% rare_title]  <- 'Rare Title'

#feature extraction from cabin
df$ifCabin[df$Cabin == ""]        <- 'No Cabin'
df$ifCabin[df$Cabin != ""]        <- 'Cabin'

#fam
df$Family <- df$SibSp + df$Parch

# Show title counts by sex again
table(df$Title)

#Age
ageAvg <- df %>%
          select(Title, Age) %>%
          group_by(Title) %>%
          summarise(avg.Title = median(Age, na.rm = T))

ageNA <- df %>%
          select(everything()) %>%
          filter(is.na(Age))

ageVal <- df %>%
          select(everything()) %>%
          filter(is.na(Age)==F)

ageImp <- left_join(ageNA, ageAvg, by=c("Title"))
ageImp$Age <- ageImp$avg.Title
ageImp$avg.Title <- NULL

dfNew <- rbind(ageImp, ageVal)
dfNew <- dfNew %>%
          select(everything()) %>%
          arrange(PassengerId)

trainNew <- dfNew %>%
            filter(is.na(Survived)==F)
testNew <- dfNew %>%
            filter(is.na(Survived))


#######################################################################
#training model
inTrain <- createDataPartition(p=.8, y=trainNew$Survived, list=F)
table(trainNew$Survived)

train.s <- trainNew[inTrain,]
test.s <- trainNew[-inTrain,]

cntrl <- trainControl(verboseIter = T)
tunegrid <- expand.grid(.mtry=c(1:7))

#train sample
fit.rpart.s1 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age, data=train.s, method="rpart", trControl = cntrl)
fit.rpart.s2 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train.s, method="rpart", trControl = cntrl)

fit.rf.s1 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age, data=train.s, method="rf", trControl = cntrl)
fit.rf.s2 <- train(factor(train.s$Survived) ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train.s, method="rf", trControl = cntrl)
fit.rf.s3 <- train(factor(train.s$Survived) ~ Title + Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train.s, method="rf", trControl = cntrl)

fit.rf.s4 <- train(factor(train.s$Survived) ~ factor(Title) + factor(Pclass) + factor(ifCabin) + Family + factor(Sex) + Age + Fare,
                   data=train.s,
                   method="rf",
                   trControl = cntrl)

fit.glm <- train(factor(train.s$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare,
                   data=train.s,
                   method="glm",
                   trControl = cntrl)

fit.svm.s1 <- svm(factor(train.s$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare,
                 data=train.s)

fit.svm.s2 <- svm(factor(train.s$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare + PassengerId,
                  data=train.s)

fit.svm.s3 <- svm(factor(train.s$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare + PassengerId,
                  data=train.s,
                  kernel="radial", cost=1, gamma=0.5)

confusionMatrix(test.s$Survived, predict(fit.svm.s3, newdata=test.s))

# Fitting best SVM parameters
x <- subset(train.s, select=c(Title, PassengerId, Pclass, Sex, Age, Fare, ifCabin, Family))
y <- subset(train.s, select=Survived)

str(train.s)

svm_tune <- tune(svm, train.x=x, train.y=y,
                 kernel="radial", ranges=list(cost=10^(-1:2), gamma=c(.5,1,2)))

fit.gbm.s1 <- train(factor(train.s$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare,
                  data=train.s,
                  method="gbm")


str(train)
table(train$Pclass,train$Survived)
summary(train$Age)


varImp(fit.rf.s3)
varImp(fit.rf.s4)

#test sample
test.s <- test.s[complete.cases(test.s),]
confusionMatrix(test.s$Survived, predict(fit.rpart.s1, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.rpart.s2, newdata=test.s))

confusionMatrix(test.s$Survived, predict(fit.rf.s1, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.rf.s2, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.rf.s3, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.rf.s4, newdata=test.s))

confusionMatrix(test.s$Survived, predict(fit.glm, newdata=test.s))

confusionMatrix(test.s$Survived, predict(fit.svm, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.svm.s2, newdata=test.s))
confusionMatrix(test.s$Survived, predict(fit.svm.s3, newdata=test.s))

confusionMatrix(test.s$Survived, predict(fit.gbm.s1, newdata=test.s))

#train full
fit.rpart <- train(factor(train$Survived) ~ Pclass + Sex + Age, data=train, method="rpart", trControl = cntrl)
fit.rf <- train(factor(train$Survived) ~ Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train, method="rf", trControl = cntrl)
fit.rf1 <- train(factor(train$Survived) ~ Title + Pclass + Sex + Age + SibSp + Parch + Fare + Embarked, data=train, method="rf", trControl = cntrl)
fit.rf2 <- train(factor(trainNew$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare,
                 data=trainNew,
                 method="rf",
                 trControl = cntrl)
fit.svm1 <- svm(factor(trainNew$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare,
               data=trainNew)
fit.svm2 <- svm(factor(trainNew$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare + PassengerId,
                data=trainNew)

fit.svm3 <- svm(factor(trainNew$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare + PassengerId,
                  data=trainNew,
                  kernel="radial", cost=1, gamma=0.5)





fit.gbm1 <- train(factor(trainNew$Survived) ~ Title + factor(Pclass) + ifCabin + Family + Sex + Age + Fare,
                    data=trainNew,
                    method="gbm")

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


#fix missing Fare
avgFare <- df %>%
        select(Pclass, ifCabin, Fare) %>%
        group_by(Pclass, ifCabin) %>%
        summarise(avg.Pclass.ifCabin = mean(Fare, na.rm = T))


summary(testNew$Fare)

testNew[is.na(testNew$Fare)]

testNew1 <- testNew
testNew1$Fare[is.na(testNew1$Fare)] = 13.35152

output.rf2 <- testNew1
output.rf2$Survived <- predict(fit.rf2, newdata=testNew1)
output.rf2 <- subset(output.rf2, select=c(2:3))
write.csv(output.rf2, file="output.rf2.csv", row.names = F)

output.svm1 <- testNew1
output.svm1$Survived <- predict(fit.svm1, newdata=testNew1)
output.svm1 <- subset(output.svm1, select=c(2:3))
write.csv(output.svm1, file="output.svm1.csv", row.names = F)

output.svm2 <- testNew1
output.svm2$Survived <- predict(fit.svm2, newdata=testNew1)
output.svm2 <- subset(output.svm2, select=c(2:3))
write.csv(output.svm2, file="output.svm2.csv", row.names = F)

output.svm3 <- testNew1
output.svm3$Survived <- predict(fit.svm3, newdata=testNew1)
output.svm3 <- subset(output.svm3, select=c(2:3))
write.csv(output.svm3, file="output.svm3.new.csv", row.names = F)

str(testNew1)
str(trainNew)

output.gbm1 <- testNew1
output.gbm1$Survived <- predict(fit.gbm1, newdata=testNew1)
output.gbm1 <- subset(output.gbm1, select=c(2:3))
write.csv(output.gbm1, file="output.gbm1.csv", row.names = F)











############################################################################################
#feature exploring

prop.table(table(trainNew$Survived, trainNew$Sex))




