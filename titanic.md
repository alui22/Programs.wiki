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

library(sm)

install.packages("sm")

#read in data
train <- fread("train.csv")
test <- fread("test.csv")

summary(train)
head(train)
str(train)





#################################
#data exploration

#appears that females have a better chance of survival
ggplot(train, aes(x=Sex, fill=factor(Survived)))+
  geom_bar(stat="count", position="stack")

#appears 1st class has the best chance, 2nd class lower, and 3rd class least chance of survival
ggplot(train, aes(x=Pclass, fill=factor(Survived)))+
  geom_bar(stat="count", position="stack")

#appears children have a better chance of survival
ggplot(train, aes(x=Age)) +
  geom_density(aes(group=factor(Survived), colour=factor(Survived), fill=factor(Survived)),
               alpha=0.3)

#appears higher fares have a better chance of survival
ggplot(train, aes(x=Fare)) +
  geom_density(aes(group=factor(Survived), colour=factor(Survived), fill=factor(Survived)),
               alpha=0.3)

########################
#feature extraction

df <- rbind(train, test, fill=T)

#name
df$Title <- gsub('(.*, )|(\\..*)', '', df$Name)
table(df$Title)

#nobility and job titles
nob_title <- c('Lady', 'the Countess', 'Sir', 'Master', 'Jonkheer')
job_title <- c('Capt', 'Col', 'Dr', 'Rev', 'Major')

#reassign mlle, ms, mme, dona, don accordingly
df$Title[df$Title == 'Mlle']        <- 'Miss' 
df$Title[df$Title == 'Ms']          <- 'Miss'
df$Title[df$Title == 'Mme']         <- 'Mrs' 
df$Title[df$Title == 'Dona']         <- 'Mrs' 
df$Title[df$Title == 'Don']         <- 'Mr' 

df$Title[df$Title %in% nob_title]  <- 'Nobility'
df$Title[df$Title %in% job_title]  <- 'Position'

#appears that Miss, Mrs, Nobility have a better chance of survival than Mr, Position
ggplot(df, aes(x=Title, fill=factor(Survived)))+
  geom_bar(stat="count", position="stack")




#feature extraction from cabin
df$ifCabin[df$Cabin == ""]        <- 'No Cabin'
df$ifCabin[df$Cabin != ""]        <- 'Cabin'

dfCabin <- subset(df, ifCabin == "Cabin")

#appears that passengers with a cabin had a better chance of survival
ggplot(df, aes(x=ifCabin, fill=factor(Survived)))+
  geom_bar(stat="count", position="stack")


df$cabin_loc <- substr(df$Cabin, 1, 1)
df$cabin_loc[df$ifCabin == "No Cabin"] <- "No Cabin"

##appears that cabin B, C, D, E, F have a better chance of survival than A, G, and T
ggplot(df, aes(x=cabin_loc, fill=factor(Survived)))+
  geom_bar(stat="count", position="stack")






#Ticket
summary(df$Ticket)
head(df$Ticket)

df$ticket_len <- nchar(df$Ticket)

ggplot(df, aes(x=ticket_len, fill=factor(Survived)))+
  geom_bar(stat="count", position="stack")


require(stringr)
df$TktPre <- NA
df$TktNum <- NA
# Get the raw TktPre (or NA), TktNum
df[,c('TktPre','TktNum')] <- stri_match(df$Ticket, regex='(.* )?([0-9]+)' ) [,-1]
# Postprocess punctuation out of TktPre
tr$TktPre <- str_replace_all(str_to_upper(tr$TktPre), '[.]', '') # you can also include ' ' and '/' in the '[...]' regex to be removed

# or here's the table...
table(str_replace_all(str_to_upper(tr$TktPre), '[ .]', ''), useNA='ifany')








#fam
df$Family <- df$SibSp + df$Parch


#appears that family of 1,2,3 have a better chance of survival
ggplot(train, aes(x=factor(Family), fill=factor(Survived)))+
  geom_bar(stat="count", position="stack")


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

fit.svm.s4 <- svm(factor(train.s$Survived) ~ Title + factor(Pclass) + factor(Family) + Sex + Age + Fare + PassengerId + cabin_loc,
                  data=train.s,
                  kernel="radial", cost=1, gamma=0.5)

confusionMatrix(test.s$Survived, predict(fit.svm.s4, newdata=test.s))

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

fit.svm4 <- svm(factor(trainNew$Survived) ~ Title + factor(Pclass) + factor(Family) + Sex + Age + Fare + PassengerId + cabin_loc,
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


output.svm4 <- testNew1
output.svm4$Survived <- predict(fit.svm4, newdata=output.svm4)
output.svm4 <- subset(output.svm4, select=c(2:3))
write.csv(output.svm4, file="output.svm4.new.csv", row.names = F)

str(testNew1)
str(trainNew)

output.gbm1 <- testNew1
output.gbm1$Survived <- predict(fit.gbm1, newdata=testNew1)
output.gbm1 <- subset(output.gbm1, select=c(2:3))
write.csv(output.gbm1, file="output.gbm1.csv", row.names = F)











############################################################################################
#feature exploring

prop.table(table(trainNew$Survived, trainNew$Sex))




