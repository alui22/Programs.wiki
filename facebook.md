library(ggplot2)
library(dplyr)
library(caret)
library(class)
library(KODAMA)
library(FNN)
library(ranger)
library(randomForest)
install.packages("GBM")

setwd("H:/Projects/R/Kaggle")

train <- read.csv("train.csv")
test <- read.csv("test.csv")
#sample <- read.csv("sample_submission.csv", nrows=1000)
#sample_test <- read.csv("submission.csv", nrows=1000)

glimpse(train)

train_s <- sample_frac(train, 0.1)
test_s <- sample_frac(train, 0.001)


#Extract values from time
createTime = function(df) {
  df %>% 
    mutate(hour = (time/60) %% 24,
           wday = (time/(60*24)) %% 7,
           month = (time/(60*24*30)) %% 12,
           year = (time/(60*24*365)),
           day = (time/(60*24)) %% 365
    )
}  
train <- createTime(train)
test <- createTime(test)

train_s <- createTime(train_s)
test_s <- createTime(test_s)

#Add bins
#train_s$bin <- cut(train_s$y, breaks = seq(0.0, 10, by = .1), labels = 1:100)





########################################################################################
##FNN kNN using 3 nearest neighbors
#fit.knn1 <- knn(train=train[,2:3], test=test[,2:3], cl=as.factor(train[,6]), k=3)

##FNN kNN with new variables
fweight = function(df) {
  df %>% 
    mutate(x = x * 500,
           y = y * 1000,
           hour = hour * 4,
           wday = wday * 3,
           month = month * 2,
           year = year * 10,
           day = day / 22
           
    )
}  

train <- fweight(train)
test <- fweight(test)

train_s <- fweight(train_s)
test_s <- fweight(test_s)

fit.knnw <- knn(train=train[,c(2,3,7,8,9,10,11)], test=test[,c(2,3,6,7,8,9,10)], cl=as.factor(train[,6]), k=3)

fit.knns <- knn(train=train_s[,c(2,3,7,8,9,10,11)], test=test_s[,c(2,3,6,7,8,9,10)], cl=as.factor(train_s[,6]), k=3)

#Prediction rate
preds <- as.character(fit.knns)
truth <- as.character(test_s$place_id)
mean(truth==preds)

##Find values of the 3 closest
indices <- attr(fit.knnw, "nn.index")
closest.labels = data.frame(apply(indices, 2, function(col) train[col,6]))
options(scipen = 999)
write.csv(closest.labels, "closest.labels.csv", row.names=F)

#New dataset with predicted values

closest.labels$place_id = paste(closest.labels$X1, closest.labels$X2, closest.labels$X3, sep=" ")
closest.labels$row_id <- seq.int(nrow(closest.labels))-1

##Submission File for kNN
options(scipen = 999)
write.csv(closest.labels[,c(5,4)], "submission_knn_new.csv", row.names=F)







########################
##test new variables
########################
fit.knn1 <- knn(train=train_s[,2:3], test=test_s[,2:3], cl=as.factor(train_s[,6]), k=3)
preds1 <- as.character(fit.knn1)
truth1 <- as.character(test_s$place_id)
mean(truth1==preds1)

x <- train
y <- test

#use time
x$hour = (x$time/60) %% 24
x$weekday = (x$time/(60*24)) %% 7
x$month = (x$time/(60*24*30)) %% 12 #month-ish
x$year = x$time/(60*24*365)
x$day = x$time/(60*24) %% 365

#use time y
y$hour = (y$time/60) %% 24
y$weekday = (y$time/(60*24)) %% 7
y$month = (y$time/(60*24*30)) %% 12 #month-ish
y$year = y$time/(60*24*365)
y$day = y$time/(60*24) %% 365

#scale
s = 2
l = 125
w = 500

create_matrix = function(train) {
  cbind(s*train$y,
        train$x,
        train$hour/l,
        train$weekday/w,
        train$year/w,
        train$month/w,
        train$time/(w*60*24*7))
}

X_tr = create_matrix(x)
X_val = create_matrix(y)


#scaled model
fit.knn2 <- knn(train=X_tr, test=X_val, cl=as.factor(x$place_id), k=15)
preds2 <- as.character(fit.knn2)
truth2 <- as.character(y$place_id)
mean(truth2==preds2)



##
##Random Forest
##

train_s <- subset(train, x<=2 & y <= 2)
test_s <- sample_frac(train_s, .01)

tr1 <- sample_frac(train_s, .5)
ts1 <- sample_frac(train_s, .05)


tr1$place_id <- as.factor(tr1$place_id) # ranger needs factors for classification

model_rf <- ranger(place_id ~ x + y ,
                   tr1,
                   num.trees = 100,
                   write.forest = T,
                   importance = "impurity")

pred = predict(model_rf, ts1)
pred = pred$predictions
accuracy = mean(pred == ts1$place_id) 



head(pred)
head(ts1$place_id)


summary(model_rf)

model_rf <- randomForest(place_id ~ x + y,
                   data = x,
                   ntree = 50,
                   keep.forest = F,
                   importance = T)

set.seed(4543)
data(mtcars)
mtcars.rf <- randomForest(mpg ~ ., data=mtcars, ntree=1000,
                          keep.forest=FALSE, importance=TRUE)



df_sub %>%
  ggplot(aes(x, y, z = accuracy)) +
  stat_summary_2d(fun = mean, bins = 50)


df_sub %>%
  group_by(place_id) %>% 
  summarise(count_place = length(place_id)) %>%
  top_n(n=10, wt=count_place) %>%
  arrange(desc(count_place)) ->
  top_places

places <- subset(df_sub, place_id %in% top_places$place_id)

places %>%
  ggplot(aes(x, y, colour = as.factor(place_id))) +
  geom_point() +
  lims(x = c(0, .5), y = c(0, .5))


df_sub %>% 
  group_by(place_id) %>% 
  summarise(mean_x = mean(x), sd_x = sd(x), mean_y = mean(y), sd_y = sd(y)) %>%
  arrange(desc(sd_x))


set.seed(20)
placeCluster <- kmeans(places[,2:3], 10, nstart=20)
table(placeCluster$cluster, places$place_id)


placeCluster$cluster <- as.factor(placeCluster$cluster)
ggplot(places, aes(x, y, color = placeCluster$cluster)) + geom_point()



fit1 <- tree(as.factor(place_id) ~ x + y, data=places)
fit1.pred <- predict(fit1, places, type="class")

confusionMatrix(places$place_id, fit1.pred)







fit2 <- knn(train=df_sub[,2:3], test=df_sub[,2:3], cl=df_sub[,6], k=100)
fit2.pred <- predict(fit2, df_sub, type="class")
df_sub[1:50, 6]



x$place_id <- as.factor(x$place_id)
str(x)
x<-cbind(df_sub[,1:6], fit2)

preds <- as.character(fit2)
truth <- as.character(x$place_id)

mean(truth==preds)





##R Scripts

train %>% filter(x > 1, x <= 1.25, y > 2.5, y <= 2.75) -> sample

sample$place_id <- as.factor(sample$place_id)

sampletrain = sample[sample$time < 7.3e5,]
sampletest = sample[sample$time >= 7.3e5,] 

sampletrain <- sampletrain %>% 
  mutate(minute = time %% (24*60),
         hour = round(minute / 60),
         day = (time-minute)/(24*60),
         wday = day %% 7,
         month = day/30 %% 12)

sampletest <- sampletest %>% 
  mutate(minute = time %% (24*60),
         hour = round(minute / 60),
         day = (time-minute)/(24*60),
         wday = day %% 7,
         month = day/30 %% 12)

head(sampletrain)

model_rf <- ranger(place_id ~ x + y + accuracy + hour + wday + month,
                   sampletrain,
                   num.trees = 100,
                   write.forest = TRUE,
                   importance = "impurity")

pred = predict(model_rf, sampletest)
predictions = pred$predictions
print('Accuracy =')
mean(predictions == sampletest$place_id) 

sort(model_rf$variable.importance, decreasing=T)

model_rf1 <- ranger(place_id ~ x + y,
                   sampletrain,
                   num.trees = 100,
                   write.forest = TRUE,
                   importance = "impurity")

pred1 = predict(model_rf1, sampletest)
predictions1 = pred1$predictions
mean(predictions1 == sampletest$place_id) 

model_rf2 <- ranger(place_id ~ x + y + hour + wday + minute + day,
                    sampletrain,
                    num.trees = 100,
                    write.forest = TRUE,
                    importance = "impurity")

pred2 = predict(model_rf2, sampletest)
predictions2 = pred2$predictions
mean(predictions2 == sampletest$place_id) 

sort(model_rf2$variable.importance, decreasing=T)



model_rf3 <- ranger(place_id ~ x + y + hour + wday + minute + day + accuracy,
                    sampletrain,
                    num.trees = 100,
                    write.forest = TRUE,
                    importance = "impurity")

pred3 = predict(model_rf3, sampletest)
predictions3 = pred3$predictions
mean(predictions3 == sampletest$place_id) 

sort(model_rf3$variable.importance, decreasing=T)




#######################################################################################################################

##choose model
##split dataset into grid

train_s %>% filter(bin == 1 | bin == 2, x<2.5) -> fb1

fb1$place_id <- as.factor(fb1$place_id)

sampletrain_fb1 = fb1[fb1$time < 7.3e5,]
sampletest_fb1 = fb1[fb1$time >= 7.3e5,] 

str(sampletrain_fb1)

model_rf <- ranger(place_id ~ x + y + accuracy + hour + wday,
                   sampletrain_fb1,
                   num.trees = 100,
                   write.forest = TRUE,
                   importance = "impurity")

pred = predict(model_rf, sampletest_fb1)
predictions = pred$predictions
print('Accuracy =')
mean(predictions == sampletest_fb1$place_id) 

sort(model_rf$variable.importance, decreasing=T)



df
length(df_sample$bin)

split(df, df$bin)



##run models

model_rf <- ranger(place_id ~ x + y + accuracy + hour + wday,
                   sampletrain_fb1,
                   num.trees = 100,
                   write.forest = TRUE,
                   importance = "impurity")



##combine with kNN output



##bin it
bin_it <- function(dat) {
  dat$bin_x <- cut.default(dat$x, breaks = 500, labels = FALSE)
  dat$bin_y <- cut.default(dat$y, breaks = 1000, labels = FALSE)
  dat$bins <- paste(dat$bin_x, dat$bin_y)
  dat}
train.bin <- bin_it(train_s)
str(train.bin)


train.bin$place_id <- as.factor(train.bin$place_id)
train.bin1 <- subset(train.bin, bin_x > 250 & bin_x <260 & bin_y > 400 & bin_y < 450)
str(train.bin)

train.bin1_tr = train.bin1[train.bin1$time < 7.3e5,]
train.bin1_ts = train.bin1[train.bin1$time >= 7.3e5,] 


model_rf.bin1 <- ranger(place_id ~ x + y + accuracy + hour + wday,
                  train.bin1_tr,
                   num.trees = 100,
                   write.forest = TRUE,
                   importance = "impurity")

pred.bin1 = predict(model_rf.bin1, train.bin1_ts)
predictions.bin1 = pred.bin1$predictions
print('Accuracy =')
mean(predictions.bin1 == train.bin1_ts$place_id) 