library(dplyr)
library(read.table)


setwd("H:/Projects/R/Kaggle/digit")

train <- fread("train.csv")


#split training data into list by label number
digit_groups <- split(train, train$label)


# Remove label column in each
dg2 <- lapply(digit_groups, function(x) { x[["label"]] <- NULL; x })

gs1 = grey(c(0:128)/128)


# Pixel-wise function
pixel_wise <- function(df, func) {
  output <- apply(t(df),1,func)
  u <- matrix(output, ncol = 28)
  v <- u
  for(i in 1:28)  {
    v[i,] <- rev(u[i,])
  }
  image(v, col = gs1, axes = FALSE)
}

# Plot each digits mean
par(mfrow=c(4,3))
plot <- lapply(dg2, pixel_wise, func = mean)
title("Pixel-wise Mean", outer=TRUE, line = -2)


# Plot each digits median
par(mfrow=c(4,3))
plot <- lapply(dg2, pixel_wise, func = median)
title("Pixel-wise Median", outer=TRUE, line = -2)


par(mfrow=c(4,3))
# Plot each digits standard deviation
plot <- lapply(dg2, pixel_wise, func = sd)
title("Pixel-wise Standard Deviation", outer=TRUE, line = -2)

par(mfrow=c(1,1))
####################
#sample and test
mysample <- train[sample(1:nrow(train), 5000,
                          replace=FALSE),] 
mysample1 <- mysample
mysample1$label <- NULL

digit.pca <- princomp(mysample1,
                 center = TRUE,
                 scale. = TRUE) 

summary(digit.pca)
loadings(digit.pca) # pc loadings

plot(digit.pca,type="lines") # scree plot
digit.pca$scores # the principal components
biplot(digit.pca) 

digit.pca[1]

digit.pca$scores[,1:10]

mysample.pca <- data.frame(cbind(mysample$label, digit.pca$scores[,1:10]))
colnames(mysample.pca)[1] <- "label"

library(caret)


inTrain <- createDataPartition(y=mysample.pca$label, p=0.85)[[1]]
train.s <- mysample.pca[inTrain,]
test.s <- mysample.pca[-inTrain,]

fit.rpart <- train(factor(label) ~ . , data=train.s, method="rpart")

confusionMatrix(test.s$label, predict(fit.rpart, newdata=test.s))



trainctrl <- trainControl(verboseIter = TRUE)
fit.knn <- train(factor(label) ~ . , data=train.s, method="knn", trControl=trainctrl)

confusionMatrix(test.s$label, predict(fit.knn, newdata=test.s))


outcome <- test.s
outcome$pred <- predict(fit.knn, newdata=test.s)
