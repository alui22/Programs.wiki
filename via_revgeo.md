library(bigrquery)
library(ggmap)


setwd("H:/Projects/R/Via/Data")

pass_loc <- read.csv("pass_loc1.csv")


pass_loc1 <- pass_loc
pass_loc1$V4 <- as.character(pass_loc1$V4)




##Cut down to Via service area
pass_loc2 <- subset(pass_loc1 , lat > 40.70073 & lat < 40.81487 & long >-74.025805 & long < -73.923798)
sum(pass_loc2$pass_tot)

##Generate Visual for pickup and/or dropoff locations
myLocation <- c(lon=-73.8993, lat=40.7223)
myMap <- get_map(location=myLocation, source="google", maptype="terrain", crop= FALSE, zoom=11)

ggmap(myMap) +
  geom_point(aes(x=long, y= lat), data=pass_loc2, alpha=.25, color="darkred", size = 1)


##Just missing
pass_loc_exist <- subset(pass_loc2, V4 != "NA")
pass_loc_miss <- subset(pass_loc2, is.na(V4))

##Reverse Geo
for(i in 1001:nrow(pass_loc_miss)) {
  pass_loc_miss[i, 5] <- revgeocode(c(pass_loc_miss[i,3], pass_loc_miss[i,2]), override_limit=T)  
  #row <- dataFrame[i,]
  # do stuff with row
}

pass_loc_exist1 <- subset(pass_loc_miss, V4 != "NA")
pass_loc_miss1 <- subset(pass_loc_miss, is.na(V4))

for(i in 1:nrow(pass_loc_miss1)) {
  pass_loc_miss1[i, 5] <- revgeocode(c(pass_loc_miss1[i,3], pass_loc_miss1[i,2]), override_limit=T)  
  #row <- dataFrame[i,]
  # do stuff with row
}

pass_loc_complete <- rbind(pass_loc_exist, pass_loc_exist1, pass_loc_miss1)

str(pass_loc_complete)


write.csv(pass_loc_complete, "pass_loc_complete.csv")
