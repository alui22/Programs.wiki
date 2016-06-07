install.packages("lubridate")
install.packages("stringer")

library(ggmap)
library(lubridate)
library(plyr)
library(stringer)

setwd("H:/Projects/R/Via")
list.files(getwd())

df <- read.csv("taxi_sample.csv")

head(df)
str(df)


##Generate Visual for pickup and/or dropoff locations
myLocation <- c(lon=-73.8993, lat=40.7223)
myMap <- get_map(location=myLocation, source="google", maptype="terrain", crop= FALSE, zoom=11)

ggmap(myMap) +
  geom_point(aes(x=pickup_longitude, y= pickup_latitude), data=df, alpha=.5, color="darkred", size = 2) +
  geom_point(aes(x=dropoff_longitude, y= dropoff_latitude), data=df, alpha=.2, color="lightblue", size = 1)

##Group by coordinates before converting to address and zipcode
df$dropoff_latitude <- round(df$dropoff_latitude, 2)
df$dropoff_longitude <- round (df$dropoff_longitude, 2)

df1 <-ddply(df, .(dropoff_latitude, dropoff_longitude), nrow)
df2 <- df1[2:10,]
df2$drop_addy <- mapply(FUN = function(lon, lat) revgeocode(c(lon, lat)), df2$dropoff_longitude, df2$dropoff_latitude)
df2$zip <- regmatches(df2$drop_addy, regexpr("[0-9]{5}", df2$drop_addy))


##Find the distribution of taxi rides that originate from Via locations and drop off at JFK or LGA
##Find the distribution of taxi rides that originate from JFK or LGA and drop off in via locations
##Find trifecta of distribution

midtown and below
10004
10280
10006
10005
10038
10007
10281
10282
10013
10002
10012
10014
10009
10003
10011
10278
10271
10016
10010
10001
uptown
10018
10017
10036
10022
10019
10020
10065
10023
10021
10075
10024
10028
10128
10025
10029
10026
10027
10035





df$text_addressrevgeocode

df$pickup_addy <- mapply(FUN = function(lon, lat) revgeocode(c(lon, lat)), df$pickup_longitude, df$pickup_latitude)
df$dropoff_addy <- mapply(FUN = function(lon, lat) revgeocode(c(lon, lat)), df$dropoff_longitude, df$dropoff_latitude)

##For dropoff to LGA and JFK, how many of the rides pickup from specific zip codes that are within range? Hours?
##For pickup from LGA and JFK, how many of the rides dropoff from specific zip codes that are within range? Hours?

df_sample <- df[1:50,]
df_sample$pickup_addy <- mapply(FUN = function(lon, lat) revgeocode(c(lon, lat)), df_sample$pickup_longitude, df_sample$pickup_latitude)
df_sample$dropoff_addy <- mapply(FUN = function(lon, lat) revgeocode(c(lon, lat)), df_sample$dropoff_longitude, df_sample$dropoff_latitude)

str(df_sample)




##