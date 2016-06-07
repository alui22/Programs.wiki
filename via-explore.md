setwd("C:/Users/Anthony/Documents/Projects/Via")
library(ggmap)

myLocation <- c(lon = -73.872161, lat = 40.720370)
myMap <- get_map(location=myLocation, source="google", maptype="terrain", crop=FALSE, zoom = 11)
ggmap(myMap)

test_coor <- trip_data[1:100,]


test_coor$textAddress <- mapply(FUN = function(lon, lat) revgeocode(c(lon, lat)),
                                as.numeric(test_coor$pickup_longitude),
                                        as.numeric(test_coor$pickup_latitude))






test_coor$location <- revgeocode(location = c(as.numeric(test_coor$pickup_longitude[1]),
                                              as.numeric(test_coor$pickup_latitude[1])))
??revgeocode



ggmap(myMap) + geom_point(aes(x = as.numeric(test_coor$pickup_longitude),
                              y = as.numeric(test_coor$pickup_latitude)),
                        data = test_coor,
                        alpha = .5, color="darkred", size = 1.5)
+ geom_point(aes(x = as.numeric(test_coor$dropoff_longitude),
                 y = as.numeric(test_coor$dropoff_latitude)),
             data = test_coor,
             alpha = .5, color="darkred", size = 1.5)


?get_map
osm <- get_openstreetmap(urlonly = TRUE)
ggmap(osm)

qmap(location = "new york city", zoom = 14, source = "osm")








##Query for data
project <- "via-challenge"
sql <- "SELECT *
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                (round(cast(pickup_longitude as float), 4) between -73.7935 and -73.7744 and
                round(cast(pickup_latitude as float), 4) between 40.6399 and 40.6510) or
                (round(cast(dropoff_longitude as float), 4) between -73.7935 and -73.7744 and
                round(cast(dropoff_latitude as float), 4) between 40.6399 and 40.6510)

        limit 50000
        "

taxi_sample <- query_exec(sql, project=project)

write.csv(taxi_sample, file="taxi_sample.csv")
