#Set Working Directory
setwd("C:/Users/Anthony/Documents/Projects/Via")

library(bigrquery)
library(ggmap)
library(ggplot2)

get_access_cred()
auth_code <- "4/cw8-ldOrZiChwV6ju7zflngTd-_oIrifIZL7NITGUAY"

##Question 1
##How would you assess the efficiency of aggregating rides to/from each airport?

##JFK 
##40.6510, -73.7935
##40.6399, -73.7744

##LGA Terminal A
##40.7736, -73.8870
##40.7698, -73.8844

##LGA Terminal B
##40.7750, -73.8795
##40.7705, -73.8674

##LGA Terminal C, D
##40.7714, -73.8672
##40.7666, -73.8608

##Airport Dropoff Passenger Counts
project <- "via-challenge"
sql <- "SELECT 
                passenger_count,
                count(*) as pass_tot
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                (round(cast(dropoff_longitude as float), 4) between -73.7935 and -73.7744 and
                round(cast(dropoff_latitude as float), 4) between 40.6399 and 40.6510) or
                (round(cast(dropoff_latitude as float), 4) between 40.7698 and 40.7736 and
                round(cast(dropoff_longitude as float), 4) between -73.8870 and -73.8844) or
                (round(cast(dropoff_latitude as float), 4) between 40.7705 and  40.7750 and
                round(cast(dropoff_longitude as float), 4) between -73.8795 and -73.8674) or
                (round(cast(dropoff_latitude as float), 4) between 40.7666 and 40.7714 and
                round(cast(dropoff_longitude as float), 4) between -73.8672 and -73.8608)
        GROUP BY passenger_count
        ORDER BY passenger_count
        "
air_drop <- query_exec(sql, project=project)
air_drop$pass_dist <- paste(round((air_drop$pass_tot / sum(air_drop$pass_tot))
                                       *100,digits=2),"%",sep="")

air_drop$type <- "Dropoff"
air_drop


##Airport Pickup Passenger Counts
project <- "via-challenge"
sql <- "SELECT 
                passenger_count,
                count(*) as pass_tot
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                (round(cast(pickup_longitude as float), 4) between -73.7935 and -73.7744 and
                round(cast(pickup_latitude as float), 4) between 40.6399 and 40.6510) or
                (round(cast(pickup_latitude as float), 4) between 40.7698 and 40.7736 and
                round(cast(pickup_longitude as float), 4) between -73.8870 and -73.8844) or
                (round(cast(pickup_latitude as float), 4) between 40.7705 and  40.7750 and
                round(cast(pickup_longitude as float), 4) between -73.8795 and -73.8674) or
                (round(cast(pickup_latitude as float), 4) between 40.7666 and 40.7714 and
                round(cast(pickup_longitude as float), 4) between -73.8672 and -73.8608)
        GROUP BY passenger_count
        ORDER BY passenger_count
        "
air_pick <- query_exec(sql, project=project)
air_pick$pass_dist <- paste(round((air_pick$pass_tot / sum(air_pick$pass_tot))
                                  *100,digits=2),"%",sep="")
air_pick$type <- "Pickup"
air_pick

air_pass <- rbind(air_drop, air_pick)

ggplot(air_pass, aes(passenger_count, pass_tot/1000, fill=factor(type))) + 
        geom_bar(position="stack", stat="identity") +
        labs(x="Passengers", y="Count (1000's)") +
        ggtitle("Taxi Passenger Distribution") +
        scale_fill_brewer(name="Type", palette="Paired")


##Question 2
##How does this compare to our current area of service (e.g. the Upper East Side)?
##Email Saar and ask about Via data?

##Question 3
##Which of the airport expansion options is most beneficial and why? 
##Volume and passengers to which airport
##Breakout by airport
project <- "via-challenge"
sql <- "SELECT 
                passenger_count,
                count(*) as pass_tot
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                (round(cast(pickup_longitude as float), 4) between -73.7935 and -73.7744 and
                round(cast(pickup_latitude as float), 4) between 40.6399 and 40.6510) or
                (round(cast(dropoff_longitude as float), 4) between -73.7935 and -73.7744 and
                round(cast(dropoff_latitude as float), 4) between 40.6399 and 40.6510)    
        GROUP BY passenger_count
        ORDER BY passenger_count
        "

jfk <- query_exec(sql, project=project)
jfk$airport <- "JFK"

project <- "via-challenge"
sql <- "SELECT 
                passenger_count,
                count(*) as pass_tot
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                (round(cast(pickup_latitude as float), 4) between 40.7698 and 40.7736 and
                round(cast(pickup_longitude as float), 4) between -73.8870 and -73.8844) or
                (round(cast(pickup_latitude as float), 4) between 40.7705 and  40.7750 and
                round(cast(pickup_longitude as float), 4) between -73.8795 and -73.8674) or
                (round(cast(pickup_latitude as float), 4) between 40.7666 and 40.7714 and
                round(cast(pickup_longitude as float), 4) between -73.8672 and -73.8608) or
                (round(cast(dropoff_latitude as float), 4) between 40.7698 and 40.7736 and
                round(cast(dropoff_longitude as float), 4) between -73.8870 and -73.8844) or
                (round(cast(dropoff_latitude as float), 4) between 40.7705 and  40.7750 and
                round(cast(dropoff_longitude as float), 4) between -73.8795 and -73.8674) or
                (round(cast(dropoff_latitude as float), 4) between 40.7666 and 40.7714 and
                round(cast(dropoff_longitude as float), 4) between -73.8672 and -73.8608)
        GROUP BY passenger_count
        ORDER BY passenger_count
        "
lga <- query_exec(sql, project=project)
lga$airport <- "LGA"

air_location <- rbind(jfk,lga)

ggplot(air_location, aes(passenger_count, pass_tot/1000, fill=factor(airport))) + 
        geom_bar(position="dodge", stat="identity") +
        labs(x="Passengers", y="Count (1000's)") +
        ggtitle("Airport Passenger Distribution") +
        scale_fill_discrete(name="Type")



##Question 4
##Would you launch airports as a separate service or as a new service? Why?
##Are most pickups from Manhattan?

##Analyze the location where passengers are picked up for LGA and JFK.
##Pull zip codes and compare if its within range of Via's service.
##If there are many LGA/JFK pickups within range then the service can be combined.

project <- "via-challenge"
sql <- "SELECT 
                round(cast(pickup_latitude as float), 4) as lat,
                round(cast(pickup_longitude as float), 4) as long,
                count(*) as pickup_tot
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                (round(cast(dropoff_latitude as float), 4) between 40.7698 and 40.7736 and
                round(cast(dropoff_longitude as float), 4) between -73.8870 and -73.8844) or
                (round(cast(dropoff_latitude as float), 4) between 40.7705 and  40.7750 and
                round(cast(dropoff_longitude as float), 4) between -73.8795 and -73.8674) or
                (round(cast(dropoff_latitude as float), 4) between 40.7666 and 40.7714 and
                round(cast(dropoff_longitude as float), 4) between -73.8672 and -73.8608)
        GROUP BY lat, long
        "
pick_loc <- query_exec(sql, project=project)




##Analyze the location where passengers are dropped off from LGA and JFK.
##Pull zip codes and compare if its within range of Via's service.
##If there are many LGA/JFK dropoffs within range then the service can be combined.

sql <- "SELECT 
                round(cast(pickup_latitude as float), 4) as lat,
                round(cast(pickup_longitude as float), 4) as long,
                count(*) as pickup_tot
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                (round(cast(pickup_latitude as float), 4) between 40.7698 and 40.7736 and
                round(cast(pickup_longitude as float), 4) between -73.8870 and -73.8844) or
                (round(cast(pickup_latitude as float), 4) between 40.7705 and  40.7750 and
                round(cast(pickup_longitude as float), 4) between -73.8795 and -73.8674) or
                (round(cast(pickup_latitude as float), 4) between 40.7666 and 40.7714 and
                round(cast(pickup_longitude as float), 4) between -73.8672 and -73.8608) or
        GROUP BY lat, long
  "
drop_loc <- query_exec(sql, project=project)


##Question 5
##Would you launch airport rides during all our hours of service (6am-12am on weekdays and 10am-12am on Saturdays) or only for certain hours? Which hours?
##Pickup day of week, time of day

##Question 6
##How would you price airport rides and why (our current model is a $5.00 flat fee weekdays before 9pm and $5.95 weeknights after 9pm and all day Saturdays)?
##Charge more when its high volume, rush hour

















##Time
project <- "via-challenge"
sql <- "SELECT 
        cast(trip_distance as float) as trip_dist,
        avg(cast(trip_time_in_secs as float) / 60) as mins_avg
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                round(cast(dropoff_longitude as float), 4) between -73.7935 and -73.7744 and
                round(cast(dropoff_latitude as float), 4) between 40.6399 and 40.6489 and 
                cast(trip_time_in_secs as float) > 0 and
                cast(trip_distance as float) < 500
        GROUP BY trip_dist
        ORDER BY trip_dist
        "
jfk_pick_time <- query_exec(sql, project=project)
jfk_pick_time

jfk_pick_time1 <- subset(jfk_pick_time, jfk_pick_time$mins_avg < 240)
hist(jfk_pick_time1$mins_avg)
hist(jfk_pick_time1$trip_dist)
?subset


ggplot(jfk_pick_time, aes(x=trip_distance, y=mins_avg)) + geom_point()

str(jfk_pick_time1)
qplot(trip_dist, mins_avg, data=jfk_pick_time1, geom="line",
      xlab="Distance", ylab="Time", main="JFK Time")

str(jfk_pick_time)
summary(jfk_pick_time)

?qplot


sql <- "SELECT 
round(cast(dropoff_longitude as float), 4) as long,
round(cast(dropoff_latitude as float), 4) as lat,
sum(cast(passenger_count as float)) as num_pass,
count(*) as num_drop

FROM [imjasonh-storage:nyctaxi.trip_data]
WHERE
round(cast(dropoff_longitude as float), 4) between -73.7935 and -73.7744 and
round(cast(dropoff_latitude as float), 4) between 40.6399 and 40.6489
group by lat, long
"
jfk_drop <- query_exec(sql, project=project)


sql <- "SELECT 
sum(cast(passenger_count as float)) as pass_tot,
count(*) as drop_tot

FROM [imjasonh-storage:nyctaxi.trip_data]
WHERE
round(cast(dropoff_longitude as float), 4) between -73.7935 and -73.7744 and
round(cast(dropoff_latitude as float), 4) between 40.6399 and 40.6489

"
jfk_drop_tot <- query_exec(sql, project=project)

jfk_drop_tot

#Total passengers dropped off at JFK 2,017,539
#Total rides dropped off at JFK 1,151,151



sum(trip_data$num_pass)
sum(trip_data$num_drop)




plot <- ggplot(trip_data, aes(x=long, y=lat)) +
        geom_point(size=0.06) +        
        scale_x_continuous(limits=c(-74.15, -73.7004), breaks = seq(-74.15, -73.7004, .1)) +
        scale_y_continuous(limits=c(40.5774, 40.9176), breaks = seq(40.5774, 40.9176, .1))
png("nyc_taxi_1.png", w=600, h=600)
plot
dev.off()







names(trip_data)
df<-trip_data[,c(8,13,14)]

df$passenger_count <- as.numeric(df$passenger_count)
df$dropoff_longitude <- as.numeric(df$dropoff_longitude)
df$dropoff_latitude <- as.numeric(df$dropoff_latitude)

str(df$dropoff_longitude)

plot <- ggplot(df, aes(x=dropoff_longitude, y=dropoff_latitude)) +
               geom_point(size=0.06) +

                       scale_x_continuous(limits=c(-74.15, -73.7004)) +
                       scale_y_continuous(limits=c(40.5774, 40.9176))

png("nyc_taxi_2.png", w=600, h=600)
plot
dev.off()

getwd()




sql <- "SELECT *
        FROM [imjasonh-storage:nyctaxi.trip_data]
        WHERE
                round(cast(dropoff_latitude as float), 2) = 40.64 and
                round(cast(dropoff_longitude as float), 2) = -73.78

        LIMIT 100000"
trip_data <- query_exec(sql, project=project)


sql1 <- "SELECT min(pickup_datetime), max(pickup_datetime)
        FROM [imjasonh-storage:nyctaxi.trip_data]
        "
query_exec(sql1, project=project)

sql2 <- "SELECT *
        FROM [imjasonh-storage:nyctaxi.trip_data]
        where month(date(pickup_datetime)) = 8
        "
trip_aug13 <- query_exec(sql2, project=project)









df <- trip_data
df$dropoff_longitude <- as.numeric(df$dropoff_longitude)
df$dropoff_latitude <- as.numeric(df$dropoff_latitude)
str(df)






names(trip_data)

map_test <- get_map(location = c(lon = mean(as.numeric(trip_data$dropoff_lon), na.rm=T),
                                 lat = mean(as.numeric(trip_data$dropoff_lat), na.rm=T)),
                                 zoom = 4,
                                 maptype = "satellite",
                                 scale = 2)
ggmap(map_test)

?StatIdentity
?get_map

str(trip_data$dropoff_lon)


?mean

mapgilbert <- get_map(location = c(lon = mean(df$lon), lat = mean(df$lat)), zoom = 4,
                      maptype = "satellite", scale = 2)
