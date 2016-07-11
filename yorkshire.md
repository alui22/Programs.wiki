library(ggplot2)
library(spatstat)
library(maptools)
library(ggmap)
library(sp)
library(raster)
library(binr)
library(Hmisc)

install.packages("binr")
install.packages("raster")

setwd("C:/Users/Anthony/Documents/Projects/Neene")
df <- read.csv("yorkshire.csv")
ggplot(df, aes(x,y)) + geom_point()

names(df)
bodyCluster <- kmeans(df[, 6:7], 3, nstart = 20)
df$cluster <- as.factor(bodyCluster$cluster)
bodyCluster$center

ggplot(df, aes(x,y, color=cluster)) + geom_point() 

p <- SpatialPoints(coords = df[,6:7])

pp = ppp(df$x,df$y) # all points in a (0,1) default window
d <- density.ppp(pp, sigma = 0.1)
dp <- density.ppp(pp, sigma = 0.1, at="points")

plot(p)

p <- as.ppp(p)
d <- density.ppp(p, sigma = 0.04)
plot(d)

??density.ppp







houston <- get_map(location = "london", zoom = 14, color = "bw",
                   source = "osm")
HoustonMap <- ggmap(houston, base_layer = ggplot(aes(x = x, y = y),
                                                 data = df))



HoustonMap +
        stat_density2d(aes(x = x, y = y, fill = , alpha = ),
                       bins = 5, geom = "polygon",
                       data = df) +
        scale_fill_gradient(low = "black", high = "red") +
        facet_wrap(~ day)




set.seed(1985)
x <- runif(20)
y <- runif(20)
p <- SpatialPoints(coords = matrix(c(x, y), ncol = 2))
plot(p)
summary(df)
pp = ppp(df$x,df$y,c(-2.5,-1.25), c(53.25,54)) # all points in a (0,1) default window
d <- density.ppp(pp, sigma = 0.1)
dp <- density.ppp(pp, sigma = 0.1, at="pixels")
plot(dp)

names(dp)

x <- data.frame(dp)

density <- data.frame(dp)


dr = raster(d)
xyFromCell(dr, which.max(dr))


#bin x
x$bin <- cut(x$value, breaks=5)
x$bin3 <- cut(x$value, breaks=c(0,25,50,75,100,125,150), labels=c("1","2","3","4","5","6"))

##ggmap of yorkshire
myLocation <- c(lon=-1.85 , lat=53.75)
myMap <- get_map(location=myLocation, source="google", maptype="terrain", crop= FALSE, zoom=10)

summary(x)
str(x)

ggmap(myMap, legend="topright") +        
        geom_point(aes(x=x, y= y),
                   data=x,
                   alpha=1,
                   color=x$bin3,
                   size = 1)


df_map <- x[,1:3]
ggmap(myMap, extent = "panel", legend="topright") + 
        geom_density2d(data = df_map, aes(x = x, y = y)) +
           stat_density2d(data = df_map, aes(x = x, y = y,  fill =value, alpha = ..level..),
                                             size = 0.01, bins = 16, geom = 'polygon')



ggmap(houston.map, extent = "panel", maprange=FALSE) +
        +   geom_density2d(data = W, aes(x = lon, y = lat)) +
        +   stat_density2d(data = W, aes(x = lon, y = lat,  fill = val, alpha = ..level..),
                           +                  size = 0.01, bins = 16, geom = 'polygon')
