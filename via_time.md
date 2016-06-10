library(ggplot2)
library(lubridate)
library(plyr)

setwd("H:/Projects/R/Via/Data")

list.files(getwd())

df <- read.csv("pass_time.csv")

df$date <- as.character(df$date)

df$wday <-wday(mdy(df$date))

df$weekend <- ifelse((df$wday==1),"Sunday",
                    ifelse((df$wday==7), "Saturday", "Weekday"))

df_wknd <- ddply(df, .(weekend, time_day), summarize, avg = mean(pass_tot))
df_wday <- ddply(df, .(wday, time_day), summarize, avg = mean(pass_tot))


write.csv(df, file="pass_time_v1.csv")

##weekday, sat, sun time
ggplot(df_wknd, aes(factor(time_day), avg, fill=factor(weekend))) + 
  geom_bar(position="dodge", stat="identity") +
  facet_grid(.~weekend)

ggplot(df_wday, aes(time_day, avg, fill=factor(wday))) + 
  geom_bar(position="dodge", stat="identity") +
  facet_grid(.~wday)


df_sat <- subset(df, wday==7)
df_sun <- subset(df, wday==1)
df_week <- subset(df, wday>1 & wday<7)

##fitting some linear models
fit0 <- lm(df$pass_tot ~ factor(df$weekend) * factor(df$time_day))
fit1 <- lm(df$pass_tot ~ factor(df$time_day))
fit2 <- lm(df$pass_tot ~ factor(df$weekend))
fit3 <- lm(df$pass_tot ~ factor(df$weekend) + factor(df$time_day))

fit4 <- lm(df_sat$pass_tot ~ factor(df_sat$time_day))
fit5 <- lm(df_sun$pass_tot ~ factor(df_sun$time_day))
fit6 <- lm(df_week$pass_tot ~ factor(df_week$time_day))


summary(fit0)
summary(fit1)
summary(fit2)
summary(fit3)
summary(fit4)
summary(fit5)
summary(fit6)

x<- plot(fit3)



