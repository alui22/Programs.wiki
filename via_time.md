library(ggplot2)

setwd("H:/Projects/R/Via/Data")

list.files(getwd())

df <- read.csv("pass_time1.csv")

ggplot(df) + geom_bar(aes(x=time_day), y=pass_tot)data=df)
names(df)



ggplot(df, aes(day_week, pass_tot,)) + 
  geom_bar(position="stack", stat="identity") 


+
  labs(x="Passengers", y="Count (1000's)") +
  ggtitle("Taxi Passenger Distribution") +
  scale_fill_brewer(name="Type", palette="Paired")

fit <- lm(df$pass_tot ~ factor(df$day_week) + factor(df$time_day) + factor(df$month))

summary(fit)

x<- plot(fit)


