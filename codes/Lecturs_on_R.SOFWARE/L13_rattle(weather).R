##30/07/15   LECTURE DAY-13..RATTLE..WEATHER DATA
#library("rattle"
data("weather")
attach(weather)

##qtn1...use a data mining technique to predict whether it wil rain tomorrow
  ##selecting 3 variables from d dataset..rainfall,rain2day,rain2moro
sub=weather[c(5,22,24)]
##obseve d fisrst 6obs

###to get d summary of d variables
summary(Sunshine)
     ####### 
library(Hmisc)
describe(Sunshine)
     ##########
library(fBasics)
basicStats(Sunshine)
  ####rattle interface
rattle()
###clasification...the decision tree is like a flow-chart type which uses a huristic algorithm.

# Histogram Plot for Sunshine
ar <- range(with(crs, select(dataset[sample,], Sunshine)))
#bw <- (ar[2]-ar[1])/nclass.FD(with(crs, dataset[sample,]$Sunshine))
p  <- ggplot(with(crs, select(dataset[sample,], Sunshine, RainTomorrow)), aes(x=Sunshine),na.rm=T) +
  geom_histogram(aes(y=..density..), fill="grey", colour="black") +
  geom_density(aes(colour=RainTomorrow)) +
  xlab("Sunshine\n\nRattle 2015-Jul-30 10:29:32 eghan") +
  ggtitle("Distribution of Sunshine (sample)\nby RainTomorrow") +
  labs(colour="", y="Density")
print(p)