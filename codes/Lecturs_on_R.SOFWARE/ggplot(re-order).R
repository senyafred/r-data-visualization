
##library(ggplot2)
##library(lock5data)

####### re-order functiomn
mtcars3 <-mtcars2 <-data.frame(car=rownames(mtcars), mtcars, row.names=NULL)
mtcars3
mtcars3$cyl <-mtcars2$cyl <-as.factor(mtcars2$cyl)
mtcars3$cyl
head(mtcars2)
###An Example of Unordered Bars/Point
#library(ggplot2)
#library(gridExtra)
x <-ggplot(mtcars2, aes(y=car, x=mpg))+geom_point(stat="identity")
y <-ggplot(mtcars2, aes(x=car, y=mpg)) +geom_bar(stat="identity") + coord_flip()
grid.arrange(x, y, ncol=2)

#Below we use the levels argument to factor in conjunction with order to order the levels of car by miles per gallong (mpg).
### An Example of Ordered Bars/Points
## Relevel the cars by mpg(miles per gallon)
mtcars3$car <-factor(mtcars2$car, levels=mtcars2[order(mtcars$mpg), "car"])
x <-ggplot(mtcars3, aes(y=car, x=mpg))+geom_point(stat="identity")
y <-ggplot(mtcars3, aes(x=car, y=mpg))+geom_bar(stat="identity")+coord_flip()
grid.arrange(x, y, ncol=2)

###Speeding Up the Workflow With the plotflow Package
  #Getting the plotflow package
#To get plotflow you can install the devtools package and use the install_github function:
install.packages("devtools")
library(devtools)
install_github("plotflow", "trinker")

#### What Does order_by do?
library(plotflow)
dat <-aggregate(cbind(mpg, hp, disp)~carb, mtcars, mean)
dat$carb <-factor(dat$carb)
dat$carb
library(ggplot2)

## Reset the data from Section 1
dat2 <-data.frame(car=rownames(mtcars), mtcars, row.names=NULL)
ggplot(order_by(car, ~ mpg, dat2), aes(x=car, y=mpg)) + 
  geom_bar(stat="identity") + 
  coord_flip() + ggtitle("Order Pretty Easy")


  ####example 2
y <- 1:9
x <- c(rep("B", 3), rep("A", 3), rep("C", 3))
plot(y ~ as.factor(x))

x1= factor(x, levels=c("B","A","C"))
dplot(y~ x1)
