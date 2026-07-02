library(ggplot2)
library(Lock5Data)


#### qlot()
install.packages("ggplot2") ## install the package
library(ggplot2) ## loads the package
data("diamonds")
attach(diamonds)
str(diamonds)
head(diamonds,10) # first ten dataset. carat is the weight, 54000 observations

### random sampling 100 observations
set.seed(123)
P<- sample(nrow(diamonds),200)
dsmall=diamonds[P,] #changed frm 100 to  200
# running this again takes diff sample.
# to keep the dsmall not changing we use set.seed(100) before running the dsmall
dsmall1=diamonds[c(1:100),] # takes the first 100.

# to save user defined data, use save(). Check on ?save()

###par(mfrow=c(1,2))
qplot(carat,price,data=diamonds,xlim = c(0,3),ylim = c(0,20000),main = "Price against Weight")
qplot(carat,price,data=dsmall,xlim = c(0,2.5),colour=color,ylim = c(0,20000),main = "Price against Weight")

#####
qplot(carat,x*y*z,data=diamonds,xlim = c(0,3),ylim = c(0,20000),main = "Price against Weight")

qplot(carat,price,data=dsmall,xlim = c(0,2.5), xlab = "Weight(Carat)", 
      colour=color, ylab = expression(volume(m^3)),
      ylim = c(0,20000), main = "Price against Weight") 
## using expresion to output formulas, eg. ylab = expression(volume(m^3)
## colour=color is a built in function for qplot, the aestitic attribute


qplot(carat,price,data=dsmall,xlim = c(0,2.5), xlab = "Weight(Carat)", 
      colour=color, ylab = "Price",
      ylim = c(0,20000), main = "Price against Weight")



qplot(carat,price,data=diamonds, xlab = "Weight(Carat)", 
      colour=color, ylab = "Price",
      main = "Price against Weight")


##Its a transformation of the variable. we can use math functions in qplot
qplot(log(carat),log(price),data=dsmall, xlab = "Weight(Carat)", 
      colour=color, ylab = "Price",
      main = "Price against Weight") # The log linearises the data

#### Aestitic attribute (shape())
qplot(carat,price,data=diamonds, shape=cut)##   we have shape,size,colour,depth

qplot(carat,price,data=dsmall, shape=cut) 
### shape=cut assigns diff shapes to the points based on the variable "cut"

#### Aestetic attribute (size())
qplot(carat,price,data=diamonds, size=z)
qplot(carat,price,data=dsmall, size=z,colour=color,shape=cut)


par(mfrow=c(1,2))
qplot(carat,price,data=diamonds, alpha=I(1/40)) 
qplot(carat,price,data=diamonds, alpha=I(1/100)) 

qplot(carat,price,data=diamonds, size=depth,colour=color, alpha=I(1/40)) ##alpha is use for fading/making it sm sort of transparent 
# alpha removes the deep effect. Use alpha for the whole data, diamonds


qplot(carat,price,data=dsmall, size=depth, colour=color, shape=cut) 


## Using geom; geom="point", is the default feature, smooth is a smoothing effect
qplot(carat,price,data=dsmall, geom=c("point","smooth")) 

### span=0.2, the value can be varied between 0 and 1. Span is a smothing parameter
qplot(carat,price,data=dsmall, geom=c("point","smooth"), method="loess")   #when the data is large,the gam performs better than the loess

qplot(carat,price,data=dsmall, geom=c("point","smooth"), method="lm") # lm linearizes it

##### boxplots(gives the summary of the data) and jittered points
set.seed(200)
dsmall2=diamonds[sample(nrow(diamonds),200),] 

qplot(color, price/carat,data=dsmall2, geom="boxplot", colour=color)
qplot(color, price/carat,data=dsmall2, geom="line", colour=color)


qplot(color, price/carat,data=dsmall2, geom="jitter", colour=color)

qplot(color, price/carat,data=diamonds, geom="jitter", colour=color)  ##jitter(for continuous/categorical) shows the spread of the observation.it doesn't give much information
qplot(color, price/carat,data=diamonds, geom="boxplot", colour=color)

#### histogram and density plots; 

qplot(carat,data=dsmall2, geom="histogram",binwidth=0.05)
qplot(carat,data=dsmall2, geom="histogram",binwidth=0.05, fill=color)

qplot(carat,data=diamonds, geom="density", colour=color)

qplot(carat,data=dsmall2, geom="density", colour=color)

##### bar Charts (for categorical variables)
qplot(color,data=dsmall2, geom="bar",fill=color)
qplot(color,data=dsmall2, geom="bar",fill=color, 
      weight = carat) +scale_y_continuous("carat") # 

##scale_y_continuous
##### Time Series data, line plot

## Do not use for unequal time interval. If the interval is daily, you can ignore date

data("economics")
attach(economics)
head(economics,10)
qplot(date,unemploy/pop,data=economics, geom="line", col="red")
qplot(date, unemploy, data=economics, geom = "line", col="grey")

qplot(unemploy/pop,uempmed, data=economics, geom=c("line","path"), col="red")
qplot(unemploy/pop,uempmed, data=economics, geom="path", col=5)

### Faceting  
### color~. gives color with fixed columns and .~color fixed rows

qplot(carat,data=dsmall2, facets = color~., geom="histogram", binwidth=0.1, fill=color)

qplot(carat, ..density.., data=dsmall2, facets = .~color, geom="histogram", binwidth=0.1, fill=color)



data(SleepStudy)
str(SleepStudy)
with(SleepStudy, table(Gender))
with(SleepStudy, table(Gender,AlcoholUse))
tab=with(SleepStudy, table(Gender,AlcoholUse))
tab/sum(tab)
require(ggplot2)
ggplot(SleepStudy, aes(x = AlcoholUse)) + geom_bar()
with(SleepStudy, table(Gender,AlcoholUse))
ggplot(SleepStudy, aes(x = AlcoholUse, fill = Gender)) + geom_bar(position = "dodge")