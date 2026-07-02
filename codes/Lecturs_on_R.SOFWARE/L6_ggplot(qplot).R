#15/07/15...LECTURE DAY-6..(GGPLOT PKG)
##elegant graphix for data visualization
#componenets in the ggplot pkg.
#1.aestitic features(aes)--color,shape,size
#2.geometric features(geomm)--poiints,paths,lines
#3.statistic(stat)--
#4.feceting(facets)--subgrps
#5.cordinate(cord)--

#intall and load the ggplot2 pkg
#considering the diamonds data
data("diamonds")
attach(diamonds)
str(data)
head(diamonds,10)  # first ten dataset. carat is the weight, 54000 observations

# to save user defined data, use save(). Check on save()
#selecting a sample from the data set
set.seed(100)
dsmall=diamonds[sample(nrow(diamonds),100),] #running this again takes diff sample.
# so to keep the dsmall not changing we use set.seed(100) before running the dsmall
dsmall1=diamonds[c(1:100),] # takes the first 100.


###plot of price againt weight for the whole data 
qplot(carat,price,data=diamonds,xlim = c(0,3),ylim = c(0,20000),
      main = "Price against Weight")

###plot of price againt weight for the sample data 
qplot(carat,price,data=dsmall,xlim = c(0,2.5),ylim = c(0,20000),
      main = "Price against Weight")

###plot of volume of diamond againt weight for the whole data 
qplot(carat,x*y*z,data=diamonds,xlim = c(0,3),ylim = c(0,20000),
      main = "volume against Weight")

#### using expresion to output formulas,
## the aestitic attribute "colour=color" is a built in function for qplot, 
qplot(carat,price,data=dsmall,xlim = c(0,2.5), xlab = "Weight(Carat)", 
      colour=color, ylab = expression(volume(m^3)),
      ylim = c(0,20000), main = "volume against Weight") 

qplot(carat,price,data=dsmall,xlim = c(0,2.5), xlab = "Weight(Carat)", 
      colour=color, ylab = "Price",
      ylim = c(0,20000), main = "Price against Weight")

##for the whole data..the attribute colour=color
qplot(carat,price,data=diamonds, xlab = "Weight(Carat)", 
      colour=color, ylab = "Price",
      main = "Price against Weight")

###linearizing the output by log
qplot(log(carat),log(price),data=dsmall, xlab = "Weight(Carat)", 
      colour=color, ylab = "Price",
      main = "Price against Weight") # The log linearises the data

#### Aestitic attribute (shape=cut).#shape=cut assigns diff shapes to the points

qplot(carat,price,data=diamonds, shape=cut)

qplot(carat,price,data=dsmall, shape=cut) 

#### Aestitic attribute size()
qplot(carat,price,data=diamonds, size=z)
### alpha removes the deep efect. Use alpha for the whole data, diamonds
qplot(carat,price,data=diamonds, size=depth,colour=color, alpha=I(1/40)) 
###combination of the 3 attributes 
qplot(carat,price,data=dsmall, size=depth, colour=color, shape=cut) 

## Using geom; geom="point", is the default feature, smooth is a smoothing effect
qplot(carat,price,data=dsmall, geom=c("point","smooth")) 

### span=0.2, the value can be varied between 0 and 1. Span is a smothing parameter
qplot(carat,price,data=dsmall, geom=c("point","smooth"),span=0.5, method="loess") 

qplot(carat,price,data=dsmall, geom=c("point","smooth"), method="lm") # lm linearizes it

##### boxplots and jittered points
set.seed(200)
dsmall2=diamonds[sample(nrow(diamonds),200),] 

qplot(color, price/carat,data=dsmall2, geom="boxplot", colour=color)
qplot(color, price/carat,data=dsmall2, geom="jitter", colour=color)

qplot(color, price/carat,data=diamonds, geom="jitter", colour=color)
qplot(color, price/carat,data=diamonds, geom="boxplot", colour=color)

#### histogram and density plots; 
qplot(carat,data=dsmall2, geom="histogram",binwidth=0.9, fill=color)

qplot(carat,data=diamonds, geom="density", colour=color)
qplot(carat,data=dsmall2, geom="density", colour=color)

##### bar Charts (for categorical variables)
qplot(color,data=dsmall2, geom="bar",fill=color)
qplot(color,data=dsmall2, geom="bar",fill=color, 
      weight = carat) +scale_y_continuous("carat") #note: unequal interval this will not work. If the interval is daily, you can ignore date


##### Time Series data, line plot
considering the economics data in ggplot2
data("economics")
attach(economics)
head(economics,10)
qplot(date,unemploy/pop,data=economics, geom="line", col="red")
qplot(date, unemploy, data=economics, geom = "line", col="grey")

qplot(unemploy/pop,uempmed, data=economics, geom=c("line","path"), col="red")
qplot(unemploy/pop,uempmed, data=economics, geom="path", col=5)

### Faceting  (color~.)gives color with fixd columns, and (.~color) gives fixed rows
qplot(carat,data=dsmall2, facets = color~., geom="histogram", binwidth=0.1, fill=color)
qplot(carat, ..density.., data=dsmall2, facets = .~color, 
      geom="histogram", binwidth=0.1, fill=color)



