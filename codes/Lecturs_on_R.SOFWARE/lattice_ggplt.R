###library(lattice)

##Data on the heights and voice parts of choral members is provided in the singer
#dataset contained in the lattice package
data(singer)
attach(singer)

#q1...How do the heights of singers in the New York Choral Society vary by their vocal parts?
histogram(~height | voice.part, data = singer,
          main="Distribution of Heights by Voice Pitch",
          xlab="Height (inches)")
#height is the dependent variable, voice.part is called the conditioning variable, 
#and a histogram is created for each of the eight voice parts. 
#frm d graph ,It appears that tenors and basses tend to be taller than altos and sopranos.

data(mtcars)
attach(mtcars)
###Create factors with value labels
gear<-factor(gear,levels=c(3, 4, 5),labels=c("3 gears","4 gears","5 gears"))
cyl<-factor(cyl,levels=c(4, 6, 8),labels=c("4 cylinders","6 cylinders","8 cylinders"))
   ###density plot of mpg
densityplot(~mpg,main="Density Plot",xlab="Miles per Gallon")
   ###density plot of mpg conditionin on cylinders
densityplot(~mpg|cyl,main="Density Plot by Number of Cylinders", xlab="Miles per Gallon")

    ###box-plot of cylinder n mpg conditioning on number of gears
bwplot(cyl ~ mpg | gear,main="Box Plots by Cylinders and Gears",
       xlab="Miles per Gallon", ylab="Cylinders")

        ####xy-plot(scatter plot) of mpg n wt on cylder n gear
xyplot(mpg ~ wt | cyl * gear,main="Scatter Plots by Cylinders and Gears",
       xlab="Car Weight", ylab="Miles per Gallon")

         ###3d scatter plot
cloud(mpg ~ wt * qsec | cyl,main="3D Scatter Plots by Cylinders")
           ###
dotplot(cyl ~ mpg | gear, main="Dot Plots by Number of Gears and Cylinders",
        xlab="Miles Per Gallon")
       ### scatter plot-matrix
splom(mtcars[c(1, 3, 4, 5, 6)],main="Scatter Plot Matrix for mtcars Data")

#Typically, conditioning variables are factors. But what if you want to condition on
#a continuous variable? One approach would be to transform the continuous variable
#into a discrete variable using R’s cut() function

#For example, let’s use the mtcars dataset to explore the
#relationship between miles per gallon and car weight conditioned on engine displacement. 
#Because engine displacement is a continuous variable, first let’s convert
#it to a single variable with three levels:
 displacement <- equal.count(mtcars$disp, number=3, overlap=0)
   #Next, use this variable in the xyplot() function:
  xyplot(mpg~wt|displacement, data=mtcars,
         main = "Miles per Gallon vs. Weight by Engine Displacement",
         xlab = "Weight", ylab = "Miles per Gallon",
         layout=c(3, 1), aspect=1.5)

   ###CUSTOMISING PLOT WITH PANEL() FXN
displacement <- equal.count(mtcars$disp, number=3, overlap=0)
mypanel <- function(x, y) {
                           panel.xyplot(x, y, pch=19)
                           panel.rug(x, y)
                           panel.grid(h=-1, v=-1)
                           panel.lmline(x, y, col="red", lwd=1, lty=2)
                          }
xyplot(mpg~wt|displacement, data=mtcars,
       layout=c(3, 1), aspect=1.5,
       main = "Miles per Gallon vs. Weight by Engine Displacement",
       xlab = "Weight",ylab = "Miles per Gallon",
       panel = mypanel)

          ####customise 2
mtcars$transmission <- factor(mtcars$am, levels=c(0,1),labels=c("Automatic", "Manual"))
panel.smoother <- function(x, y){
                                panel.grid(h=-1, v=-1)
                                panel.xyplot(x, y)
                                panel.loess(x, y)
                                panel.abline(h=mean(y), lwd=2, lty=2, col="green")
                              }
xyplot(mpg~disp|transmission,data=mtcars,scales=list(cex=.8, col="red"),
       panel=panel.smoother,
       xlab="Displacement", ylab="Miles per Gallon",
       main="MGP vs Displacement by Transmission Type",
       sub = "Dotted lines are Group Means", aspect=1)

           ##customise 3...grouping variables
mtcars$transmission <- factor(mtcars$am, levels=c(0, 1),labels=c("Automatic", "Manual"))
densityplot(~mpg, data=mtcars,
            group=transmission,
            main="MPG Distribution by Transmission Type",
            xlab="Miles per Gallon",auto.key=TRUE)

auto.key=list(space=”right”, columns=1, title=”Transmission”)
#would move the legend to the right of the graph, present the key values in a single
#column, and add a legend title.

     ###GGPLOT2()PKG
#qplot(x, y, data=, color=, shape=, size=, alpha=, geom=, method=, formula=,
#      facets=, xlim=, ylim=, xlab=, ylab=, main=, sub=)

#library(ggplot2)
mtcars$cylinder <- as.factor(mtcars$cyl)
qplot(cylinder, mpg, data=mtcars, geom=c("boxplot", "jitter"),
      fill=cylinder,
      main="Box plots with superimposed data points",
      xlab= "Number of Cylinders",
      ylab="Miles per Gallon")
        
     #######The size of each data point represents the car’s horsepower rating.
mtcars$cyl <- factor(mtcars$cyl, levels=c(4, 6, 8),
                     labels=c("4 cylinders", "6 cylinders", "8 cylinders"))
mtcars$am <- factor(mtcars$am, levels=c(0, 1), labels=c("Automatic", "Manual"))
qplot(wt,mpg, data=mtcars, facets=am~cyl, size=hp)
  
            ###considering the singer data
##library(ggplot2)
##data(singer, package="lattice")
qplot(height, data=singer, geom=c("density"),facets=voice.part~. ,fill=voice.part)

    ##Interacting with graphs: identifying points
plot(mtcars$wt, mtcars$mpg)
identify(mtcars$wt, mtcars$mpg, labels=row.names(mtcars))

    ##Interactive graphics with the iplots package
#iplots demonstration
install.packages(iplot)
library(iplots)
attach(mtcars)
cylinders <- factor(cyl)
gears <- factor(gear)
transmission <- factor(am)
ihist(mpg)
ibar(gears)
iplot(mpg, wt)
ibox(mtcars[c("mpg", "wt", "qsec", "disp", "hp")])
ipcp(mtcars[c("mpg", "wt", "qsec", "disp", "hp")])
imosaic(transmission, cylinders)
detach(mtcars)
