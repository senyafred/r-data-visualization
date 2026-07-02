##17/07/15....LECTURE DAY-7.....GGPOT
##qplot() to plotcomplex graphix
##build our own graphix..using layers.
###layers is a mechanism of pducing plot in a systematic way
data("mpg")  ##mpq--miles per gallon
str(mpg)
data("mtcars")

p=qplot(displ,hwy,data=mpg,colour=factor(cyl))
summary(p)
p
qplot(displ,hwy,data=mpg,facets=.~year)+geom_smooth()   #building d layer by smooth()
qplot(displ,hwy,data=mpg,facets=.~year,geom=c("point","smooth"),span=0.5) 
#building d layer by smooth() and point

####build a layer layer by layer...Customising our visualisatn wf ggplot()
##syntax---p=ggplot(data,aes(x,y,colour=,shape=,size=...))
##        p=p + geom_point()
##        p=p+geom_smooth()    thus buidind the layers.
##WORKING EXAMPLE 1,,,,,,,,building layers wth ggplot()
data(diamonds)
d=ggplot(diamonds)+aes(carat,price,colour=cut)+geom_smooth()+geom_point()
d

####layers.........layer(geom,geom_par,stat,stat_par)
#d=d+layer(geom="point")
d=ggplot(diamonds,aes(x=carat)) +geom_histogram(binwidth=0.3,fill="steelblue")
d  ##manupulate the binwidth to see the changes in d area of histogram 

##WORKING EXAMPLE 2..building layers with qplot
data(msleep)
attach(msleep)
#qtn::get the equivalent wf ggplot()
qplot(sleep_rem,sleep_total,data=msleep)
     ggplot(msleep,aes(sleep_rem,sleep_total))+geom_point()
#####
qplot(sleep_rem,sleep_total,data=msleep,geom="smooth")
      ggplot(msleep,aes(sleep_rem,sleep_total))+
             geom_smooth(method="lm",se=F,colour=I("steelblue"),size=2)

##### scaling in qplot
bestfit=geom_smooth(method="lm",se=F,colour=I("steelblue"),size=1.5)
##getin the line of bestfit in addition to the layer.
qplot(awake,brainwt,data=msleep)+bestfit
qplot(awake,brainwt,data=msleep,log="y")+bestfit #log of y values
qplot(awake,brainwt,data=msleep,log="xy")+bestfit #log of x val and y val

##### scaling in ggplot
bestfit=geom_smooth(method="lm",se=F,colour=I("steelblue"),size=1.5)
ggplot(msleep,aes(awake,brainwt))+bestfit+scale_y_log10()
+ scale_x_log10()+geom_point

####points and layers
p=ggplot(mtcars)
p=p+aes(mpg,wt)
p=p+geom_point()
p

####extensions or override in layers.......check the diffrence
p1=p+geom_point(aes(colour=factor(cyl))) ; p1
p2=p+geom_point(aes(y=disp)) +ylab("displ") ; p2  
##p2...the axis name dosnt chage,bt changes the data of wt to displ..
#so add lable to change the axis name
p=ggplot(mtcars,aes(mpg,wt)) 
p4=p+geom_point(colour="darkblue") ; p4
p5=p+geom_point(aes(colour="darkblue")) ; p5    
# P5 comes wf a defualt col wf a leble to dat color as darkblue.

####  WORKING EXAMPLE3..PANEL DATA/LONGITUDINAL DATA
library("nlme")
data("Oxboys")
attach(Oxboys)
str(Oxboys)
##for panel data u nid to define droup
l=ggplot(Oxboys,aes(age,height,group=Subject)) + geom_line()
l+geom_smooth(aes(group=1),method="lm",size=2,se=F)
##aternating the value of group has no effect on the graph.


