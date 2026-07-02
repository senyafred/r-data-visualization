
       ###DRAWING MAPS
###(Longitudes,latitudes) WGPS
### borders()
install.packages("maps")

library("maps")
library(ggplot2)
data("us.cities")
View(us.cities)
big_cities=subset(us.cities,pop>500000)  # Selecting population greater than 500000
qplot(long,lat,data=big_cities)+borders("state",size=0.8,colour="green") ## size adjust the borders width
ggplot(big_cities,aes(long,lat))+borders("state",size=0.5,colour = "blue")+
  geom_point()

tx_cities=subset(us.cities,country.etc=="TX")
ggplot(tx_cities,aes(long,lat))+ borders("county","texas",colour="red")+
 geom_point(colour="blue", size=3)


ggplot()+ borders("world","china",colour="blue")




data("world.cities")
View(world.cities)
qplot()+borders("world","Ghana",size=0.8,colour = "red")
### Spatial Data Visualization (Application in Environmental Data)
#packages for Spatial Data Visualization; 
#sp, maps, maptools,lattice,latticeExtra
#install first before you load the package
install.packages("sp")
#Work on this data 1. Meuse 2. scotland
data("meuse")
data("scotland")

#Tools
#points: spatialpoints()
#line: SpatialLines()
#Polygons: spatialpolygons()
#Grids:Spatial Grids()

#Transforming coordinate system

install.packages("maps")
install.packages("maptools")
install.packages("lattice")
install.packages("latticeExtra")


library("sp")
library("maps")
library("lattice")
library("maptools")
library("latticeExtra")


getClass("SpatialPoints")
getClass("SpatialLines")
getClass("SpatialPolygons")

## COordinate reference points to visualize either north south east or west

coordinates(meuse)=c("x","y")
plot(meuse)
title("points")

## to increase the visuals size do the ff. the parameters(9,9) adjsut the the size
## the plot should be run together with the par
plot(meuse)
par(pin=c(3,3))



## lines can be added. check spatialLines  
#cc=coordinates(meuse)=c("x","y")

## visualizing the the river with the data meuse.riv
data("meuse.riv")
View(meuse.riv)
meuse.lst=list(Polygons(list(Polygon(meuse.riv)), "meuse.riv"))
meuse.pol=SpatialPolygons(meuse.lst)
plot(meuse.pol,col="steelblue")
title("Polygons")
dev.off() ## to clear the plot

## to visualize the banks coordinates as land
data("meuse.grid")
View(meuse.grid)
coordinates(meuse.grid) = c("x","y")
spatial.grid = as(meuse.grid,"SpatialPixels")
image(spatial.grid,col="darkgreen")

##Adding all the plots together (coordinates, polygons, and image)

image(spatial.grid,col="darkgreen")
plot(meuse.pol, add=TRUE, col=5)
plot(meuse, add=TRUE, pch=16, col=1, axes=TRUE)
box(lty = '1373', col = 'red')


#Adding legends to the plot (polygons)
plot(meuse, pch=16, col="red", axes=TRUE)
plot(meuse.pol, col=5, add=TRUE)
SpatialPolygonsRescale(layout.scale.bar(), offset = locator(1),scale = 1000,
                       fill = c("transparent","red"), plot.grid = FALSE)
# layout.scale.bar draws a horizontal bar with a scale

text(locator(1),"0")
text(locator(1),"1 km")

SpatialPolygonsRescale(layout.north.arrow(), offset = locator(1), scale = 400,
                       plot.grid = FALSE)



## Adding Axes to the plots
par(mar=c(1,2))

## Adding the attributes (concn of cadmium, etc) to the plot in place of the points

p=spplot(meuse["cadmium"])
p

## adding the polyogon to the concentration
m=SpatialPolygonsDataFrame(meuse.pol, data.frame(col=1),
                           match.ID = FALSE)
l=spplot(m)
l+p
p+l

q=spplot(meuse, "zinc", do.log=T, colorkey=TRUE); q
r=bubble(meuse, "zinc", do.log=T, key.space = "bottom"); r
xyplot(log(zinc)~sqrt(dist), as.data.frame(meuse)) ## Is a scatter plot. 
zn.lm = lm(log(zinc)~sqrt(dist), meuse) ## fiting lm model for zinc and sqrt

## Trial Exercise: Do for the other attributes in the data "meuse"
#change the zinc to copper and led