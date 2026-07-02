##27/07/15   LECTURE DAY-11..
##LOAD THE FF..library
##sp,maps,lattice,maptools,latticeExtra

##OUR interest is how to project spacial data unto a map(Coordinate Reference System(CRS))
        ##Plotting Points, Lines, Polygons, and Grids
library(sp)    #spatial point
data("meuse")
attach(meuse)
class(SpatialPoints) 
getClass("SpatialPoints") ; getClass("SpatialLines") ; getClass("SpatialPolygons")
 plot.new()
coordinates(meuse)=c("x","y")
plot(meuse) 
#box()   ##placing the plot in a box
###to increase the plane of the plot.
par(pin=c(3,3))
box()

##getting the data for the river.."meuse.riv"
data("meuse.riv")
##a spatialline obj is made by joining up d points in sequence n plot the result
meuse.lst=list(Polygons(list(Polygon(meuse.riv)),"meuse.riv"))
meuse.pol=SpatialPolygons(meuse.lst)
plot(meuse.pol,col="blue")
par(pin=c(3,3))
title("polygons")

#We make a SpatialPolygons object from data provided with sp 
#outlining the banks of the River Meuse.
## the grid.visual
data("meuse.grid")
coordinates(meuse.grid)=c("x","y")
meuse.grid=as(meuse.grid,"SpatialPixels")
image(meuse.grid,col="green")
title("grid-visual")

##adding up all d visualizatn(grid,polygon,point)..the order is of much importance
image(meuse.grid,col="green")
plot(meuse.pol,add=T,col="blue")
plot(meuse,add=T,pch=16,col=1)

##addition of axes.
plot(meuse,axes=T,cex=0.5)
plot(meuse.pol,add=T)
title("sample location on the riv")
par(mar=c(1,2,2,2)+0.1)

###
plot(meuse)
plot(meuse.pol,add=T)
SpatialPolygonsRescale(layout.scale.bar(),offset=locator(1),scale=1000,
                        fill=c("transparent","black"),plot.grid=F)
text(locator(1),"0")
text(locator(1),"1km")
SpatialPolygonsRescale(layout.north.arrow(),offset=locator(1),scale=400,plot.grid=F)


###VISUALISE THE ZINC DATA..using sp-plot fxn
p=spplot(meuse["zinc"])
p  ##the legend gives the concentration level of d zinc

###transforming the data  in layers for gud visuals;
m=SpatialPolygonsDataFrame(meuse.pol,data.frame(col=2),match.ID = F)
l=spplot(m)
l+p  ##the visuals gives the concntratn of zinc from a high to low concn on colour base.
p+l

##exploratory data analysis
spplot(meuse,"zinc",do.log=F,colorkey=F)
spplot(meuse,"zinc",do.log=T,colorkey=T)


bubble(meuse,"zinc",do.log=T,colourkey=F)
##xy-plot for scatter plot in d lattice pkg
xyplot(log(zinc) ~ sqrt(dist),as.data.frame(meuse)) 
xyplot(log(zinc) ~ sqrt(dist),data=meuse) 
## from the visuals,the closer the distance,the heigher the conc of zinc n vise versa



