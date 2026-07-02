###22/07/15........LECTURE DAY-9.ELEGANT GRAPHIX N VISUALIZATION
##SURFACE PLOT N DRAWING OF MAPS
data(diamonds)
attach(diamonds)
##
d=ggplot(diamonds,aes(carat,price))+xlim(0,3)+labs(legend.position="none")
d+geom_point()+geom_density2d(contour=T)  ##contour cud be true or false.
d+stat_density2d(geom="point",aes(size=..density..),contour=F)
+scale_size_area(0.2,1.0)

####scaling x n y
d=ggplot(diamonds,aes(carat,price))+labs(legend.position="none")
+scale_y_log10()+scale_x_log10()
d+geom_point()+geom_density2d(contour=T)
d+stat_density2d(geom="point",aes(size=..density..),contour=F)

###MAPS
#(logitudes,latitudes)  borders()  install maps n load
#install.packages(maps)
#library("maps")
data(us.cities)
attach(us.cities)

##taking out subsets of the us.cities data
big_cities=subset(us.cities,pop>500000) 

##plot of bigcity map
qplot(long,lat,data=big_cities)+borders("state",size=1.0)
ggplot(big_cities,aes(long,lat))+borders("state",size=0.5)+geom_point()

##another subset..taking out the map of texas from the previous whole map
tx_cities=subset(us.cities,country.etc=="TX")
ggplot(tx_cities,aes(long,lat))+borders("county","texas",colour="blue")+
  geom_point(colour="red")
##note that the red points in there specifies the cities in d country.