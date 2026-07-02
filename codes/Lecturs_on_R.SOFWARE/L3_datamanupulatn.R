# 09/07/15...LECTURE DAY3..DATA MANUPULATION IN R

#extractind hot-dog data for our data manupulations
data=read.csv("http://datasets.flowingdata.com/hot-dog-contest-winners.csv")
attach(data)

#output of lines of data............head(name,number)
#output of latter lines of data.....tail(name,number)
#output of total obsevations........lenght(name)
#structure of data..................str(name)
#dimension of data..................dim(name)
#structure of function...............print()

#example..to get the structure of head fxn
print(head)

#working example{CONSIDERING THE HOT-DOG DATA}
#1.extracting the data of hot dog eaten greater than 14
data1=subset(data,Dogs.eaten>14)
data1

#2.winners of dog.eaten>14 and and are from outside the united states
data2=subset(data,Dogs.eaten>14 & Country!="United States",select=c(Country,Winner))
data2

#3.year and names of winners of hot-dog competition
data3=subset(data,select=c(Year,Winner))
data3

#4.year and names of winners of hot-dog competiton frm e US
data4=subset(data,Country=="United States",select=c(Year,Winner))
data4

#5.year and name of winners of hot-dog competition who sets new record
data5=subset(data,New.record=="1",select=c(Year,Winner))
data5

#6.country of winners of competition who sets new record
data6=subset(data,New.record=="1",select=c(Country,Winner))
data6

#   working example2
#USAGE OF transform(data,exprssion,...) .for the same hot-dog data
#note,..we can only transform continous variables
trndata1=transform(data,Dogs.eaten=Dogs.eaten/60) #1.Dogs.eaten minute to per seconds
trndata2=transform(data,new.dogs=Dogs.eaten/60)
trndata3=transform(data,Dogs.eaten=round(Dogs.eaten/60,0))  #round to e nearest whole no.
trndata4=transform(data,new.dogs=round(Dogs.eaten/60,2))   #round to 2dp

#working example3.
#USAGE OF WITH(data,expressins/fxns,.....) for the same data above
with(data,subset())
with(data,table(Country,New.record))    #table() fxn is used for categorical variables
with(data,plot(Year,Dogs.eaten,pch=12,type="l",col="blue"))

#dev.new().....to get graphs on new windows
#graphics.off()
?dev.new()

#CONSIDERING the googlevis.pkg n Visreg pkg
data("airquality")
attach(airquality)
str(airquality)
d=with(airquality,c(Temp,Wind,Solar.R))

#creating a new data with only temp,wind,solar.r(HISTOGRAM PLOT)
airq=subset(airquality,select=c(Temp,Wind,Solar.R))
#Plotting an histograme for d data n visualizing with visreg().pkg
hist1=gvisHistogram(airq,options=list(width=700,height=700,gvis.editor="esi"))
plot(hist1)

#creating a data with solar.r and the ozone.(SCATTER PLOT)
dt=subset(airquality,select=c(Temp,Ozone))
scatter=gvisScatterChart(dt,options=list(legend="none",
                         lineWidth=0,pointSize=1,title="Climatology",
                         vAxis="{title:'Ozone()'}",hAxis="{title:'Temp(degress)'}",
                         width=500,height=500))
plot(scatter)

####(GEO PLOT)
df=data.frame(country=c("US","GB","BR"),val1=c(10,13,14),val2=c(23,12,32))
Intensity=gvisIntensityMap(df,options=list(width=700,height=900))
plot(Intensity)
