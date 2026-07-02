##10/07/15 ....LECTURE DAY-4..USING NATHAN YAU'S BOOK on BARPLOTS
#Still wf the Dogs.eaten data
data=read.csv("http://datasets.flowingdata.com/hot-dog-contest-winners.csv")
attach(data)

#A barplot for dogs.eatenn data that is our variable of interest
barplot(data$Dogs.eaten)
barplot(data$Dogs.eaten,names.arg=data$Year)

#spacing the bars out n customising our plot.
barplot(data$Dogs.eaten,names.arg=data$Year,space=0.5,
        xlab="Years",ylab="Hots-dogs eaten",
        main="Winnres of Hot-dogs eaten from 1980-2008",
        col="blue")

###Logical Statesments in R(for n if) statement
#Q1...highlight d yr d united states won the contest
#using 
fill_color=c()
for(i in 1:length(data$Country))
            {
              if(data$Country[i]=="United States")
                 { fill_color=c(fill_color,"red")}
                 else{fill_color=c(fill_color,"blue")}
            }
fill_color
barplot(data$Dogs.eaten,names.arg=data$Year,space=0.5,
        xlab="Years",ylab="Hots-dogs eaten",
        main="Winnres of Hot-dogs eaten from 1980-2008",
        col=fill_color)
legend("topleft",c("United States","other Countries"),col=c("red","blue"),lwd=10)

#Q2..Highlight the years when records were brokrn on thr barplot
data.2=transform(data,New.record=New.record+1)  ##we nid this transformatn coz of the 0,s..
fill_color=c()
for(i in 1:length(data.2$New.record))
{
  if(data.2$New.record[i]=="2")
  { fill_color=c(fill_color,"green")}
  else{fill_color=c(fill_color,"red")}
}
fill_color
barplot(data.2$New.record,names.arg=data.2$Year,space=0.5,
        xlab="Years",ylab="new-records",
        main="years of new-records",
        col=fill_color)
legend("topleft",c("New.record","no record"),col=c("green","red"),lwd=10)


#CONSIDERING A DFT DATA
data2=read.csv("http://datasets.flowingdata.com/hot-dog-places.csv",header=TRUE)  #dont 4get u nid internet connectn to acess diz data

names(data2)=c(2000:2010)     #renaming the column names
attach(data2)

# organising the data in terms of a matrix form
mdata2=as.matrix(data2)

#construct a barplot for the matrix....we get a stack barplot since its a matrix form
barplot(mdata2,xlab="Year",ylab="obs",ylim=c(0,300),col=c("red","blue","green"))
legend("topleft",c("obs1","obs2","obs3"),col=c("red","blue","green"),lwd=10)

#CONSIDERING ANOTHER DATA
data3=read.csv("http://datasets.flowingdata.com/flowingdata_subscribers.csv",header=TRUE)
attach(data3)
#showing the trend of subscribers over time
plot(Subscribers,type="h",pch=15)

