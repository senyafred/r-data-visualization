#07/07/15.........LECTURE DAY1

#ploting a simple pie chart
 mypie=c(40,30,20,10)
 pie(mypie)
#Adding Lables to the pie-chart
 names(mypie)=c("red","blue","green","brown")
#adding colors to the piechart
 mycolors=c("red","blue","green","brown")
 #Next, we pass the colors in mycolors to the col argument of the function mypie.
  pie(mypie,col=mycolors)

 #A simple barchart
 x=c(10,20,30,40)
 barplot(x)
 #to add labels to barchart
 names(x)=c("red","blue","green","brown")
 #adding colors to the barchart
 mycolors=c("red","blue","green","brown")
 #Next, we pass the colors in mycolors to the col argument of the function barplot.
 barplot(x,col=mycolors)
 
 #HISTOGRAM-rnorm(n,mean,sd)
 #generating the first 100numbers frm the standard normal distribution
 x=rnorm(100,mean=0,sd=1)
 x
 hist(x,col="purple",xlab="x-values",ylab="count",
main="random numbers frm the standard normal distribtn")
 
 #gettin the mean of numbers
 x=c(1,2,3,4,5,6,7,8,9,10)
 sum(x)/length(x)   ### or
 mean(x)
 #the meadian
 x=c(3,6,19,43,2,9)
 median(x)
 mode(x)
x
 