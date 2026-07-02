#08/07/15...lecture day 2.

#Creating a table for reseviour data given in clzz
year=c("2008","2009","2010","2011") #note we treat the year as a string
R1=c(20,22,21,22)
R2=c(14,18,19,17)
R3=c(21,23,24,26)
Reseviour=data.frame(year,R1,R2,R3)
Reseviour
attach(Reseviour)

#drawing the barchar for the data using googlevis

#1.visualizing using row-barchart
Bar=gvisBarChart(Reseviour)
plot(Bar)

#2.visualizing using column-barchart
Column=gvisColumnChart(Reseviour)
plot(Column)

#3.visualizing using linechart
ln=gvisLineChart(Reseviour,xvar="year",yvar=c("R1","R2","R3"))
plot(ln)

##Area chart
Area <- gvisAreaChart(Reseviour)
plot(Area)

###Stepped Area chart
SteppedArea <- gvisSteppedAreaChart(Reseviour, xvar="country", 
                                    yvar=c("val1", "val2"),
                                    options=list(isStacked=TRUE))
plot(SteppedArea)

#4.Assuming the variables are of difft scalings or unit of measurement and using lineplot
ln2=gvisLineChart(Reseviour,xvar="year",yvar=c("R1","R2"),
options=list(series="[{targetAxisIndex:0},{targetAxisIndex:1}]",
             vAxes="[{title:'R1'},{title:'R2'}]"))
plot(ln2)

# vAxes gives the title as R1 and R2 on both axes..so one can change it to preference.
#we can also include colors,line-types,line-width to the target-axis
ln3=gvisLineChart(Reseviour,xvar="year",yvar=c("R1","R2"),
                  options=list(series="[{color:'green',targetAxisIndex:0,
                            lineWidth:1,lineDashStyle:[2,20]},
                      {color:'yellow',targetAxisIndex:1,lineWidth:2,lineDashStyle:[4,1]}]",
                        vAxes="[{title:'R1'},{title:'R2'}]"))
plot(ln3)

#5.visualizing the data by piechart
#lets first load the data...data("CityPopularity")
data("CityPopularity")
CityPopularity
Pie=gvisPieChart(CityPopularity)
plot(Pie)

#Dealing with gvisBubbleChart() associated wf a model like z=a+bx+cy
#first load the data...data("Fruits")
#to edit an existing data....fix(name of data)
data("Fruits")
Fruits
#now using the gvisbubble to visualise the data
Bubble=gvisBubbleChart(Fruits,idvar="Fruit",xvar="Sales",yvar="Expenses",
                       colorvar="Year",sizevar="Profit")
plot(Bubble)
#ALTERNATIVELY
Bubble2=gvisBubbleChart(Fruits,idvar="Fruit",xvar="Sales",yvar="Expenses",
                       colorvar="Year",sizevar="Profit",
                       options=list(hAxis='{minValue:75,maxValue:125}'))
plot(Bubble2)

#CONSIDERING THE Visreg pkg
data("airquality")
attach(airquality)
str(airquality)
#creating a new data with only temp,wind,solar.r


data(Regions)
###Customizing Lines
Dashed <-  gvisLineChart(df, xvar="country", yvar=c("val1","val2"),
                         options=list(
                           series="[{color:'green', targetAxisIndex: 0, 
                          lineWidth: 1, lineDashStyle: [2, 2, 20, 2, 20, 2]}, 
                          {color: 'blue',targetAxisIndex: 1, 
                          lineWidth: 2, lineDashStyle: [4, 1]}]",
                           vAxes="[{title:'val1'}, {title:'val2'}]"
                         ))
plot(Dashed)


######Customizing points
M <- matrix(nrow=6,ncol=6)
M[col(M)==row(M)] <- 1:6
dat <- data.frame(X=1:6, M)
SC <- gvisScatterChart(dat, 
                       options=list(
                         title="Customizing points",
                         legend="right",
                         pointSize=30,
                         series="{
                              0: { pointShape: 'circle' },
                              1: { pointShape: 'triangle' },
                              2: { pointShape: 'square' },
                              3: { pointShape: 'diamond' },
                              4: { pointShape: 'star' },
                              5: { pointShape: 'polygon' }
                              }"))
plot(SC)

