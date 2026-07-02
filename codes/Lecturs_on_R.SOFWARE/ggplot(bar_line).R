##BAR N LINE GRAPHS 
##To make graphs with ggplot2, the data must be in a data frame, and in “long” 
#(as opposed to wide) format.
##With bar graphs, there are two different things that the heights of bars commonly represent:
   #1The count of cases for each group – typically, each x value represents one group. 
   #This is done with stat_bin, which calculates the number of cases in each group (if x is discrete, then each x value is a group; if x is continuous, then all the data is automatically in one group, unless you specifiy grouping with group=xx).

#2The value of a column in the data set. This is done with stat_identity, which leaves the y values unchanged.

##In ggplot2, the default is to use stat_bin, so that the bar height represents the count of cases.

                  #Bar graphs of values
##Here is some sample data (derived from the tips dataset in the reshape2 package)
data(tips) ; attach(tips)
##total bill for two pple.
dat<- data.frame(time = factor(c("Lunch","Dinner"), levels=c("Lunch","Dinner")),
    total_bill = c(14.89, 17.23))
dat
# Load the ggplot2 package
#library(ggplot2)
                  # Very basic bar graph
ggplot(data=dat, aes(x=time, y=total_bill)) +geom_bar(stat="identity")
ggplot(data=tips, aes(x=time, y=total_bill)) +geom_bar(stat="identity")
               
# Map the time of day to different fill colors
ggplot(data=dat, aes(x=time, y=total_bill, fill=time)) +geom_bar(stat="identity")
ggplot(data=tips, aes(x=time, y=total_bill, fill=time)) +geom_bar(stat="identity")
             
## This would have the same result as above
ggplot(data=dat, aes(x=time, y=total_bill))+geom_bar(aes(fill=time), stat="identity")
ggplot(data=tips, aes(x=time, y=total_bill))+geom_bar(aes(fill=time), stat="identity")
               
## Add a black outline
ggplot(data=dat, aes(x=time, y=total_bill, fill=time))+geom_bar(colour="black", stat="identity")
ggplot(data=tips,aes(x=time, y=total_bill, fill=time))+geom_bar(colour="black", stat="identity")            

## No legend, since the information is redundant
ggplot(data=dat, aes(x=time, y=total_bill, fill=time)) +
      geom_bar(colour="black", stat="identity") +guides(fill=FALSE)

# Add title, narrower bars, fill color, and change axis labels
ggplot(data=dat,aes(x=time,y=total_bill,fill=time)) + 
  geom_bar(colour="black", fill="#DD8888", width=0.5, stat="identity")+
  xlab("Time of day") + ylab("Total bill") +
ggtitle("Average bill for 2 people")
## this is d same as ggtitle......labs(title="")
See ../Colors (ggplot2) for more information on colors.
    
         ###Bar graphs of counts
ggplot(data=tips,aes(x=day)) +geom_bar(stat="bin") 
#To get a bar graph of counts,don’t map a variable to y, and use stat="bin"
#(which is the default) instead of stat="identity":

## Equivalent to this, since stat="bin" is the default:
ggplot(data=tips, aes(x=day)) +geom_bar()


                    #### Basic line graph
ggplot(data=dat, aes(x=time, y=total_bill, group=1))+geom_line()
  ## This would have the same result as above
ggplot(data=dat, aes(x=time, y=total_bill)) +geom_line(aes(group=1))

# Add points
ggplot(data=dat, aes(x=time, y=total_bill, group=1)) +geom_line() +geom_point()

# Change color of both line and points
# Change line type and point type, and use thicker line and larger points
# Change points to circles with white fill
ggplot(data=dat, aes(x=time, y=total_bill, group=1)) + 
geom_line(colour="red", linetype="dashed", size=1.5) + 
geom_point(colour="red",shape=21,size=8, fill="white")
      ## 0r diz. is eqivalent..
#geom_point(pch=16, cex=8, col="white")+
#geom_line(colour="red",lty=2, size=1.0)


  #### extraction 2
dat1 <- data.frame(
  sex = factor(c("Female","Female","Male","Male")),
  time = factor(c("Lunch","Dinner","Lunch","Dinner"), levels=c("Lunch","Dinner")),
  total_bill = c(13.53, 16.81, 16.24, 17.42) )

# Stacked bar graph -- this is probably not what we want
ggplot(data=dat1,aes(x=time, y=total_bill, fill=sex))+geom_bar(stat="identity")

# Bar graph, time on x-axis, color fill grouped by sex -- use position_dodge()
ggplot(data=dat1, aes(x=time, y=total_bill, fill=sex)) +
  geom_bar(stat="identity", position=position_dodge())
      ##black outline of the bars
ggplot(data=dat1,aes(x=time, y=total_bill, fill=sex)) +
  geom_bar(stat="identity", position=position_dodge(), colour="black")

# Change colors
ggplot(data=dat1, aes(x=time, y=total_bill, fill=sex)) +
  geom_bar(stat="identity", position=position_dodge(), colour="black") +
  scale_fill_manual(values=c("#999999", "#E69F00"))

# Bar graph, sex on x-axis, color fill grouped by time -- use position_dodge()
ggplot(data=dat1, aes(x=sex, y=total_bill, fill=time)) +
  geom_bar(stat="identity", position=position_dodge(), colour="black")

###To draw multiple lines, the points must be grouped by a variable; 
###otherwise all points will be connected by a single line
        # Basic line graph with points
ggplot(data=dat1, aes(x=time, y=total_bill, group=sex)) +
  geom_line() +geom_point()

# Map sex to color
ggplot(data=dat1, aes(x=time, y=total_bill, group=sex, colour=sex)) +
  geom_line() + geom_point()

# Map sex to different point shape, and use larger points
ggplot(data=dat1, aes(x=time, y=total_bill, group=sex, shape=sex)) +
  geom_line() + geom_point()

# Use thicker lines and larger points, and hollow white-filled points
ggplot(data=dat1, aes(x=time, y=total_bill, group=sex, shape=sex)) + 
  geom_line(size=1.5) + geom_point(size=3, fill="white") +
  scale_shape_manual(values=c(22,21))

##map time to group,shape,color and sex to x-axis
ggplot(data=dat1, aes(x=sex, y=total_bill, group=time, shape=time, color=time)) +
  geom_line() +geom_point()

       ###more elegant way
# A bar graph
ggplot(data=dat1, aes(x=time, y=total_bill, fill=sex)) + 
  geom_bar(colour="black", stat="identity",position=position_dodge(),size=.3) + # Thinner lines
  scale_fill_hue(name="Sex of payer") +      # Set legend title
  xlab("Time of day") + ylab("Total bill") + # Set axis labels
  ggtitle("Average bill for 2 people") +     # Set title
  theme_bw()


# A line graph
ggplot(data=dat1, aes(x=time, y=total_bill, group=sex, shape=sex, colour=sex)) + 
  geom_line(aes(linetype=sex), size=1) +     # Set linetype by sex
  geom_point(size=3, fill="white") +         # Use larger points, fill with white
  expand_limits(y=0) +                       # Set y range to include 0
  scale_colour_hue(name="Sex of payer",      # Set legend title
                  l=30)  +                  # Use darker colors (lightness=30)
  scale_shape_manual(name="Sex of payer",
                     values=c(22,21)) +      # Use points with a fill color
  scale_linetype_discrete(name="Sex of payer") +
  xlab("Time of day") + ylab("Total bill") + # Set axis labels
  ggtitle("Average bill for 2 people") +     # Set title
  theme_bw() +
  theme(legend.position=c(.7, .4))           # Position legend inside
# This must go after theme_bw



#When the variable on the x-axis is numeric, it is sometimes useful to treat it as continuous, and sometimes useful to treat it as categorical. In this data set, the dose is a numeric variable with values 0.5, 1.0, and 2.0. 
#It might be useful to treat these values as equal categories when making a graph.
datn <- read.table(header=TRUE, text='
supp dose length
  OJ  0.5  13.23
  OJ  1.0  22.70
  OJ  2.0  26.06
  VC  0.5   7.98
  VC  1.0  16.77
  VC  2.0  26.14
')

     ####With x-axis treated as continuous
#A simple graph might put dose on the x-axis as a numeric value.
#It is possible to make a line graph this way, but not a bar graph.

ggplot(data=datn, aes(x=dose, y=length, group=supp, colour=supp)) +
  geom_line() +geom_point()

        ###With x-axis treated as categorical
#If you wish to treat it as a categorical variable instead of a numeric one, 
#it must be converted to a factor. This can be done by modifying the data frame, 
#or by changing the specification of the graph.

# Copy the data frame and convert dose to a factor
datn2 <- datn
datn2$dose <- factor(datn2$dose)
ggplot(data=datn2, aes(x=dose, y=length, group=supp, colour=supp)) +
  geom_line() +geom_point()

# Use the original data frame, but put factor() directly in the plot specification
ggplot(data=datn, aes(x=factor(dose), y=length, group=supp, colour=supp)) +
  geom_line() + geom_point()

###It is also possible to make a bar graph when the variable is treated as categorical
##rather than numeric.

# Use datn2 from above
ggplot(data=datn2, aes(x=dose, y=length, fill=supp)) +
  geom_bar(stat="identity", position=position_dodge())

# Use the original data frame, but put factor() directly in the plot specification
ggplot(data=datn, aes(x=factor(dose), y=length, fill=supp)) +
  geom_bar(stat="identity", position=position_dodge())

