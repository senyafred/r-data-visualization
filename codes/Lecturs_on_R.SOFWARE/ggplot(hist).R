plot.new()
legend ("center",palette(),lty=1:8,col=1:8,ncol =2)
legend ("center",palette(),lty=1:18,col=1:18,ncol=3)

palette()               # obtain the current palette
palette(rainbow(6))     # six color rainbow
legend ("center",palette(),lty=1:18,col=1:18,ncol=3)

#You can generate a contiguous colour palette using cm.colors.
cm.colors (10)

#Similarly, to generate a sequence of colours from a rainbow:
rainbow(10)


##internet connection is needed
chol <- read.table(url("http://assets.datacamp.com/blog_assets/chol.txt"), header = TRUE)

qplot(chol$AGE, geom="histogram", binwidth = 0.5,  main = "Histogram for Age", 
      xlab = "Age", fill=I("blue"),  col=I("red"))


##You can also fill the bins with colors according to 
#the count numbers that are presented in the y-axis
ggplot(data=chol, aes(chol$AGE)) + 
    geom_histogram(breaks=seq(20, 50, by =2), col="red", aes(fill=..count..))

##fill bins with specific colors
ggplot(data=chol, aes(chol$AGE)) + 
  geom_histogram(breaks=seq(20, 50, by =2), col="red", aes(fill=..count..)) +
  scale_fill_gradient("Count", low = "green", high = "red")

##You can easily add a trendline to your histogram by adding geom_density to your code:
  ggplot(data=chol, aes(chol$AGE)) + 
  geom_histogram(aes(y =..density..), breaks=seq(20, 50, by = 2),  col="red", 
                 fill="green", alpha = .2) + 
  geom_density(col=2) + 
  labs(title="Histogram for Age") +
  labs(x="Age", y="Count")


##still with more examples for elegant graphix...ggplot
##library(ggplot)
data.df <- data.frame(
                  Plant =c("Plant1", "Plant1", "Plant1", "Plant2", "Plant2", "Plant2"), 
                  Type = c(1, 2, 3, 1, 2, 3), 
                  Axis1 = c(0.2, -0.4, 0.8, -0.2, -0.7, 0.1),
                  Axis2 = c(0.5, 0.3, -0.1, -0.3, -0.1, -0.8)
                     )
##plot of axis1 against axis2,,map plant to shape n type to color
ggplot(data.df,aes(x=Axis1,y=Axis2,shape=Plant,colour=Type)) +geom_point(size=5)
ggplot(data.df,aes(x=Axis1,y=Axis2,colour=Plant)) +geom_point(size=5)


#################################################################################################
##considering msleep data frm ggplot pkg
data(msleep)
attach(msleep)

##Let’s create a scatterplot of body weight against total hours sleep
a=ggplot(data=msleep,aes(x=bodywt,y=sleep_total))+geom_point()
a + ggtitle("body_wght against total_hour_sleep")
##one can use the command ggsave() to save the plot as a file, as in
ggsave("sleepplot.png", plot = a, width = 4, height = 4)

##plot another variable against color: the variable vore
a=ggplot(data=msleep,aes(x=bodywt,y=sleep_total,colour=vore))+geom_point()
a + ggtitle("body_wght against total_hour_sleep")

## transform variables directly in the ggplot call
ggplot(data=msleep,aes(x=log(bodywt),y=sleep_rem/sleep_total,colour=vore))+
geom_point() + xlab("Log Body Weight") + ylab("Fraction of Sleep that is REM") +
 ggtitle("Some Sleep Data") +scale_color_discrete(name = "Trophic Level")

#####change plotting options
ggplot(data=msleep,aes(x=log(bodywt),y=sleep_rem/sleep_total,colour=vore))+
  geom_point(size=5) + xlab("Log Body Weight") + ylab("Fraction of Sleep that is REM") +
  ggtitle("Some Sleep Data") +scale_color_discrete(name = "Trophic Level")

##Another way to split up the way we look at data is with facets. 
##These break up the plot into multiple plots. 
##If you are splitting the plot up by one variable, use facet_wrap. 
##If you are using two variables, use facet_grid.

#########################facet_wrap
ggplot(data=msleep,aes(x=log(bodywt),y=sleep_rem/sleep_total,colour=vore))+
  geom_point(size=5,shape=5) + xlab("Log Body Weight") + ylab("Fraction of Sleep that is REM") +
  ggtitle("Some Sleep Data") +scale_color_discrete(name = "Trophic Level")+
  facet_wrap(~conservation,as.table=T)

############################fact_grid
ggplot(data=msleep,aes(x=log(bodywt),y=sleep_rem/sleep_total))+
  geom_point(size=5,color="blue") + xlab("Log Body Weight") + ylab("Fraction of Sleep that is REM") +
  ggtitle("Some Sleep Data") +scale_color_discrete(name = "Trophic Level")+
  facet_grid(conservation~vore,as.table=T)

#####Loading Data into an R Session
#To load the SleepStudy data set from the lock5data, first load the Lock5Data library and then use
#data() to load the specific data set.
data(StudentSurvey)  
attach(StudentSurvey)
ggplot(data=StudentSurvey,aes(x=Year))+ geom_bar()

    ##The function reorder() can be used to change the order of the levels of a factor.
reorder(Year,Height)

# create an empty variable foo by repeating 0 for the number of cases in students
foo = rep(0, nrow(StudentSurvey))
# set the positions where year == 'fistyr' to be 1
foo[with(StudentSurvey,Year=="")]=0
foo[with(StudentSurvey,Year=="FirstYear")] = 1
# now do the others
foo[with(StudentSurvey,Year=="Junior")] = 2
foo[with(StudentSurvey, Year=="Senior")] = 3
foo[with(StudentSurvey, Year=="Sophomore")] = 4
# look at foo to see if it looks right
foo
# change students$year to the reordered version and discard foo
Year= with(StudentSurvey,reorder(Year,foo))
Year
rm(foo)
##Now, redo the plot.
ggplot(data=StudentSurvey,aes(x=Year))+ geom_bar()



###Bar plots for 2 Categorical Variables
ggplot(data=StudentSurvey,aes(x=Year,fill=Gender))+ geom_bar()
#Change the position to "dodge" if we want to have separate bars for each sex within each
#level. (The bars dodge each other to avoid overlapping.)
ggplot(data=StudentSurvey,aes(x=Year,fill=Gender))+ geom_bar(position="dodge")

###One Quantitative Variable
ggplot(StudentSurvey, aes(x=Height)) + geom_dotplot()
ggplot(StudentSurvey, aes(x = Height)) + geom_histogram(binwidth=2)
ggplot(StudentSurvey, aes(x = Height)) + geom_histogram(binwidth=2, aes(y=..density..))
ggplot(StudentSurvey, aes(x = Height)) + geom_density()
ggplot(StudentSurvey, aes(x = Height)) + geom_density(adjust=0.5)

     ####Box and Whisker Plots
ggplot(StudentSurvey, aes(x=Gender,y=Height)) + geom_boxplot()
#One additional layer command flips the coordinates so that the quantitative variable is hori-
#zontal (which often makes comparisons about center and spread easier to perceive).
ggplot(StudentSurvey, aes(x=Gender,y=Height)) + geom_boxplot()+ coord_flip()

    
     