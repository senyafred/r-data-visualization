library(ggplot2)
##Basic Plot Types
# ggplot(data,aes(x,y,colour=.shape=.,size=.)) to add the layers asign ggplot
df=data.frame(x=c(3,1,5),y=c(2,4,6), label=c("a","b","c"))
p=ggplot(df,aes(x,y,label=label))+xlab(NULL)+ylab(NULL)
p+geom_point() + labs(title="Geom_Point")
p+geom_bar(stat = "identity") + labs(title="geom_bar(stat = \"identity\")")
p+geom_line() + labs(title="Geom_Line")
p+geom_area() + labs(title="Geom_Area")
p+geom_path() + labs(title="Geom_Path")
p+geom_text() + labs(title="Geom_Text")
p+geom_tile() + labs(title="Geom_Tile")
p+geom_polygon() + labs(title="Geom_Polygon")

library(Lock5Data)
data("StudentSurvey")
View(StudentSurvey)
library(ggplot2)

na.omit(StudentSurvey)

attach(StudentSurvey)
names(StudentSurvey)
str(StudentSurvey)
with(StudentSurvey, table(Gender, Award))


## For categorical data
d=ggplot(StudentSurvey, aes(x=Award,fill=Gender)) 
d + geom_bar() # Barplot for one categorical variable
d + geom_bar(position = "fill")     ##change count to proportion or relative frequency
d+geom_bar(position = "dodge") 
sort(unique(StudentSurvey$GPA)) ##to identify uniquely the values of the x variable



## For continuous
k=ggplot(StudentSurvey, aes(x = GPA)) 
k+ geom_dotplot(dotsize = 0.4)
k+geom_histogram(binwidth = 0.1)
k+geom_histogram(binwidth = 0.1, aes(y = ..density..))
k+geom_density(adjust = 0.1)    ##the higher the adjust value, the smoother the densitty becomesd


p=ggplot(StudentSurvey, aes(x = Gender, y = GPA)) 
p+ geom_boxplot()
p+ geom_boxplot()+ coord_flip() #for fliping the coordinates



ggplot(StudentSurvey, aes(x=factor(0), y = GPA)) + geom_boxplot() + xlab("Male") +
  scale_x_discrete(breaks = NULL) + coord_flip()
k+ geom_dotplot(dotsize = 0.3)+facet_grid(HigherSAT ~.)   #row wise
k+ geom_dotplot(dotsize = 0.3)+facet_grid(.~HigherSAT )   #column wise
k+geom_histogram(binwidth = 0.1)+facet_grid(HigherSAT ~.)
ggplot(StudentSurvey, aes(x = GPA, color = Gender)) + geom_density()


f=ggplot(StudentSurvey, aes(x =Height ,y=GPA)) 
f+ geom_point()+ylab('Height and GPA')+labs(title="My first work")
f+geom_point()+geom_smooth()

l=ggplot(StudentSurvey, aes(x =VerbalSAT ,y=MathSAT, color = Gender))#conditional
l=ggplot(StudentSurvey, aes(x =VerbalSAT ,y=MathSAT)) #unconditional
l+geom_point()+geom_smooth()






### Surface Plots
d=ggplot(diamonds,aes(carat,price))+xlim(1,3)+labs(legend.position="none")
d+geom_point()+geom_density2d(contour=T)
d+geom_point()+geom_density2d(contour=F)
d+stat_density2d(geom = "point",aes(size=..density..), contour = F)+
  scale_size_area(0.2,1.5)
d+stat_density2d(geom = "point", contour = T, colour="Red")

