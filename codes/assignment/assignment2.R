#Reading data into R
DATA<- read.csv(file.choose(), header = T, na.strings = " ")

##Attaching data 
attach(DATA)

##Quick scan through the data
head(DATA)
summary(DATA)
class(DATA)


#(A)
#Comparing Multiple categorical variables
##First up: contigency tables
library(ggplot2)

ggplot(DATA,aes(x=Income.Group, fill= Workclass))+ 
  geom_bar(position = "dodge")+ ggtitle("Effect of Workclass on Income")+
  xlab("Income.Group")+ ylab("Total count")+labs(fill="Workclass")



#(B)
#Comparing Multiple categorical variables
##First up: contigency tables

ggplot(DATA,aes(x=Income.Group, fill = Education))+
  geom_bar(position = "dodge")+ ggtitle("Effect of Education on Income")+
  xlab("Income.Group")+ ylab("Total count")+labs(fill="Education")



#(c)
#Comparing Multiple categorical variables
##First up: contigency tables

ggplot(DATA,aes(x=Income.Group, fill = Occupation))+
  geom_bar(position = "dodge")+ ggtitle("Effect of Occupation on Income")+
  xlab("Income.Group")+ ylab("Total count")+labs(fill="Occupation")






#(D)
#Comparing Multiple categorical variables
##First up: contigency tables

ggplot(DATA,aes(x=Income.Group, fill =Race ))+
  geom_bar(position = "dodge")+ ggtitle("Effect of Race on Income.Group")+
  xlab("Income.Group")+ ylab("Total count")+labs(fill="Race")




#(E)
#Comparing Multiple categorical variables
##First up: contigency tables

boxplot(DATA$Hours.Per.Week~DATA$Income.Group,las=1,
        col=c('yellow','green'),main='Effect of Hours Per Week on Income',
        xlab="Income Group",ylab="Hours Per week")



library(MASS)
library(visreg)
#fitting the model
fit1=glm(Income.Group ~ Hours.Per.Week + Race + Workclass, family="binomial", data=DATA)  
summary(fit1)

visreg(fit1, "Race","Hours.Per.Week", partial=FALSE,breaks = 1,
       scale = "response",ylab="Log odd(Income.Group)",xlab="Race",main="Effect of Race conditioned on hours per week")









