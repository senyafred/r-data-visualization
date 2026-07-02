??visreg
library(Lock5Data)
library(visreg)

data("iris")
data("UCBAdmissions")
data("CarbonDioxide")
data("airquality")
data("HotDogs")
data("sleep")
data("cocaineTreatment")

View(UCBAdmissions)
View(CarbonDioxide)
View(airquality)



#####DATA VISUALISATION

class(UCBAdmissions)      #to check the class of the object
dat=as.data.frame(UCBAdmissions)  #Transforming the object to frame/matrice
attach(dat)

dat1=subset(dat,Dept=="A")  ##Subset of data dat,selecting Dept=A

dat2=subset(dat,select = c("Dept","Admit","Gender"))  ##selecting variables Dept,Admit and gender
View(dat2)

dat3=subset(dat,Admit=="Admitted"&Gender=="Male")
View(dat3)


library(lattice)
#xyplot(Freq-Gender)

##  Boxplot
View(iris)
attach(iris)
class(iris)


boxplot(Petal.Width~Species,xlab='species',ylab='petal width',col=c('red','yellow','green'),main='Iris data')      ##purely for classification purpose. A discrete against continuous.
##you can use title('Iris data')


##Plotting mutiple graphs on the same page
par(mfrow=c(1,2))
boxplot(Petal.Width~Species,xlab='species',ylab='petal width',col=c('red','yellow','green'),main='Iris data')
boxplot(Sepal.Width~Species,xlab='species',ylab='sepal width',col=c('red','yellow','green'),main='Iris data')


###Distribution
plot.new()        #Plotting on a fresh device.

par(mfrow=c(1,3))
hist(Sepal.Length,col = 'blue')
hist(Sepal.Length,probability = T,col = 'blue')

par(mfrow=c(1,3))
hist(Sepal.Length,breaks=20,col = 'blue')
hist(Petal.Length,probability = T,col = 'green')

##Select only the continuous data in the iris dataset
iris.1=subset(iris,select = c(Sepal.Length,Sepal.Width,Petal.Length,Petal.Width))
iris.2=iris[1:4]

pairs(iris.2,lower.panel = NULL,col=c("red","blue"))

