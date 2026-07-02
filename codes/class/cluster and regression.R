##LINEAR REGRESSION

year<- rep(2008:2010, each=4)
quarter<- rep(1:4,3)
cpi<- c(162.2,164.6,166.5,166.0,166.2,
        167.0,168.6,169.5,171.0,172.1,173.3,174.0)

plot(cpi,xaxt="n",ylab="CPI", xlab="",las=2)
axis(1,labels = paste(year,quarter,sep="Q"),at=1:12,las=3)

cor(year,cpi)
cor(quarter,cpi)

fit<- lm(cpi~year+quarter)

##CPI in 2011 is predicted
cpi2011<- fit$coefficients[[1]] + fit$coefficients[[2]]*2011+
           fit$coefficients[[3]]*(1:4)  
  
attributes(fit)  
summary(fit)
plot(fit)

##creating a 3D  
library(scatterplot3d)
s3d<- scatterplot3d(year,quarter,cpi,type = "h",highlight.3d = T, lab = c(2,3))
s3d$plane3d(fit)

##the year 2011 can also be predicted as follows
data2011<- data.frame(year=2011,quarter=1:4)
cpi2011<- predict(fit,newdata = data2011)

style<- c(rep(1,12),rep(2,4))
plot(c(cpi,cpi2011), xaxt="n", ylab="CPI",xlab="",pch=style,col=style)

axis(1,at=1:16,las=3,labels = c(paste(year,quarter,sep="Q"),"2011Q1","2011Q2","2011Q3","2011Q4"))


##LOGISTIC REGRESSION
Logistic regression can be built with function glm() by setting family to
binomial(link="logit") .


##Generalised linear model
bodyfat<- read.table(file.choose(),header = F)
names(bodyfat)<- c( "Density",
                    "Percent body fat",
                    "Age (years)",
                    "Weight (lbs)",
                    "Height (inches)",
                    "Neck circumference (cm)",
                    "Chest circumference (cm)",
                    "Abdomen 2 circumference (cm)",
                    "Hip circumference (cm)",
                    "Thigh circumference (cm)",
                    "Knee circumference (cm)",
                    "Ankle circumference (cm)",
                    "Biceps (extended) circumference (cm)",
                    "Forearm circumference (cm)",
                    "Wrist circumference (cm)")
attach(bodyfat)


myFormula<- Density~`Age (years)`+ `Wrist circumference (cm)`+
             `Hip circumference (cm)`+ `Knee circumference (cm)`  

bodyfat.glm<- glm(myFormula,family=gaussian("log"),
                  data = bodyfat)
summary(bodyfat.glm)

pred<- predict(bodyfat.glm, type = "response")

plot(bodyfat$Density,pred, xlab="Observed", ylab="Predicted values")

abline(a=0,b=1)




##CLUSTERING
#k-means
data("iris")
attach(iris)

iris2<- iris
iris2$Species <- NULL

kmeans.result<- kmeans(iris2,3)

table(iris$Species,kmeans.result$cluster)

plot(iris2[c("Sepal.Length","Sepal.Width")],col=kmeans.result$cluster)
points(kmeans.result$centers[,c("Sepal.Length","Sepal.Width")],
                          col=1:3,pch=8,cex=2)

##k-mediod
#using pamk
library(fpc)
pamk.result<- pamk(iris2)

summary(pamk.result)
attributes(pamk.result)

pamk.result$nc

table(iris$Species,pamk.result$pamobject$clustering)

layout(matrix(c(1,2),1,2)) # 2 graphs per page
plot(pamk.result$pamobject)

#using pam
library(cluster)
pam.result<- pam(iris2,3)

summary(pam.result)
table(pam.result$clustering,iris$Species)

plot(pam.result)


##Heirrectical
set.seed(123)
idx<- sample(1:dim(iris)[1],40)
irissample<- iris[idx,]
irissample$Species<- NULL
hc<- hclust(d=dist(irissample),method = "average")
plot(hc, hang = -1,labels = iris$Species[idx])
#cut tree into 3 clusters
rect.hclust(hc, k=3)
groups<- cutree(hc, k=3)


