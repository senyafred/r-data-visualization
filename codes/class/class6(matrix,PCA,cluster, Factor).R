### PCA
library(car)
### Defining a matrix
x=matrix(1:9,3,3,byrow=T)
y=matrix(rep(1,9),3,3)
z=diag(1,3,3)  # define a unit matrix of size 3x3
dx=diag(x) # the diagonal of x
dx
tx=t(x)   # transpose
tx
addxy=x+y  # add two matrices 
invz=solve(z) # inverse of a matrix
calc=x%*%y # multiplying two matrices
ca=t(x)%*%y
lx=sqrt(sum(x[,1]^2))  # length of first column vector in x
(lx^-1)*x[,1]
mx=apply(x,2,mean) # mean vector
vx=apply(x,2,var) # variance vector
sdx=sqrt(apply(x,2,var)) # standard deviation vector
sdxx=apply(x,2,sd) # or u can use this as standard deviation.
covx=cov(x)   # covariance of x
corx=cor(x)   # correlation of x



# graphical techniques
pairs(x,lower.panel = NULL)  # scatter plot of x
scatterplotMatrix(x) # scatter plot matrix with histogram and loess curves
hist(x[,1])  # histogram
x=data.frame(x) # from matrix to a dataframe
names(x)=c("me","you","others") # name columns of dataframe
# clear all variables
rm(list = ls(all = TRUE))
graphics.off()



DATA=data(iris)
attach(iris)
siris=scale(iris[,1:4])   ## Standardising data if not on same scale
View(siris)
scatterplotMatrix(iris[,1:4])   
plot(iris$Sepal.Length,iris$Sepal.Width)
text(iris$Sepal.Length,iris$Sepal.Width,iris$Species,col=c("Blue","red","green"),pos=4)
cov(iris[,1:4])
eigen(cov(iris[,1:4]))$vectors
eigen(cov(iris[,1:4]))


#ds$money=c(rep(0,100),rep(1,100))
iris.pca=prcomp(iris[,1:4])
summary(iris.pca)
sum((iris.pca$sdev)^2)

n = nrow(x)
e  = eigen((n - 1) * cov(x)/n)   # calculates eigenvalues and eigenvectors and sorts them by size
e1 = e$values
x = as.matrix(x) %*% e$vectors # data multiplied by eigenvectors


screeplot(iris.pca, type="lines")
(iris.pca$sdev)^2  ## Kaisers criterion

iris.pca$rotation[,1] # Loadings
sum(iris.pca$rotation[,1]^2)

iris.pca$x[,1]  # calculate the values of the first principal component for each observation
iris.pca$x[,2]  # calculate the values of the second principal component for each observation
plot(iris.pca$x[,1],iris.pca$x[,2]) # make a scatterplot
text(iris.pca$x[,1],iris.pca$x[,2], iris$Species, cex=0.7, pos=4, col="red") # add labels









psycho=read.csv(file.choose(),header=T)
attach(psycho)
dim(psycho)
######### FACTOR ANALYSIS
#Varimax Rotated Principal Components
# retaining 5 components
library(psych)
fit = principal(psycho[,1:7], nfactors=5, rotate="varimax") #in practice, we use the varimax, principal doesnt mean PCI
fit # print results
# Determine Number of Factors to Extract
library(nFactors)
ev =eigen(cor(psycho[,1:7])) # get eigenvalues
ap = parallel(subject=nrow(psycho[,1:7]),var=ncol(psycho[,1:7]),
              rep=100,cent=.05)
nS=nScree(x=ev$values, aparallel=ap$eigen$qevpea)
plotnScree(nS)




## Maximum Likelihood estimation          stick to this
fit = factanal(psycho[,1:7], 3, rotation="varimax")    #factoranalysis
print(fit, digits=2, cutoff=.3, sort=TRUE)
# plot factor 1 by factor 2
load =fit$loadings[,1:2]
plot(load,type="n") # set up plot
text(load,labels=names(psycho[,1:7]),cex=.7) # add variable names ,loadings are between 0 and 1


### CLUSTER ANALYSIS
# EXPLORATORY
data("mtcars")
View(mtcars)
str(mtcars)
# Prepare Data
mtcars=na.omit(mtcars) # listwise deletion of missing
mtcars=scale(mtcars) # standardize variables
# Determine number of clusters
wss=(nrow(mtcars)-1)*sum(apply(mtcars,2,var))
for (i in 2:15) wss[i]=sum(kmeans(mtcars,
                                  centers=i)$withinss)
plot(1:15, wss, type="b", xlab="Number of Clusters",ylab="Within groups sum of squares")
# K-Means Cluster Analysis
fit=kmeans(mtcars, 5) # 5 cluster solution
# get cluster means
aggregate(mtcars,by=list(fit$cluster),FUN=mean)
# append cluster assignment
# K-Means Clustering with 5 clusters
fit=kmeans(mtcars, 5)
# vary parameters for most readable graph
require(cluster)
clusplot(mtcars, fit$cluster, color=TRUE, shade=TRUE,
         labels=2, lines=0)

m# Ward Hierarchical Clustering
d =dist(mydata, method = "euclidean") # distance matrix
fit1= hclust(d, method="ward")
plot(fit1) # display dendogram
groups=cutree(fit1, k=5) # cut tree into 5 clusters
# draw dendogram with red borders around the 5 clusters
rect.hclust(fit1, k=5, border="red")
ydata=data.frame(mtcars, fit1$cluster)
# Model Based Clustering
require(mclust)
fit2= Mclust(mtcars)
plot(fit2) # plot results
summary(fit2) # display the best model 
