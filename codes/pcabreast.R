# clear all variables
rm(list = ls(all = TRUE))
graphics.off()


breast=read.csv(file.choose(), header = T)
attach(breast)

set.seed(1234)

ind<- sample(2,nrow(breast), replace = T, prob = c(0.7,0.3))

trainData<- breast[ind==1,]
testData<- breast[ind==2,]



DATA=as.data.frame(scale(breast[,3:ncol(breast)]))   ## Standardising data if not on same scale
View(DATA)


#scatterplotMatrix(iris[,1:4])   
#plot(iris$Sepal.Length,iris$Sepal.Width)
#text(iris$Sepal.Length,iris$Sepal.Width,iris$Species,col=c("Blue","red","green"),pos=4)

eigen(cov(DATA))$vectors
eigen(cov(DATA))


#ds$money=c(rep(0,100),rep(1,100))
breast.pca=prcomp(DATA, center = T)
summary(breast.pca)
#sum((breast.pca$sdev)^2)

library(xtable)
xtable(summary(breast.pca))



screeplot(breast.pca, type="lines")
#(iris.pca$sdev)^2  ## Kaisers criterion

breast.pca$rotation[,1] # Loadings
sum(breast.pca$rotation[,1]^2)


pca_df <- as.data.frame(breast.pca$x)
ggplot(pca_df, aes(x=PC1, y=PC2, col=breast$diagnosis)) + geom_point(alpha=0.5)

library(caret)
library(caretEnsemble)
library(MASS)

fitControl <- trainControl(method="cv",
                           number = 5,
                           preProcOptions = list(thresh = 0.99), # threshold for pca preprocess
                           classProbs = TRUE,
                           summaryFunction = twoClassSummary)

model_rf <- train(diagnosis~.,
                  trainData,
                  method="ranger",
                  metric="ROC",
                  #tuneLength=10,
                  #tuneGrid = expand.grid(mtry = c(2, 3, 6)),
                  preProcess = c('center', 'scale'),
                  trControl=fitControl)

pred_rf <- predict(model_rf, testData)
cm_rf <- confusionMatrix(pred_rf, testData$diagnosis, positive = "M")
cm_rf










breast.pca$x[,1]  # calculate the values of the first principal component for each observation
breast.pca$x[,2]  # calculate the values of the second principal component for each observation
plot(breast.pca$x[,1],breast.pca$x[,2]) # make a scatterplot
text(breast.pca$x[,1],breast.pca$x[,2], breast$diagnosis, cex=0.7, pos=4, col="red") # add labels







