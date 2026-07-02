
##Decision tree with Package party
library(party)
data(iris)
require(iris)
attach(iris)
str(iris)
set.seed(1234)

ind<- sample(2,nrow(iris), replace = T, prob = c(0.7,0.3))

trainData<- iris[ind==1,]
testData<- iris[ind==2,]

myFormula<- Species ~ Sepal.Length + Sepal.Width + Petal.Length +Petal.Width

iris_ctree<- ctree(myFormula, data=trainData)

table(predict(iris_ctree),trainData$Species)

print(iris_ctree)

plot(iris_ctree)
plot(iris_ctree, type="simple")

testpred<- predict(iris_ctree, newdata=testData)
table(testpred,testData$Species)




##########################################################################################



##Decision tree with package rpart
library(rpart)
inde<- sample(2, nrow(bodyfat), replace = T, prob = c(0.7,0.3))

trained<- bodyfat[inde==1,]
tested<- bodyfat[inde==2,]

formular=DEXfat ~ age + waistcirc +hipcirc + elbowbreadth + kneebreadth
bodyfat_rpart<- rpart(formular, data = trained,control = rpart.control(minsplit = 10) )

attributes(bodyfat_rpart)

bodyfat_rpart$cptable
print(bodyfat_rpart)
plot(bodyfat_rpart)
text(bodyfat_rpart,use.n = T)

bodyfat_rpart$cptable

MIN<- which.min(bodyfat_rpart$cptable[,"xerror"])
cp<- bodyfat_rpart$cptable[MIN,"CP"]
body_prume<- prune(bodyfat_rpart,cp=cp)
print(body_prume)
plot(body_prume)
text(body_prume,use.n = T)

DEXfat_pred<- Predict(bodyfat_rpart,newdata=tested)
xlim<- range(bodyfat$DEXfat)
plot(DEXfat_pred ~ DEXfat ,data=tested,xlab="Observed",ylab="Predicted",ylim=xlim,xlim=xlim)
abline(a=0,b=1)

#After that, the selected tree is used to make prediction and the predicted values are
#compared with actual labels. In the code below, function abline() draws a diago-
#  nal line. The predictions of a good model are expected to be equal or very close to
#their actual values, that is, most points should be on or close to the diagonal line







###BODYFAT DATASET USING PARTY
library(TH.data)
data("bodyfat")
View(bodyfat)
attach(bodyfat)
attributes(bodyfat)
str(bodyfat)
summary(bodyfat)
head(bodyfat)
library(psych)
pairs.panels(bodyfat,hist.col = "cyan")

ind= sample(2, nrow(bodyfat),replace = T, prob=c(0.7,0.3))
train= bodyfat[ind==1,]
test= bodyfat[ind==2,]

MYFORMULA<- DEXfat~ age + waistcirc +hipcirc + elbowbreadth + kneebreadth
bodyfat_tree<- ctree(MYFORMULA, data = train )
attributes(bodyfat_tree)
print(bodyfat_tree)
plot(bodyfat_tree)

pred<- predict(bodyfat_tree,newdata=test)
print(pred)






