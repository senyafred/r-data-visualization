### Decision tree analysis
library(party)
library(rpart)

set.seed(101)
ind=sample(2, nrow(iris), replace=TRUE, prob=c(0.7, 0.3))
trainData=iris[ind==1,]
testData=iris[ind==2,]
myFormula=Species~Sepal.Length + Sepal.Width +Petal.Length + Petal.Width
iris_ctree=ctree(myFormula, data=trainData)
iris_ctree
table(predict(iris_ctree), trainData$Species)
plot(iris_ctree,type="simple")
testPred=predict(iris_ctree, newdata = testData)
table(testPred, testData$Species)
iris_rpart= rpart(myFormula, data = trainData,control = rpart.control(minsplit = 10))
print(iris_rpart)
plot(iris_rpart)
text(iris_rpart, use.n=T)
opt=which.min(iris_rpart$cptable[,"xerror"])
cp=iris_rpart$cptable[opt, "CP"]
iris_prune= prune(iris_rpart, cp = cp)
print(iris_prune)
plot(iris_prune)
text(iris_prune, use.n=T)
DEXiris_pred=predict(iris_prune, newdata=testData)
xlim= range(DEXiris_pred)
plot(DEXiris_pred~Species, data=testData, xlab="Observed",
     ylab="Predicted", ylim=xlim, xlim=xlim)
abline(a=0, b=1)