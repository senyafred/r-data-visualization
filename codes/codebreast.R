
##Decision tree with Package party
library(party)

cancer<- read.csv(file.choose(),header = T)



attach(cancer)
str(cancer)
set.seed(150)

ind<- sample(2,nrow(cancer), replace = T, prob = c(0.7,0.3))

trainData<- cancer[ind==1,]
testData<- cancer[ind==2,]

myFormula<- diagnosis ~ . 

cancer_ctree<- ctree(myFormula, data=trainData)

table(predict(cancer_ctree),trainData$Diagnosis)

print(cancer_ctree)

plot(cancer_ctree)
plot(cancer_ctree, type="simple")

testpred<- predict(cancer_ctree, newdata=testData)
table(testpred,testData$diagnosis)
