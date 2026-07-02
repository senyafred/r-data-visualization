library(corrplot)
library(Hmisc)
library(rmarkdown)
library(caTools)
library(stringr)
library(randomForest)
library(readr) # CSV file I/O, e.g. the read_csv function
library(caTools)
library(rpart.plot)
library(Amelia)
library(dplyr)

boobs <- read.csv(file.choose(),header=T)
str(boobs)

boobs$ids <- boobs$id
boobs$id <- NULL

str(boobs)

boob.cor <- test <-boobs[,1:31]
boob.cor$diagnosis <- as.numeric(boobs$diagnosis)
B <- cor(boob.cor)
corrplot(B, method="circle")

