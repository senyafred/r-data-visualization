#####DATA MINNING WITH RATTLE..T
#Together they provide a sophisticated environments for data mining, statistical analyses, and data visualisation.
##Data mining is about building models from data
#RATTLE (the R Analytical Tool To Learn Easily) is a graphical data mining
#application built upon the statistical language R

##STEP1..LOADING THE RATTLE PKG
#loading the package ; library(rattle) 
#lauching the GUI  ; rattle() 
rattle()

#The common work flow for a data mining project can be summarised as:
#1.Load a Data set and select variables N entities for exploring n minning
#2.Explore the data to understand distributions;
#3.Test distributions;
#4.Transform the data to suit the modelling; thus into "training" n "test" dataset
#5.Build Models;
#6.Evaluate models and score datasets;
#7.Review the Log of the data mining proces

##working example 1

###STEP2..WE GET A DATA SET..the audit data from rattle dataset
data(audit)
attach(audit)
summary(audit) ; str(audit)


##STEP3..Importing the data file 
#Into the “Data” tab, we click on the FILENAME button.
#We select the ”heart_for_rattle.txt” datafile.



