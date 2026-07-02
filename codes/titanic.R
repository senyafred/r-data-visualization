#setting the working directory
setwd("Desktop")

#Loading files into R
test<- read.table("test.csv",header = T,sep=",")
train<- read.table("train.csv",header=T,sep=",")

#adding a column to the testdata
test.survived<-data.frame(survived=rep("none",nrow(test)),test[,])

#Combining data
combine.data<- rbind(train,test.survived)

#changing numeric to factor
combine.data$pclass<-as.factor(combine.data$pclass)
combine.data$survived<-as.factor(combine.data$survived)

#structure of the combined data
str(combine.data)

#attaching to memory
attach(combine.data)

#looking at a gross survival rate
table(combine.data$survived)

#Distribution across classes
table(combine.data$pclass)


#Load up ggplot2 package to use for visualization
library(ggplot2)

#plotting of graph
ggplot(train,aes(x=pclass,fill=factor(survived)))+geom_histogram(binwidth = 0.5)+
  xlab("pclass")+ylab("Total count")+labs(fill="survived")

#Examine the first few names in the train data set
head(as.character(train$name))

#How many unique names are there across both train and test
length(unique(as.character(combine.data$name)))

#checking for duplicates
dup.names<-as.character(combine.data[which(duplicated(as.character(combine.data$name))),"name"])

#next, take a look at the records in the combined data set
combine.data[which(combine.data$name %in% dup.names),]

#what's up with the 'Miss' and 'Mr' thing
library(stringr)

#Any correlation of 'Miss' with other variables
Miss<-combine.data[which(str_detect(combine.data$name,"Miss")),]
Miss[1:5,]


#Hypothesis- Name title correlates with Age
Mrs<-combine.data[which(str_detect(combine.data$name,"Mrs")),]
Mrs[1:5,]

males <-combine.data[which(train$sex=="male"),]
males[1:5,]


#Create a utility function to extract the titles
extractTitle<- function(name)
{
  name<- as.character(name)
  
  if (length(grep("Miss",name))>0){
        return("Miss")
  }else if (length(grep("Mrs",name))>0){
    return("Mrs")
  }else if (length(grep("Mr",name))>0){
    return("Mr")
  }else if (length(grep("Master",name))>0){
    return("Master")
   } else {
      return("Others")
    }    
}  
  
  
  title<- NULL
  for (i in 1:nrow(combine.data)){
  title<-c(title,extractTitle(combine.data[i,"name"]))
  }
  combine.data$title<- as.factor(title)

  #Since we only have survived lables for the train set, only use the 
  #first 891 rows
  ggplot(combine.data[1:891,],aes(x=title,fill=survived))+facet_wrap(~pclass)+
           geom_bar(width = 0.5)+xlab("title")+ylab("Total count")+
           labs(fill="survived")+ggtitle("Pclass")
         
#whats the distribution of females to males across the train
  table(combine.data$sex)

  
#Visualize the 3-way relationship of sex, pclass, and survival compare to analysis
  ggplot(combine.data[1:891,], aes(x=sex, fill= survived))+facet_wrap(~pclass)+
  geom_bar(width = 0.5)+ggtitle("pclass")+xlab("sex")+ylab("Total count")+labs(fill="survived")
    
   
#OK,age and sex seem pretty important as derived from analysis of title
#Take a look at the distributions of age over entire data set
  summary(combine.data$age)
  
  
#Just to be thorough,take a look at the survival rates broken out by sex,pclass and age  
 ggplot(combine.data[1:891,],aes(x=age, fill = survived))+
 facet_wrap(~sex + pclass)+xlab("Age")+ylab("Total count")+
 geom_histogram(binwidth = 10)  
    
                                                                      
#Validate that "master" is a good proxy for male children
    boys<-combine.data[which(combine.data$title=="Master"),]
    summary(boys$age)
 
#We know that "Miss" is more complicated, let's examine and see
    Misses<-combine.data[which(combine.data$title=="Miss"),]
    summary(Misses$age)
    
#A look at the plot
    ggplot(Misses[Misses$survived != "None",],aes(x=age, fill = survived))+
      facet_wrap(~pclass)+geom_histogram(binwidth = 5)+xlab("Ages")+
      ylab("Total count")+ ggtitle("pclass")+ labs("survived")
    
#Ok,appears female children may have different survival rate,
#could be a candidate for feature engineering later.
    misses.alone  <- Misses[which(Misses$sibsp==0 & Misses$parch==0),]        
    summary(misses.alone$age)
    length(which(misses.alone$age <= 14.5))  
    
#Move on to the sibsp variable,summarize the variable
summary(combine.data$sibsp)
    
#We believe title is predictive. Visualise survival rates by sibsp,pclass and title
  ggplot(combine.data[1:891,],aes(x=sibsp, fill= survived))+facet_wrap(~pclass + title)+
  geom_histogram(binwidth = 1)+xlab("sibsp")+ylab("Total count")+ ggtitle("Pclass,Title")+
  ylim(0,300)
  
#Treat the parch variable as a factor and visualize
combine.data$parch  <- as.factor(combine.data$parch)
ggplot(combine.data[1:891,],aes(x=parch, fill = survived))+ facet_wrap(~pclass + title)+
ggtitle("\tPclass , Title") + geom_histogram(binwidth = 1)+ xlab("parch")+
ylab("Total count") + ylim(0,300)  
    
#structure of the ticket variable
str(combine.data$ticket)
combine.data$ticket<- as.character(combine.data$ticket)    
combine.data$ticket[1:10]  

#There is no immediate apparant structure in the data, lets see if we can find something
#we will start with taking a look at just the first char each
ticket.first.char <- ifelse( combine.data$ticket == ""," ",substr(combine.data$ticket,1,1))  
unique(ticket.first.char) 
    
#Ok, we can make a factor for analysis purpose and visualization
combine.data$ticket.first.char<-as.factor(ticket.first.char)
    
#first, a high level plot of the data
ggplot(combine.data[1:891,],aes(x=ticket.first.char, fill = survived))+
geom_bar()+ ggtitle("pclass, sex")+
#facet_wrap(~pclass + sex)+
xlab("Ticket.first.char")+ ylab("Total count")+labs(fill="survived")    

    
# Nexts up - the fare Titanic passengers paid
summary(combine.data$fare)
length(unique(combine.data$fare))
    
    
#can't make fare a factor,treat as numeric & visualise with histogram
ggplot(combine.data,aes(x=fare))+geom_histogram(binwidth=5)+
  ylim(0,200)+ xlab("fare")+ ylab("Total count")
  

#Lets check to see if fare has predictive power
ggplot(combine.data[1:891,],aes(x=fare, fill= survived))+geom_histogram(binwidth=5)+
  ylim(0,50)+ xlab("fare")+ ylab("Total count")+
  facet_wrap(~pclass + title)


#Analysis of the cabin variable
summary(combine.data$cabin)

#cabin really isnt a factor,make a string and display first 100
combine.data$cabin<- as.character(combine.data$cabin)
combine.data$cabin[1:100]

#Replace empty cabins with a "u"
combine.data[which(combine.data$cabin == ""), "cabin"] <- "u"
combine.data$cabin[1:100]

#Take a look at just the first char as a factor
cabin.first.char<- as.factor(substr(combine.data$cabin,1,1))
str(cabin.first.char)
levels(cabin.first.char)


#high level plot
ggplot(combine.data[1:891,],aes(x = cabin.first.char[1:891], fill = survived))+
geom_bar()+ggtitle("Survivability by cabin.first.char")+
xlab("cabin.first.char")+ylab("Total count")

library(rattle)











