###HOME WORK 3 (DUE: 25 th July 2015)
##Instruction: You may use qplot() and/or ggplot()
#Q1:
  #1.Import the data MarriageAges in the Lock5Data package. 
data(MarriageAges)  #ages for husband and wife from marriage lincence.
attach(MarriageAges)

##2.Visualize the distribution of ages of husband’s and ages of wifes’ separately.
qplot(Husband,data=MarriageAges,main="distribution of ages of husband’s ",
      binwidth=5,col=2,xlab="Husband(ages)",geom="histogram")
qplot(Wife,data=MarriageAges,main="distribution of ages of wife's",
      binwidth=5,col="red",xlab="Wife(ages)")

ggplot(MarriageAges, aes(Husband)) + geom_freqpoly(binwidth = 0.5)
ggplot(MarriageAges, aes(Wife)) + geom_freqpoly(binwidth = 0.5)

##3.Overlay the two distributions on the same plot, are the two distributions similar? 
dat <- data.frame(age= c(Husband,Wife),lines = rep(c("wife", "husband")))
#Plot.
ggplot(dat, aes(x =age, fill = lines,))+geom_density(alpha = 1)+
  labs(title="densities of husband and wife ages")


##4.Visualize the relationship between the two variables possibly fitting a model that describes
#the relationship between the two variables. Interpret the visualize outputs.
qplot(Husband,Wife,data=MarriageAges,method="lm",geom=c("point","smooth"),
      main="The relationship between husband's and wife's ages")



####Q2:
  #The CAOS (Comprehensive Assessment of Outcomes in First Statistics Course) 
#exam is designed to measure comprehension basic statistical ideas in an introductory statistics 
#course. This dataset has scores for ten students who took the CAOS pre-test at the start of a
#course and the post-test during the course itself. Each exam consists
#of 40 multiple choice questions and the score is the percentage correct. 
#The data is named CAOSExam in Lock5Data.

data(CAOSExam)
attach(CAOSExam)

#Hint: shape the data in panel or longitudinal form.
##in dis we need the reshape2() pkg..so u load it..library(reshape2)
rshp=melt(CAOSExam, id = "Student")

#.Examine the difference in the pretest and post-test scores of the ten students by 
#1.visualizing the individual test scores 

#individual pre-test score
ggplot(data = rshp,aes(x=Student, y=variable)) +
geom_point(col="blue") + facet_wrap(~Pretest) +labs(title="Individual Pre-Test Score")

#individual post-test score
ggplot(data = CAOSExam, aes(x = Student, y = Posttest)) + 
  geom_point(col="red")+ facet_wrap(~Student)+labs(title="Individual Post-Test Score")

##ggplot(data=CAOSExam,aes(Student,Pretest))+geom_point(col=2)
##ggplot(data=CAOSExam,aes(Student,Posttest))+geom_point(col="blue")

#2.as well as the difference in scores. 
ggplot(CAOSExam, aes(Posttest,Pretest)) + 
  geom_point() + facet_wrap(~Student)

#ggplot(data =CAOSExam, aes(x =Student, y =Pretest, group = Student, color = factor(Student))) + 
 # geom_line() + 
  #geom_point() + 
  #acet_wrap(~Student) + 
  #ylim(0, 100) + 
  #xlab("Test Time") + 
  ##scale_color_manual(values = c("#8B7355", "#EE2C2C", "#1C86EE", "#8B0000", "#228B22", 
    #                            "#000000", "#9400D3", "#FF7F00", "#FFD700", "#8B7D6B"), guide = FALSE) + 
  #theme_bw()
