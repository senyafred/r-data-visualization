#Reading data into R
swissbank<- read.table(file.choose(), header = F,col.names = c("x1","x2","x3","x4","x5","x6"))

##Attaching the variables
attach(swissbank)

##checking the structure 
str(swissbank)
head(swissbank)

#put histograms on the diagonal
panel.hist<- function(x, ...)
{
  usr<- par("usr"); on.exit(par(usr))
  par(usr = c(usr[1:2],0,1.5) )
  h<- hist(x,plot = F)
  breaks<- h$breaks; nB <- length(breaks)
  y<- h$counts; y<- y/max(y)
  rect(breaks[-nB], 0, breaks[-1], y, ...)
}

##Visualizing the scatter plot matrix
#Scatterplot matrix using "pairs"
pairs(swissbank[,1:6],panel = panel.smooth,main="Scatterplot Matrix of Swiss Bank Note",
diag.panel = panel.hist, pch=19, col="lightgray")


#summary of the data
summary(swissbank)

##creating the status of the bank note
b1<-rep("gen",100); b2<-rep("fake",100)
repeated=c(b1,b2)
swissbank$x7<- repeated

##changing to a categorical data
swissbank$x7<- as.factor(swissbank$x7)


fill_colors=c()
for ( i in 1:length(swissbank$x7) ) {
  if (swissbank$x7[i] == "gen") {
    fill_colors=c(fill_colors, "mediumslateblue")
  } else {
    fill_colors=c(fill_colors, "palevioletred4")
  }
}


##(c) Visualize the relationship among the six indicators 
#including the status of the note.

pairs(log(swissbank[,1:6]),main="Scatterplot Matrix of Swiss Bank Note",
      diag.panel = panel.hist, pch=19, col=fill_colors, upper.panel = NULL,cex=0.7,las=1)
legend("topright", legend =c("Genuine","Counterfeit"),col = c("mediumslateblue","palevioletred4"),lwd = 1,bty = "n",pch = 19)


##(d) Visualize the status of the note difference by X6 and X3.
#Use the visual tool, boxplot(). Interpret the output!

par(mfrow(2,1))
boxplot(x3~x7,xlab="Status of Note",ylab='Height of the bill (right)', 
        col=c('red','yellow'),main='Status of note difference by Height',las=1,font.lab=0.5)
boxplot(x6~x7,xlab="Status of Note",ylab='Length of the diagonal of the central picture', 
        col=c('red','yellow'),main='Status of note difference by Length',las=1,font.lab=0.9)



library(ggplot2)
#For cleaning up the background
clean<- theme(panel.grid.major = element_blank(),
              panel.grid.minor = element_blank(),
              panel.background = element_blank(),
              axis.line = element_line(color = "black"))

##(e) Visualize the scatter plot of X4 against X3 conditioning on status of the note.
##include legend to display genuine and counterfeit  note

ggplot(data=swissbank, aes(x3,x4,color=x7))+geom_point()+geom_smooth(method = "lm", aes(fill=x7))+
  xlab("height of the bill (right)")+ ylab("distance of inner frame to lower border")+
  scale_fill_manual(name="Status of Note",
                    labels=c("counterfeit","Genuine"),
                    values = c("black","grey"))+
  scale_color_manual(name="Status of Note",
                    labels=c("counterfeit","Genuine"),
                    values = c("blue","red")) + clean + ggtitle("A scatter plot of distance of inner frame against height of bill(right)")




####################################################################################
















