### Barplot 
hotdogs=read.csv("http://datasets.flowingdata.com/hot-dog-contest-winners.csv",
                 sep=",", header=TRUE)

##you can attach 
attach(hotdogs)
str(hotdogs)
levels(Dogs.eaten)
levels(Country)


barplot(hotdogs$Dogs.eaten) #we want to know the distribution of hotdogs eaten

barplot(hotdogs$Dogs.eaten, names.arg=hotdogs$Year)

barplot(hotdogs$Dogs.eaten, names.arg=hotdogs$Year, col="red",
        border=NA, xlab="Year", ylab="Hot dogs and buns (HDB) eaten")


fill_colors=c()
for ( i in 1:length(hotdogs$Country) ) {
  if (hotdogs$Country[i] == "United States") {
    fill_colors=c(fill_colors, "Red")
  } else {
    fill_colors=c(fill_colors, "Blue")
  }
}

barplot(hotdogs$Dogs.eaten,names.arg=hotdogs$Year, col =fill_colors,las=1,space = 1, border=NA, xlab="Year", 
        ylab="Hot dogs and buns (HDB) eaten")
legend(x=1,y=57,c("USA","Other countries"),col=c("red","blue"),lwd=1,pch=19,bty = "n")



fill_colors1 = c()
for ( i in 1:length(hotdogs$New.record) ) {
  if (hotdogs$New.record[i] == 1) {
    fill_colors1=c(fill_colors1, "Green")
  } else {
    fill_colors1=c(fill_colors1, "Yellow")
  }
}
barplot(hotdogs$Dogs.eaten, names.arg=hotdogs$Year, col=fill_colors1,
        border=NA, xlab="Year", ylab="Hot dogs and buns (HDB) eaten")
legend("topleft", c("New record","No Record"), col=c("Green","Yellow"), lwd = 3)





hot_dog_places=read.csv(file.choose(),
                        sep=",", header=TRUE)

names(hot_dog_places)=c("2000", "2001", "2002", "2003", "2004",
                        "2005", "2006", "2007", "2008", "2009", "2010")

hot_dog_matrix=as.matrix(hot_dog_places)
barplot(hot_dog_matrix, border=NA, space=0.25, ylim=c(0, 200),
        xlab="Year", ylab="Hot dogs and buns (HDBs) eaten",
        main="Hot Dog Eating Contest Results, 1980-2010")

#stack barplot
x=table(New.record,Country)
barplot(x)

### Creating your own data

favColor=c("Red","Blue","Green","Brown") ## 
fSample=c(40,30,20,10)
fColdata=cbind(favColor,fSample) 
#cbind puts the two variables together but displays in row form. 
#To display in row forms use rbind() as shown
fColdata=rbind(favColor,fSample)
barplot(fSample, col=favColor,names.arg =c("Red","Blue","Green","Brown") )



Mamalian=c("Potar monkey","Gorilla", "Human", "Rhesus monkey", "Chimp")
Bodywt=c(10.0,207.0,62.0,6.8,52.2)
Brainwt=c(115,406,1320,179,440)
coldata=cbind(Mamalian,Bodywt,Brainwt)
coldata=data.frame(Mamalian,Bodywt,Brainwt)


attach(coldata)
plot(Bodywt,Brainwt,xlim=c(0,300),ylim=c(0,1500),xlab="Body Weight(kg)",ylab="Brain Weight(g)" ) 
points(Bodywt,Brainwt,pch=19)
identify(Bodywt,Brainwt,labels=Mamalian)
#text(Bodywt,Brainwt,labels=c(Mamalian), pos=2) #


### Visualizing a model 
library(visreg)   ##for both linear and non-linear models,
data("airquality")
attach(airquality)
dim(airquality)
str(airquality)
length(airquality$Solar.R)
I(airquality$Wind^2)
sort(Temp)
library(lattice)

fit1=lm(Ozone ~Temp, data=airquality)  #fitting the model
visreg(fit1, "Temp",,,"contrast")

airquality$Heat=cut(airquality$Temp,3,labels=c("Cool","Mild","Hot"))
m2=lm(Ozone ~ Heat, data=airquality)
visreg(m2,"Heat",,,"contrast")


fit.heat=lm(Ozone ~ Solar.R + Wind + Heat,data=airquality)

visreg(fit.heat,"Heat")


m3=lm(Ozone ~ Solar.R + Wind + Temp, data=airquality)
summary(m3)

visreg(m3, "Temp","Wind",2) ## adding Breaks

visreg(m3, "Wind","Temp",2)  #relationship between ozone and wind given temp/     by effect(impact)

visreg(m3, "Temp","Wind",2,"contrast")  #the changes in the y given the x

fit<-lm(Ozone~Wind+Temp)
visreg(fit, "Temp","Wind",2,"contrast") 
visreg(fit, "Wind")

visreg(m2,"Heat",whitespace=.3)
visreg(fit.heat,"Heat",whitespace=.5)

m4=lm(Ozone ~ Solar.R + Wind + Temp + I(Wind^2) + I(Temp^2) +
        I(Wind*Temp)+I(Wind*Temp^2) + I(Temp*Wind^2) + I(Temp^2*Wind^2),
      data=airquality)

#visreg2d(m4,x="Temp",y="Wind",plot.type="image")


#visreg2d(m3,x="Temp",y="Wind",plot.type="image")
visreg2d(m3,x="Wind",y="Temp",plot.type="persp")


visreg2d(m4,x="Temp",y="Wind",plot.type="image")
visreg2d(fit,x="Wind",y="Temp",plot.type="persp")

### Non-Linear model      Any binary data

#Logistic model,mosaic,lattice
library(MASS)
data("birthwt")
birthwt$rrace <- factor(birthwt$race,labels=c("White","Black","Other"))
birthwt$rsmoke <- factor(birthwt$smoke,labels=c("Nonsmoker","Smoker"))

#Genelarize linear model

nfit=glm(low~lwt,data=birthwt,family="binomial")  #continous, binomial    count data,poission, normal is identity
nfit1=glm(low~age+rrace+smoke+lwt,data=birthwt,family="binomial")
visreg(nfit1,"rrace",xlab="Race",ylab="Log odds (low birthweight)")
visreg(nfit1,"rrace",scale="response",partial=FALSE,xlab="Race",ylab="P(low birthweight)")



##### Two vertical axes in R
x=1:5
y1=rnorm(5)
y2=rnorm(5,20)
par(mar=c(5,4,4,5))
plot(x,y1,type="l",col="red")
par(new=TRUE)
plot(x, y2,,type="l",col="blue",xaxt="n",yaxt="n",xlab="",ylab="")
axis(4)
mtext("y2",side=4,line=3)
legend("topleft",col=c("red","blue"),lty=1,legend=c("y1","y2"))

data("SandP500")
attach(SandP500)
SandP500=transform(SandP500,rt=(Open-Close)/Close)
par(mar=c(5,4,4,5))
plot(SandP500$rt,type="l",col="red",ylab="Returns",xlab="days")
par(new=TRUE)
plot(SandP500$High,,type="l",col="blue",xaxt="n",yaxt="n",xlab="",ylab="")
axis(4)
mtext("High",side=4,line=3)
legend("bottomleft",col=c("red","blue"),lty=1,legend=c("return","high"))

data("WaterTaste")
attach(WaterTaste)
sex=rep(0,length(Gender))
for(i in 1:length(Gender)){if(Gender[i]=="F"){WaterTaste$sex[i]=1}else{WaterTaste$sex[i]=0}  }
barplot(WaterTaste$sex)
barplot(table(Gender,First))
dat=with(WaterTaste,table(WaterTaste$sex,WaterTaste$First))
barplot(dat)
dat1=table(WaterTaste$sex,FavBotWatBrand)
barplot(dat1,space=0.1)
barplot(table(WaterTaste$sex,UsuallyDrink))
barplot(table(WaterTaste$sex,Preference))
barplot(table(Class,UsuallyDrink),col=c("black","red","blue","green","yellow"),ylim=c(0,60))#\00\00\00\00\00\00\00\00\00\00\00\00
