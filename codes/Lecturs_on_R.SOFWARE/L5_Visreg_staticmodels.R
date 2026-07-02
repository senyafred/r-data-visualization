#13/07/15......LECTURE DAY5
#visualize STATIC MODELS OUTPUT(visreg pkg)...
##we considering the LINEAR REGRESSION MODELS.
#using the airquality data
#load the pkg visreg
data(airquality)
attach(airquality)

#indepnt variable= y=ozone layer
#dependet variable= x1=wind,x2=temperature

#q1...effect of temp on the ozone layer depletion..y=ozne,x=temp,,,y=b0+b1x+e
#using the fxn lm()--linear model
m1=lm(Ozone~Temp,airquality)    #Fitting linear model in R
summary(m1)
# syntax;;;visreg(model.name,xvar,by,breakpoint,"conditional"...)
visreg(m1,"Temp",xlab="Temp(F)",ylab="Ozone()")
visreg(m1,"Temp",,,"contrast")   #contrast gives the delta change in the model w.r.t the dpt.
min(Temp)
max(Temp)
median(Temp)

#recategorising the temp into cold and hot..using the cut()
airquality$heat=cut(Temp,2,label=c("cold","hot"))     #assignin the cut() to airqty.heat.
airquality$heat1=cut(Temp,3,label=c("cool","mild","hot"))

#after this operation our conti temp is now into discrete or qualitative variable
#visualising it
m2=lm(Ozone~heat1,airquality)
visreg(m2,"heat1",,,"contrast")
#to see the pic distinct,,add whitespace=.
visreg(m2,"heat1",,,"contrast",whitespace=0.5)

#MULTIPLE REGRESSN..of more than 1 dpt variable
m3=lm(Ozone~Temp+Wind+Solar.R,airquality)

#considering the effect on temp on the ozone conditioning on wind

visreg(m3,"Temp","Wind",2)    #temp by wind n breking wind into 2(50 percent)

#working in 2D...
visreg2d(m3,"Temp","Wind",plot.type="image")
visreg2d(m3,"Temp","Wind",plot.type="persp") 

#adding a quadratic effect...I is d indicator
m4=lm(Ozone~Temp+Wind+Solar.R+I(Temp^2)+I(Wind^2)+I(Solar.R^2),airquality)
visreg2d(m4,"Temp","Wind",plot.type="image")

#adding an linear interaction effect
m4=lm(Ozone~Temp+Wind+Solar.R+I(Temp^2)+I(Wind^2)+I(Solar.R^2)
       +I(Temp*Wind)+I(Temp*Solar.R)
       +I(Temp*Wind^2)+I(Temp*Solar.R^2)+I(Wind*Solar.R^2),airquality)
visreg2d(m4,"Temp","Wind",plot.type="persp")
visreg2d(m4,"Temp","Wind",plot.type="image")

##NON-LINEAR REGRESSION MODEL...LOGISTIC REGRESSION MODEL
data(birthwt)    ##in the mass pkg...so first lod the pkg
attach(birthwt)
#by the use of the glm()...generalised linearised model
#q1.the mother weight in predicting low births
mm1=glm(low~lwt,family="binomial",birthwt)   #binomial distributn coz itz of two binary
visreg(mm1,"lwt",xlab="mothers weight(lbs)",ylab="log odds (low brf rate)")

#q2..the effect on the indpt y(response).
visreg(mm1,"lwt",scale="response",partial=FALSE,
       xlab="mothers weight(lbs)",ylab="p(low brf wgt)")

#use factor() to change the smoke n race from int to factors
birthwt$rrace=factor(birthwt$race,label=c("white","black","others"))
birthwt$rsmoke=factor(birthwt$smoke,label=c("non-smoker","smoker")

mm2=glm(low~age+lwt+rrace+rsmoke,family="binomial",birthwt)  

##visualize the output for race status
visreg(mm2,"rrace",scale="response",partial=FALSE, xlab="race",ylab="p(low brf wgt)")

##visualize the output for smoking status
visreg(mm2,"rsmoke",scale="response",partial=FALSE, xlab="smoke",ylab="p(low brf wgt)")

##mosaic() in the vcd pkg cdplot() to visualize categorical data.
                      
