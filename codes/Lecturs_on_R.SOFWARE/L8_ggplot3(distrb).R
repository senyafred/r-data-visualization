###21/07/15...LECTURE DAY-8  Combining geoms and stats
data(diamonds)
attach(diamonds)
##by connecting geoms with different statistics
d=ggplot(diamonds,aes(carat))+xlim(0,3)
d+stat_bin(aes(y=..density..),binwidth=0.1,geom="histogram",fill=2)
d+stat_bin(aes(ymax=..count..),binwidth=0.1,geom="area",fill=2)
d+stat_bin(aes(size=..density..),binwidth=0.1,geom="point",position="identity")


##probability Distributions
#rnorm(n,mu,sigma)-random standard normal,
#rbinom()-random binomial
#rpois()-random poisson
#rexp()-random exponential

##simulating 2000 indpt observatns frm d standard normal distrbtn
set.seed(100)
n=2000 ; x=rnorm(n,0,1)
x
##visualising the data by ggplot
y=data.frame(x)
p=ggplot(y,aes(y)+geom_histogram(aes(y=..density..))
p

##simulate two different samples frm th e stndard normal
d1=data.frame(x=rnorm(n,0,1),y=rnorm(n,0,1))
##visualise the scatter plot of x n  y
p=ggplot(d1,aes(x,y))+geom_point()
p

#####basic plot types
df=data.frame(x=c(3,1,5),y=c(2,4,6),label=c("a","b","c"))
p=ggplot(df,aes(x,y,label=label))+xlab(NULL)+ylab(NULL)

p+geom_point()+labs(title="geom_point")  #point
p+geom_bar(stat="identity")+labs(title="geom_bar(stat=\"identity\")") ##layer for bar

p+geom_line()+labs(title="geom_line") #line
p+geom_area()+labs(title="geom_area") #area
p+geom_path()+labs(title="geom_path") #path
p+geom_text()+labs(title="geom_text") #text
p+geom_polygon()+labs(title="geom_polygon") #polygon

