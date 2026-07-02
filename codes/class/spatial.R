set.seed(110)
x=runif(100)
y=runif(100)
par(pty="s")
plot(x,y,pch=19)
grid(10,10,lty = 1)


distance<- function(x1,y1,x2,y2) sqrt((x2-x1)^2+(y2-y1)^2)
d=c(); m=c(); nn=c();

for(i in 1:100)
  {
    for(j in 1:100) d[j]=distance(x[i],y[i],x[j],y[j]);
    
    m[i]=min(d[-i])
    nn[i]=which(d==min(d[-i]))
 
 }

for(i in 1:100){ lines(c(x[i],x[nn[i]]), c(y[i],y[nn[i]]))}

#Quadrat
plot(x,y,pch=19)
grid(10,10,lty = 1)

topd=1-y
right<- 1-x
edge<- pmin(x,y,topd,right)
sum(edge<m)
id<- which(edge<m)
id




set.seed(110)
x=rnorm(200,0,1)
y=rnorm(200,0,1)
par(pty="s")
plot(x,y,pch=19)
grid(10,10,lty = 1)


distance<- function(x1,y1,x2,y2) sqrt((x2-x1)^2+(y2-y1)^2)
d=c(); m=c(); nn=c();

for(i in 1:100)
{
  for(j in 1:100) d[j]=distance(x[i],y[i],x[j],y[j]);
  
  m[i]=min(d[-i])
  nn[i]=which(d==min(d[-i]))
  
}

for(i in 1:100){ lines(c(x[i],x[nn[i]]), c(y[i],y[nn[i]]))}
















