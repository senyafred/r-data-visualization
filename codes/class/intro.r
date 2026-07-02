xx=c(1,2,3,4)
xx
A=matrix(x,2,2,byrow = T)
A
#transpose
B=t(A)
#determinant
det(A)
#Inverse
solve(A)
##diagonal
diag(A)
diag(diag(A))
#matrix multiplication
A%*%B
A*B
## singular value decomposition
svd(A)
### define a data in r
y=seq(0,10,length=100)
z=seq(10,20,length=100)
w=data.frame(y,z)
View(w)
w$y
head(w);tail(w)
##
yy=2*x^2+3
zz=3+x
ww=3*x^2
max(yy);max(zz);max(ww)
x=seq(0,1,length=100)
plot(x,yy,ylim=c(0,5),type = "l",xlab="amount of fertilizer",ylab="yield",main="impact of ferlizer use",col="Red")
lines(x,zz,lty=2,col="blue")
lines(x,ww,lty=3,col="green")
points(x,zz)
 legend(0.2,2.5,c("model1","model2","model3"),lty=c(1,2,3),col=c("red","blue","green"))
 