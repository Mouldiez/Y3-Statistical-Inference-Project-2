#b
#plot log relative function against sensible theta 
#from handwritten work, MLE is 0.5302 
MLE = 0.5302

logrellikelihood <-function(x)
{
  #x = theta
  10*log(x) - 18.86033621*x + 16.34476011
}
thetaXAxis <- seq(from=0.15, to=1.1,by=0.001)
plot(thetaXAxis,logrellikelihood(thetaXAxis), type = "l", xlab= "suitable theta",ylab="log relative likelihood")
abline(h = (-1.92), col = "pink")
#got rid of the legend as I cant format it without it taking up my plot 

#from handwritten work:
#95% confidence level has a critical value of 3.84
#-2r(theta) = 3.84 at end point
#rtheta = -1.92

#finding end points
endpoints <- function(thetaXAxis)
{
  logrellikelihood(thetaXAxis) + 1.92
}
uniroot(f= endpoints, interval = c(0.2,MLE))
#end point  = 0.2657182
uniroot(f = endpoints, interval = c(MLE, 1.1))
#end point  = 0.929869


#therefore interval = [0.2657182,0.9298682]



#c
#plot normal approximation onto same graph as part b
normalapproximation <- function(x)
{
  #x = theta
  -17.78650249*(x-MLE)**2
}
plot(thetaXAxis,logrellikelihood(thetaXAxis), type = "l", xlab= "suitable theta",ylab="log relative likelihood")
points(thetaXAxis, normalapproximation(thetaXAxis), type = "l", col = "purple")
abline(h = (-1.92), col = "pink")
#no legends as they overlap graph


#normal approximation end points at 95 % confidence interval
nseq =seq(0.01, 1.1, 0.001) # i made a new sequence as original wont work (look at graph)
endpointsnormal <- function(nseq)
{
  normalapproximation(nseq) + 1.92
}

uniroot(f= endpointsnormal, interval = c(0.01,MLE))
#end point = 0.2016466
uniroot(f= endpointsnormal, interval = c(MLE,1.1))
#end point = 0.8587554

#interval using normal approx = [0.2016466, 0.8587554]