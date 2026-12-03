#b 
#plot log likelihood function against sensible lambda.
loglikelihood <- function(x)
{  #x is used in place of lambda
  
  274*log(1-exp(-x)) -200*log(x)
}


#to preface, when i originally completed this, i hadn't calculated the mle so i guessed the suitable lambda range as 0.1 to 5.
#Now im amending it, so my MLE will be slightly different to my handwritten notes.


lambdaXAxis <- seq(from=0.4, to=0.85,by=0.01) # cant start from zero as lambda is greater than 0

plot(lambdaXAxis,loglikelihood(lambdaXAxis), type = "l", xlab= "suitable lambda",ylab="loglikehood")
legend("topright",
       "plot 
log-likehood
against lambda")

#determine MLE
#optimise my loglikelihood fucntion to get the max. This will give me my MLE
optimise(loglikelihood, interval = c(0.4, 0.85), maximum = TRUE)



#save as a variable to potentially be used later.
MLE = 0.5997336




#c
#plot log relative likelihood function against sensible lambda
logrellikelihood <-function(x)
{
  #x = lambda
  274*log((1-exp(-x))/(1-exp(-MLE))) -200*log(x/MLE)
}
lambdaXAxis <- seq(from=0.4, to=0.85,by=0.01)
plot(lambdaXAxis,logrellikelihood(lambdaXAxis), type = "l", xlab= "suitable lambda",ylab="log relative likehood")
legend("topright",
       "plot 
log- realtive
likehood 
against lambda")

#just checking my function works
logrellikelihood(MLE) # returns 0 at the max point



#10% and 50% intervals and their respective end points

log(0.1)
log(0.5)

lambdaXAxis <- seq(from=0.4, to=0.85,by=0.01) 
plot(lambdaXAxis,logrellikelihood(lambdaXAxis), type = "l", xlab= "suitable lambda",ylab="log relative likehood")
legend("topright", c("10% LI","50% LI"), pch =c(19,19), col = c("pink","purple"))
abline(h = log(0.1), col = "pink")
abline(h = log(0.5), col = "purple")


#finding end points for 10% likelihood, this is where log relative likelihood = ln(0.1) 
endpoints10 <- function(lambdaXAxis)
{
  logrellikelihood(lambdaXAxis) - log(0.1)
}
uniroot(f= endpoints10, interval = c(0.1,MLE))

uniroot(f = endpoints10, interval = c(MLE, 2))


#Therefore the interval's end points are [0.456152,0.7746675]


#finding end points for 50% likelihood
endpoints50 <- function(lambdaXAxis)
{
  logrellikelihood(lambdaXAxis) - log(0.5)
}
uniroot(f= endpoints50, interval = c(0.1,MLE))

uniroot(f = endpoints50, interval = c(MLE, 2))

#Therefore interval's end points are [0.5173598,0.6915356]

#The interval is narrower at 50% then at 10%






#d
#find test ratio statistic and find p value

#from my handwritten answer, my D = 7.3594 


#test statistic 
d = 2*(150*log(150/150.42)+30*log(30/33.92)+16*log(16/10.2)+4*log(4/3.46)) # equals  7.359366


#find p value
pchisq(q = d , df = 3, lower.tail = FALSE)


