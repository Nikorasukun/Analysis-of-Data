### Create a new Script file and save it as LastName.R or GroupName.R. 
### You have 45 minutes, once you have completed the excercise, please send
### the script file to m.novelli@unibo.it 

# silly examples on how to create a function
f1 = function(x,y) {
  return(x+y)
}
f1(2,5)

#experiment : dice throw

dice = function(n = 100, seed = 42) {
  set.seed(seed)
  
  throws = sample(1:6, size = n, replace = T)

  freq = table(throws) / n
  
  barplot(freq, main="")
  abline(h = 1/6)
  
  return( invisible(freq)) # invisible means I will see the return only if I assign it to an obj
}
dice(n = 1000000)
#




# Exercise 1
# Create a function that given an integer will calculate 
# how many divisors it has (other than 1 and itself). 
# Make the divisors appear by screen.

f = function(int){
  return(cat(sum(c(ifelse((int%%seq(1:int)[-c(1,int)]) == 0, 1, 0))), (which(int%%seq(1:int)==0)[-c(1,sum(int%%seq(1:int)==0))] ), sep=","))
  }
f(5647389)




# Exercise 2
# The following function calculates the mean and standard deviation 
# of a numeric vector.
meanANDsd <- function(x=rnorm(20), mode="M") {
  # x = x[-which(is.na(x))] / x = na.omit(x)
  xnew = na.omit(x)
  median = xnew[round(length(xnew))]
  replace(x, is.na(x), median)
  print(c(x,xnew,median))
  av <- mean(x)
  sdev <- sd(x)
  print(xnew)
  return(c(mean = av, sd = sdev)) # The function returns this vector
}
meanANDsd(c(NA,NA,NA,3,4,5))
# na.rm = T is very useful in mean and sd to remove the NAs

# Modify the function so that: 
# (a) the default is to use rnorm() to generate 20 random normal numbers, 
# and return the standard deviation; 
# (b) if there are missing values, 
# the mean and standard deviation are calculated for the remaining values.
# (c) add the possibility to replace the missing values
# with the median of the data

# Exercise 3
# With a user-written function, reproduce the Fibonacci sequence. 
# The latter has many mathematical relationships and 
# has been discovered repeatedly in nature. 
# The sequence is constructed considering the sum of the previous 
# two values, initialized with the values 1 and 1.
# 1,1,2,3,5,8,13,21,34,55,89,144,...
# input: an integer indicating the elements of the sequence to be calculated

fibo.tail = function(n, a=0, b=1) {
  
  if (n==0)
    return(a)
  
  if(n==1)
    return(b)
  
  return(fibo.tail(n = n-1, a = b, b = a+b))  
  
  
}


fibo.tail(50)


# Exercise 4
# write a function that, taking as imput a data.frame, 
# calculate mean and variance for each variable and
# collect the results in a list
# input: a data-frame

data.1 <- data.frame(matrix(rnorm(1000000), ncol = 100))

# do at home

# se devi fare una rotonda e andare a sinistra devi incolonnarti nella corsia più a sinistra a
# ingresso rotonda, se devi andare dritta o a destra devi incolonnarti nella corsia
# più a destra in ingresso rotonda

# se devi andare a destra la freccia va messa subito verso destra
# se devi andare a sinistra la frecca va messa subito verso sinistra
# se devi andare dritta, o la rotonda ha più di 3 uscite, devi entrare senza freccia e 
# metterla solamente una volta che hai superato l'uscita prima di quella che devi prendere

mat1 = matrix(1:20, 4, 5)

apply(mat1, 1, sum) # margin = 1, row wise, = 2, col wise
apply(mat1, 2, sum)
apply(mat1, 1, sd)
apply(mat1, 1, median)

apply(mat1, 1, median, simplify = F)
apply(mat1, 1, median, simplify = T)

func1 = function(x) {
  return(c(mean(x), var(x)))
}
abc1 = apply(data.1, 2, func1)

# lapply tutorial
names = c("maRCo", "lAura", "jOHn", "KAte")
ex1 = lapply(names, toupper) # toupper/tolower for creating a list with upper/lower case letters

first = list(1,2,5,6,7)
ex2 = lapply(first, function(x)x^2)

# sapply tutorial
ex3 = sapply(names, toupper) # vector of strings
ex4 = sapply(first, function(x)x^2) # same as before
# basically is the same as lapply but for lists and vectors and also simplifies the objects

# tapply
require(ggplot2) # to plot

tapply(diamonds$price, diamonds$color, mean) # mean of price grouped by color
                                             # very much similar to sql functions

aggregate(diamonds$price, list(diamonds$color), mean) # aggregate wants list as index

# tapply returns a vector, aggregate returns a dataframe

aggregate(diamonds$price, list(diamonds$color, diamonds$cut), mean) # now the groups are made
                                                                    # based on 2 indexes simultaneously

summary(diamonds$carat)



# Exercise 5
# write a function that, taking as input a vectors of positive numbers,
# calculate the "population" coefficient of variation of the differences from the highest 
# value, namely from (2,5,1,9,4) --> the differences will be given by
# 9-2, 9-5, 9-1, etc...
# pay attention on how R calculates the standard deviation!

# Exercise 6
# compute exponential series
# sum_{n=0,1,...} (x^n)/n!
# up to a pre-specified tolerance
# check if it converges to exp(x)
expSer = function(x, tol=1e-5, nrep=1000000) {
  approx = 0
  for (i in 0:nrep)
    approx = approx + x^i/factorial(i)
  return(c(abs(approx-exp(x))<tol, approx))
}
expSer(64)

expSerLog = function(x, tol=1e-5, nrep=1000000) {
  approx = 0
  for (i in 0:nrep)
    approx = approx + exp(i*log(x) - lfactorial(i))
  return(c(abs(approx-exp(x))<tol, approx))
}
expSerLog(64)
exp(64) - expSerLog(64)[2]




# Exercise 7
# Write a function to compute (hint: by simulation using N points), the portion of the area
# of the rectangle [x_min,x_max] x [y_min,y_max] that is not covered by two circles of radius r 
# with centers at (x1,y1) and (x2,y2).

# try with: x_min and y_min = 0, x_max = 3, y_max = 2
# r = 1 and centers (x1 = 0, y1 = 0) and (x2 = 3, y2 = 2)


distance = function(x1,y1,x2,y2) {
  return(sqrt((x1-x2)^2+(y1-y2)^2))
}

rectSim = function(x.min, x.max, y.min, y.max, r, x1, y1, x2, y2, nrep=1000, colors=c(1,2), bCex=0.5) {
  
  # random point generator
  pointsx = runif(nrep, x.min, x.max)
  pointsy = runif(nrep, y.min, y.max)
  points = cbind(as.vector(pointsx), as.vector(pointsy))
  
  # circles' setup
  theta = seq(0, 2 * pi, length.out = 200)
  xcirc1 = x1 + r * cos(theta)
  ycirc1 = y1 + r * sin(theta)
  xcirc2 = x2 + r * cos(theta)
  ycirc2 = y2 + r * sin(theta)
  
  # circles
  plot(xcirc1,ycirc1,type="l", lwd=3, asp=1, xlim=c(min(pointsx), max(pointsx)), ylim=c(min(pointsy), max(pointsy)))
  lines(xcirc2, ycirc2, lwd=3)
  
  # rectangle
  lines(c(x.min,x.min), c(y.min, y.max), lwd=3)
  lines(c(x.min,x.max), c(y.min, y.min), lwd=3)
  lines(c(x.min,x.max), c(y.max, y.max), lwd=3)
  lines(c(x.max,x.max), c(y.min, y.max), lwd=3)
  
  # body of the function
  count = 0
  for(i in 1:nrep) {
    
    if(distance(x1=x1, x2=pointsx[i], y1=y1, y2=pointsy[i])<r || distance(x1=x2, x2=pointsx[i], y1=y2, y2=pointsy[i])<r) {
      points(pointsx[i], pointsy[i], col = colors[1], pch=16, cex=bCex)
    }
    else{
      points(pointsx[i], pointsy[i], col = colors[2], pch=16, cex=bCex)
      count=count+1
    }
    
  }
  return(count/nrep)
}

rectSim(x.min=0,x.max=10,y.min=0,y.max=10,r=4,x1=2,y1=5,x2=8,y2=5, nrep=10000)
rectSim(x.min=0,x.max=3,y.min=0,y.max=2,r=1,x1=0,y1=0,x2=3,y2=2, nrep=10000)
rectSim(x.min=0,x.max=10,y.min=0,y.max=10,r=4,x1=3,y1=3,x2=7,y2=7, nrep=100000, bCex=1, colors = c(2,3))


# generate several samples from a normal distribution, store the max of each sample, make a hist and
# summaries using a while() loop

distmax = function(r, n, mu, sigma) {
  maxvec = rep(NA, r)
  i = 1
  
  while(i<=r) {
    samp = rnorm(n, mean=mu, sd= sigma)
    maxvec[i] = max(samp)
    i = i+1
  }
  
  windows()
  hist(maxvec, xlab="Maxima", main="")
  
  print(summary(maxvec))
  
  return(invisible(maxvec))
}

distmax(400, 100, 30, 10)

maxvec1 = replicate(400, {max(rnorm(100, 30, 10))})










