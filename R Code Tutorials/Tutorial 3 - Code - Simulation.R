## SIMULATION IN R

## install.packages("tseries", dependencies = TRUE)
## install.packages("astsa", dependencies = TRUE)
## install.packages("forecast", dependencies = TRUE)
library(tseries)
library(astsa)
library(forecast)


## NORMAL DISTRIBUTION SIMULATION IN R
## The 'sims' parameter is the number of draws and the 'size.sim' paremeter is
## the sample size. The 'mean' and 'sd' specify the mean and sd of the simulated
## series. The 'hist' function creates the histogram for the simulated
## data
sims=1000000
size.sim<-100000
sim.z <- rnorm (n=size.sim, mean=0, sd=1)

mean(sim.z)
sd(sim.z)

hist(sim.z, freq=FALSE, xlim=c(-8,8), ylim=c(0,0.5),
     xlab="Simulated Rate")

## This step shows the 'sim.z' data, first several values
head(sim.z, 6)

## The 'ts' function transforms the 'sim.z' data set into a time series
sim.ts<-ts(sim.z)

## Here is the plot of the simulated data in time series form
## Since this particular simulation is random normal, the plot
## of the simulated values is basically a 'white noise' series
plot.ts(sim.ts)

## In the context of the equation we discussed in class, Yt=rho(Yt-1)+ut,
## the above steps can be used to create ut. But it is easier to create an equation like this
## and simulate a stationary or random walk series by changing the value of rho.

## Initialize variable `Yt` and set value for rho, for example 1 for a random walk,
## 0 for a white noise (which is the same as the simulated series above), or
## some value in between 0 and 1, for example 0.4 or 0.6 for a potentially 
## stationary series (potentially because it needs to be tested)
Yt <- 1
rho<- 0.5

## Use a loop to get through several iterations of the formula. Use the rnorm() function
## to generate a standard random normal (white noise) at each iteration. The print() step 
## outputs the simulated value to the screen to be copy-pasted onto Excel for a graph

for(i in 1:5000) {
## i-th element of Yt
 Yt[i+1] <- (rho*Yt[i]) + rnorm(1)
 print(Yt[i])
}

Yt

Yt.ts<-ts(Yt)
plot.ts(Yt.ts)

## Perform ADF test and white noise test
## In ADF test, the alternative hypothesis is that the series is stationary
## So, in this test, if p-value is high, we cannot reject the null hypothesis
## that the series is non-stationary. Setting rho to 1 would lead to this result.
adf.test(Yt.ts, alternative = "stationary")

## In white noise test, we reject or not reject the hypothesis that the 
## series is white noise. In this test, if p-value is high, we cannot reject the null
## hypothesis that the series is white noise. Setting rho to 0 would lead to
## this result.
Box.test(Yt.ts, type = c("Ljung-Box"))

## THANKS!
