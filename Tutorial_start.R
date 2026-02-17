## University of Twente
## Advanced Discrete Event Simulation
## Tutorial assignment part 3
## Date: feb. 26, 2025
## Good luck!

### Tutorial x: Build your own DES model ----
# Clear workspace
rm(list=ls()); gc();

setwd(dirname(rstudioapi::getActiveDocumentContext()$path)) # Set working directory to current file location

## load packages ----
require(fitdistrplus) # use for estimating distribution parameters

## load data file ---- 
load("data.RData")

# set seed for reproducibility 
set.seed(1234)

## Parameters ----
# Use this section to define all parameters used in the model
Sales.X <- 1475

# The probability of failing a production step 
P.fail.X1 <- 0.1 # please replace with a logistic regression function which predicts the failure rate based on time spend in step 1

## Functions ----
# Use this section to define all functions used in the model 
# Time to Event functions
Time.fun.X1 <- function(){return(2)} # replace the output of the function with a weibull distribution, use provided data to estimate the distribution parameters


# Production step completion
Succes.fun.X <- function(){ # Determine if step 1 for product X is completed successfully
  # In this function replace "P.fail.X1" with a prediction function which provides a failure probability based on time spend on step 1, using the logistic regression function created above. 
  succes <- ifelse(runif(1)<P.fail.X1, 1, 2) # 1 = failed production step, 2 = successful production step
  
  return(succes)
} # end Succes.fun.X

## DES ----
# Object to track time past in global environment during simulation
time.X <- integer(); time.X <- 0

Product.nr.X <- integer(); Product.nr.X <- 0


## Current production line simulation
# Product X
Production.X <- function(.){
  
  # Get time for step 1
  Time.step.1 <- Time.fun.X1()
  # Check succession of step 1
  Completion.step.1 <- Succes.fun.X()
  
  # Step 2 only if step 1 is successful, i.e., Completion.step.1 == 2 
  Time.step.2 <- 1 # Create a function using the outcome of "Completion.step.1" as input
  
  # Check completion of step 2
  Completion.step.2 <- 2 
  
  # track product number in global env. using <<- 
  Product.nr.X <<- Product.nr.X + 1
  
  # Set output
  output.X <- data.frame(Product.nr = c(Product.nr.X, Product.nr.X),
                         Product = c("X", "X"),
                         Step = c(1, 2), 
                         Time = c(Time.step.1, Time.step.2), 
                         Time.step = c(Time.step.1, Time.step.2), 
                         Costs = c(1, 2),
                         Complete = c(Completion.step.1, Completion.step.2))  
  
  return(output.X)
}

## New production line simulation
# Product Y

## simulation ----
n <- 1e4 # simulation runs 
# List object to store results
X.out <- vector(mode = "list", length = n)

# Run simulation on production line X
X.out <- lapply(X.out, Production.X)

## Analysis
# convert output
Conversion.fun <- function(list){
  ID <- list$Product.nr[1]
  Time <- switch (list$Product[1],
                  "X" = list$Time[2],
                  "Y" = list$Time[3])
  Costs <- sum(list$Costs)
  Sales <- switch (list$Product[1],
                   "X" = ifelse(mean(list$Complete) == 2, Sales.X, 0),
                   "Y" = ifelse(mean(list$Complete) == 2, Sales.Y, 0))
  return(data.frame(ID = ID, Time = Time, Costs = Costs, Sales = Sales))
}

# Convert results to dataframe 
X.results <- vector(mode = "list", length = n);

X.results <- as.data.frame(do.call(rbind, lapply(X.out, Conversion.fun)))

# Investment costs
Investment <- 1e5

# Calculate profit
X.results <- rbind(data.frame(ID = 0, Time = 0, Costs = 0, Sales = 0), X.results)
X.results$Profit <- cumsum(X.results$Sales - X.results$Costs)

## Make graphs ----
# axix limits
Max.Time <- max(c(X.results$Time, X.results$Time))    # after incorporation of product Y, change one of the X.results to Y.results from here on 
Max.Profit <- max(c(X.results$Profit, X.results$Profit))
Min.Profit <- min(c(X.results$Profit, X.results$Profit))

# Figure - profit over time
plot(X.results$Time, X.results$Profit, col = "blue", type = "s", xlab = "Production time (hours)", ylab = "Profit (Euro)", xlim = c(0, Max.Time), ylim = c(Min.Profit, Max.Profit))
lines(X.results$Time, X.results$Profit, col = "red", type = "s")
abline(a = 0, b = 0)
title("Profit over production time")
legend(0,Max.Profit,c("Product X","Product Y"), lwd = c(2,2), col=c("blue","red"), y.intersp = 0.2, x.intersp = 0.1, cex = 0.5)

# Figure - profit over production units
plot(X.results$ID, X.results$Profit, col = "blue", type = "s", xlab = "Production units (#)", ylab = "Profit (Euro)", xlim = c(0, n), ylim = c(Min.Profit, Max.Profit))
lines(X.results$ID, X.results$Profit, col = "red", type = "s")
abline(a = 0, b = 0)
title("Profit over production units")
legend(0,Max.Profit,c("Product X","Product Y"), lwd = c(2,2), col=c("blue","red"), y.intersp = 0.2, x.intersp = 0.1, cex = 0.5)


