## University of Twente
## Advanced Discrete Event Simulation
## Tutorial assignment part 3
## Date: feb. 26, 2025
## Good luck!

### Tutorial x: Build a DES model using Simmer ----
# Clear workspace
rm(list=ls()); gc();
library(simmer)
library(simmer.plot)
library(dplyr)
library(fitdistrplus)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path)) # Set working directory to current file location
# Load funtions for extracting monitored attributes
source("getSingleAttribute.R", echo=T);
source("getMultipleAttributes.R", echo=T);

## load data file ---- 
load("data.RData")

## Parameters ----
# Sales price units
Sales.X <- 1364
Sales.Y <- 1396
# production costs units
Costs.X1 <- 698
Costs.X2 <- 586
Costs.Y1 <- 409
Costs.Y2 <- 764
Costs.Y3 <- 127

# fail rate per production step
P.fail.X1 <- 0 # please replace with a logistic regression function which predicts the failure rate based on time spend in step 1
P.fail.X2 <- 0.013
P.fail.Y1 <- 0.014 # Y is product Y, 1, 2, or 3 refers to production step.
P.fail.Y2 <- 0.011
P.fail.Y3 <- 0.008

# time to event production steps
TTE.X1 <- c(0.1, 0.1) # please estimate these parameters based on the data provided
TTE.X2 <- c(2, 1.1)
TTE.Y1 <- c(4, 1.5)
TTE.Y2 <- c(2, 0.9)
TTE.Y3 <- c(5, 1)

# number of workers
Workers.Step.X1 <- 1

## Functions ----
# Time to Event
Time.fun.X1 <- function(){return(rweibull(n = 1, shape = TTE.X1[1], scale = TTE.X1[2]))} #Time to event step 1

# Step completion function
Succes.fun.X <- function(){
  # Please incorporate the logistic regression model in a prediction function to obtain the failure probability based on step duration
  succes <- ifelse(runif(1)<0, 1, 2) # 1 = failed production step, 2 = successful production step
  
  return(succes)
} 

# step costs function
Costs.fun.X <- function(Step){
  Costs <- 100
   
  return(Costs)
}

# Sales function
Sales.fun <- function(Completion, price){
  return(ifelse(Completion == 1, 0, price))
}

## DES ----
# Product X ----
Product.X <- trajectory() %>%
  
  # Initialization
  set_attribute(keys ="trajectory", values = 1) %>%      
  set_attribute(keys = "time", values = function() now(Product.X.sim)) %>% # Current time in simulation
  set_attribute(keys = "time_start", values = function() now(Product.X.sim)) %>% # Start time of production
  set_attribute(keys = "Costs", values = 0) %>% #Keep track of production costs
  set_attribute(keys = "Sales", values = 0) %>% #Keep track of sales
  set_attribute(keys = "Succes", values = 0) %>% #Keep track of success of production step
  set_attribute(keys = "Step", values = 0) %>% #Keep track of production step number
  set_attribute(keys = "Sales_price", values = Sales.X) %>% 

  # Production step 1
  set_attribute(keys = "time_step", values = function() Time.fun.X1()) %>% # time needed to complete production step
  # Seize workers 
  seize(resource="Worker", amount = Workers.Step.X1) %>%    #seize a worker                                                             
  set_attribute("waiting_time_X1", function() now(Product.X.sim)-get_attribute(Product.X.sim, "time"))%>% #calculate waiting time and assign queuing time for step 1
  timeout_from_attribute(key = "time_step") %>% 
  release(resource="Worker", amount = Workers.Step.X1) %>%  
  # update values
  set_attribute(keys = "Step", values = 1) %>% #keep track of production step
  set_attribute(keys = "Costs", mod = "+", values = function() Costs.fun.X(Step = get_attribute(Product.X.sim, "Step"))) %>% #assign costs for production step
  set_attribute(key = "Succes", value = function() Succes.fun.X()) %>% #check if production step was completed successfully
  set_attribute(keys = "time", values = function() now(Product.X.sim)) %>% #update simulation time
  
  ## *hint: insert second production step here using a branch (1) completed step 1 successfully, 2) step 1 was not completed successfully) 
  
  # Time of completion production of product and sales income
  set_attribute(key = "time_end", value = function() now(Product.X.sim)) %>% #update time
  set_attribute(key = "Sales", mod = "+", values = 500)# End trajectory product X

plot(Product.X);
  
## Simulation ----

# Simulation settings
n.products <- 1e4     # number of products to simulate 
mon.products <- 2;    # level of monitoring (see add_generator)
Investment <- 1e5     # Investment costs
nr.workers.X <- 10    # number of production workers for product X

# Run simulation for product X & Y
# Run with queue or without (1=with, 2=without)
Queuing <- 2

## Perform simulation: Hint - include product.Y
if (Queuing == 1) {
 
  Product.X.sim <- simmer() %>%
    add_resource(name="Worker", capacity=nr.workers.X, queue_size = Inf ,mon = TRUE) %>%
    add_generator(name_prefix="Product", trajectory=Product.X, distribution=function(){c(seq(from = 0, to = (n.products+1)/n.products, length.out = n.products+1),-1)}, mon=mon.products);

  Product.X.sim %>% run();
  
} else {
  
Product.X.sim <- simmer() %>%
  add_resource(name="Worker", capacity=Inf, queue_size = Inf ,mon=T) %>%
  add_generator(name_prefix="Product", trajectory=Product.X, distribution=at(rep(x=0, times=n.products)), mon=mon.products);

Product.X.sim %>% run();
} 


# Get the outcomes for the monitored attributes
Product.X.results <- get_mon_attributes(Product.X.sim);

# Get the arrivals per product per resources 
arrivals.X <- get_mon_arrivals(Product.X.sim, per_resource = TRUE)


## Extract data ----
# Retrieve outcomes using "getMultipleAttributes" function
X.results <- getMultipleAttributes(c("Costs", "Sales", "time_end", "time"), Product.X.results); X.results$ID <- seq(1:nrow(X.results))
X.results <- rbind(data.frame(Costs = 0, Sales = 0, time_end = 0, time = 0, ID = 0), X.results)

# Adjust outcomes based on time of completion of the product
if(Queuing == 1){
  X.results$Time <- X.results$time_end; # time_end is the time of completion of the product, due to queuing products are finished in altered order
  X.results <- arrange(X.results, Time); # Rearrange on completion time of product for graphics
  X.results$ID <- c(seq(-1:n.products-1)); # Change ID based on completion time for graphics
  }else{
    X.results$Time <- cumsum(X.results$time);
    X.results <- arrange(X.results, Time); 
    }; 

X.results <- arrange(X.results, Time); 

# Calculate profit per produced product
X.results$Margin <- X.results$Sales - X.results$Costs; X.results$Profit <- cumsum(X.results$Margin)

## Make graphs ----
# axis limits
Max.Time <- max(c(X.results$Time, 0))
Max.Profit <- max(c(X.results$Profit, 0))
Min.Profit <- min(c(X.results$Profit, 0))

# Figure - profit over time
plot(X.results$Time, X.results$Profit, col = "blue", type = "s", xlab = "Production time (hours)", ylab = "Profit (Euro)", xlim = c(0, Max.Time), ylim = c(Min.Profit, Max.Profit))
lines(c(seq(0,100,1)), c(seq(0,100,1)), col = "red", type = "s")
abline(a = 0, b = 0)
title("Profit over production time")
legend(0,Max.Profit,c("Product X","Product Y"), lwd = c(2,2), col=c("blue","red"), y.intersp = 0.2, x.intersp = 0.1, cex = 0.5)

# Figure - profit over production units
plot(X.results$ID, X.results$Profit, col = "blue", type = "s", xlab = "Production units (#)", ylab = "Profit (Euro)", xlim = c(0, n.products), ylim = c(Min.Profit, Max.Profit))
lines(c(seq(0,100,1)), c(seq(0,100,1)), col = "red", type = "s")
abline(a = 0, b = 0)
title("Profit over production units")
legend(0,Max.Profit,c("Product X","Product Y"), lwd = c(2,2), col=c("blue","red"), y.intersp = 0.2, x.intersp = 0.1, cex = 0.5)


## Process Mining part
## !! ## Only run Process Mining when multiple workers are included ## !! ##
## !! ## Name of workers should be as followed: Worker1.X / Worker1.Y the number can be adjusted from 1 to 3 ## !! ##
library(tidyr)
library(tidyverse)
library(bupaR)
library(processanimateR)
library(lubridate)

# Prepare the event logs per product
source("getEventLog.R", echo = T)
# Product X
eventlog.X <- Event.log(Sim.Data = arrivals.X, product = "X")
# Product Y

### create process map, trace explorer, precedence matrix
# Product X
ProcessMap.X <- eventlog.X %>% processmapR::process_map()
eventlog.X %>% animate_process()
eventlog.X %>% trace_explorer(n_traces = 3)
eventlog.X %>% precedence_matrix() %>% plot
# Product Y

# Removal of lubridate and associated packages to avoid package conflicts with simmer
pkg <- c("package:processanimateR", "package:processmapR", "package:edeaR", "package:bupaR", "package:lubridate")
lapply(pkg, detach, character.only = TRUE, unload = TRUE)
