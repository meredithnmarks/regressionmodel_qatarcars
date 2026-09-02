# Metadata ---------------------------------------------------------------------

# Code written by: Meredith Marks
# Last Update: 2026-04-21
# Filename: sts2320-task2.R

# Purpose of this script: STS 2320 Project Task 2


## Load functions and data -----------------------------------------------------

cars <- read.csv("qatarcars.csv")

library(ggplot2)
library(dplyr)
library(Hmisc)
library(car)
library(olsrr)
library(gglm)

##Changing dataset -------------------------------------------------------------
carscl <- filter(cars, price < 5000000) |>
  mutate(origin2 = case_when(origin %in% c("Italy", "Germany", "UK", "Sweden")~ "Europe", 
                             origin %in% c("Japan", "PR China", "South Korea")~ "Asia",
                             TRUE~ origin))

##Creating Full Model -------------------------------------------------------------
carsfull<-lm(price ~ horsepower + performance + economy + origin2 + type + enginetype + mass, data=carscl)

##Checking collinearity---------------------------------------------------------
vif(carsfull)
  #No collinearity concerns
carsdisc <-select(carscl, horsepower, performance, economy, mass, price)
rcorr(as.matrix(carsdisc))
  #horsepower and performance are strongly correlated
  #economy and mass are highly correlated, econ has weakest correlation w price

##Comparing models-------------------------------------------------------------
summary(carsfull)

  #Drop type
cars1<-lm(price ~ horsepower + performance + economy + origin2 + enginetype + mass, data=carscl)
summary(cars1)
  #Adj R^2 barely drops, simplifies

  #Drop economy
cars2<-lm(price ~ horsepower + performance + origin2 + enginetype + mass, data=carscl)
summary(cars2)
  #Adj R^2 drops, origin USA becomes significant, performance loses sig

  #Drop mass
cars3<-lm(price ~ horsepower + performance + origin2 + enginetype, data=carscl)
summary(cars3)
  #Increase in Adj R^2
  
  #Add economy back in
cars4<-lm(price ~ horsepower + performance + origin2 + economy +enginetype, data=carscl)
summary(cars4)
  #still not significant p value, but jump up in Adj R^2

  #Drop Engine Type
cars5<-lm(price ~ horsepower + performance + origin2 + economy, data=carscl)
summary(cars5)
  #R^2 increases

  #Drop performance
cars6<-lm(price ~ horsepower + origin2 + economy, data=carscl)
summary(cars6)
  #origin becomes less sig, economy is less sig, Adj R^2 goes down

  #Drop economy (again)
cars7<-lm(price ~ horsepower + origin2, data=carscl)
summary(cars7)
#origin becomes less sig, economy is less sig, Adj R^2 goes down

  #Add performance 
cars8<-lm(price ~ horsepower + origin2 + performance, data=carscl)
summary(cars8)
#tiny increase in Adj R^2, performance not significant,

#Add interaction 
cars9<-lm(price ~ horsepower + origin2 + performance*economy, data=carscl)
summary(cars9)

#Add quadratic
cars10<-lm(price ~ (horsepower^2) + origin2 + performance*economy, data=carscl)
summary(cars10)
  #doesn't really change anything, no need

#Cars9 is best adjusted R^2- 0.7447
#Cars 7 is simple and every variable is significant- Adj R^2= 0.6849


##Testing automated methods----------------------------------------------------
ols_step_backward_p(carsfull, p_val= 0.05)
  #says cars7 is best
ols_step_forward_p(carsfull, p_val= 0.05)
  #says cars7 is best
  
  #Choosing cars9 (automated methods dont really test interactions)

##Checking Assumptions/Transformations------------------------------------------
gglm(cars9)
gglm(cars10)
  #Fanning and long tails
carscl$logp <-log(carscl$price)
logpcars9<- lm(logp ~ horsepower+ origin2 + performance*economy, data=carscl)
gglm(logpcars9)
  #Significant improvement in both fanning and long tails, fanning still present
summary(logpcars9)
  #Massive improvement in AdjR^2- 0.8901
  #Going forward, will use logpcars9

##Checking Automated Method with logpcars9---------------------------------
carslogfull <- lm(logp ~ horsepower + origin2 + performance*economy + economy +
                  performance + type + enginetype + mass + mass*performance, data=carscl)
ols_step_backward_p(carslogfull, p_val= 0.05)
ols_step_forward_p(carslogfull, p_val= 0.05)

autologlm<- lm(logp ~ horsepower + origin2 + mass + performance, data=carscl)
summary(autologlm)
gglm(autologlm)
   #Assumptions much better- will use autologlm as final model

##Checking Outliers/Influence Points/Leverage Points----------------------------
  #Note, already removed prices over 5,000,000 because it was skewing the data

augau <- augment(autologlm)
  #No high influence points
  #No high leverage points
  #Not removing the outliers because they are not high influence/leverage




#Task 3-------------------------------------------------------------------------
predict(autologlm,
        newdata = data.frame(origin2= "Europe", horsepower=400, mass=1700, 
                             performance= 4.3),
        interval = "prediction",
        level = 0.95)

predict(autologlm,
        newdata = data.frame(origin2= "Europe", horsepower=400, mass=1700, 
                             performance= 4.3),
        interval = "confidence",
        level = 0.95)
