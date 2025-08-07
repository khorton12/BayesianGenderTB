#-----------------------------------------------------------------------------------------------------------------------------------------#
# A Bayesian approach to understanding gender differences in tuberculosis disease burden                                                  #
# Katherine C. Horton, Rein M.G.J. Houben, Elizabeth L. Corbett, Richard G. White                                                         #
#                                                                                                                                         #
# Sensitivity analyses - Model structure                                                                                                  #
#   Examine all combinations of fixing individual parameters by gender and allowing individual parameters to differ by gender             #
#                                                                                                                                         #
# Last updated 14 March 2018                                                                                                              #
#-----------------------------------------------------------------------------------------------------------------------------------------#

## INSTALL PACKAGES ##

library(R2WinBUGS)
library(coda)


## PREPARE DATA AND PARAMETER LISTS ##

# Set working directory (all related files must be saved to this folder)

setwd("C:/WinBUGSModel")

# Import data files

Data_VPr <- read.csv("C:/WinBUGSModel/Data_VBPr.csv")
Data_VPo <- read.csv("C:/WinBUGSModel/Data_VBPo.csv")
Data_MPr <- read.csv("C:/WinBUGSModel/Data_MBPr.csv")
Data_MPo <- read.csv("C:/WinBUGSModel/Data_MBPo.csv")

# List parameters

Params0 <- c("inc","timetoti","sc","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params1A <- c("inc.m","inc.f","timetoti","sc","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params1B <- c("inc","timetoti.m","timetoti.f","sc","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params1C <- c("inc","timetoti","sc.m","sc.f","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params1D <- c("inc","timetoti","sc","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params2B <- c("inc.m","inc.f","timetoti","sc.m","sc.f","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params2C <- c("inc.m","inc.f","timetoti","sc","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params2D <- c("inc","timetoti.m","timetoti.f","sc.m","sc.f","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params2E <- c("inc","timetoti.m","timetoti.f","sc","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params2F <- c("inc","timetoti","sc.m","sc.f","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params3A <- c("inc.m","inc.f","timetoti.m","timetoti.f","sc.m","sc.f","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params3B <- c("inc.m","inc.f","timetoti.m","timetoti.f","sc","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params3C <- c("inc.m","inc.f","timetoti","sc.m","sc.f","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params3D <- c("inc","timetoti.m","timetoti.f","sc.m","sc.f","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")
Params4 <- c("inc.m","inc.f","timetoti.m","timetoti.f","sc.m","sc.f","mu.m","mu.f","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")

## RUN MODELS ##

sink("results.txt")


### SCENARIO 0

 ## Viet Nam

 # Priors (no confrontation)

 Model_V1PrW0 <- bugs(data=Data_VPr, inits=NULL, Params0, model.file="C:/WinBUGSModel/Model_V1PrW0.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW0$summary,digits=5)
 gelman.diag(Model_V1PrW0, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW0)

 # Posteriors (after confrontation)

 Model_V1PoW0 <- bugs(data=Data_VPo, inits=NULL, Params0, model.file="C:/WinBUGSModel/Model_V1PoW0.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW0$summary,digits=5)
 gelman.diag(Model_V1PoW0, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW0)

 ## Malawi 

 # Priors (no confrontation)

 Model_M1PrW0 <- bugs(data=Data_MPr, inits=NULL, Params0, model.file="C:/WinBUGSModel/Model_M1PrW0.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW0$summary,digits=5)
 gelman.diag(Model_M1PrW0, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW0)

 # Posteriors (after confrontation)

 Model_M1PoW0 <- bugs(data=Data_MPo, inits=NULL, Params0, model.file="C:/WinBUGSModel/Model_M1PoW0.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW0$summary,digits=5)
 gelman.diag(Model_M1PoW0, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW0)


### SCENARIO 1A

 ## Viet Nam

 # Priors (no confrontation)

 Model_V1PrW1A <- bugs(data=Data_VPr, inits=NULL, Params1A, model.file="C:/WinBUGSModel/Model_V1PrW1A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW1A$summary,digits=5)
 gelman.diag(Model_V1PrW1A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW1A)

 # Posteriors (after confrontation)

 Model_V1PoW1A <- bugs(data=Data_VPo, inits=NULL, Params1A, model.file="C:/WinBUGSModel/Model_V1PoW1A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW1A$summary,digits=5)
 gelman.diag(Model_V1PoW1A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW1A)

 ## Malawi 

 # Priors (no confrontation)

 Model_M1PrW1A <- bugs(data=Data_MPr, inits=NULL, Params1A, model.file="C:/WinBUGSModel/Model_M1PrW1A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW1A$summary,digits=5)
 gelman.diag(Model_M1PrW1A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW1A)

 # Posteriors (after confrontation)

 Model_M1PoW1A <- bugs(data=Data_MPo, inits=NULL, Params1A, model.file="C:/WinBUGSModel/Model_M1PoW1A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW1A$summary,digits=5)
 gelman.diag(Model_M1PoW1A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW1A) 


### SCENARIO 1B

 ## Viet Nam

 # Priors (no confrontation)

 Model_V1PrW1B <- bugs(data=Data_VPr, inits=NULL, Params1B, model.file="C:/WinBUGSModel/Model_V1PrW1B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW1B$summary,digits=5)
 gelman.diag(Model_V1PrW1B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW1B)

 # Posteriors (after confrontation)

 Model_V1PoW1B <- bugs(data=Data_VPo, inits=NULL, Params1B, model.file="C:/WinBUGSModel/Model_V1PoW1B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW1B$summary,digits=5)
 gelman.diag(Model_V1PoW1B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW1B)

 ## Malawi 

 # Priors (no confrontation)

 Model_M1PrW1B <- bugs(data=Data_MPr, inits=NULL, Params1B, model.file="C:/WinBUGSModel/Model_M1PrW1B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW1B$summary,digits=5)
 gelman.diag(Model_M1PrW1B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW1B)

 # Posteriors (after confrontation)

 Model_M1PoW1B <- bugs(data=Data_MPo, inits=NULL, Params1B, model.file="C:/WinBUGSModel/Model_M1PoW1B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW1B$summary,digits=5)
 gelman.diag(Model_M1PoW1B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW1B)


### SCENARIO 1C

 ## Viet Nam 

 # Priors (no confrontation)

 Model_V1PrW1C <- bugs(data=Data_VPr, inits=NULL, Params1C, model.file="C:/WinBUGSModel/Model_V1PrW1C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW1C$summary,digits=5)
 gelman.diag(Model_V1PrW1C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW1C)

 # Posteriors (after confrontation)

 Model_V1PoW1C <- bugs(data=Data_VPo, inits=NULL, Params1C, model.file="C:/WinBUGSModel/Model_V1PoW1C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW1C$summary,digits=5)
 gelman.diag(Model_V1PoW1C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW1C)

 ## Malawi 

 # Priors (no confrontation)

 Model_M1PrW1C <- bugs(data=Data_MPr, inits=NULL, Params1C, model.file="C:/WinBUGSModel/Model_M1PrW1C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW1C$summary,digits=5)
 gelman.diag(Model_M1PrW1C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW1C)

 # Posteriors (after confrontation)

 Model_M1PoW1C <- bugs(data=Data_MPo, inits=NULL, Params1C, model.file="C:/WinBUGSModel/Model_M1PoW1C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW1C$summary,digits=5)
 gelman.diag(Model_M1PoW1C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW1C)


### SCENARIO 1D

 ## Viet Nam

 # Priors (no confrontation)

 Model_V1PrW1D <- bugs(data=Data_VPr, inits=NULL, Params1D, model.file="C:/WinBUGSModel/Model_V1PrW1D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW1D$summary,digits=5)
 gelman.diag(Model_V1PrW1D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW1D)

 # Posteriors (after confrontation)

 Model_V1PoW1D <- bugs(data=Data_VPo, inits=NULL, Params1D, model.file="C:/WinBUGSModel/Model_V1PoW1D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW1D$summary,digits=5)
 gelman.diag(Model_V1PoW1D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW1D)

 ## Malawi 

 # Priors (no confrontation)

 Model_M1PrW1D <- bugs(data=Data_MPr, inits=NULL, Params1D, model.file="C:/WinBUGSModel/Model_M1PrW1D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW1D$summary,digits=5)
 gelman.diag(Model_M1PrW1D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW1D)

 # Posteriors (after confrontation)

 Model_M1PoW1D <- bugs(data=Data_MPo, inits=NULL, Params1D, model.file="C:/WinBUGSModel/Model_M1PoW1D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW1D$summary,digits=5)
 gelman.diag(Model_M1PoW1D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW1D)


### SCENARIO 2B

 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW2B <- bugs(data=Data_VPr, inits=NULL, Params2B, model.file="C:/WinBUGSModel/Model_V1PrW2B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW2B$summary,digits=5)
 gelman.diag(Model_V1PrW2B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW2B)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW2B <- bugs(data=Data_VPo, inits=NULL, Params2B, model.file="C:/WinBUGSModel/Model_V1PoW2B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW2B$summary,digits=5)
 gelman.diag(Model_V1PoW2B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW2B)

 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW2B <- bugs(data=Data_MPr, inits=NULL, Params2B, model.file="C:/WinBUGSModel/Model_M1PrW2B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW2B$summary,digits=5)
 gelman.diag(Model_M1PrW2B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW2B)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW2B <- bugs(data=Data_MPo, inits=NULL, Params2B, model.file="C:/WinBUGSModel/Model_M1PoW2B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW2B$summary,digits=5)
 gelman.diag(Model_M1PoW2B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW2B)
 
 
### SCENARIO 2C
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW2C <- bugs(data=Data_VPr, inits=NULL, Params2C, model.file="C:/WinBUGSModel/Model_V1PrW2C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW2C$summary,digits=5)
 gelman.diag(Model_V1PrW2C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW2C)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW2C <- bugs(data=Data_VPo, inits=NULL, Params2C, model.file="C:/WinBUGSModel/Model_V1PoW2C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW2C$summary,digits=5)
 gelman.diag(Model_V1PoW2C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW2C)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW2C <- bugs(data=Data_MPr, inits=NULL, Params2C, model.file="C:/WinBUGSModel/Model_M1PrW2C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW2C$summary,digits=5)
 gelman.diag(Model_M1PrW2C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW2C)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW2C <- bugs(data=Data_MPo, inits=NULL, Params2C, model.file="C:/WinBUGSModel/Model_M1PoW2C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW2C$summary,digits=5)
 gelman.diag(Model_M1PoW2C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW2C)
 
 
### SCENARIO 2D
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW2D <- bugs(data=Data_VPr, inits=NULL, Params2D, model.file="C:/WinBUGSModel/Model_V1PrW2D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW2D$summary,digits=5)
 gelman.diag(Model_V1PrW2D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW2D)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW2D <- bugs(data=Data_VPo, inits=NULL, Params2D, model.file="C:/WinBUGSModel/Model_V1PoW2D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW2D$summary,digits=5)
 gelman.diag(Model_V1PoW2D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW2D)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW2D <- bugs(data=Data_MPr, inits=NULL, Params2D, model.file="C:/WinBUGSModel/Model_M1PrW2D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW2D$summary,digits=5)
 gelman.diag(Model_M1PrW2D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW2D)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW2D <- bugs(data=Data_MPo, inits=NULL, Params2D, model.file="C:/WinBUGSModel/Model_M1PoW2D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW2D$summary,digits=5)
 gelman.diag(Model_M1PoW2D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW2D)
 
 
### SCENARIO 2E
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW2E <- bugs(data=Data_VPr, inits=NULL, Params2E, model.file="C:/WinBUGSModel/Model_V1PrW2E.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW2E$summary,digits=5)
 gelman.diag(Model_V1PrW2E, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW2E)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW2E <- bugs(data=Data_VPo, inits=NULL, Params2E, model.file="C:/WinBUGSModel/Model_V1PoW2E.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW2E$summary,digits=5)
 gelman.diag(Model_V1PoW2E, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW2E)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW2E <- bugs(data=Data_MPr, inits=NULL, Params2E, model.file="C:/WinBUGSModel/Model_M1PrW2E.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW2E$summary,digits=5)
 gelman.diag(Model_M1PrW2E, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW2E)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW2E <- bugs(data=Data_MPo, inits=NULL, Params2E, model.file="C:/WinBUGSModel/Model_M1PoW2E.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW2E$summary,digits=5)
 gelman.diag(Model_M1PoW2E, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW2E)
 
 
### SCENARIO 2F
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW2F <- bugs(data=Data_VPr, inits=NULL, Params2F, model.file="C:/WinBUGSModel/Model_V1PrW2F.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW2F$summary,digits=5)
 gelman.diag(Model_V1PrW2F, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW2F)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW2F <- bugs(data=Data_VPo, inits=NULL, Params2F, model.file="C:/WinBUGSModel/Model_V1PoW2F.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW2F$summary,digits=5)
 gelman.diag(Model_V1PoW2F, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW2F)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW2F <- bugs(data=Data_MPr, inits=NULL, Params2F, model.file="C:/WinBUGSModel/Model_M1PrW2F.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW2F$summary,digits=5)
 gelman.diag(Model_M1PrW2F, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW2F)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW2F <- bugs(data=Data_MPo, inits=NULL, Params2F, model.file="C:/WinBUGSModel/Model_M1PoW2F.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW2F$summary,digits=5)
 gelman.diag(Model_M1PoW2F, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW2F)
 
 
### SCENARIO 3A
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW3A <- bugs(data=Data_VPr, inits=NULL, Params3A, model.file="C:/WinBUGSModel/Model_V1PrW3A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW3A$summary,digits=5)
 gelman.diag(Model_V1PrW3A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW3A)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW3A <- bugs(data=Data_VPo, inits=NULL, Params3A, model.file="C:/WinBUGSModel/Model_V1PoW3A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW3A$summary,digits=5)
 gelman.diag(Model_V1PoW3A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW3A)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW3A <- bugs(data=Data_MPr, inits=NULL, Params3A, model.file="C:/WinBUGSModel/Model_M1PrW3A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW3A$summary,digits=5)
 gelman.diag(Model_M1PrW3A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW3A)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW3A <- bugs(data=Data_MPo, inits=NULL, Params3A, model.file="C:/WinBUGSModel/Model_M1PoW3A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW3A$summary,digits=5)
 gelman.diag(Model_M1PoW3A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW3A)
 
 
### SCENARIOS 3B
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW3B <- bugs(data=Data_VPr, inits=NULL, Params3B, model.file="C:/WinBUGSModel/Model_V1PrW3B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW3B$summary,digits=5)
 gelman.diag(Model_V1PrW3B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW3B)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW3B <- bugs(data=Data_VPo, inits=NULL, Params3B, model.file="C:/WinBUGSModel/Model_V1PoW3B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW3B$summary,digits=5)
 gelman.diag(Model_V1PoW3B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW3B)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW3B <- bugs(data=Data_MPr, inits=NULL, Params3B, model.file="C:/WinBUGSModel/Model_M1PrW3B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW3B$summary,digits=5)
 gelman.diag(Model_M1PrW3B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW3B)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW3B <- bugs(data=Data_MPo, inits=NULL, Params3B, model.file="C:/WinBUGSModel/Model_M1PoW3B.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW3B$summary,digits=5)
 gelman.diag(Model_M1PoW3B, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW3B)
 
 
### SCENARIO 3C
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW3C <- bugs(data=Data_VPr, inits=NULL, Params3C, model.file="C:/WinBUGSModel/Model_V1PrW3C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW3C$summary,digits=5)
 gelman.diag(Model_V1PrW3C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW3C)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW3C <- bugs(data=Data_VPo, inits=NULL, Params3C, model.file="C:/WinBUGSModel/Model_V1PoW3C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW3C$summary,digits=5)
 gelman.diag(Model_V1PoW3C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW3C)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW3C <- bugs(data=Data_MPr, inits=NULL, Params3C, model.file="C:/WinBUGSModel/Model_M1PrW3C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW3C$summary,digits=5)
 gelman.diag(Model_M1PrW3C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW3C)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW3C <- bugs(data=Data_MPo, inits=NULL, Params3C, model.file="C:/WinBUGSModel/Model_M1PoW3C.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW3C$summary,digits=5)
 gelman.diag(Model_M1PoW3C, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW3C)
 
 
### SCENARIO 3D
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW3D <- bugs(data=Data_VPr, inits=NULL, Params3D, model.file="C:/WinBUGSModel/Model_V1PrW3D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW3D$summary,digits=5)
 gelman.diag(Model_V1PrW3D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW3D)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW3D <- bugs(data=Data_VPo, inits=NULL, Params3D, model.file="C:/WinBUGSModel/Model_V1PoW3D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW3D$summary,digits=5)
 gelman.diag(Model_V1PoW3D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW3D)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW3D <- bugs(data=Data_MPr, inits=NULL, Params3D, model.file="C:/WinBUGSModel/Model_M1PrW3D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW3D$summary,digits=5)
 gelman.diag(Model_M1PrW3D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW3D)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW3D <- bugs(data=Data_MPo, inits=NULL, Params3D, model.file="C:/WinBUGSModel/Model_M1PoW3D.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW3D$summary,digits=5)
 gelman.diag(Model_M1PoW3D, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW3D)
 
 
### SCENARIO 4
 
 ## Viet Nam
 
 # Priors (no confrontation)
 
 Model_V1PrW4 <- bugs(data=Data_VPr, inits=NULL, Params4, model.file="C:/WinBUGSModel/Model_V1PrW4.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW4$summary,digits=5)
 gelman.diag(Model_V1PrW4, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW4)
 
 # Posteriors (after confrontation)
 
 Model_V1PoW4 <- bugs(data=Data_VPo, inits=NULL, Params4, model.file="C:/WinBUGSModel/Model_V1PoW4.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW4$summary,digits=5)
 gelman.diag(Model_V1PoW4, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW4)
 
 ## Malawi 
 
 # Priors (no confrontation)
 
 Model_M1PrW4 <- bugs(data=Data_MPr, inits=NULL, Params4, model.file="C:/WinBUGSModel/Model_M1PrW4.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW4$summary,digits=5)
 gelman.diag(Model_M1PrW4, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW4)
 
 # Posteriors (after confrontation)
 
 Model_M1PoW4 <- bugs(data=Data_MPo, inits=NULL, Params4, model.file="C:/WinBUGSModel/Model_M1PoW4.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW4$summary,digits=5)
 gelman.diag(Model_M1PoW4, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW4)
 
 
sink()