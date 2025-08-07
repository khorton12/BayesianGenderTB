#-----------------------------------------------------------------------------------------------------------------------------------------#
# A Bayesian approach to understanding gender differences in tuberculosis disease burden                                                  #
# Katherine C. Horton, Rein M.G.J. Houben, Elizabeth L. Corbett, Richard G. White                                                         #
#                                                                                                                                         #
# Sensitivity analyses - Treatment initiation rate                                                                                        #
#   Explore the implications of assuming that self-reported symptom duration prior to treatment accurately describes untreated disease    #
#   duration by setting model priors for untreated disease duration equal to the median self-reported symptom duration prior to treatment #
#   for each gender                                                                                                                       #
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

Params2A <- c("inc.m","inc.f","sc","mu","prev.m","prev.f","not.m","not.f","prev.mf","not.mf","pn.mf")


## RUN MODELS ##

sink("results.txt")

 ## Viet Nam

 # Priors (no confrontation)

 Model_V1PrW2A <- bugs(data=Data_VPr, inits=NULL, Params2A, model.file="C:/WinBUGSModel/Model_V1PrW2A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PrW2A$summary,digits=5)
 gelman.diag(Model_V1PrW2A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PrW2A)

 # Posteriors (after confrontation)

 Model_V1PoW2A <- bugs(data=Data_VPo, inits=NULL, Params2A, model.file="C:/WinBUGSModel/Model_V1PoW2A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_V1PoW2A$summary,digits=5)
 gelman.diag(Model_V1PoW2A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_V1PoW2A)

 ## Malawi 

 # Priors (no confrontation)

 Model_M1PrW2A <- bugs(data=Data_MPr, inits=NULL, Params2A, model.file="C:/WinBUGSModel/Model_M1PrW2A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PrW2A$summary,digits=5)
 gelman.diag(Model_M1PrW2A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PrW2A)

 # Posteriors (after confrontation)

 Model_M1PoW2A <- bugs(data=Data_MPo, inits=NULL, Params2A, model.file="C:/WinBUGSModel/Model_M1PoW2A.txt", n.chains=3, n.iter=21000, n.burnin=1000, n.thin=1, digits=5, bugs.directory="c:/WinBUGS14", DIC=FALSE)
 print(Model_M1PoW2A$summary,digits=5)
 gelman.diag(Model_M1PoW2A, confidence = 0.95, transform=FALSE, autoburnin=TRUE, multivariate=TRUE)
 gelman.plot(Model_M1PoW2A)
 
sink()