
##############################
# Run the code below to reproduce the figures without rerunning the sims

library(bestsubset)
library(here)
n = 50; p = 1000 # Size of training set, and number of predictors
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting
#nrep = 1 #demo
seed = 0 # Random number generator seed
s = 5 # Number of nonzero coefficients
type.vec = c(1,2,3,5,6) # Simulation settings to consider
#type.vec = 1 #demo
rho.vec = c(0,0.35,0.7,0.9) # Pairwise predictor correlations
#rho.vec = 0.35 #demo
snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
#snr.vec = exp(seq(log(0.05),log(6),length=2)) #demo
stem = paste0("sim.n",n,".p",p)
# source(here("R", "plot.zoomed.code.R")) #edit beta types in sim.R
source(here("R", "sim.R")) #edit beta types in sim.R
source(here("R", "common.R")) #pull in enlist function for sim.R - for some reason, it doesntt source properly from common.R in the bestsubset github
print("loaded libraries and source files")

file.list = system(paste0("ls rds/sim.n",n,".p",p,".*.rds"),intern=TRUE)


method.nums = c(1,2,3,4,5,6,7)#,8)
# method.names = c("Lasso","Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net", "Adaptive Elastic Net Zhuo")

method.names = c("Forward stepwise","Lasso","Relaxed lasso", "Adaptive lasso", "Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net")

# Create the directories (recursive=TRUE creates the parent folder too)
if(!dir.exists("fig/val")) dir.create("fig/val", recursive = TRUE)
# if(!dir.exists("fig/ora")) dir.create("fig_/ora", recursive = TRUE)

# Validation tuning

plot.from.file(file.list, what="F", tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
               fig.dir="fig/val",
               file.name=paste0("sim.n",n,".p",p,".val.F"))
print("done val")

# # Oracle tuning
# plot.from.file(file.list, what="F", tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora",
#                file.name=paste0("sim.n",n,".p",p,".ora.F"))







##############################
# Run the code below to reproduce the figures without rerunning the sims

library(bestsubset)
library(here)
n = 100; p = 1000 # Size of training set, and number of predictors
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting
#nrep = 1 #demo
seed = 0 # Random number generator seed
s = 10 # Number of nonzero coefficients
type.vec = c(1,2,3,5,6) # Simulation settings to consider
#type.vec = 1 #demo
rho.vec = c(0,0.35,0.7,0.9) # Pairwise predictor correlations
#rho.vec = 0.35 #demo
snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
#snr.vec = exp(seq(log(0.05),log(6),length=2)) #demo
stem = paste0("sim.n",n,".p",p)

# source(here("R", "plot.zoomed.code.R")) #edit beta types in sim.R
source(here("R", "sim.R")) #edit beta types in sim.R
source(here("R", "common.R")) #pull in enlist function for sim.R - for some reason, it doesntt source properly from common.R in the bestsubset github
print("loaded libraries and source files")

file.list = system(paste0("ls rds/sim.n",n,".p",p,".*.rds"),intern=TRUE)


method.nums = c(1,2,3,4,5,6,7)#,8)
# method.names = c("Lasso","Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net", "Adaptive Elastic Net Zhuo")

method.names = c("Forward stepwise","Lasso","Relaxed lasso", "Adaptive lasso", "Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net")

# Create the directories (recursive=TRUE creates the parent folder too)
if(!dir.exists("fig/val")) dir.create("fig/val", recursive = TRUE)
#if(!dir.exists("fig/ora")) dir.create("fig_/ora", recursive = TRUE)

# Validation tuning

plot.from.file(file.list, what="F", tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
               fig.dir="fig/val",
               file.name=paste0("sim.n",n,".p",p,".val.F"))
print("done val")
# Oracle tuning

# plot.from.file(file.list, what="F", tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora",
#                file.name=paste0("sim.n",n,".p",p,".ora.F"))
# print("done hi10")







##############################
# Run the code below to reproduce the figures without rerunning the sims

library(bestsubset)
library(here)
n = 100; p = 10 # Size of training set, and number of predictors
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting
seed = 0 # Random number generator seed
s = 5 # Number of nonzero coefficients
type.vec = c(1,2,3,5,6) # Simulation settings to consider
rho.vec = c(0,0.35,0.7,0.9) # Pairwise predictor correlations
# type.vec = c(1,2) # Simulation settings to consider
# rho.vec = c(0,0.35) # Pairwise predictor correlations
snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios
stem = paste0("sim.n",n,".p",p)
# source(here("R", "plot.zoomed.code.R")) #edit beta types in sim.R
source(here("R", "sim.R")) #edit beta types in sim.R
source(here("R", "common.R")) #pull in enlist function for sim.R - for some reason, it doesntt source properly from common.R in the bestsubset github
print("loaded libraries and source files")

file.list = system(paste0("ls rds/sim.n",n,".p",p,".*.rds"),intern=TRUE)


method.nums = c(1,2,3,4,5,6,7)#,8)
# method.names = c("Lasso","Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net", "Adaptive Elastic Net Zhuo")

method.names = c("Forward stepwise","Lasso","Relaxed lasso", "Adaptive lasso", "Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net")

# Create the directories (recursive=TRUE creates the parent folder too)
if(!dir.exists("fig/val")) dir.create("fig/val", recursive = TRUE)
#if(!dir.exists("fig/ora")) dir.create("fig_/ora", recursive = TRUE)


plot.from.file(file.list, what="F", tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
               fig.dir="fig/val",
               file.name=paste0("sim.n",n,".p",p,".val.F"))
print("done val")
# Oracle tuning

# plot.from.file(file.list, what="F", tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora",
#                file.name=paste0("sim.n",n,".p",p,".ora.F"))





##############################
# Run the code below to reproduce the figures without rerunning the sims

library(bestsubset)
library(here)
n = 500; p = 100 # Size of training set, and number of predictors
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting
seed = 0 # Random number generator seed
s = 5 # Number of nonzero coefficients
type.vec = c(1,2,3,5,6) # Simulation settings to consider
rho.vec = c(0,0.35,0.7,0.9) # Pairwise predictor correlations
snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
stem = paste0("sim.n",n,".p",p)
# source(here("R", "plot.zoomed.code.R")) #edit beta types in sim.R
source(here("R", "sim.R")) #edit beta types in sim.R
source(here("R", "common.R")) #pull in enlist function for sim.R - for some reason, it doesntt source properly from common.R in the bestsubset github
print("loaded libraries and source files")

file.list = system(paste0("ls rds/sim.n",n,".p",p,".*.rds"),intern=TRUE)


method.nums = c(1,2,3,4,5,6,7)#,8)
# method.names = c("Lasso","Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net", "Adaptive Elastic Net Zhuo")

method.names = c("Forward stepwise","Lasso","Relaxed lasso", "Adaptive lasso", "Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net")

# Create the directories (recursive=TRUE creates the parent folder too)
if(!dir.exists("fig/val")) dir.create("fig/val", recursive = TRUE)
#if(!dir.exists("fig/ora")) dir.create("fig_/ora", recursive = TRUE)

# Validation tuning
plot.from.file(file.list, what="F", tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
               fig.dir="fig/val",
               file.name=paste0("sim.n",n,".p",p,".val.F"))
print("done val")
# # Oracle tuning
# plot.from.file(file.list, what="F", tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora",
#                file.name=paste0("sim.n",n,".p",p,".ora.F"))