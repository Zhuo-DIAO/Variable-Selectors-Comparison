## High-dimensional simulation, n=50 and p=1000
library(bestsubset)
library(L0Learn)
library(here)
glmnet.control(fdev=0)#disable the early stopping criterion based on deviance change
source(here("R", "sim.R")) #edit beta types in sim.R
source(here("R", "common.R")) #pull in enlist function for sim.R - for some reason, it doesntt source properly from common.R in the bestsubset github
source(here("R", "adaptive_lasso.R"))
source(here("R", "adaptive_elastic_net.R")) #not naive
source(here("R", "elastic_net_2Dgrid_naive.R"))
# source(here("R", "elastic_net_2Dgrid_notnaive.R"))
source(here("R", "elastic_net_2Dgrid_notnaive_editcoefs.R"))

# default is fdev=1.0e-5

# Set some overall simulation parameters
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

# Regression functions: lasso, forward stepwise, and best subset selection

# Regression functions: lasso, forward stepwise, and best subset selection
reg.funs = list()
reg.funs[["Forward stepwise"]] = function(x,y) fs(x,y,intercept=FALSE)
reg.funs[["Lasso"]] = function(x,y) lasso(x,y,intercept=FALSE,nlam=50)
# reg.funs[["Best subset"]] = function(x,y) bs(x,y,intercept=FALSE,
#                                              time.limit=1800,
#                                              params=list(Threads=4))
reg.funs[["Relaxed lasso"]] = function(x,y) lasso(x,y,intercept=FALSE,
                                                  nrelax=10,nlam=50)
reg.funs[["Adaptive lasso"]] = function(x,y) adaptive_lasso(x,y,intercept=FALSE)
reg.funs[["Elastic Net Naive"]] = function(x,y) elastic_net_naive(x,y,intercept=FALSE) #naive
reg.funs[["Elastic Net"]] = function(x,y) elastic_net_notnaive_editcoefs(x,y,intercept=FALSE)
# reg.funs[["Adaptive Elastic Net"]] = function(x,y) adaptive_elastic_net_nikita(x,y,intercept=FALSE)
reg.funs[["Adaptive Elastic Net"]] = function(x,y) adaptive_elastic_net(x,y,intercept=FALSE)


## NOTE: the loop below was not run in serial, it was in fact was split up
## and run on a Linux cluster

file.list = c() # Vector of files for the saved rds files
for (beta.type in type.vec) {
  for (rho in rho.vec) {
    name = paste0(stem, ".beta", beta.type, sprintf(".rho%0.2f", rho))
    for (snr in snr.vec) {
      file = paste0("rds/", name, ".snr", round(snr,2), ".rds")
      cat("..... NEW SIMULATION .....\n")
      cat("--------------------------\n")
      cat(paste0("File: ", file, "\n\n"))
      
      sim.master(n, p, nval, reg.funs=reg.funs, nrep=nrep, seed=seed, s=s,
                 verbose=TRUE, file=file, rho=rho, beta.type=beta.type, snr=snr)
      
      file.list = c(file.list, file)
      cat("\n")
    }
  }
}

save(list=ls(), file=paste0("rds/",stem,".rda"))

##############################
# Run the code below to reproduce the figures without rerunning the sims

library(bestsubset)
n = 100; p = 1000
file.list = system(paste0("ls rds/sim.n",n,".p",p,".*.rds"),intern=TRUE)

method.nums = c(1,2,3,4,5,6,7)#,8)

method.names = c("Forward stepwise","Lasso","Relaxed lasso", "Adaptive lasso", "Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net")

# Validation tuning
plot.from.file(file.list, what="risk", rel.to=NULL, tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), ylim=c(0,3.5),
               make.pdf=TRUE, fig.dir="fig/val",
               file.name=paste0("sim.n",n,".p",p,".val.risk.rel"))

plot.from.file(file.list, what="error", rel.to=NULL, tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
               fig.dir="fig/val", 
               file.name=paste0("sim.n",n,".p",p,".val.err.rel"))

plot.from.file(file.list, what="prop", tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
               fig.dir="fig/val", 
               file.name=paste0("sim.n",n,".p",p,".val.prop"))

plot.from.file(file.list, what="nonzero", tuning="val",
               method.nums=method.nums, method.names=method.names,
               main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
               fig.dir="fig/val", 
               file.name=paste0("sim.n",n,".p",p,".val.nzs"))

# Oracle tuning
# plot.from.file(file.list, what="risk", rel.to=NULL, tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora", 
#                file.name=paste0("sim.n",n,".p",p,".ora.risk.rel"))

# plot.from.file(file.list, what="error", rel.to=NULL, tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora", 
#                file.name=paste0("sim.n",n,".p",p,".ora.err.rel"))

# plot.from.file(file.list, what="prop", tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora", 
#                file.name=paste0("sim.n",n,".p",p,".ora.prop"))

# plot.from.file(file.list, what="nonzero", tuning="ora",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s), make.pdf=TRUE,
#                fig.dir="fig/ora", 
#                file.name=paste0("sim.n",n,".p",p,".ora.nzs"))