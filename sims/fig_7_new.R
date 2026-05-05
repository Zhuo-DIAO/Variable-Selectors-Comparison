#Code to make figures for report based on simulation results
#2 changes are needed to make figures for different settings - see see change #1 and change #2 below
#plot_from_file_zoomed can be used to make zoomed in versions of the plots.

library(bestsubset)
library(here)
# install.packages("patchwork") #uncomment if patchwork not installed
library(patchwork)

# nval = n # Size of validation set
# nrep = 10 # Number of repetitions for a given setting
#nrep = 1 #demo
seed = 0 # Random number generator seed
# s = 5 # Number of nonzero coefficients
# type.vec = c(1,2,3,5,6) # Simulation settings to consider
#type.vec = 1 #demo
# rho.vec = c(0,0.35,0.7,0.9) # Pairwise predictor correlations
#rho.vec = 0.35 #demo
# snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
#snr.vec = exp(seq(log(0.05),log(6),length=2)) #demo
# stem = paste0("sim.n",n,".p",p)
# source(here("R", "plot.zoomed.code.R")) #edit beta types in sim.R
source(here("R", "sim.R")) #edit beta types in sim.R
source(here("R", "common.R")) #pull in enlist function for sim.R - for some reason, it doesntt source properly from common.R in the bestsubset github
source(here("R", "plot.zoomed.F.R")) 
source(here("R", "plot.zoomed.nzs.R")) 
source(here("R", "plot.zoomed.rr.R")) 
source(here("R", "plot.zoomed.rte.R")) 
source(here("R", "plot.zoomed.pve.R")) 


print("loaded libraries and source files")

# file.list = system(paste0("ls rds/sim.n",n,".p",p,".*.rds"),intern=TRUE)


method.nums = c(1,2,3,4,5,6,7)
method.names = c("Forward stepwise","Lasso","Relaxed lasso", "Adaptive lasso", "Elastic Net Naive", "Elastic Net", "Adaptive Elastic Net")

# Create the directories (recursive=TRUE creates the parent folder too)
if(!dir.exists("fig/report/")) dir.create("fig/report/", recursive = TRUE)
# if(!dir.exists("fig/ora")) dir.create("fig_/ora", recursive = TRUE)




#Figure 2.3, n=1000, p=50, beta-type=2, correlation=0.35, s=5
n = 50
p = 1000
s=5
beta=2
rho=0.35
rho_no_dec=35
#CHANGE 1 END!!


snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
stem = paste0("sim.n",n,".p",p)
file.list = system(paste0("ls rds/sim.n",n,".p",p,".beta",beta,".rho",rho,".*.rds"),intern=TRUE)
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting

p1 = plot.from.file.zoomed_nzs(file.list, what="nonzero", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho),
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed")) +
                    ggtitle(paste0("Figure 2.3: n=",n,", p=",p,", beta type = ",beta,", rho = ",rho))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed.pdf"), 
       plot=p1, width=7, height=5)




#Figure 3, n=50, p=1000, beta-type=1, correlation=0.35, s=5
#CHANGE #1 HERE FOR OTHER FIGURES
n = 50
p = 1000
s=5
beta=1
rho=0.35
rho_no_dec=35
#CHANGE 1 END!!

snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
stem = paste0("sim.n",n,".p",p)
file.list = system(paste0("ls rds/sim.n",n,".p",p,".beta",beta,".rho",rho,".*.rds"),intern=TRUE)
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting

p2 = plot.from.file.zoomed_nzs(file.list, what="nonzero", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho),
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed")) +
                    ggtitle(paste0("Figure 3: n=",n,", p=",p,", beta type = ",beta,", rho = ",rho))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed.pdf"), 
       plot=p2, width=7, height=5)




#Figure 4.3, n=50, p=1000, beta-type=2, correlation=0.9, s=5
#CHANGE #1 HERE FOR OTHER FIGURES
n = 50
p = 1000
s=5
beta=2
rho='0.90'
rho_no_dec='90'
#CHANGE 1 END!!

snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
stem = paste0("sim.n",n,".p",p)
file.list = system(paste0("ls rds/sim.n",n,".p",p,".beta",beta,".rho",rho,".*.rds"),intern=TRUE)
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting

p3 = plot.from.file.zoomed_nzs(file.list, what="nonzero", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho),
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed")) +
                    ggtitle(paste0("Figure 4.3: n=",n,", p=",p,", beta type = ",beta,", rho = ",rho))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed.pdf"), 
       plot=p3, width=7, height=5)




#----------------------------------------------------------------------------------
#Figure 6.3, n=50, p=1000, beta-type=6, correlation=0.35, s=5
#CHANGE #1 HERE FOR OTHER FIGURES
n = 50
p = 1000
s=5
beta=6
rho=0.35
rho_no_dec=35
#CHANGE 1 END!!

snr.vec = exp(seq(log(0.05),log(6),length=10)) # Signal-to-noise ratios 
stem = paste0("sim.n",n,".p",p)
file.list = system(paste0("ls rds/sim.n",n,".p",p,".beta",beta,".rho",rho,".*.rds"),intern=TRUE)
nval = n # Size of validation set
nrep = 10 # Number of repetitions for a given setting

p4 = plot.from.file.zoomed_nzs(file.list, what="nonzero", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho),
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed")) +
                    ggtitle(paste0("Figure 6.3: n=",n,", p=",p,", beta type = ",beta,", rho = ",rho))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs_zoomed.pdf"), 
       plot=p4, width=7, height=5)


# 2. Combine them side-by-side (roughly 10x6)
# You can adjust ncol/nrow to change layout (e.g., 4 columns in 1 row, or a 2x2 grid)

# Layout: 2 Rows, 2 Columns (Standard 10x6 fit)

#CHANGE 2: EDIT MAIN TITLE FOR DIFFERENT FIGURES, CAPTION!
main_title = bquote(atop(
  "Number of nonzeros (zoomed)",
  "Figures 2.3, 3, 4.3, and 6.3"
))
caption_template <- "Figure 7: Supplemental views of the Number of nonzero coefficients as functions of SNR for various simulation settings (figures 2.3, 3, 4.3, 6.3) zoomed in."
#CHANGE 2 END!

combined_plot <- (p1 + p2) / (p3 + p4) + 
  plot_layout(guides = "collect") +
  plot_annotation(
    title = main_title,
    caption = caption_template,
    theme = theme(
      plot.title = element_text(size = 16, hjust = 0.5, face = "bold"),
      plot.caption = element_text(size = 10, hjust = 0, face = "italic")
    )
  ) & theme(legend.position = "bottom")

# Save the combined PDF
ggsave(
  filename = paste0("fig/report/nzs_zoomed_combined.pdf"), 
  plot = combined_plot, 
  width = 10, 
  height = 8
)

print("Plots created, saved individually, and combined.")
