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


#----------------------------------------------------------------------------------
#Figure 2.1, n=100, p=10, beta-type=2, correlation=0.35, s=5
#CHANGE #1 HERE FOR OTHER FIGURES
n = 100
p = 10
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

p1 = plot.from.file(file.list, what="error", rel.to=NULL, tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), 
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_err_rel"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_F.pdf"), 
       plot=p1, width=7, height=5) # Save individual

# plot.from.file(file.list, what="risk", rel.to=NULL, tuning="val",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), make.pdf=TRUE,
#                fig.dir="fig/report/",
#                file.name=paste0("sim.n",n,".p",p,".beta",beta,".rho",rho,".val.risk.rel"))

p2 = plot.from.file(file.list, what="prop", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), 
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_prop"))


ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_err_rel.pdf"), 
       plot=p2, width=7, height=5)

p3 = plot.from.file(file.list, what="nonzero", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho),
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_prop.pdf"), 
       plot=p3, width=7, height=5)

p4 = plot.from.file(file.list, what="F", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), #commented out titles
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_F"))


ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs.pdf"), 
       plot=p4, width=7, height=5)

# 2. Combine them side-by-side (roughly 10x6)
# You can adjust ncol/nrow to change layout (e.g., 4 columns in 1 row, or a 2x2 grid)

# Layout: 2 Rows, 2 Columns (Standard 10x6 fit)

#CHANGE 2: EDIT MAIN TITLE FOR DIFFERENT FIGURES, CAPTION!
main_title = bquote(atop(
  "Low setting:" ~ n == .(n) ~ "," ~ p == .(p) ~ "," ~ s == .(s),
  "Correlation" ~ rho == .(rho) ~ "," ~ "beta-type" ~ .(beta)
))
caption_template <- "Figure 2.1: RTE, PVE, number of nonzero coefficients and F-score as functions of SNR, in the low setting with beta-type 2 and rho = 0.35"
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
  filename = paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_combined.pdf"), 
  plot = combined_plot, 
  width = 10, 
  height = 8
)

print("Plots created, saved individually, and combined.")


#-----------------------------------------------------------------------------------

#Figure 2.2, n=500, p=100, beta-type=2, correlation=0.35, s=5
#CHANGE #1 HERE FOR OTHER FIGURES
n = 500
p = 100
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


p4 = plot.from.file(file.list, what="F", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), #commented out titles
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_F"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_F.pdf"), 
       plot=p4, width=7, height=5) # Save individual

# plot.from.file(file.list, what="risk", rel.to=NULL, tuning="val",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), make.pdf=TRUE,
#                fig.dir="fig/report/",
#                file.name=paste0("sim.n",n,".p",p,".beta",beta,".rho",rho,".val.risk.rel"))

p1 = plot.from.file(file.list, what="error", rel.to=NULL, tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), 
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_err_rel"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_err_rel.pdf"), 
       plot=p1, width=7, height=5)

p2 = plot.from.file(file.list, what="prop", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), 
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_prop"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_prop.pdf"), 
       plot=p2, width=7, height=5)

p3 = plot.from.file(file.list, what="nonzero", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho),
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs.pdf"), 
       plot=p3, width=7, height=5)

# 2. Combine them side-by-side (roughly 10x6)
# You can adjust ncol/nrow to change layout (e.g., 4 columns in 1 row, or a 2x2 grid)

# Layout: 2 Rows, 2 Columns (Standard 10x6 fit)

#CHANGE 2: EDIT MAIN TITLE FOR DIFFERENT FIGURES, CAPTION!
main_title = bquote(atop(
  "Medium setting:" ~ n == .(n) ~ "," ~ p == .(p) ~ "," ~ s == .(s),
  "Correlation" ~ rho == .(rho) ~ "," ~ "beta-type" ~ .(beta)
))
caption_template <- "Figure 2.2: RTE, PVE, number of nonzero coefficients and F-score as functions of SNR, in the medium setting with beta-type 2 and rho = 0.35"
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
  filename = paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_combined.pdf"), 
  plot = combined_plot, 
  width = 10, 
  height = 8
)

print("Plots created, saved individually, and combined.")


#------------------------------------------------------------------------------------
#Figure 2.3, n=50, p=1000, beta-type=2, correlation=0.35, s=5
#CHANGE #1 HERE FOR OTHER FIGURES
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


p4 = plot.from.file(file.list, what="F", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), #commented out titles
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_F"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_F.pdf"), 
       plot=p4, width=7, height=5) # Save individual

# plot.from.file(file.list, what="risk", rel.to=NULL, tuning="val",
#                method.nums=method.nums, method.names=method.names,
#                main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), make.pdf=TRUE,
#                fig.dir="fig/report/",
#                file.name=paste0("sim.n",n,".p",p,".beta",beta,".rho",rho,".val.risk.rel"))

p1 = plot.from.file(file.list, what="error", rel.to=NULL, tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), 
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_err_rel"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_err_rel.pdf"), 
       plot=p1, width=7, height=5)

p2 = plot.from.file(file.list, what="prop", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho), 
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_prop"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_prop.pdf"), 
       plot=p2, width=7, height=5)

p3 = plot.from.file(file.list, what="nonzero", tuning="val",
                    method.nums=method.nums, method.names=method.names,
                    #    main=paste0("n=",n,", p=",p,", s=",s, ", beta=", beta, ", rho=", rho),
                    make.pdf=FALSE,
                    fig.dir="fig/report/",
                    file.name=paste0("sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs"))

ggsave(paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_val_nzs.pdf"), 
       plot=p3, width=7, height=5)

# 2. Combine them side-by-side (roughly 10x6)
# You can adjust ncol/nrow to change layout (e.g., 4 columns in 1 row, or a 2x2 grid)

# Layout: 2 Rows, 2 Columns (Standard 10x6 fit)

#CHANGE 2: EDIT MAIN TITLE FOR DIFFERENT FIGURES, CAPTION!
main_title = bquote(atop(
  "High-5 setting:" ~ n == .(n) ~ "," ~ p == .(p) ~ "," ~ s == .(s),
  "Correlation" ~ rho == .(rho) ~ "," ~ "beta-type" ~ .(beta)
))
caption_template <- "Figure 2.3: RTE, PVE, number of nonzero coefficients and F-score as functions of SNR, in the high-5 setting with beta-type 2 and rho = 0.35. \n Note there is a zoomed-in version of the number of nonzeros plot in Figure 7."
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
  filename = paste0("fig/report/sim_n",n,"_p",p,"_beta",beta,"_rho",rho_no_dec,"_combined.pdf"), 
  plot = combined_plot, 
  width = 10, 
  height = 8
)

print("Plots created, saved individually, and combined.")



#END OF FIGURE 2
