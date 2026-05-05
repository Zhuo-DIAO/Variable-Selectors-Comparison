#SECTION 0
# Load necessary libraries
library(bestsubset) # For sim.xy data generation
library(glmnet)
library(ggplot2)
library(dplyr)
library(tidyr)
library(here)

#load wrappers
source(here("R", "adaptive_lasso.R"))
source(here("R", "adaptive_elastic_net.R")) #not naive
source(here("R", "elastic_net_2Dgrid_naive.R"))
source(here("R", "elastic_net_2Dgrid_notnaive_editcoefs.R"))
source(here("R", "sim.R"))
source(here("R", "common.R"))




#SECTION 1
# Set some overall simulation parameters
n = 70; p = 30 # Size of training set, and number of predictors
nval = n # Size of validation set
nrep = 500 # Number of repetitions
seed = 0 # Random number generator seed
s = 5 # Number of nonzero coefficients




#SECTION 2
#risk simulations
nrep = 20
reg.funs = list()
reg.funs[["Forward stepwise"]] = function(x,y) fs(x,y,intercept=FALSE)

#SECTION 2.1
#we have to do the workaround that tibshirani suggested to get lasso to return one solution per size
#otherwise we get jagged lines for each x-axis, especially for EN/AEN, since they return many models per path
#we have to also create that for the rest of the methods!

#actually, we just choose to get the best model per size based on training error (RSS), instead of what tibshirani did
# Universal helper to pick the best model for each size k based on Training RSS
# Universal helper to pick the best model for each size k based on Training RSS
get_best_coeffs_by_size = function(full_beta, x, y) {
  
# Ensure inputs are matrices to prevent "non-conformable" errors
  full_beta = as.matrix(full_beta)
  x = as.matrix(x)
  y = as.numeric(y)
  
  # 1. Manual Prediction (Crucial to avoid recursion with predict() generic)
  # Check if beta has an intercept row (p+1 rows)
  p = ncol(x)
  has_intercept = (nrow(full_beta) == p + 1)
  
  if (has_intercept) {
    # Add column of 1s to x for intercept multiplication
    # We assume the intercept is the first row (standard in glmnet)
    newx = cbind(1, x) 
  } else {
    newx = x
  }
  
  # Calculate y_hats for ALL models in the matrix at once
  y_hats = newx %*% full_beta
  
  # 2. Calculate RSS
  # RSS = sum((y - yhat)^2) for each column
  rss = colSums((as.vector(y) - y_hats)^2)
  
  # 3. Count variables (Sparsity)
  # If intercept exists, exclude the first row (intercept) from the count
  if (has_intercept) {
     nzs = colSums(full_beta[-1, , drop=FALSE] != 0) 
  } else {
     nzs = colSums(full_beta != 0)
  }
  
# 4. Filter: Find the min-RSS model for each integer size k
  # CRITICAL CHANGE: Initialize with NA to handle missing sizes (Gaps)
  # We need exactly p+1 indices (for sizes 0 to p)
  best_indices = rep(NA, p + 1)
  
  # Loop through every possible size from 0 to p
  for (k in 0:p) {
    candidates = which(nzs == k)
    
    if (length(candidates) > 0) {
      # THE GOLDEN RULE: Pick the candidate with minimum Training Error
      winner = candidates[which.min(rss[candidates])]
      best_indices[k + 1] = winner
    }
  }

  # Return the subset of betas that won
  return(full_beta[, best_indices, drop=FALSE])
}



#LASSO
#Taken from Tibshirani's github
# 1. Define the Wrapper to assign the special class
reg.funs[["Lasso"]] = function(x,y) {
  out = lasso(x,y,intercept=FALSE,nlam=300)
  # IMPORTANT: Save x and y so the helper can calculate RSS
  out$x = x
  out$y = y
  class(out) = "lasso_rrbynzs"
  return(out)
}
# Now define custom coef and predict functions: where the hacking happens
coef.lasso_rrbynzs = function(object, s=NULL, gamma=NULL) {
  full_beta = as.matrix(coef.lasso(object, s, gamma))
  best_beta = get_best_coeffs_by_size(full_beta, object$x, object$y)
  # CRITICAL FIX: If intercept=FALSE, strip the first row (intercept)
  # to match the dimensions expected by sim.master (30 rows, not 31)
  if (!object$intercept && nrow(best_beta) > ncol(object$x)) {
    return(best_beta[-1, , drop=FALSE])
  }
  return(best_beta)
}
predict.lasso_rrbynzs = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  if (object$intercept) newx = cbind(rep(1,nrow(newx)),newx)
  return(newx %*% coef.lasso_rrbynzs(object,s))
}


#RELAXED LASSO
reg.funs[["Relaxed Lasso"]] = function(x,y) {
  out = lasso(x, y, intercept=FALSE, nrelax=10, nlam=300)  
  out$x = x
  out$y = y
  class(out) = "relaxed_lasso_rrbynzs" 
  return(out)
}
coef.relaxed_lasso_rrbynzs = function(object, s=NULL, gamma=NULL) {
  full_beta = as.matrix(coef.lasso(object, s))
  best_beta = get_best_coeffs_by_size(full_beta, object$x, object$y)
  # CRITICAL FIX: If intercept=FALSE, strip the first row (intercept)
  # to match the dimensions expected by sim.master (30 rows, not 31)
  if (!object$intercept && nrow(best_beta) > ncol(object$x)) {
    return(best_beta[-1, , drop=FALSE])
  }
  return(best_beta)
}
predict.relaxed_lasso_rrbynzs = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  if (object$intercept) newx = cbind(rep(1,nrow(newx)), newx)
  return(newx %*% coef.relaxed_lasso_rrbynzs(object, s))
}


#ADAPTIVE LASSO
reg.funs[["Adaptive lasso"]] = function(x,y) {
  out = adaptive_lasso(x,y,intercept=FALSE, nlambda=300)
  out$x = x
  out$y = y
  class(out) = "adaptive_lasso_rrbynzs" 
  return(out)
}
coef.adaptive_lasso_rrbynzs = function(object, s=NULL, gamma=NULL) {
  full_beta = as.matrix(coef.adaptive_lasso(object, s))
  best_beta = get_best_coeffs_by_size(full_beta, object$x, object$y)
  # CRITICAL FIX: If intercept=FALSE, strip the first row (intercept)
  # to match the dimensions expected by sim.master (30 rows, not 31)
  if (!object$intercept && nrow(best_beta) > ncol(object$x)) {
    return(best_beta[-1, , drop=FALSE])
  }
  return(best_beta)
}
predict.adaptive_lasso_rrbynzs = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  if (object$intercept) newx = cbind(rep(1,nrow(newx)), newx)
  return(newx %*% coef.adaptive_lasso_rrbynzs(object, s))
}


#ELASTIC NET NAIVE
reg.funs[["Elastic Net Naive"]] = function(x,y) {
  out = elastic_net_naive(x, y, intercept=FALSE, nlambda=300)
  out$x = x
  out$y = y
  class(out) = "elastic_net_naive_rrbynzs" 
  return(out)
}
# 2. Define the Custom Coef Function (The Hack)
coef.elastic_net_naive_rrbynzs = function(object, s=NULL, gamma=NULL) {
  full_beta = as.matrix(coef.elastic_net_naive(object, s))
  best_beta = get_best_coeffs_by_size(full_beta, object$x, object$y)
  # CRITICAL FIX: If intercept=FALSE, strip the first row (intercept)
  # to match the dimensions expected by sim.master (30 rows, not 31)
  if (!object$intercept && nrow(best_beta) > ncol(object$x)) {
    return(best_beta[-1, , drop=FALSE])
  }
  return(best_beta)
}
# 3. Define the Custom Predict Function
predict.elastic_net_naive_rrbynzs = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  if (object$intercept) newx = cbind(rep(1,nrow(newx)),newx)
  return(newx %*% coef.elastic_net_naive_rrbynzs(object,s))
}


#ELASTIC NET (NOT NAIVE)
reg.funs[["Elastic Net"]] = function(x,y) {
  # CHECK NAME: ensure 'elastic_net_notnaive' matches your sourced function
  out = elastic_net_notnaive_editcoefs(x, y, intercept=FALSE, nlambda=300) 
  out$x = x; out$y = y
  class(out) = "elastic_net_notnaive_editcoefs_rrbynzs" 
  return(out)
}
coef.elastic_net_notnaive_editcoefs_rrbynzs = function(object, s=NULL, gamma=NULL) {
  # CHECK NAME: ensure 'coef.elastic_net_notnaive' matches your sourced function
  full_beta = as.matrix(coef.elastic_net_notnaive_editcoefs(object, s))
  best_beta = get_best_coeffs_by_size(full_beta, object$x, object$y)
  # CRITICAL FIX: If intercept=FALSE, strip the first row (intercept)
  # to match the dimensions expected by sim.master (30 rows, not 31)
  if (!object$intercept && nrow(best_beta) > ncol(object$x)) {
    return(best_beta[-1, , drop=FALSE])
  }
  return(best_beta)
}
predict.elastic_net_notnaive_editcoefs_rrbynzs = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  if (object$intercept) newx = cbind(rep(1,nrow(newx)),newx)
  return(newx %*% coef.elastic_net_notnaive_editcoefs_rrbynzs(object,s))
}


#ADAPTIVE ELASTIC NET
reg.funs[["Adaptive Elastic Net"]] = function(x,y) {
  out = adaptive_elastic_net(x, y, intercept=FALSE, nlambda=300) 
  out$x = x
  out$y = y
  class(out) = "adaptive_elastic_net_rrbynzs" 
  return(out)
}
coef.adaptive_elastic_net_rrbynzs = function(object, s=NULL, gamma=NULL) {
  full_beta = as.matrix(coef.adaptive_elastic_net(object, s))
  best_beta = get_best_coeffs_by_size(full_beta, object$x, object$y)
  # CRITICAL FIX: If intercept=FALSE, strip the first row (intercept)
  # to match the dimensions expected by sim.master (30 rows, not 31)
  if (!object$intercept && nrow(best_beta) > ncol(object$x)) {
    return(best_beta[-1, , drop=FALSE])
  }
  return(best_beta)
}
predict.adaptive_elastic_net_rrbynzs = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  if (object$intercept) newx = cbind(rep(1,nrow(newx)),newx)
  return(newx %*% coef.adaptive_elastic_net_rrbynzs(object, s))
}

nrep=500

#low snr, low rho, beta type 2, hastie scenario
rho_val=0.35
beta_type=2
snr_val=0.7
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)


#high snr, low rho, beta type 2, low scenario
rho_val=0.35
beta_type=2
snr_val=2
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)



#low snr, high rho, beta type 2, low scenario
rho_val=0.9
beta_type=2
snr_val=0.7
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone 20.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)


#high snr, high rho, beta type 2, low scenario
rho_val=0.9
beta_type=2
snr_val=2
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)


#low snr, low rho, beta type 6, low scenario
rho_val=0.35
beta_type=6
snr_val=0.7
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)


#high snr, low rho, beta type 6, low scenario
rho_val=0.35
beta_type=6
snr_val=2
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)



#low snr, high rho, beta type 6, low scenario
rho_val=0.9
beta_type=6
snr_val=0.7
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)


#high snr, high rho, beta type 6, low scenario
rho_val=0.9
beta_type=6
snr_val=2
p=30
n=70

xy.obj = sim.xy(n,p,nval,rho=rho_val,s=s,beta.type=beta_type,snr=snr_val)
x = xy.obj$x
y = xy.obj$y
mu = as.numeric(x %*% xy.obj$beta)
sigma = xy.obj$sigma
# nlam = 300
# nrel = 9

ip.list = list()
for(m in names(reg.funs)) {
  ip.list[[m]] = matrix(NA,nrep, p+1)
}

cat("Running Degrees of Freedom Simulation...\n")

for (r in 1:nrep) {
  if (r %% 10 == 0) cat(r, "... ")
  
  # Generate new noise (y changes, X stays fixed)
  eps = rnorm(n) * sigma
  y = mu + eps
  
  # Loop over every method defined in Section 2
  for (method in names(reg.funs)) {
    
    # A. Fit the model
    # This calls your wrappers (Lasso, Elastic Net, etc.)
    fit = reg.funs[[method]](x, y)
    
    # B. Predict
    # Your wrappers ensure this returns a matrix of predictions for sizes 0..p
    # (n rows, p+1 columns)
    yhat = predict(fit)
    
    # C. Calculate Covariance Sum: Sum(yhat_i * eps_i)
    # This results in a vector of length p+1
    ip.vec = colSums(as.matrix(yhat) * eps)
    
    # D. Store
    # Handle cases where a method might return fewer columns (robustness)
    cols_to_fill = min(length(ip.vec), p + 1)
    ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
  }
}
cat("\nDone.\n")

# 6. Calculate Average DF and Prepare for Plotting
df_results = list()

for (method in names(ip.list)) {
  # Formula: DF = 1/sigma^2 * E[ sum(yhat * eps) ]
  # na.rm=TRUE handles any rare missing models
  df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
  
  df_results[[method]] = data.frame(
    Size = 0:(length(df_vec)-1),
    DF = df_vec,
    Method = method
  )
}

df_all = do.call(rbind, df_results)
ylim_max = min(p*1.1,100)
xlim_max = min(p,100)
# 7. Plot
ggplot(df_all, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x (Unbiased / Best Subset Ideal)
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Customize Colors (Optional - adjust to match your preferences)
  # scale_color_manual(values = c(
  #   "Best Subset" = "grey30",
  #   "Forward stepwise" = "darkgreen",
  #   "Lasso" = "grey60",
  #   "Relaxed Lasso" = "black",
  #   "Adaptive lasso" = "red",
  #   "Elastic Net Naive" = "lightblue",
  #   "Elastic Net" = "blue",
  #   "Adaptive Elastic Net" = "purple"
  # )) +
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom") + 
  labs(
    title = "Degrees of Freedom vs. Sparsity",
    subtitle = paste("n =", n, ", p =", p, ", snr =", snr_val, ", beta =", beta_type, ", rho =", rho_val),
  )

ggsave(paste0("fig/df/df_comparison_n", n, "_p", p, "_snr =", snr_val, "_beta =", beta_type, "_rho =", rho_val, ".pdf"), height=6, width=8)


#ENDED HERE NIKITA
