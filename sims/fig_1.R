# {r fig-1}
#| echo: false
#| message: false
#| warning: false

# Your code goes here. 
# The `echo: false` option disables the printing of code (only output is displayed).
# The programming language can be changed to Python or Julia

#SECTION 0
# Load necessary libraries
library(bestsubset) # For sim.xy data generation
library(glmnet)
library(ggplot2)
library(dplyr)
library(tidyr)
library(here)
library(stringr)

#load wrappers
source(here("R", "adaptive_lasso.R"))
source(here("R", "adaptive_elastic_net.R")) #not naive
source(here("R", "elastic_net_2Dgrid_naive.R"))
source(here("R", "elastic_net_2Dgrid_notnaive_editcoefs.R"))
source(here("R", "sim.R"))
source(here("R", "common.R"))

#SECTION 2
seed_val = 0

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

# ## Degrees of freedom simulation
# --- SIMULATION FUNCTION ---

run_df_simulation <- function(n, p, rho_val, beta_type, snr_val, nrep, seed, reg.funs) {
  set.seed(seed_val)
  s = 5
  nval = n # using same size for generation structure
  
  # Generate data
  xy.obj = sim.xy(n, p, nval, rho=rho_val, s=s, beta.type=beta_type, snr=snr_val)
  x = xy.obj$x
  mu = as.numeric(x %*% xy.obj$beta)
  sigma = xy.obj$sigma
  
  # Prep storage
  ip.list = list()
  for(m in names(reg.funs)) {
    ip.list[[m]] = matrix(NA, nrep, p+1)
  }
  
  # Run Loops
  for (r in 1:nrep) {
    # Generate new noise (y changes, X stays fixed)
    print('nrep')
    print(r)
    eps = rnorm(n) * sigma
    y = mu + eps
    
    for (method in names(reg.funs)) {
      fit = reg.funs[[method]](x, y)
      yhat = predict(fit)
      
      # Calculate Covariance Sum: Sum(yhat_i * eps_i)
      ip.vec = colSums(as.matrix(yhat) * eps)
      
      cols_to_fill = min(length(ip.vec), p + 1)
      ip.list[[method]][r, 1:cols_to_fill] = ip.vec[1:cols_to_fill]
    }
  }
  
  # Calculate Average DF
  df_results = list()
  for (method in names(ip.list)) {
    df_vec = colMeans(ip.list[[method]], na.rm=TRUE) / sigma^2
    df_results[[method]] = data.frame(
      Size = 0:(length(df_vec)-1),
      DF = df_vec,
      Method = method
    )
  }
  
  return(do.call(rbind, df_results))
}


# --- EXECUTE SIMULATIONS ---

# Simulation 1: Low Rho
df_low = run_df_simulation(
  n = 70, p = 30, 
  rho_val = 0.35, beta_type = 2, snr_val = 0.7, 
  nrep = 500, seed = seed_val, reg.funs = reg.funs
)
df_low$Scenario = 'SNR=0.7, Cor=0.35'

# Simulation 2: High Rho
df_high = run_df_simulation(
  n = 70, p = 30, 
  rho_val = 0.9, beta_type = 2, snr_val = 0.7, 
  nrep = 500, seed = seed_val, reg.funs = reg.funs
)
df_high$Scenario = 'SNR=0.7, Cor=0.9'

# Combine Results
df_combined = rbind(df_low, df_high)

# Ensure 'Low Rho' appears on the left by setting factor levels
df_combined$Scenario = factor(df_combined$Scenario, 
                               levels = c('SNR=0.7, Cor=0.35', 'SNR=0.7, Cor=0.9'))

# --- PLOT ---


caption_text = "Figure 1: Effective degrees of freedom for the methods examined, in a problem setup with n = 70 and
p= 30 (computed via Monte Carlo evaluation of the covariance with 500 replications). The setup has an SNR of 0.7 and the coefficients in this setup followed the beta-type 2 pattern with s = 5, and we compare scenarios where the predictors have low vs high correlation. The lasso's degrees of freedom equals the (expected) number of nonzero coefficients, with the naive elastic net's being slightly lower. The elastic net's degrees of freedom is slightly higher than the lasso's in the low correlation scenario, but in the high correlation scenario the elastic net's degrees of freedom is similar to the lasso's. Other methods are more aggressive, with forward stepwise continuing to be the most aggressive method, followed by relaxed lasso and adaptive lasso."

xlim_max = 30
ylim_max = 40
  
ggsave(filename = "fig-1.pdf",
plot = ggplot(df_combined, aes(x = Size, y = DF, color = Method)) +
  # Reference line: y=x
  geom_abline(intercept = 0, slope = 1, linetype = 3, color = "black") +
  
  geom_line(linewidth = 1) + 
  geom_point(pch = 19, size = 1.5) +
  
  # Facet Wrap to put them side-by-side
  facet_wrap(~Scenario) + 
  
  xlab("Number of nonzero coefficients") +
  ylab("Degrees of freedom") +
  coord_cartesian(xlim = c(0, xlim_max), ylim = c(0, ylim_max)) + 
  theme_bw() + 
  theme(legend.position = "bottom",
      plot.caption = element_text(hjust = 0)
       ) + 
  labs(
    color = "Method",
    caption = str_wrap(caption_text, width = 170)
      ),
      width=10,
      height=6
)

print("done")