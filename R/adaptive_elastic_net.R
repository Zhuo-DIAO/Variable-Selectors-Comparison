#' Adaptive Elastic Net Regression with Two-Step Tuning.
#'
#' Compute the Adaptive Elastic Net solutions.
#' This version implements a two-step process:
#' 1. Best Initialization: Selects the best alpha for the initial estimator via CV.
#' 2. Adaptive Fit: Fits a grid of paths for different gamma and final alpha values.
#'
#' @param gamma.seq A vector of gamma values for the adaptive weights w_j = 1 / (|beta_j^enet|)^gamma.
#'   Default is c(0.5, 1, 2).
#' @param alpha.seq A vector of alpha values for the final Elastic Net penalty (the mixing parameter).
#'   Default is seq(0, 1, by=0.25).
#' @param init.alpha.seq A vector of alpha values to try for the INITIAL estimator.
#'   The function will run CV on these and pick the winner to generate the weights.
#'   Default is seq(0, 1, by=0.25).
#'
#' @description This function fits the Adaptive Elastic Net.
#'   1. Runs CV on init.alpha.seq to find the best initial estimator.
#'   2. Calculates penalty weights based on that best estimator (scaled properly).
#'   3. Fits a weighted Elastic Net path for each combination of gamma.seq and alpha.seq.
#'
#' @author Adapted from adaptive_lasso.R and "On the Adaptive Elastic-Net" (Zou & Zhang, 2009)
#' @export adaptive_elastic_net

adaptive_elastic_net = function(x, y,
                                gamma.seq=c(0.5, 1, 2),
                                alpha.seq=seq(0, 1, by=0.25),
                                init.alpha.seq=seq(0, 1, by=0.25), 
                                nlambda=50,
                                lambda.min.ratio=ifelse(nrow(x)<ncol(x),0.01,0.0001),
                                lambda=NULL, intercept=TRUE, standardize=TRUE) {
  
  # Check for glmnet package
  if (!require("glmnet",quietly=TRUE)) {
    stop("Package glmnet not installed (required here)!")
  }
  
  # Set up data
  x = as.matrix(x)
  y = as.numeric(y)
  
  # Reset nlambda if a specific lambda sequence is passed
  if (!is.null(lambda)) nlambda = length(lambda)
  

  # STEP 1: Find the Best Initial Estimator (beta.init)
  best_cv_error = Inf
  best_init_fit = NULL
  best_init_alpha = 0
  
  # Loop through candidate initial alphas to find the best starting point
  for (ia in init.alpha.seq) {
    # We use tryCatch to skip any alpha that fails convergence
    cv.try = tryCatch({
      glmnet::cv.glmnet(x, y, alpha=ia, intercept=intercept, standardize=standardize)
    }, error = function(e) return(NULL))
    
    if (!is.null(cv.try)) {
      min_err = min(cv.try$cvm)
      if (min_err < best_cv_error) {
        best_cv_error = min_err
        best_init_fit = cv.try
        best_init_alpha = ia
      }
    }
  }
  
  if (is.null(best_init_fit)) stop("Initialization step failed for all init.alpha values.")
  
  # Extract "naive" coefficients from the winner
  beta.naive = as.numeric(coef(best_init_fit, s="lambda.min"))
  beta.naive = beta.naive[-1] # Remove intercept
  
  # Apply Scaling Factor: 1 + lambda * (1 - alpha)
  # This converts the naive glmnet coefs into the proper "Elastic Net" coefs
  init.scaling.factor = 1 + best_init_fit$lambda.min * (1 - best_init_alpha)
  beta.init = beta.naive * init.scaling.factor
  
  # Take absolute value for weight calculation
  beta.init = abs(beta.init)

  #prevent division by zero in weights
  epsilon = 1e-6 # Add epsilon to the pilot estimates before taking the inverse, preventing division by zero or near-zero results. 
  zero_indices = (beta.init < 1e-10) # Check which coefficients are effectively zero (TRUE/FALSE vector). Use a small tolerance instead of '== 0' to catch near-zeros, often needed due to floating point arithmetic.
  beta.init[zero_indices] = epsilon # 2. Apply the floor: Set all coefficients at zero indices to 'eps'


  # STEP 2: Fit Paths for Grid (Gamma x Alpha)
  fit_list = list()
  alpha_map = list() # Tracks which alpha was used for which fit
  
  for (g in gamma.seq) {
    
    # Calculate weights: w = 1 / |beta|^g
    # glmnet handles Infinite weights (where beta.init is 0) by removing the variable
    weights = 1 / (beta.init^g)
    
    for (a in alpha.seq) {
      
      # Run weighted glmnet for this specific final alpha
      fit = tryCatch({
        glmnet::glmnet(x, y, alpha=a, nlambda=nlambda, 
                       lambda.min.ratio=lambda.min.ratio, lambda=lambda,
                       intercept=intercept, standardize=standardize,
                       penalty.factor = weights)
      }, error = function(e) return(NULL))
      
      if (!is.null(fit)) {
        key = paste0("gamma_", g, "_alpha_", a)
        fit_list[[key]] = fit
        alpha_map[[key]] = a
      }
    }
  }
  
  if (length(fit_list) == 0) stop("All Adaptive Elastic Net fits failed.")
  
  # Append items to the returned object
  obj = list(
    fit_list = fit_list,       
    gamma.seq = gamma.seq,     
    beta.init = beta.init,    
    init.method = paste0("best_alpha=", best_init_alpha), 
    intercept = intercept,     
    nlambda = nlambda,
    alpha.seq = alpha.seq,    
    alpha_map = alpha_map      
  )
  class(obj) = "adaptive_elastic_net"
  return(obj)
}


#' Coef function for adaptive_elastic_net object.
#' Flattens the grid (Gamma x Alpha x Lambda) and applies proper scaling.
#' @export coef.adaptive_elastic_net
#' @export

coef.adaptive_elastic_net = function(object, s=NULL) { 
  # s is lambda.
  
  coef_list = list()
  
  # Loop through each fit in the list
  for (fit_name in names(object$fit_list)) {
    fit = object$fit_list[[fit_name]]
    
    # Retrieve the alpha used for this specific fit to calculate scaling
    a = object$alpha_map[[fit_name]]
    
    # 1. Extract Naive Coefficients from glmnet
    if (is.null(s)) {
      coefs = coef.adaptive_elastic_net.from.glmnet(fit, nlambda=object$nlambda)
      
      # We need the lambdas corresponding to these columns for scaling
      if (length(fit$lambda) == ncol(coefs)) {
        lambdas = fit$lambda
      } else {
        # Re-create the log sequence used if interpolation happened
        min.lam = min(fit$lambda)
        max.lam = max(fit$lambda)
        lambdas = exp(seq(log(max.lam),log(min.lam),length=object$nlambda))
      }
      
    } else {
      coefs = glmnet::coef.glmnet(fit, s=s)
      lambdas = s 
    }
    
    # 2. Apply Scaling Factor: (1 + lambda2/n)
    # In glmnet terms: Scaling = 1 + lambda * (1 - alpha)
    scaling.factors = 1 + lambdas * (1 - a)
    
    # Convert to matrix
    beta_mat = as.matrix(coefs)
    
    # Apply scaling to all rows EXCEPT intercept (row 1)
    if (nrow(beta_mat) > 1) {
      beta_mat[-1, ] = sweep(beta_mat[-1, , drop=FALSE], 2, scaling.factors, "*")
    }
    
    coef_list[[fit_name]] = beta_mat
  }
  
  # Combine all columns into one large matrix
  return(do.call(cbind, coef_list))
}


coef.adaptive_elastic_net.from.glmnet = function(object, s=NULL, nlambda=50) {
  class(object) = "glmnet"
  if (length(object$lambda)==nlambda) { 
    return(glmnet::coef.glmnet(object,s=s))
  } 
  else { 
    min.lam = min(object$lambda)
    max.lam = max(object$lambda)
    svec = exp(seq(log(max.lam),log(min.lam),length=nlambda))
    return(glmnet::coef.glmnet(object,s=svec)) 
  }
}


#' Predict function for adaptive_elastic_net object.
#' @export predict.adaptive_elastic_net
#' @export

predict.adaptive_elastic_net = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  newx = cbind(rep(1,nrow(newx)),newx)
  # Get scaled coefficients
  betas = coef.adaptive_elastic_net(object, s=s)
  return(as.matrix(newx %*% betas))
}