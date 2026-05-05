#' Elastic Net Regression with Alpha Tuning.
#'
#' Compute the Elastic Net solutions in regression by mixing L1 (Lasso) and L2 (Ridge) penalties.
#' This version fits a grid of paths for different alpha values, allowing external
#' validation tuning to select the best (alpha, lambda) pair.
#'
#' @param alpha.seq A vector of alpha values to try. Alpha = 1 is Lasso, Alpha = 0 is Ridge.
#'   Default is seq(0, 1, 0.1).
#'
#' @description This function fits the Elastic Net. It iterates over the provided
#'   sequence of alpha values and fits a standard glmnet path for each.
#'   The returned object contains the fits for all alphas.
#'
#' @author Adapted from lasso.R (Trevor Hastie, Robert Tibshirani, Ryan Tibshirani)
#' @export elastic_net

elastic_net_notnaive_editcoefs = function(x, y,
                       alpha.seq=seq(0, 1, by=0.25),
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
  n = nrow(x)
  p = ncol(x)
  
  # Reset nlambda if a specific lambda sequence is passed
  if (!is.null(lambda)) nlambda = length(lambda)
  
  # 2. Fit Paths for each Alpha in the Grid
  fit_list = list()
  alpha_map = list() 
  
  for (a in alpha.seq) {
    key=paste0("alpha_", a)
    # Run glmnet for this specific alpha
    fit = glmnet::glmnet(x, y, alpha=a, nlambda=nlambda,
                         lambda.min.ratio=lambda.min.ratio, lambda=lambda,
                         intercept=intercept, standardize=standardize)
    
    fit_list[[key]] = fit
    alpha_map[[key]] = a
  }
  
  # Append a few things to the returned object
  obj = list(
    fit_list = fit_list,     # List containing the glmnet objects
    alpha.seq = alpha.seq,
    intercept = intercept,
    nlambda = nlambda,
    alpha_map = alpha_map
  )
  class(obj) = "elastic_net_notnaive_editcoefs"
  return(obj)
}

#' Coef function for elastic_net object.
#' Flattens the 2D grid (Alpha x Lambda) into a single matrix of coefficients.
#' @export coef.elastic_net
#' @export

coef.elastic_net_notnaive_editcoefs = function(object, s=NULL) { 
  # s is lambda.
  
  coef_list = list()
  
  # Loop through each fit in the list
  for (fit_name in names(object$fit_list)) {
    fit = object$fit_list[[fit_name]]
    
    # Retrieve the alpha used for this specific fit to calculate scaling
    a = object$alpha_map[[fit_name]]
    
    # 1. Extract Naive Coefficients from glmnet
    if (is.null(s)) {
      coefs = coef.elastic_net_notnaive_editcoefs.from.glmnet(fit, nlambda=object$nlambda)
      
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


coef.elastic_net_notnaive_editcoefs.from.glmnet = function(object, s=NULL, nlambda=50) {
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


#' Predict function for elastic_net object.
#' Flattens the 2D grid (Alpha x Lambda) into a single matrix of predictions.
#' @export predict.elastic_net
#' @export

predict.elastic_net_notnaive_editcoefs = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  newx = cbind(rep(1,nrow(newx)),newx)
  return(as.matrix(newx %*% coef.elastic_net_notnaive_editcoefs(object, s=s)))
}