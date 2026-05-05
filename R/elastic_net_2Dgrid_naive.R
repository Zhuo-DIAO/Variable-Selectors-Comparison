#' Elastic Net Regression with Alpha Tuning.
#' Note that it appears that only the first function is used. Subsequent functions are not called.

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

elastic_net_naive = function(x, y,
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
  
  for (a in alpha.seq) {
    
    # Run glmnet for this specific alpha
    fit = glmnet::glmnet(x, y, alpha=a, nlambda=nlambda,
                         lambda.min.ratio=lambda.min.ratio, lambda=lambda,
                         intercept=intercept, standardize=standardize)
    
    fit_list[[paste0("alpha_", a)]] = fit
  }
  
  # Append a few things to the returned object
  obj = list(
    fit_list = fit_list,     # List containing the glmnet objects
    alpha.seq = alpha.seq,
    intercept = intercept,
    nlambda = nlambda
  )
  class(obj) = "elastic_net_naive"
  return(obj)
}

#' Coef function for elastic_net object.
#' Flattens the 2D grid (Alpha x Lambda) into a single matrix of coefficients.
#' @export coef.elastic_net
#' @export

coef.elastic_net_naive = function(object, s=NULL) { #s is lambda
  # Initialize list to store coefficient matrices from each alpha fit
  coef_list = list()
  
  # Loop through each fit in the list
  for (fit_name in names(object$fit_list)) {
    fit = object$fit_list[[fit_name]]
    
    # Extract coefficients for this path
    # force as.matrix to ensure safe column-binding later
    # Note: If specific 's' (lambda) logic is needed, it would go here, 
    # but for the simulation master, we generally want the full path.
    if (is.null(s)) {
      # Check if we need to enforce exactly nlambda
      coefs = coef.elastic_net_naive.from.glmnet(fit, nlambda=object$nlambda)
    } else {
      coefs = glmnet::coef.glmnet(fit, s=s)
    }
    
    coef_list[[fit_name]] = as.matrix(coefs)
  }
  
  # Combine all columns into one large matrix: p x (nlambda * nalpha)
  # sim.master will see this as 'm' total models to tune over.
  return(do.call(cbind, coef_list))
}


coef.elastic_net_naive.from.glmnet = function(object, s=NULL, nlambda=50) {
  class(object) = "glmnet"
  if (length(object$lambda)==nlambda) { #nlambda is requested
    return(glmnet::coef.glmnet(object,s=s))
  } #glmnet correctly computed the full path
  else { #if glmnet solver terminated early or skipped some lambda
    min.lam = min(object$lambda)
    max.lam = max(object$lambda)
    svec = exp(seq(log(max.lam),log(min.lam),length=nlambda))
    return(glmnet::coef.glmnet(object,s=svec))
    ## RJT TODO: should we used exact=TRUE above? Requires additional
    ## arguments to match the initial call to glmnet(), kind of clunky
    ## TH: use glmnet.control(fdev=0) at beginning of session
    ## Still needed though for cases when df exceeds p (can happen with
    ## glmnet, and bad for relaxed lasso)
  }
}


#' Predict function for elastic_net object.
#' Flattens the 2D grid (Alpha x Lambda) into a single matrix of predictions.
#' @export predict.elastic_net
#' @export

predict.elastic_net_naive = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  newx = cbind(rep(1,nrow(newx)),newx)
  return(as.matrix(newx %*% coef.elastic_net_naive(object, s=s)))
}