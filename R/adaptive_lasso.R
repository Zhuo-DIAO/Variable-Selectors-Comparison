#' Adaptive Lasso Regression with Gamma Tuning.
#'
#' Compute the Adaptive Lasso solutions in regression by applying weights to the L1 penalty.
#' This version fits a grid of paths for different gamma values, allowing external
#' validation tuning to select the best (gamma, lambda) pair.
#'
#' @param gamma.seq A vector of gamma values to try. The Adaptive Lasso weight is 
#'   calculated as w_j = 1 / (|beta_j^init|)^gamma. Default is c(0.5, 1, 2).
#' @param init.method The method for calculating the initial consistent estimator (beta_j^init).
#'   Options: "ridge" (default) or "ols". Ridge is safer for high-dimensional data.
#'
#' @description This function fits the Adaptive Lasso. It first calculates an 
#'   initial estimator (Ridge or OLS), then calculates penalty weights based on 
#'   multiple gamma values, and finally fits a standard Lasso path for each gamma.
#'   The returned object contains the fits for all gammas.
#'
#' @author Adapted from lasso.R (Trevor Hastie, Robert Tibshirani, Ryan Tibshirani)
#' @export adaptive_lasso

adaptive_lasso = function(x, y,
                          gamma.seq=c(0.5, 1, 2),
                          init.method=NULL,
                          alpha=1, # Kept for glmnet, but fixed at 1 for Lasso/Adaptive Lasso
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
  
  # Determine init.method if the user left it NULL
  if (is.null(init.method)) {
    # If n > p, the paper recommends OLS 
    if (n > p) {
      init.method = "ols"
    } else {
      # If p >= n, we must use Ridge (L2) as OLS is undefined/unstable 
      init.method = "ridge"
    }
  }

  # 1. Calculate Initial Estimator (beta.init)
  if (init.method == "ridge") {
    # use Ridge Regression (alpha=0) to get initial estimates
    # use CV to find the single "best" ridge vector
    cv.ridge = glmnet::cv.glmnet(x, y, alpha=0, intercept=intercept, standardize=standardize)
    beta.init = as.numeric(coef(cv.ridge, s="lambda.min"))
    # Remove intercept from weights calculation, lm always give intercept
    beta.init = beta.init[-1] #penalty.factor expects exactly p values
    
  } else if (init.method == "ols") {
    if (p >= n) stop("Cannot use 'ols' initialization when p >= n. Use 'ridge'.")
    # OLS
    beta.init = coef(lm(y ~ x))
    beta.init = beta.init[-1]
  } else {
    stop("init.method must be 'ridge' or 'ols'")
  }
  
  beta.init = abs(beta.init)
  
  # 2. Fit Paths for each Gamma in the Grid
  fit_list = list()
  
  for (g in gamma.seq) {
    # Calculate weights: w = 1 / |beta|^g
    # If beta.init is 0, weight becomes Inf. glmnet handles this by excluding the variable.
    weights = 1 / (beta.init^g)
    
    # Run glmnet for this specific gamma
    fit = glmnet::glmnet(x, y, alpha=alpha, nlambda=nlambda, 
                         lambda.min.ratio=lambda.min.ratio, lambda=lambda,
                         intercept=intercept, standardize=standardize,
                         penalty.factor = weights)
    
    fit_list[[paste0("gamma_", g)]] = fit
  }
  
  # Append a few things to the returned object
  obj = list(
    fit_list = fit_list,     # List containing the glmnet objects
    gamma.seq = gamma.seq,
    beta.init = beta.init,
    init.method = init.method,
    intercept = intercept,
    nlambda = nlambda
  )
  class(obj) = "adaptive_lasso"
  return(obj)
}


#' Coef function for adaptive_lasso object.
#' Flattens the 2D grid (Gamma x Lambda) into a single matrix of coefficients.
#' @export coef.adaptive_lasso
#' @export

coef.adaptive_lasso = function(object, s=NULL) { #s is lambda
  # Initialize list to store coefficient matrices from each gamma fit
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
      coefs = coef.adaptive_lasso.from.glmnet(fit, nlambda=object$nlambda)
    } else {
      coefs = glmnet::coef.glmnet(fit, s=s)
    }
    
    coef_list[[fit_name]] = as.matrix(coefs)
  }
  
  # Combine all columns into one large matrix: p x (nlambda * ngamma)
  # sim.master will see this as 'm' total models to tune over.
  return(do.call(cbind, coef_list))
}


coef.adaptive_lasso.from.glmnet = function(object, s=NULL, nlambda=50) {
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


#' Predict function for adaptive_lasso object.
#' Flattens the 2D grid (Gamma x Lambda) into a single matrix of predictions.
#' @export predict.adaptive_lasso
#' @export

predict.adaptive_lasso = function(object, newx, s=NULL) {
  if (missing(newx)) newx = object$x
  newx = cbind(rep(1,nrow(newx)),newx)
  return(as.matrix(newx %*% coef.adaptive_lasso(object, s=s)))
}