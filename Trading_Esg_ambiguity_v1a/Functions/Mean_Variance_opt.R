Mean_Variance_esg_opt <- function(
    Ret,        # List (Txn) of Returns 
    ESG,
    x0,         # Initial holdings 
    w,          # Initial cash holding
    alpha,      # Expected return weight 
    lambda,     # Expected ESG vs Expected return trade-off inside alpha
    cost_p,     # per-unit buy transaction cost
    cost_m,     # per-unit sell transaction cost
    u)          # Variation in the proportion for each asset
{
  
  # Output: List with portfolio, weights, turnover, costs, and stats
  #===========================================================
  
  
  x0 <- as.matrix(x0);
  Ret <- as.matrix(Ret);
  
  #Number of assets
  n <- dim( Ret )[2]
  
  # An n-dimmensional vector of expected returns
  if (typeof(Ret)=='double'){
    mu     <- colMeans( Ret, dims = 1)
  }else{
    mu      <- unlist( lapply( Ret , mean ) )
  }
  
  # An n-dimmensional vector of expected esg scores
  if (typeof(ESG)=='double'){
    mu_z     <- colMeans( ESG, dims = 1)
  }else{
    mu_z      <- unlist( lapply( ESG , mean ) )
  }
  
  
  # Gt is a matrix with n columns so (GT')*GT  = covariance matrix
  Sigma         <- cov( Ret )
  GT            <- chol( Sigma )
  
  # Initialize optimization problem
  prob <- list(sense="max")
  
  ## Specify linear constraints.
  # Coefficient Matrix
  prob$A <- rbind( cbind( Matrix(1.0,ncol=n)  ,                       0.0  ,  Matrix(0.0,nrow=1, ncol=n)           ),
                   cbind( Diagonal(n,  1.0)  , Matrix(0.0,nrow=n, ncol=1) ,   Diagonal( n, 1.0)           ),
                   cbind( Diagonal(n, -1.0)    , Matrix(0.0,nrow=n, ncol=1) , Diagonal( n, 1.0)           ),
                   cbind( Matrix(0,1,n)       , Matrix(0.0,nrow=1, ncol=1) ,  Matrix( 1,nrow=1, ncol=n) ) 
  )
  # vector
  prob$bc <- rbind( blc = c( w + 1 , x0/sum(x0)  , -x0 /sum(x0)    ,-Inf ) ,
                    buc = c( w + 1 , rep(Inf,n) , rep(Inf,n)       ,u ) )
  
  # No short-selling and the linear bound 0 <= y <= 1     
  prob$bx <- rbind( blx = c( rep( 0.0,n ), -Inf  , rep( -Inf, n )   ),
                    bux = c( rep( Inf,n ), n + 1 , rep( Inf , n ) ) )
  
  # Specify the affine conic constraints.
  NUMCONES <- 1
  
  prob$F <- rbind(
    
    cbind( Matrix( 0.0 , ncol=n ) , 1.0  , Matrix( 0.0 , ncol= n )  ),
    
    rep(   0 , 2*n + 1 ),
    
    cbind( GT                 ,  0.0  , Matrix( 0.0 , nrow = n, ncol = n ) )
  )
  
  prob$g <- c( 0 , 0.5, rep(0, n) )
  
  prob$cones <- matrix( list(), nrow = 3, ncol = NUMCONES )
  
  rownames(prob$cones) <- c("type","dim","conepar")
  
  prob$cones[-3,1] <- list( "RQUAD", n + 2 )
  
  
  
  # Specify the linear Objective function
  prob$c <- c( alpha *(1-lambda) * mu + alpha*lambda*mu_z, -(1-alpha) , rep(0, 1, n ) )
  
  # Solve the optimization problem
  r<- mosek(prob, list(verbose = 1))
  #r<- mosek(prob)
  
  exit     <- r$response$code
  stopifnot(identical(exit, 0))
  
  weight <- r$sol$itr$xx[1:n]
  
  # New Portfolio weights
  x <- weight*sum(x0);
  
  # Transaction cost: buy vs sell different
  cost <- sum(cost_p * pmax(x - x0, 0) + cost_m * pmax(x0 - x, 0))
  
  x_adj <- x - cost * (x / sum(x))
  
  # Turnover
  gamma        <- 0.5*sum(abs(weight - x0 / sum(x0)))
  
  #Absolute amount of money traded
  gamma_dollar <- sum(abs(x - x0))
  
  # Scenario results
  z_star <- ESG %*% matrix(weight, ncol = 1)
  r_star <- Ret %*% matrix(weight, ncol = 1)
  Ez <- mean(z_star)
  Er <- mean(r_star)
  Sr <- sd(r_star)
  
  # Output
  Sol <- list(
    Portfolio = x_adj,
    Weights_raw = weight,
    Turnover = gamma,
    Transcost = cost,
    Weights_adj = x_adj / sum(x_adj),
    gamma_dollar=gamma_dollar,
    z_star = z_star,
    r_star = r_star,
    mu_z = Ez,
    mu_r = Er,
    sigma_r = Sr,
    alpha = alpha,
    exit = exit,
    status = r$response$msg
  )
  
  cat("Portfolio composition (weights):\n")
  cat(sprintf("%0.3f ", weight), "\n")
  
  return(Sol)
}
