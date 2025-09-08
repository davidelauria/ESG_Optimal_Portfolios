Mean_Variance_ksum_esg_opt <- function(
    Ret,        # List (Txn) of Returns 
    ESG,
    x0,         # Initial holdings 
    w,          # Initial cash holding
    alpha,      # Expected return weight 
    lambda,     # Expected ESG vs Expected return trade-off inside alpha
    cost_p,     # per-unit buy transaction cost
    cost_m,     # per-unit sell transaction cost
    u,        # Variation in the proportion for each asset
    kappa       # parameter for k-sum
)
{
  
  # Output: List with portfolio, weights, turnover, costs, and stats
  #===========================================================
  

  x0 <- as.matrix(x0);
  Ret <- as.matrix(Ret);
  
  #Number of assets
  n <- dim( Ret )[2]
  #Number of rating agencies
  m <- dim( ESG )[1]
  
  # Transform ESG scores in [0,1] to NoN-ESG scores
  ESG=1-ESG;
  
  # An n-dimensional vector of expected returns
  if (typeof(Ret)=='double'){
    mu     <- colMeans( Ret, dims = 1)
  }else{
    mu      <- unlist( lapply( Ret , mean ) )
  }
  
  # An n-dimensional vector of expected esg scores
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
  n_rowA = 1 + 2*n + 1 + m
  n_colA = n  +1 + n   + m + 1

  a1 = rep(1,1,n);
  aI = seq(1,n,1);
  aM = seq(1,m,1);
  am = rep(1,1,m);
  r1 = 1+2*n+1;
  c1 = 2*n+1;
  Ar_1 = c( a1, aI+1, aI+n+1, aI+1  , aI+n+1, a1+2*n+1, aM+r1     , aM+ r1      )
  Ac_1 = c( aI, aI  , aI    , aI+n+1, aI+n+1, aI+n+1  , aM+c1     , 1+m*am+c1  )
  Av_1 = c( a1, a1  , -a1   , a1    , a1    , a1      , rep(1,1,m), rep(1,1,m)  )

  Ar_2a = c( aM+r1     , aM+ r1      )
  Ac_2a = c( aM+c1     , 1+m*am+c1  )
  Av_2a = c( rep(1,1,m), rep(1,1,m)  )
  
  Ar_2b = c(matrix(  rep(seq(1,m,1),n), nrow = n, ncol = m, byrow = TRUE)) +r1
  Ac_2b = rep(seq(1,n,1),m) 
  Av_2b =  -matrix(  t(ESG), nrow = 1, ncol = m*n, byrow = FALSE)
  
  Ar = c( Ar_1, Ar_2a, Ar_2b );
  Ac = c( Ac_1, Ac_2a, Ac_2b );
  Av = c( Av_1, Av_2a, Av_2b );
  
  prob$A <-sparseMatrix(i = Ar, j = Ac, x = Av, dims = c(n_rowA, n_colA))

  
  prob$bc <- rbind( blc = c( w + 1 , x0/sum(x0)  , -x0 /sum(x0)  ,-Inf ,rep( 0 ,m) ) ,
                 buc = c( w + 1 , rep(Inf,n)  , rep(Inf,n)    , u   ,rep(Inf,m) ) 
                 )


  
  # No short-selling and the linear bound 0 <= y <= 1     
  prob$bx <- rbind( blx = c( rep( 0.0,n ), -Inf  , rep( -Inf, n )  , rep( 0.0 , m ) ,   0 ),
                    bux = c( rep( Inf,n ), n + 1 , rep(  Inf, n )  , rep( Inf , m ) , Inf ) 
                  )
  
  # Specify the affine conic constraints.
  NUMCONES <- 1
  
  prob$F <- rbind(
    
    cbind( Matrix( 0.0 , ncol=n ) , 1.0  , Matrix( 0.0 , ncol= n + m +1 )  ),
    
    rep(   0 , 2*n + 1 + m +1 ),
    
    cbind( GT                 ,  0.0  , Matrix( 0.0 , nrow = n, ncol = n + m +1 ) )
  )
  
  prob$g <- c( 0 , 0.5, rep(0, n) )
  
  prob$cones <- matrix( list(), nrow = 3, ncol = NUMCONES )
  
  rownames(prob$cones) <- c("type","dim","conepar")
  
  prob$cones[-3,1] <- list( "RQUAD", n + 2 )
  
  
  
  # Specify the linear Objective function
  prob$c <- c( alpha *(1-lambda) * mu , -(1-alpha) , rep(0, 1, n ) , -alpha*lambda*rep(1, 1, m ),-alpha*lambda*kappa )
  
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
