DRO_Mean_CVaR_opt = function( Ret, alpha , beta, eps, cost_p ,cost_m, x0, u, cl,cu){

  #===========================================================
  #DRO-Mean-CVaR  - Esfahani & Kuhn style
  #===========================================================
  # Inputs:
  # 1) Ret vector of simulations TxI
  # 2) alpha scalar, mean proportion in objective function
  # 3) beta scalar, CVaR level 
  # 4) cost_p and cost_m transaction cost to buy and sell
  # 5) x0 initial portfolio positions, in dollars
  # 6)  u turnover constraint on portfolio             !!!NOT YET IMPLEMENTED!!!
  
  # Output: List with portfolio, weights, turnover, costs, and stats
  #===========================================================
  
  #specify output !!!
  
  # Specify support bounds C*xi=[cl,cu]
  if ( !exists('cl') ){ cl=c() }
  if ( !exists('cu') ){ cu=c() }
  
  # here cost to buy and to sell are equals
  c = cost_m
  
  ## ==================================================
  a_k = c( -alpha, -alpha - (1-alpha)/beta  ) ;
  b_k = c( 1-alpha, (1-alpha)*( 1 - 1/beta) );  
  #eps   = 0.0001;
  ## ==================================================

  
  ## ================================================== 
  x0 <- as.matrix(x0);
  Ret <- as.matrix(Ret);
  ## ==================================================

  # Initialize Problem Instance
  prob <- list()
  
  # Objective sense (maximize or minimize)
  prob$sense <- "min";
  I   <- dim( Ret )[2]; 
  K   <- length(a_k);
  N   <- dim( Ret )[1];
  #browser()
  if (!is.null(cu) | !is.null(cl) ){

    # Constraint on support C*xi<=cU and -C*xi<=cL
    L  = 2*I; # Number of support constraints
    C1 = diag( 1 , I , I );
    C2 = diag( -1 , I , I );
    C  = rbind( C1 , C2 );
    d  = c( matrix( cu ,1,I) ,  matrix( cl ,1,I) )

    
    # Number of variables
    numvar = I+N+2 + L*K*N
    # Number of constraints
    numcon = (N*K) + 2*(I*K*N) + 1
    
    # Specify matrix 'A' in sparse format
    
    ## A) First set of constraints b_k*tau+ a_k*<x,xi> + gamma_ik *(d - C*xi) 
    #Block1 # b_k*tau
    subi_1 = 1 : (N*K);
    subj_1 = matrix(1,1,(N*K));
    cof_1  = c(b_k[1]*matrix(1,1,N) , b_k[2]*matrix(1,1,N) )
    
    #Block2 # a_k*<x,xi>
    subi_2 = matrix( t( matrix( rep( 1:(K*N),I),nrow=K*N) ), K*N*I,1);
    subj_2 = rep( 3:(I+2) , K*N);
    cof_2  = c()
    for (j in  1:K){
      temp   <- matrix( t( Ret*a_k[j]),1 ,I*N);
      cof_2 <- c( cof_2 ,  temp  );
    }
    
    #Block2b # gamma_ik *(d - C*xi) 
    ncol = 2 + I + N;
    if ( !is.null(C) ){
      subi_2b = matrix( t( matrix( rep(1:(N*K), L), nrow=N*K ) ), nrow=1 ); 
      subj_2b = ncol + 1:(N*K*L);
      cof_2b  = rep( matrix( d-C%*%t(Ret) ,N*L,1) ,2 )
    }
    
    
    #Block3 -s
    subi_3 = 1 : (K*N ) ;
    subj_3 = rep( 1:N , K );
    subj_3 = subj_3 + (I+2);
    cof_3 = -1*matrix(1,1,K*N);
    
    # b_k*t + a_k*<x,xi> -s <= 0
    subi_A = c( subi_1, subi_2, subi_2b, subi_3);
    subj_A = c(subj_1,  subj_2, subj_2b, subj_3);
    cof_A = c(cof_1,  cof_2, cof_2b,  cof_3);
    
    subi_1=c(); subi_2=c(); subi_2b =c(); subi_3 =c();
    subj_1=c(); subj_2=c(); subj_2b =c(); subj_3 =c();
    cof_1 =c(); cof_2 =c(); cof_2b  =c(); cof_3  =c();
    
    
    ## B) Second set of constraints:   -C'*gamma_ik  + a_k*x - lambda <= 0
    # Block1: -lambda
    subi_1 = ( 1 : (I*K*N) )+ (K*N);
    subj_1 = 2*matrix(1,1,I*K*N);
    cof_1  =-1*matrix(1,1,I*K*N) ;
    
    # Block2:  a_k*x 
    subi_2 = ( 1 : (I*K*N) ) + (K*N);
    subj_2 = rep( ( 1:I )+2, K*N );
    cof_2  = matrix( t( matrix(a_k,K,I*N) ), 1, K*I*N );
    
    
    # Block3:  -C'*gamma_ik
    r1 = matrix( t( matrix( 1:(I*N)    , I*N , L ) ) , 1 , I*N*L);
    c1 = matrix( ( matrix( rep(1:L,I) , I*L , N ) ) + t(matrix( seq( 0 , ( L*(N-1)) , L ) , N , I*L ) ) , I*L*N,1);
    subi_3 = c();
    subj_3 = c();
    for (k in 1:K){
      subi_3 = c(subi_3 , r1 + (I*N)*(k-1) )
      subj_3 = c(subj_3 , c1 + (L*N)*(k-1) )
    }
    subi_3 = subi_3 + (N*K);
    subj_3 = subj_3 + (2+I+N);
    cof_3  = rep( matrix(-C ,1,  L*I) ,N*K);
    
    #( C'*gamma_ik - a_k*x) - lambda <0 & a_k*x + lambda >0
    subi_B = c( subi_1, subi_2, subi_3 ) ;
    subj_B = c( subj_1, subj_2, subj_3 );
    cof_B  = c( cof_1 , cof_2 , cof_3  );
    
    
    ## C) third set of constraints:   -C'*gamma_ik  +a_k*x + lambda >=0
    subi_C = c( subi_1, subi_2, subi_3 ) + (I*N*K) ;
    subj_C = c( subj_1, subj_2, subj_3 );
    cof_C  = c( -cof_1 , cof_2 , cof_3  );
    
    
    ## D) Portfolio constraints:
    subi_D = rep( 1 + N*K + 2*I*K*N , I );
    subj_D = 3:(I+2);
    cof_D = matrix(1,1,I);
    
    subi=c( subi_A , subi_B , subi_C ,  subi_D );
    subj=c( subj_A , subj_B , subj_C ,  subj_D );
    cof =c( cof_A  , cof_B  , cof_C  ,  cof_D  );
    
    prob$A <- sparseMatrix( subi, subj, x=cof );
    
    # Bound values for constraints
    blc <- c( -Inf*matrix(1,1,N*K) ,  -Inf*matrix(1,1,N*I*K) ,   0*matrix(1,1,N*I*K)  , 1 )
    buc <- c(    0*matrix(1,1,N*K) ,     0*matrix(1,1,N*I*K) , Inf*matrix(1,1,N*I*K)  , 1 )
    prob$bc <-  rbind( blc = blc , buc = buc )
    
    # Bound values for variables
    blx <- -Inf*matrix(1,1,numvar);
    bux <-  Inf*matrix(1,1,numvar);
    blx[3:(2+I)]=0; ##NO SHORT SELLING
    bux[3:(2+I)]=1;
    blx[ (2+I+N+1):(2+I+N+L*N*K) ]=0
    prob$bx <- ( rbind( blx=blx , bux=bux ) );
    
    # Objective coefficients
    prob$c = c( 0 , eps, matrix(0,1,I), 1/N*matrix(1,1,N), matrix(0,1,L*K*N) );
    ## ==================================================
    
  }else{
  
    I   <- dim( Ret )[2]; 
    K   <- length(a_k);
    N   <- dim( Ret )[1];
    
    # Number of variables
    numvar = I+N+2
    # Number of constraints
    numcon = (N*K) + 2*(I*K) + 1
    
    # Specify matrix 'A' in sparse format.
  ## A) First set of constraints
  #Block1 # b_k*tau
  subi_1 = 1 : (N*K);
  subj_1 = matrix(1,1,(N*K));
  cof_1 = c(b_k[1]*matrix(1,1,N) , b_k[2]*matrix(1,1,N) )
  
  #Block2 # a_k*<x,xi>
  subi_2 = matrix( t( matrix( rep( 1:(K*N),I),nrow=K*N) ), K*N*I,1);
  subj_2 = rep( 3:(I+2) , K*N);
  cof_2=c()
  for (j in  1:K){
    temp   <- matrix( t( Ret*a_k[j]),1 ,I*N);
    cof_2 <- c( cof_2 ,  temp  );
  }
  
  #Block3 -s
  subi_3 = 1 : (K*N ) ;
  subj_3 = rep( 1:N , K );
  subj_3 = subj_3 + (I+2);
  cof_3 = -1*matrix(1,1,K*N);
  
  # b_k*t + a_k*<x,xi> -s <= 0
  subi_A = c( subi_1, subi_2, subi_3);
  subj_A = c(subj_1,  subj_2, subj_3);
  cof_A = c(cof_1,  cof_2, cof_3);
  
  subi_1=c(); subi_2=c(); subi_3 =c();
  subj_1=c(); subj_2=c(); subj_3 =c();
  cof_1=c(); cof_2=c(); cof_3 =c();
  
  
  ## B) Second set of constraints:   
  # Block1: -lambda
  subi_1 = (1: (2*K*I) )+ (K*N);
  subj_1 = 2*matrix(1,1,2*I*K);
  cof_1 = c(-1*matrix(1,1,I*K) ,  1*matrix(1,1,I*K) );
  
  # Block2:  a_k*x 
  subi_2 = ( 1 : (2*K*I) ) + (K*N);
  subj_2 = rep( ( 1 :I )+2,2*K);
  cof_2  = rep( matrix( t(matrix(a_k,K,I)), 1,K*I),K);
  
  #a_k*x - lambda <0 & a_k*x + lambda >0
  subi_B = c( subi_1, subi_2 ) ;
  subj_B = c( subj_1, subj_2 );
  cof_B  = c( cof_1 , cof_2  );
  
  ## C) Portfolio constraints:            
  subi_C = rep( 1 + N*K+2*I*K,I);
  subj_C = 3:(I+2);
  cof_C = matrix(1,1,I);
  
  subi=c( subi_A , subi_B , subi_C );
  subj=c( subj_A , subj_B , subj_C  );
  cof =c( cof_A  , cof_B  , cof_C );
  
  prob$A <- sparseMatrix( subi, subj, x=cof );
  
  # Bound values for constraints
  blc <- c( -Inf*matrix(1,1,(N+I)*K) ,   0*matrix(1,1,(I)*K) , 1 )      
  buc <- c(    0*matrix(1,1,(N+I)*K) , Inf*matrix(1,1,(I)*K) , 1 )
  prob$bc <-  rbind( blc = blc , buc = buc ) 
  
  # Bound values for variables
  blx <- -Inf*matrix(1,1,numvar);
  bux <-  Inf*matrix(1,1,numvar);
  blx[3:(2+I)] = 0; ##NO SHORT SELLING
  bux[3:(2+I)] = 1; 
  prob$bx <- ( rbind( blx=blx , bux=bux ) );
  
  # Objective coefficients
  prob$c = c( 0 , eps, matrix(0,1,I), 1/N*matrix(1,1,N) );
  }
  #browser()
  ## ==================================================
  # Solve the problem
  r <- mosek( prob , list( verbose = 1) )
  
  exit   <- r$response$code
  status <- r$response$msg
  
  # Robustly extract solution (itr or bas)
  xx <- NULL
  pobj <- NA
  if (!is.null(r$sol$itr$xx)) { xx <- r$sol$itr$xx; pobj <- r$sol$itr$pobjval }
  if (is.null(xx) && !is.null(r$sol$bas$xx)) { xx <- r$sol$bas$xx; pobj <- r$sol$bas$pobjval }
  stopifnot(!is.null(xx))
  
  # Weights (x variables start at position 3)
  weight <- xx[3:(2 + I)]
  x <- weight * sum(x0)
  
  # Asymmetric transaction costs
  cost <- sum(cost_p * pmax(x - x0, 0) + cost_m * pmax(x0 - x, 0))
  
  # Adjusted portfolio after costs (pro-rata haircut)
  x_adj <- x - cost * (x / sum(x))
  
  # Turnover metrics (note: model has no turnover constraint)
  gamma        <- 0.5 * sum(abs(weight - x0 / sum(x0)))
  gamma_post   <- 0.5 * sum(abs((x_adj / sum(x_adj)) - (x0 / sum(x0))))
  gamma_dollar <- sum(abs(x - x0))
  
  # Scenario stats
  z_star <- ESG %*% matrix(weight, length(weight))
  r_star <- Ret %*% matrix(weight, length(weight))
  Ez <- mean(z_star); Er <- mean(r_star); Sr <- sd(r_star)
  
  Sol <- list(
    Portfolio = x_adj,
    Weights = weight,
    Weights_adj = x_adj / sum(x_adj),
    Turnover = gamma,
    Transcost = cost,
    Turnover_fraction_post = gamma_post,
    Turnover_dollar = gamma_dollar,
    z_star = z_star,
    r_star = r_star,
    mu_z = Ez,
    mu_r = Er,
    sigma_r = Sr,
    alpha = alpha,
    exit_code = exit,
    solver_status = status,
    objective_value = pobj
  )
  
  cat("Portfolio composition:\n")
  cat(sprintf("%0.3f ", weight), "\n")
  return(Sol)
  
  
}