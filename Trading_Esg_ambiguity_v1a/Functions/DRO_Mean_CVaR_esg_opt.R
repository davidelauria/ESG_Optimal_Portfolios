DRO_Mean_CVaR_esg_opt <- function(Ret, ESG, cn, alpha, beta, eps, lambda, cost_p, cost_m, x0, u, cl, cu) {
  
  #===========================================================
  #DRO-Mean-CVaR + ESG portfolio optimization with transaction costs
  #DRO - Esfahani & Kuhn style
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
  

  # Coerce inputs
  x0  <- as.matrix(x0)
  Ret <- as.matrix(Ret)
  ESG <- as.matrix(ESG)
  
  I <- ncol(Ret)
  N <- nrow(Ret)
  K <- 2L
  
  # ESG normalization by 'cn' (assumed scalar)
  ESGn <- ESG / cn
  
  # DRO coefficients
  a_k  <- c(-alpha * (1 - lambda), -alpha * (1 - lambda) - (1 - alpha) / beta)
  a2_k <- c(-lambda * alpha,        -lambda * alpha)
  b_k  <- c(1 - alpha,              (1 - alpha) * (1 - 1 / beta))
  
  # MOSEK problem
  prob <- list()
  prob$sense <- "min"

  if (!is.null(cu) && !is.null(cl)) {
    
    if( length(cu) == I){cu=rep(cu,1,I)}
    
    if(length(cl) == I){cl=rep(cl,1,I)}
    
    # Support constraints: C xi <= d   with C = [ I ; -I ], d = [cu ; cl]
    L  <- 2 * I
    C  <- rbind(diag(1, I, I), diag(-1, I, I))
    d  <- c(matrix(cu, 1, I), matrix(cl, 1, I))
    browser()
    # Variable count (for bounds sizing)
    # Order: tau(1), rho(1), x(1..I), s(1..N), gamma(1..L*K*N)
    numvar <- I + N + 2 + L * K * N
    
    # Number of constraints
    numcon = (N*K) + 2*(I*K*N) + 1
    
    # --------- Build A (sparse) ----------
    ## A) b_k*tau + a_k <x, xi> + gamma_ik^T (d - C xi) - s <= 0  (for each scenario, k)
    # Block1: tau
    subi_1 <- 1:(N * K)
    subj_1 <- matrix(1, 1, N * K)
    cof_1  <- c(b_k[1] * matrix(1, 1, N), b_k[2] * matrix(1, 1, N))
    
    # Block2: a_k <x, xi>  (xi = scenario rows of Ret, ESGn)
    subi_2 <- matrix(t(matrix(rep(1:(K * N), I), nrow = K * N)), K * N * I, 1)
    subj_2 <- rep(3:(I + 2), K * N)
    cof_2  <- c()
    for (j in 1:K) {
      temp <- matrix(t(Ret * a_k[j]),  1, I * N) +
        matrix(t(ESGn * a2_k[j]), 1, I * N)
      cof_2 <- c(cof_2, temp)
    }
    
    # Block2b: gamma_ik * (d - C xi)
    ncol <- 2 + I + N  # variables before gamma
    subi_2b <- matrix(t(matrix(rep(1:(N * K), L), nrow = N * K)), nrow = 1)
    subj_2b <- ncol + 1:(N * K * L)
    # shape(d - C %*% t(Ret)) = (L x N); vectorize consistently with subi_2b
    cof_2b <- rep(matrix(d - C %*% t(Ret), N * L, 1), K)  # replicate over k
    
    # Block3: -s
    subi_3 <- 1:(K * N)
    subj_3 <- rep(1:N, K) + (I + 2)
    cof_3  <- -1 * matrix(1, 1, K * N)
    
    # Stack A part A
    subi_A <- c(subi_1, subi_2, subi_2b, subi_3)
    subj_A <- c(subj_1, subj_2, subj_2b, subj_3)
    cof_A  <- c(cof_1,  cof_2,  cof_2b,  cof_3)
    
    ## B) -C' * gamma_ik + a_k * x - rho <= 0  (for each i, k, n)
    # Block1: -rho
    subi_1 <- (1:(I * K * N)) + (K * N)
    subj_1 <- 2 * matrix(1, 1, I * K * N)
    cof_1  <- -1 * matrix(1, 1, I * K * N)
    
    # Block2: a_k * x
    subi_2 <- (1:(I * K * N)) + (K * N)
    subj_2 <- rep((1:I) + 2, K * N)
    cof_2  <- matrix(t(matrix(a_k, K, I * N)), 1, K * I * N)
    
    # Block3: -C' * gamma_ik
    r1 <- matrix(t(matrix(1:(I * N), I * N, L)), 1, I * N * L)
    c1 <- matrix((matrix(rep(1:L, I), I * L, N)) +
                   t(matrix(seq(0, L * (N - 1), L), N, I * L)), I * L * N, 1)
    subi_3 <- c()
    subj_3 <- c()
    for (k in 1:K) {
      subi_3 <- c(subi_3, r1 + (I * N) * (k - 1))
      subj_3 <- c(subj_3, c1 + (L * N) * (k - 1))
    }
    subi_3 <- subi_3 + (N * K)
    subj_3 <- subj_3 + (2 + I + N)
    cof_3  <- rep(matrix(-C, 1, L * I), N * K)
    
    subi_B <- c(subi_1, subi_2, subi_3)
    subj_B <- c(subj_1, subj_2, subj_3)
    cof_B  <- c(cof_1,  cof_2,  cof_3)
    
    ## C) -C' * gamma_ik + a_k * x + rho >= 0   (i.e., reverse sign on -rho)
    subi_C <- c(subi_1, subi_2, subi_3) + (I * N * K)
    subj_C <- c(subj_1, subj_2, subj_3)
    cof_C  <- c(-cof_1,  cof_2,  cof_3)
    
    ## D) Sum of weights = 1
    subi_D <- rep(1 + N * K + 2 * I * K * N, I)
    subj_D <- 3:(I + 2)
    cof_D  <- matrix(1, 1, I)
    
    # Final A
    prob$A <- sparseMatrix(
      i = c(subi_A, subi_B, subi_C, subi_D),
      j = c(subj_A, subj_B, subj_C, subj_D),
      x = c(cof_A,  cof_B,  cof_C,  cof_D)
    )
    
    # Bounds on constraints
    blc <- c(
      -Inf * matrix(1, 1, N * K),     # A
      -Inf * matrix(1, 1, N * I * K), # B
      0    * matrix(1, 1, N * I * K), # C
      1                                # D: equality
    )
    buc <- c(
      0    * matrix(1, 1, N * K),     # A
      0    * matrix(1, 1, N * I * K), # B
      Inf  * matrix(1, 1, N * I * K), # C
      1                                # D
    )
    prob$bc <- rbind(blc = blc, buc = buc)
    
    # Variable bounds
    blx <- -Inf * matrix(1, 1, numvar)
    bux <-  Inf * matrix(1, 1, numvar)
    blx[3:(2 + I)] <- 0     # no shorting
    bux[3:(2 + I)] <- 1
    blx[(2 + I + N + 1):(2 + I + N + L * N * K)] <- 0  # gamma >= 0
    prob$bx <- rbind(blx = blx, bux = bux)
    
    # Objective: min 0*tau + eps*rho + 0'x + (1/N) 1's + 0'gamma
    prob$c <- c(0, eps, matrix(0, 1, I), (1 / N) * matrix(1, 1, N), matrix(0, 1, L * K * N))

  } else {
    # No support constraints
    numvar <- I + N + 2
    
    # --- A ---
    subi_1 <- 1:(N * K)
    subj_1 <- matrix(1, 1, N * K)
    cof_1  <- c(b_k[1] * matrix(1, 1, N), b_k[2] * matrix(1, 1, N))
    
    subi_2 <- matrix(t(matrix(rep(1:(K * N), I), nrow = K * N)), K * N * I, 1)
    subj_2 <- rep(3:(I + 2), K * N)
    cof_2  <- c()
    for (j in 1:K) {
      temp <- matrix(t(Ret * a_k[j]), 1, I * N) + matrix(t(ESGn * a2_k[j]), 1, I * N)
      cof_2 <- c(cof_2, temp)
    }
    
    subi_3 <- 1:(K * N)
    subj_3 <- rep(1:N, K) + (I + 2)
    cof_3  <- -1 * matrix(1, 1, K * N)
    
    subi_A <- c(subi_1, subi_2, subi_3)
    subj_A <- c(subj_1,  subj_2, subj_3)
    cof_A  <- c(cof_1,   cof_2,  cof_3)
    
    # --- B ---
    subi_1 <- (1:(2 * K * I)) + (K * N)
    subj_1 <- 2 * matrix(1, 1, 2 * I * K)
    cof_1  <- c(-1 * matrix(1, 1, I * K), 1 * matrix(1, 1, I * K)) # -rho and +rho
    
    subi_2 <- (1:(2 * K * I)) + (K * N)
    subj_2 <- rep((1:I) + 2, 2 * K)
    cof_2  <- rep(matrix(t(matrix(a_k, K, I)), 1, K * I), K)
    
    subi_B <- c(subi_1, subi_2)
    subj_B <- c(subj_1, subj_2)
    cof_B  <- c(cof_1,  cof_2)
    
    # --- C (sum w = 1) ---
    subi_C <- rep(1 + N * K + 2 * I * K, I)
    subj_C <- 3:(I + 2)
    cof_C  <- matrix(1, 1, I)

    prob$A <- sparseMatrix(
      i = c(subi_A, subi_B, subi_C),
      j = c(subj_A, subj_B, subj_C),
      x = c(cof_A,  cof_B,  cof_C)
    )
    
    blc <- c(-Inf * matrix(1, 1, (N + I) * K),
             0  * matrix(1, 1, I * K),
             1)
    buc <- c(0  * matrix(1, 1, (N + I) * K),
             Inf * matrix(1, 1, I * K),
             1)
    prob$bc <- rbind(blc = blc, buc = buc)
    
    blx <- -Inf * matrix(1, 1, numvar)
    bux <-  Inf * matrix(1, 1, numvar)
    blx[3:(2 + I)] <- 0
    bux[3:(2 + I)] <- 1
    
    prob$bx <- rbind(blx = blx, bux = bux)
    
    prob$c <- c(0, eps, matrix(0, 1, I), (1 / N) * matrix(1, 1, N))
  }
  
  # ---------- Solve ----------
  r <- mosek(prob, list(verbose = 1))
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
