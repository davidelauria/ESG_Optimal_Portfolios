Mean_CVaR_esg_opt <- function(Ret, ESG, cn, alpha, beta, lambda, cost_p, cost_m, x0, u) {
  #===========================================================
  # Mean-CVaR + ESG portfolio optimization with transaction costs
  #===========================================================
  # Inputs:
  # Ret     - TxI matrix of asset return scenarios
  # ESG     - TxI matrix of ESG scores per scenario
  # cn      - (unused) reserved for constraints
  # alpha   - weight of mean/ESG term in objective [0,1]
  # beta    - CVaR quantile level (e.g., 0.95)
  # lambda  - ESG vs return trade-off inside alpha
  # cost_p  - per-unit buy transaction cost
  # cost_m  - per-unit sell transaction cost
  # x0      - initial dollar positions
  # u       - turnover upper bound
  #
  # Output: List with portfolio, weights, turnover, costs, and stats
  #===========================================================
  
  library(Matrix)  # required for sparse formulation
  
  # Problem dimensions
  I <- ncol(Ret)  # number of assets
  S <- nrow(Ret)  # number of scenarios
  
  # Means
  mu   <- colMeans(Ret)
  mu_z <- colMeans(ESG)
  
  # Ensure matrices
  Ret <- as.matrix(Ret)
  ESG <- as.matrix(ESG)
  x0  <- as.matrix(x0)
  
  #===========================================================
  # Build sparse constraint matrix
  #===========================================================
  # Variable ordering:
  # 1) t        (CVaR threshold variable) length 1
  # 2) z_s      (excess loss variables) length S
  # 3) w_i      (portfolio weights) length I
  # 4) y_i      (trade variables for abs value) length I
  
  # A_1: CVaR constraints per scenario
  #   -t - z_s - r_s^T w <= 0
  A_1 <- cbind(
    -Matrix(1, nrow = S, ncol = 1),       # -t
    -Diagonal(S, 1.0),                    # -z_s
    -(Ret),                               # -R * w
    Matrix(0, nrow = S, ncol = I)         # no y_i
  )
  
  # A_2: Fully invested sum(w) = 1
  A_2 <- cbind(
    Matrix(0, 1, S + 1),                  # no t, no z_s
    Matrix(1, 1, I),                      # sum w_i
    Matrix(0, 1, I)                       # no y_i
  )
  
  # A_3: y_i >= w_i - w0_i
  A_3 <- cbind(
    Matrix(0, I, S + 1),                  # no t, no z_s
    -Diagonal(I, 1.0),                    # -w_i
    Diagonal(I, 1.0)                      # +y_i
  )
  
  # A_4: y_i >= -(w_i - w0_i)
  A_4 <- cbind(
    Matrix(0, I, S + 1),                  # no t, no z_s
    Diagonal(I, 1.0),                     # +w_i
    Diagonal(I, 1.0)                      # +y_i
  )
  
  # A_5: Turnover sum(y_i) <= u
  A_5 <- cbind(
    Matrix(0, 1, S + 1),                  # no t, no z_s
    Matrix(0, 1, I),                      # no w_i
    Matrix(1, 1, I)                       # sum y_i
  )
  
  # Stack into A
  A <- rbind(A_1, A_2, A_3, A_4, A_5)
  A <- as(A, "sparseMatrix")
  
  #===========================================================
  # Constraint bounds
  #===========================================================
  buc <- c(
    rep(0, S),                   # CVaR constraints
    1,                           # sum w_i = 1
    rep(Inf, I),                 # y_i >= w_i - w0_i
    rep(Inf, I),                 # y_i >= -(w_i - w0_i)
    u                            # turnover upper bound
  )
  
  blc <- c(
    rep(-Inf, S),                # CVaR constraints lower bound
    1,                           # sum w_i = 1
    -x0 / sum(x0),               # w_i - w0_i >= ...
    x0 / sum(x0),                # -(w_i - w0_i) >= ...
    0                            # turnover >= 0
  )
  
  #===========================================================
  # Variable bounds
  #===========================================================
  blx <- c(
    -Inf,                        # t
    rep(0, S),                   # z_s >= 0
    rep(0, I),                   # w_i >= 0 (no short selling)
    rep(0, I)                    # y_i >= 0
  )
  
  bux <- c(
    Inf,                         # t
    rep(Inf, S),                 
    rep(Inf, I),                 
    rep(Inf, I)
  )
  
  #===========================================================
  # Objective coefficients
  #===========================================================
  # Maximize alpha*(returns & ESG) - (1-alpha)*CVaR
  # But since MOSEK minimizes, signs are flipped
  E <- -alpha * (1 - lambda) * mu - alpha * lambda * mu_z
  
  prob <- list()
  prob$sense <- "min"
  prob$A <- A
  prob$bc <- rbind(blc = blc, buc = buc)
  prob$bx <- rbind(blx = blx, bux = bux)
  
  prob$c <- c(
    (1 - alpha),                           # t coefficient
    rep((1 - alpha) / ((1 - beta) * S), S),# z_s coefficient
    E,                                     # w_i coefficient
    rep(0, I)                              # y_i coefficient
  )
  
  #===========================================================
  # Solve
  #===========================================================
  r <- mosek(prob, list(verbose = 1))
  exit <- r$response$code
  
  #===========================================================
  # Extract solution
  #===========================================================
  weight <- r$sol$bas$xx[(S + 2):(S + 1 + I)]
  x <- weight * sum(x0)
  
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
