#------------------------------------------------------------------------------ 
#                          Main Script
#------------------------------------------------------------------------------ 
# This script generates Trading Strategies with historical returns
#------------------------------------------------------------------------------ 

#====================
# Set the directory and load libraries
#====================

if (requireNamespace("rstudioapi", quietly = TRUE) && 
    rstudioapi::isAvailable()) {
  Mainfolder <- dirname(rstudioapi::getSourceEditorContext()$path)
} else {
  Mainfolder <- getwd()   # fallback to current working directory
}
setwd(Mainfolder)

dir_functions <- file.path(Mainfolder, "Functions")
file.path(dir_functions, "Source.R")

# Load libraries and user-defined functions
Source(dir_functions)

#====================
# Model Input Settings
#====================

# Initialize an empty model object with all default parameters
model <- initialize_model()

# Set the main folder path for the model
model$Mainfolder <- Mainfolder

# Set the name of the model
model$model_name <- "model"

# Set the file path for the price data
model$tick_name <- "Eurostoxx600/Prices_Eurostoxx600_clean.txt"

# ESG data files (optional; can include multiple agencies)
model$esg_name <- c(
  "Eurostoxx600/Bloomberg_ESG_score_Eurostoxx600_clean.txt",
  "Eurostoxx600/Refinitiv_ESG_score_eurostoxx600_clean.txt",
  "Eurostoxx600/TrueValue_AdjustedInsight_Eurostoxx600_clean.txt",
  "Eurostoxx600/SP_ESG_score_Eurostoxx600_clean.txt",
  "Eurostoxx600/Morningstar_ESG_score_eurostoxx600_full_adj_clean.txt"
)

# ESG aggregation type (applies only if multiple ESG sources are provided)
# Options: {"Index_Mean", "Index_MeanStd","k_sum"}
model$Esg_type <- "Index_Mean"
# provider z_coef for  model$Esg_type=="Index_MeanStd"
model$z_conf  <- 1.96;

# ESG normalization
# Options: {"crossec","time","global"}
model$Esg_normalization = "global";

# Time horizon for the analysis
model$t_start     <- "2017-06-01"           # start date
model$t_end       <- "2024-06-30"           # end date
model$time_format <- "%d-%b-%Y %H:%M:%S"    # format of the dates in the data


# Rebalancing & formation settings
model$t_hold <- 21       # rebalance frequency in trading days (e.g., 21 ≈ 1 month)
model$t_w    <- 3*255    # formation window in trading days (3 years × 255 days/year)


# Initial portfolio value
model$Xo <- 10000

# Optimization type # Available options: {'MeanVar', 'MeanVar_ESG','MeanVaR_ksum_ESG'
#                                        'MeanCVaR_ESG', 
#                                        'DROMeanCVaR', 'DROMeanCVaR_ESG'}
model$Optim_Type <- "DROMeanCVaR_ESG"  # selected optimization method



# Parameters
model$epsilons <- c(0.0005)  # Wasserstein radius for DRO
model$alphas   <- c(0.2)     # Risk-return tradeoff
model$betas    <- c(0.90)    # CVaR confidence
model$lambdas  <- c(0.02)    # ESG weight
model$kappa    <- 3          # ESG k-sum parameter


# Transaction costs (proportional, applied after portfolio optimization)
model$c_p <- 0.0002  # cost for buying assets
model$c_m <- 0.0002  # cost for selling assets


# Turnover constraint
model$toc <- 10


#====================
# Optimization Loop
#====================

# Build parameter grid
param_grid <- expand.grid(
  epsilon = model$epsilons,
  alpha   = model$alphas,
  beta    = model$betas,
  lambda  = model$lambdas
)

# Remove unnecessary iterations for CVaR-type strategies
if (model$Optim_Type %in% c("MeanCVaR","MeanCVaR_ESG","DROMeanCVaR","DROMeanCVaR_ESG")) {
  param_grid <- param_grid[!(param_grid$alpha == 0 & param_grid$lambda > 0), ]
}

results <- list()

cat(" Starting optimization loop...\n")
t_start <- Sys.time()   # global timer

for (i in seq_len(nrow(param_grid))) {
  params <- param_grid[i, ]
  
  # Assign parameters to model
  model$epsilon     <- params$epsilon
  model$alpha       <- params$alpha
  model$beta        <- params$beta
  model$lambda      <- params$lambda
  
  # Track run time per iteration
  iter_start <- Sys.time()
  
  if (model$Optim_Type %in% c("MeanCVaR","MeanVaR_ksum_ESG","MeanCVaR_ESG","DROMeanCVaR","DROMeanCVaR_ESG")) {
    
    if (!(model$alpha == 0 & model$lambda > 0)) {
      cat(sprintf(" Running CVaR strategy [iter=%d, eps=%.4f, alpha=%.2f, beta=%.2f, lambda=%.3f]... ",
                  i, model$epsilon, model$alpha, model$beta, model$lambda))
      
      model_temp <- Dynamic_Strategy(model)
      results[[i]] <- list(params=params, output=model_temp)
    }
    
  } else if (model$Optim_Type  %in% c("MeanVar","MeanVaR_ksum_ESG") ) {
    
    if (!(model$alpha == 0 & model$lambda > 0)) {
      
      cat(sprintf(" Running Mean-Var strategy [iter=%d, eps=%.4f, alpha=%.2f, lambda=%.3f]... ",
                  i, model$epsilon, model$alpha, model$lambda))
      
      model_temp <- Dynamic_Strategy(model)
      results[[i]] <- list(params=params, output=model_temp)
    }
    
  } else {
    cat("Error: Select a valid optimization type \n")
  }
  
  # Print elapsed time for this run
  iter_end <- Sys.time()
  cat(sprintf("done in %.2f secs.\n", as.numeric(difftime(iter_end, iter_start, units="secs"))))
}

# Save all results at once
save(results, file = sprintf("%s_all_results.RData", model$model_name))

# Print global timing
t_end <- Sys.time()
cat(sprintf("\n Optimization finished in %.2f minutes. Results saved.\n",
            as.numeric(difftime(t_end, t_start, units="mins"))))




