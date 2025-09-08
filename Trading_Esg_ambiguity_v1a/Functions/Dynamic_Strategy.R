Dynamic_Strategy <- function( model  ){
  
  start_time <- Sys.time()
  #==========================================================================
  # Load inputs 
  #==========================================================================
  Mainfolder    <- model$Mainfolder
  model_name    <- model$model_name
  
  Optim_Type    <- model$Optim_Type
  data_name     <- model$data_name
  
  Esg_type          <- model$Esg_type
  esg_name          <- model$esg_name
  Esg_normalization <- model$Esg_normalization
  #z_conf            <- model$z_conf
  time_format   <- model$time_format 
  t_start       <- model$t_start
  t_end         <- model$t_end 
  t_hold        <- model$t_hold
  Xo            <- model$Xo

  t_w           <- model$t_w

  lambda        <- model$lambda
  alpha         <- model$alpha
  beta          <- model$beta
  epsilon       <- model$epsilon
  kappa         <- model$kappa
  DRO_c         <- model$DRO_c 
  
  c_p           <- model$c_p
  c_m           <- model$c_m
  
  toc           <- model$toc
  #==========================================================================
  # Output  
  #==========================================================================
  # X_adj   => portfolio value before rebalancing 
  
  # model$x_ar   => portfolio value after rebalancing
  
  # model$gamma   => portfolio turnover
  
  # model$costs   => transaction model$costs
  
  # model$weights => model$weights of the portfolio optimization

  if (t_hold <= 0) {
    stop("Invalid value: t_hold must be at least 1.")
  }
  if (t_w <= 0) {
    stop("Invalid value: t_w must be at least 1.")
  }
  
  #==========================================================================
  # Load Data Set  
  #==========================================================================

  # ========================
  # Read Tick (price) data
  # ========================
  tick_file <- sprintf("%s/Data/%s", Mainfolder, model$tick_name)
  Tick <- read.table(tick_file, header = TRUE, sep = ";", stringsAsFactors = FALSE)
  
  # Detect date format from first few rows
  date_format <- guess_datetime_format(head(Tick[,1], 5))
  Time_tick   <- as.POSIXct(strptime(Tick[, 1], format = date_format), tz = "UTC")
  Tick[,1]    <- Time_tick
  
  # Number of securities
  I <- ncol(Tick) - 1
  model$I <- I;
  asset_ticker <- colnames(Tick)[-1]

  # ========================
  # Read ESG data (optional)
  # ========================
  if (!is.null(model$Esg_type) && model$Esg_type != 'none'){
    
    if (model$Esg_type %in% c("Index_Mean", "Index_MeanStd") || model$Optim_Type == "MeanVaR_ksum_ESG") {
      esg_filenames <- model$esg_name
      model$Esg <- list()
      for (i in seq_along(esg_filenames)) {
        model$Esg[[i]] <- read.table(
          sprintf('%s/Data/%s', Mainfolder, esg_filenames[i]),
          header = TRUE, sep = ";", stringsAsFactors = FALSE
        )
      }
    } else {
      model$Esg <- read.table(
        sprintf('%s/Data/%s', Mainfolder, model$esg_name),
        header = TRUE, sep = ";", stringsAsFactors = FALSE
      )
    }
    
    # Convert ESG dates to POSIXct in UTC
    model$Esg <- convert_esg_dates(model$Esg)
  }
  

  #==========================================================================
  # Initialize the Model
  #==========================================================================


  # Convert string to dates
  t_start <- strptime( t_start  ,  "%Y-%m-%d");
  t_end   <- strptime( t_end    ,  "%Y-%m-%d");

  # Starting date of simulation: Nearest Time_tick >= t_start
  t_start_1 <- min(Time_tick[Time_tick >= t_start])
  
  # Ending date of simulation: Nearest Time_tick <= t_end - t_hold (in seconds)
  t_end_1 <- max(Time_tick[Time_tick <= t_end - t_hold*24*60*60])

  # First date of the estimation period:  !!!t_w in days!!!
  t_0_idx    <- tail( which( Time_tick  <= t_start_1) ,1 ) - t_w ;
  t_0        <- Time_tick[t_0_idx];
  model$t0   <- t_0;

  
  # Last Date
  t_1_idx    <- tail( which( Time_tick  <= t_end ),1  )
  t_1        <- Time_tick[t_1_idx];
  model$t1   <- t_1;
  
  # Extract Prices in the selected period [ t_start , t_end ]
  Data_Tick       <- Tick[ (Time_tick  >= t_0 ) & (Time_tick  <= t_1 ) ,  ];
  model$Data_Tick <- Data_Tick;
  
  ## Number of data points (in time).
  nT     <- dim( Data_Tick )[1]
  
  # Compute Returns
  Data_Ret           <- ( Data_Tick[ 2 : nT , 2 : (I+1) ] - Data_Tick[ 1:(nT-1), 2 : (I+1) ] ) / Data_Tick[ 1: (nT-1) , 2 : (I+1) ];
  Data_Ret           <- cbind( Data_Tick[ 2 : dim( Data_Tick )[1], 1 ] , Data_Ret );
  colnames(Data_Ret) <-  c('Dates',asset_ticker)
  model$Data_Ret <- Data_Ret;

  if (!is.null(model$Esg) && model$Esg_type != 'none') {
    if (is.list(model$Esg)) {
      Data_Esg <- lapply(model$Esg, function(tbl) {
        tbl[tbl[,1] %in% Data_Ret[,1], ]
      })
      model$Data_Esg <- Data_Esg
    } else {
      Data_Esg <- model$Esg[model$Esg[,1] %in% Data_Ret[,1], ]
      model$Data_Esg <- Data_Esg
    }
  }
  
  
  # Vector of extracted time
  Time       <- Data_Ret[,1];
  model$Time <- Time
  
  # Set initial date index
  t_start_index       <- which.min(abs(Time - t_start_1))
  model$t_start_index <- t_start_index
  
  # Set final date index
  t_end_index  <- which.min(abs(Time - t_end_1))
  model$t_end_index <- t_end_index

  # Set number of periods
  num_periods <- t_end_index - t_start_index +1
  
  # Initialize Models folder and files
  model <- initialize_output(model)
  
  
  #==========================================================================
  # Time loop
  #==========================================================================
  
  # Set starting time index
  t <- t_start_index

  while ( t <= ( t_end_index) ){
    
    # ============= Print information of current ( at t) optimization 
    cat( sprintf( 'Model: %s \n' ,model$model_name_full)  )
    cat( sprintf( 'Stage: #%g \n' , t - t_w + 1 )  )
    cat( sprintf( 'Time: %s \n' , Time[t] ) )
    cat( sprintf( 'Portfolio Value: $%g \n'       , sum(model$x_br[t,2:(I+1)]) ) )
    cat( sprintf( 'EW Portfolio Value: $%g \n'    , sum(model$x_ew[t,2:(I+1)]) ) )
    cat( sprintf( 'BH Portfolio Value: $%g \n \n' , sum(model$x_bh[t,2:(I+1)]) ) )
    
    
    
    # ============= Select reuturns in [t - t_w , t ]
    Ret_t  <- Data_Ret[ (t - t_w + 1) : t , ]
    
    # ============= Select and Normalize ESG scores in [t - t_w , t ]
    if (!is.null(model$Esg) && model$Esg_type != 'none') {
      
      # confidence level multiplier (default: 95%)
      model$z_conf <- ifelse(!is.null(model$Esg_z), model$Esg_z, 1.96)
      
      if (model$Esg_type == 'Index_Mean') {
        
        Esg_t    <- matrix(0, nrow = t_w, ncol = I)
        Esg_temp <- list()
        
        for (i in seq_along(esg_filenames)) {
          # Extract ESG window
          Esg_temp[[i]] <- Data_Esg[[i]][(t - t_w + 1):t, 2:(I+1)]
          
          # Normalize to [0,1] according to chosen scheme
          if (model$Esg_normalization == "crossec") {
            Esg_temp[[i]] <- safe_minmax(Esg_temp[[i]], axis = "row")
          } else if (model$Esg_normalization == "time") {
            Esg_temp[[i]] <- safe_minmax(Esg_temp[[i]], axis = "col")
          } else if (model$Esg_normalization == "global") {
            Esg_temp[[i]] <- safe_minmax(Esg_temp[[i]], axis = "global")
          }
          
          Esg_t <- Esg_t + Esg_temp[[i]]
        }
        Esg_t <- Esg_t / length(esg_filenames)
        
        stopifnot(dim(Esg_t)[2] == I)
        
      } else if (model$Esg_type == 'Index_MeanStd') {
        
        Esg_t1   <- matrix(0, nrow = t_w, ncol = I)
        Esg_temp <- list()
        
        for (i in seq_along(esg_filenames)) {
          Esg_temp[[i]] <- Data_Esg[[i]][(t - t_w + 1):t, 2:(I+1)]
          
          if (model$Esg_normalization == "crossec") {
            Esg_temp[[i]] <- safe_minmax(Esg_temp[[i]], axis = "row")
          } else if (model$Esg_normalization == "time") {
            Esg_temp[[i]] <- safe_minmax(Esg_temp[[i]], axis = "col")
          } else if (model$Esg_normalization == "global") {
            Esg_temp[[i]] <- safe_minmax(Esg_temp[[i]], axis = "global")
          }
          
          Esg_t1 <- Esg_t1 + Esg_temp[[i]]
        }
        Esg_t1 <- Esg_t1 / length(esg_filenames)
        
        # Standard deviation across datasets
        ESG_std <- matrix(0, nrow = t_w, ncol = I)
        for (i in seq_along(esg_filenames)) {
          ESG_std <- ESG_std + (Esg_temp[[i]] - Esg_t1)^2
        }
        ESG_std <- sqrt(ESG_std / length(esg_filenames))
        
        # Lower bound adjustment and re-normalization
        Esg_l_t <- Esg_t1 - z_conf * ESG_std
        Esg_t   <- safe_minmax(Esg_l_t, axis = "row")
        
        stopifnot(dim(Esg_t)[2] == I)
        
      } else if (model$Optim_Type == 'MeanVaR_ksum_ESG') {
        
        # Different shape: one row per ESG dataset, instead of time window
        Esg_t    <- matrix(0, nrow = length(esg_filenames), ncol = I)
        Esg_temp <- list()
        
        for (i in seq_along(esg_filenames)) {
          # Take only current time row
          v <- as.numeric(Data_Esg[[i]][t, 2:(I+1)])
          
          # Normalize across assets (row-level)
          Esg_temp[[i]] <- safe_minmax(matrix(v, nrow = 1), axis = "row")
          
          Esg_t[i, ] <- Esg_temp[[i]]
        }
        
        stopifnot(dim(Esg_t)[2] == I)
        
      } else {
        # Single ESG dataset (not a list)
        if (is.list(Data_Esg)) {
          stop("Unexpected list type in ESG data for this branch.")
        }
        
        Esg_t <- Data_Esg[(t - t_w + 1):t, 2:(I+1)]
        Esg_t <- safe_minmax(Esg_t, axis = "global")  # default global normalization
        
        stopifnot(dim(Esg_t)[2] == I)
      }
    }
    
    # ============= Use historical returns  =============
    # ============= Use historical returns  =============
    Fan_t <- Ret_t[, 2:(I+1)]   # shape: t_w × I
    
    # Initial portfolio at time t
    x0_t <- model$x_br[t, 2:(I+1)]   # vector of length I
    
    # Dimension checks
    stopifnot(ncol(Fan_t) == I, length(x0_t) == I)
    if (exists("Esg_t")) stopifnot(ncol(Esg_t) == I)
    
    # ============= Portfolio Optimization ==============
    if (model$Optim_Type == 'MeanVar_ESG') {
      
      OP_t <- Mean_Variance_esg_opt(
        Fan_t, Esg_t, x0_t, 0, alpha, lambda, c_p, c_m, toc
      )
      
    } else if (model$Optim_Type == 'MeanCVaR') {
      
      OP_t <- Mean_CVaR_opt_v3(
        Fan_t, alpha, beta, c_p, c_m, x0_t, toc
      )
      
    } else if (model$Optim_Type == 'MeanCVaR_ESG') {
      
      OP_t <- Mean_CVaR_esg_opt(
        Fan_t, Esg_t, 1, alpha, beta, lambda, c_p, c_m, x0_t, toc
      )
      
    } else if (model$Optim_Type == 'DROMeanCVaR') {
      
      OP_t <- DRO_Mean_CVaR_opt(
        Fan_t, alpha, 1 - beta, epsilon, c_p, c_m, x0_t, c(), DRO_c[1], DRO_c[2]
      )
      
    } else if (model$Optim_Type == 'DROMeanCVaR_ESG') {

      OP_t <- DRO_Mean_CVaR_esg_opt(
        Fan_t, Esg_t, 1, alpha, 1 - beta, epsilon, lambda, c_p, c_m, x0_t, c(), DRO_c[1], DRO_c[2]
      )
      
    } else if (model$Optim_Type == 'MeanVaR_ksum_ESG') {
      
      OP_t <- Mean_Variance_ksum_esg_opt(
        Fan_t, Esg_t, x0_t, 0, alpha, lambda, c_p, c_m, toc, kappa
      )
      
    } else {
      stop(paste("Unknown optimization type:", model$Optim_Type))
    }
    
    #B ============= Update Optimal portfolio variables  =============
    if (!anyNA(OP_t$Portfolio)) {
      model$x_ar[t, 2:(I+1)]    <- OP_t$Portfolio
      model$weights[t, 2:(I+1)] <- OP_t$Weights_adj
      model$gamma[t, 2]         <- OP_t$Turnover
      model$cost[t, 2]          <- OP_t$Transcost
    } else {
      warning(sprintf("Step %d: optimizer FAILED, reusing last portfolio", t))
      model$x_ar[t, 2:(I+1)]    <- model$x_ar[t-1, 2:(I+1)]
      model$weights[t, 2:(I+1)] <- model$weights[t-1, 2:(I+1)]
      model$gamma[t, 2]         <- model$gamma[t-1, 2]
      model$cost[t, 2]          <- model$cost[t-1, 2]
    }
    
    #C ============= Update Equally Weighted portfolio values  =============
    EW_t                     <-
      EquallyWeighted(model$x_ew[t, 2:(I + 1)] , 0, rep(c_p , 1, I))
    
    model$x_ew_reb           <- EW_t[[1]]
    model$gamma_ew[t , 2]  <- EW_t[[3]]
    model$cost_ew[t , 2]  <- EW_t[[4]]
    
    #F ============= Next period  portfolios values  =============
    # cap holding window if near dataset end
    end_t <- min(t + t_hold, nrow(Data_Ret))
    
    if (t_hold > 1) {
      cumret_t <- apply(rbind(rep(1, I), 1 + Data_Ret[(t + 1):(end_t - 1), 2:(I +
                                                                                1)]),
                        2, cumprod)
      w_t <-
        t(replicate(nrow(cumret_t), unlist(model$x_ar[t, 2:(I + 1)])))
      model$x_ar[t:(end_t - 1), 2:(I + 1)] <- cumret_t * w_t
    }
    
    # Buy & Hold benchmark
    model$x_bh[(t + 1):end_t, 2:(I + 1)] <- apply(1 + Data_Ret[(t + 1):end_t, 2:(I +
                                                                                   1)], 2, cumprod) * t(replicate(end_t - t, unlist(model$x_bh[t, 2:(I + 1)])))
    
    # Rebalanced benchmarks
    model$x_br[(t + 1):end_t, 2:(I + 1)] <- apply(1 + Data_Ret[(t + 1):end_t, 2:(I +
                                                                                   1)], 2, cumprod) * t(replicate(end_t - t, unlist(model$x_ar[t, 2:(I + 1)])))
    
    model$x_ew[(t + 1):end_t, 2:(I + 1)] <- apply(1 + Data_Ret[(t + 1):end_t, 2:(I +
                                                                                   1)], 2, cumprod) * t(replicate(end_t - t, unlist(model$x_ew_reb)))
    
    #E ============= Esg values  =============
    
    if (!is.null(model$Esg) && model$Esg_type != 'none') {
      
      if (is.list(Data_Esg)) {
        for (i in seq_along(Data_Esg)) {
          tbl <- Data_Esg[[i]]
          # weights replicated across holding period
          Weights_t <- matrix(
            unlist(model$weights[t, 2:(I + 1)]),
            nrow = t_hold,
            ncol = I,
            byrow = TRUE
          )
          
          
          esg_slice = as.matrix(tbl[t:(t + t_hold - 1), 2:(I + 1)])
          
          model$x_esg[[i]][t:(t + t_hold - 1), 2:(I + 1)] <- esg_slice * Weights_t
        }
        
      }else{
        
        esg_slice <- Data_Esg[t:(t + t_hold - 1), 2:(I + 1)]
        # weights replicated across holding period
        Weights_t <- matrix(
          unlist(model$weights[t, 2:(I + 1)]),
          nrow = t_hold,
          ncol = I,
          byrow = TRUE
        )
        model$x_esg[t:(t + t_hold - 1), 2:(I + 1)] <- esg_slice * Weights_t
        
      }
      
    }
    
    append_tables(model, t)
    
    #G ============= Move in time  ============
    t <- t + t_hold
  }
  
  end_time <- Sys.time()
  computational_time =end_time - start_time
  

  #==========================================================================
  # Store Results 
  #==========================================================================

  
  computational_time <- end_time - start_time
  write.table(  list( computational_time ),sprintf('%s/%s/%s/computational_time.txt',  Mainfolder, 'Trading_Models',  model_name_full   ) ,
               append = FALSE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE)
  
  return( model)
  
} 

