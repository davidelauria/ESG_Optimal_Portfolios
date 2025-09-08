initialize_output <- function(model){
  
  #==========================================================================
  # Load inputs 
  #==========================================================================
  Mainfolder    <- model$Mainfolder
  model_name    <- model$model_name
  
  Optim_Type    <- model$Optim_Type
  data_name     <- model$data_name
  
  Esg_type       <- model$Esg_type
  esg_filenames  <- model$esg_filenames
  esg_name       <- model$esg_name
  
  
  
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
  
  c_p           <- model$c_p
  c_m           <- model$c_m
  
  toc           <- model$toc  

  Data_Tick     <- model$Data_Tick 
  Data_Ret      <- model$Data_Ret
  Data_Esg      <- model$Data_Esg
  t_start_index <- model$t_start_index
  t_end_index   <- model$t_end_index
  
  I             <- model$I;
  
  #========================================================================== 
  #  Check inputs 
  #========================================================================== 
  if(model$Optim_Type == "MeanVaR_ksum_ESG" ){model$Esg_type='k_sum'}
  
  #========================================================================== 
  #  Create Folder  
  #========================================================================== 

  # Name of the folder where the optimal strategy will be stored
    if ( model$Optim_Type == 'MeanCVaR' ){ 
      model$model_name_full <- sprintf( '%s_%s_%0.3f_%0.2f_%g_%g', 
                                        model_name     , Optim_Type,
                                        model$alpha    , model$beta,
                                        model$t_w      , model$t_hold       )
    }else if( model$Optim_Type == 'MeanVar' ){
      model$model_name_full <- sprintf( '%s_%s_%0.3f_nan_%g_%g', 
                                        model_name     , Optim_Type,
                                        model$alpha    ,
                                        model$t_w      , model$t_hold       )  
    }else if( model$Optim_Type == 'DROMeanCVaR' ){
      model$model_name_full <- sprintf( '%s_%s_%0.3f_%0.2f_%0.4f_%g_%g', 
                                        model_name     , Optim_Type,
                                        model$alpha    , model$beta, model$epsilon,
                                        model$t_w      , model$t_hold       )  
    }else if( model$Optim_Type == 'DROMeanCVaR_ESG' ){
      model$model_name_full <- sprintf( '%s_%s_%0.3f_%0.2f_%0.4f_%g_%g', 
                                        model_name     , Optim_Type,
                                        model$alpha    , model$beta, model$epsilon,
                                        model$t_w      , model$t_hold      )  
    }else if( model$Optim_Type == 'MeanCVaR_ESG' ){
      model$model_name_full <- sprintf( '%s_%s_%0.3f_%0.2f_%g_%g', 
                                        model_name     , Optim_Type,
                                        model$alpha    , model$beta,
                                        model$t_w      , model$t_hold      )  
    }else if( model$Optim_Type == 'MeanVaR_ksum_ESG' ){
      model$model_name_full <- sprintf( '%s_%s_%0.3f_%g_%g_%g', 
                                        model_name     , Optim_Type,
                                        model$alpha    , model$kappa,
                                        model$t_w      , model$t_hold      )  
    }
    
  
  # Add esg-parameters informations
  if (!model$Esg_type=='none'){
    model$model_name_full <- sprintf('%s_%s_%0.2f',model$model_name_full,model$Esg_type,model$lambda)
  }
  
  
  # Create Folder 
  if( dir.exists( file.path(Mainfolder, 'Trading_Models', model$model_name_full) ) ){
    
    stop('The directory already exists')
    
  }else{
    #   
    dir.create( file.path(Mainfolder, 'Trading_Models',model$model_name_full ), showWarnings = TRUE)
  }

  #==========================================================================
  # Initialize OUTPUT Tables 
  #==========================================================================
  
  write.table( c(),  sprintf('%s/%s/%s/x_ar.txt', Mainfolder , 'Trading_Models', model$model_name_full ) ,
               append = FALSE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )
  
  write.table( c(),  sprintf('%s/%s/%s/x_br.txt', Mainfolder , 'Trading_Models', model$model_name_full ) ,
               append = FALSE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )
  
  write.table( c(),  sprintf('%s/%s/%s/x_bh.txt', Mainfolder , 'Trading_Models', model$model_name_full ) ,
               append = FALSE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )
  
  write.table( c(),  sprintf('%s/%s/%s/x_ew.txt', Mainfolder , 'Trading_Models', model$model_name_full ) ,
               append = FALSE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )
  
  write.table( c()  ,  sprintf('%s/%s/%s/gamma.txt',  Mainfolder, 'Trading_Models', model$model_name_full  ) ,
               append = FALSE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )
  
  write.table( c() ,  sprintf('%s/%s/%s/cost.txt',  Mainfolder,'Trading_Models',   model$model_name_full   ) ,
               append = FALSE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )
  
  write.table( c() ,  sprintf('%s/%s/%s/weights.txt',  Mainfolder,'Trading_Models',model$model_name_full   ) ,
               append = FALSE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )
  
  write.table( c()  ,  sprintf('%s/%s/%s/gamma_ew.txt',  Mainfolder, 'Trading_Models', model$model_name_full  ) ,
               append = FALSE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )
  
  write.table( c() ,  sprintf('%s/%s/%s/cost_ew.txt',  Mainfolder,'Trading_Models', model$model_name_full   ) ,
               append = FALSE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )
  
  if (!Esg_type=='none'){
    write.table( c() ,  sprintf('%s/%s/%s/esg.txt',  Mainfolder,'Trading_Models',model$model_name_full   ) ,
                 append = FALSE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )
  }
  
  #==========================================================================
  # Save Summary Files 
  #==========================================================================
  
    if ( model$Optim_Type == 'MeanCVaR' ){ 
      
      write.table( list(  t_start            = model$t_start , t_end = model$t_end    , opt_typr = Optim_Type,
                          alpha              = model$alpha   , cvar_beta = model$beta ,
                          est_t_wind         = model$t_w     , 
                          cost_p             = model$c_p     , cost_m = model$c_m,
                          lambda             = model$lambda  , esg_type = model$Esg_type, esg_file = esg_name), 
                   sprintf( '%s/%s/%s/Summary.txt', Mainfolder,'Trading_Models',model$model_name_full ), 
                   sep = ";", append = FALSE, quote = FALSE, col.names = TRUE, row.names = FALSE 
      ) 
      
    }else if( model$Optim_Type == 'MeanVar' ){
      
      write.table( list(  t_start          = model$t_start ,    t_end  = model$t_end   , opt_typr = Optim_Type  ,
                          alpha            = model$alpha   , cvar_beta = 'NaN',
                          est_t_wind       = model$t_w     ,   cost_p = model$c_p   ,    cost_m = model$c_m,
                          lambda             = model$lambda  , esg_type = model$Esg_type , esg_file = esg_name     
      ), 
      sprintf( '%s/%s/%s/Summary.txt', Mainfolder,'Trading_Models',  model$model_name_full ), 
      sep = ";", append = FALSE, quote = FALSE, col.names = TRUE, row.names = FALSE 
      ) 
    }else if( model$Optim_Type == 'DROMeanCVaR' ){
      
      write.table( list(  t_start          = model$t_start ,    t_end  = model$t_end   , opt_typr = Optim_Type  , 
                          alpha            = model$alpha   , cvar_beta = model$beta, epsilon=model$epsilon,
                          est_t_wind       =  model$t_w    ,   cost_p = model$c_p   ,    cost_m = model$c_m,
                          lambda             = model$lambda  , esg_type = model$Esg_type, esg_file = esg_name
      ), 
      sprintf( '%s/%s/%s/Summary.txt', Mainfolder,'Trading_Models',  model$model_name_full ), 
      sep = ";", append = FALSE, quote = FALSE, col.names = TRUE, row.names = FALSE 
      )     
    }else if( model$Optim_Type == 'DROMeanCVaR_ESG' ){
      
      write.table( list(  t_start          = model$t_start ,    t_end  = model$t_end   , opt_typr = Optim_Type  ,                            alpha            = model$alpha   , cvar_beta = model$beta, epsilon=model$epsilon, 
                          est_t_wind       =  model$t_w    ,   cost_p = model$c_p   ,    cost_m = model$c_m,
                          lambda             = model$lambda  , esg_type = model$Esg_type, esg_file = esg_name
      ), 
      sprintf( '%s/%s/%s/Summary.txt', Mainfolder,'Trading_Models',  model$model_name_full ), 
      sep = ";", append = FALSE, quote = FALSE, col.names = TRUE, row.names = FALSE 
      )     
    }else if( model$Optim_Type == 'MeanCVaR_ESG' ){
      
      write.table( list(  t_start          = model$t_start ,    t_end  = model$t_end   , opt_typr = Optim_Type,
                          alpha            = model$alpha   , cvar_beta = model$beta, 
                          est_t_wind       =  model$t_w    ,   cost_p = model$c_p   ,    cost_m = model$c_m,
                          lambda            = model$lambda  , esg_type = model$Esg_type, esg_file = esg_name
      ), 
      sprintf( '%s/%s/%s/Summary.txt', Mainfolder,'Trading_Models',  model$model_name_full ), 
      sep = ";", append = FALSE, quote = FALSE, col.names = TRUE, row.names = FALSE 
      )     
    }else if( model$Optim_Type == 'MeanVaR_ksum_ESG' ){
      
      write.table( list(  t_start          = model$t_start  ,  t_end  = model$t_end   , opt_typr = Optim_Type,
                          alpha            = model$alpha    ,   
                          est_t_wind       =  model$t_w     ,  cost_p = model$c_p   ,    cost_m = model$c_m,
                          lambda            = model$lambda  ,  ksum = model$kappa, esg_type = model$Esg_type, esg_file = esg_name
      ), 
      sprintf( '%s/%s/%s/Summary.txt', Mainfolder,'Trading_Models',  model$model_name_full ), 
      sep = ";", append = FALSE, quote = FALSE, col.names = TRUE, row.names = FALSE 
      )     
    }
  

  

  num_periods <- t_end_index - t_start_index +1

  ## Initialize vectors with all possible trading dates
  
  # Portfolio
  model$x              <- Data_Ret;
  model$x[ , 2:(I+1) ] <- NaN;
  
  # Portfolio after re-balancing
  model$x_ar          <- Data_Ret;  
  model$x_ar[ , 2:(I+1) ] <- NaN;
  
  # Portfolio before re-balancing
  model$x_br           <- Data_Ret;
  model$x_br[ , 2:(I+1) ] <- NaN;
  
  # Portfolio EW B&H
  model$x_bh              <- Data_Ret; 
  model$x_bh[ , 2:(I+1) ] <- NaN;
  
  # Portfolio EW dynamic
  model$x_ew              <- Data_Ret;  
  model$x_ew[ , 2:(I+1) ] <- NaN;
  
  # weights 
  model$weights         <- Data_Ret[,]; 
  model$weights[ , 2:(I+1) ] <- NaN;
  
  # Transaction costs 
  model$cost         <- Data_Ret[,1:2];
  model$cost[ , 2 ] <- NaN;
  
  # Transaction costs EW
  model$cost_ew        <- Data_Ret[,1:2];
  model$cost_ew[ , 2 ] <- NaN;
  
  # turnover
  model$gamma        <- Data_Ret[,1:2];
  model$gamma[ , 2]  <- NaN;
  
  # turnover EW
  model$gamma_ew        <- Data_Ret[,1:2];
  model$gamma_ew[ , 2 ] <- NaN;
  
  # Initialize - Initial portfolio composition
  model$x_br[  t_start_index , 2 : (I+1) ]  <- Xo / I
  model$x_bh[  t_start_index , 2 : (I+1) ]  <- Xo / I
  model$x_ew[  t_start_index , 2 : (I+1) ]  <- Xo / I
  
  # Initialize ESG portfolio values
  if (!is.null(model$Esg) && model$Esg_type != 'none') {          
    if (is.list(Data_Esg)) {
      # Multiple ESG tables
      model$x_esg <- lapply(Data_Esg, function(tbl) {
        # keep the same time window as returns
        tmp <- tbl
        tmp[, 2:(I+1)] <- NaN
        # initialize equal weights at t_start_index
        tmp[ t_start_index, 2:(I+1)] <- (1/I) * as.numeric(tbl[t_start_index, 2:(I+1)])  
        tmp  # return modified table
      })
    } else {
      # Single ESG table
      model$x_esg <- Data_Esg
      model$x_esg[, 2:(I+1)] <- NaN
      # initialize equal weights at t_start_index
      model$x_esg[t_start_index, 2:(I+1)] <- (1/I) * as.numeric(Data_Esg[t_start_index, 2:(I+1)])  
    }        
  }
  

  
 
  
  return(model)
}