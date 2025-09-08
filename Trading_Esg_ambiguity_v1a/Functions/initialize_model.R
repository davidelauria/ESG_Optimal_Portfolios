# Function to create an empty model object with all parameters
initialize_model <- function() {
  model <- list(
    # Folder and model info
    Mainfolder   = NULL,
    model_name   = NULL,
    
    # Optimization and data
    Optim_Type   = NULL,
    data_name    = NULL,
    
    # ESG info
    Esg_type     = NULL,
    esg_name     = NULL,
    
    # Time settings
    time_format  = NULL,
    t_start      = NULL,
    t_end        = NULL,
    t_hold       = NULL,
    Xo           = NULL,
    t_w          = NULL,
    
    # Optimization parameters
    lambda       = NULL,
    alpha        = NULL,
    beta         = NULL,
    epsilon      = NULL,
    kappa        = NULL,
    DRO_c        = NULL,
    
    # Costs
    c_p          = NULL,
    c_m          = NULL,
    
    # Misc
    toc          = NULL
  )
  
  return(model)
}


