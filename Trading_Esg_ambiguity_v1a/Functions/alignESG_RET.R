
model$esg_match_type <- "exact"   # your current behavior
# or
model$esg_match_type <- "nearest" # intraday-friendly


# Helper to align ESG with Returns
align_esg <- function(ret_times, esg_tbl, match_type = c("exact", "nearest")) {
  match_type <- match.arg(match_type)
  
  if (match_type == "exact") {
    # Keep only rows with exact timestamp matches
    return(esg_tbl[esg_tbl[,1] %in% ret_times, ])
  } else {
    # Nearest-time matching (e.g. daily ESG vs intraday returns)
    idx <- sapply(ret_times, function(rt) which.min(abs(esg_tbl[,1] - rt)))
    return(esg_tbl[idx, ])
  }
}

# Main ESG alignment block
if (!is.null(model$Esg) && model$Esg_type != 'none') {
  if (is.list(model$Esg)) {
    Data_Esg <- lapply(model$Esg, function(tbl) {
      align_esg(Data_Ret[,1], tbl, match_type = model$esg_match_type)
    })
    model$Data_Esg <- Data_Esg
  } else {
    Data_Esg <- align_esg(Data_Ret[,1], model$Esg, match_type = model$esg_match_type)
    model$Data_Esg <- Data_Esg
  }
}
#########################################################################################
#########################################################################################
#########################################################################################
#########################################################################################



# ===================================
# Helper: prepare ESG data
# ===================================
prepare_esg_data <- function(model, Data_Ret) {
  
  align_esg <- function(ret_times, esg_tbl, match_type = c("exact", "nearest")) {
    match_type <- match.arg(match_type)
    
    if (match_type == "exact") {
      return(esg_tbl[esg_tbl[,1] %in% ret_times, ])
    } else {
      idx <- sapply(ret_times, function(rt) which.min(abs(esg_tbl[,1] - rt)))
      return(esg_tbl[idx, ])
    }
  }
  
  if (!is.null(model$Esg) && model$Esg_type != 'none') {
    if (is.list(model$Esg)) {
      Data_Esg <- lapply(model$Esg, function(tbl) {
        align_esg(Data_Ret[,1], tbl, match_type = model$esg_match_type)
      })
    } else {
      Data_Esg <- align_esg(Data_Ret[,1], model$Esg, match_type = model$esg_match_type)
    }
    return(Data_Esg)
  } else {
    return(NULL)
  }
}


