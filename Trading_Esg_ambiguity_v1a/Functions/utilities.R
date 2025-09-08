# ========================
# Helper function to detect datetime format
# ========================
guess_datetime_format <- function(dates) {
  for (d in dates) {
    if (grepl("^\\d{4}-\\d{2}-\\d{2}$", d)) return("%Y-%m-%d")
    if (grepl("^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}(\\.\\d+)?$", d)) return("%Y-%m-%d %H:%M:%OS")
    if (grepl("^\\d{2}-[A-Za-z]{3}-\\d{4}$", d)) return("%d-%b-%Y")
    if (grepl("^\\d{2}-[A-Za-z]{3}-\\d{4} \\d{2}:\\d{2}:\\d{2}$", d)) return("%d-%b-%Y %H:%M:%S")
    if (grepl("^\\d{2}/\\d{2}/\\d{4}$", d)) return("%d/%m/%Y")
    if (grepl("^\\d{2}/\\d{2}/\\d{4} \\d{2}:\\d{2}:\\d{2}$", d)) return("%d/%m/%Y %H:%M:%S")
  }
  stop("Unknown datetime format")
}

# ========================
# Read Tick (price) data
# ========================
#tick_file <- sprintf("%s/Data/%s", Mainfolder, model$tick_name)
#Tick <- read.table(tick_file, header = TRUE, sep = ";", stringsAsFactors = FALSE)

# Detect date format from first few rows
#date_format <- guess_datetime_format(head(Tick[,1], 5))
#Time_tick <- as.POSIXct(strptime(Tick[, 1], format = date_format), tz = "UTC")

# Number of securities
#I <- ncol(Tick) - 1
#asset_ticker <- colnames(Tick)[-1]


convert_esg_dates <- function(esg_data) {
  if (is.null(esg_data)) return(NULL)
  
  if (is.list(esg_data)) {
    lapply(esg_data, function(tbl) {
      fmt <- guess_datetime_format(tbl[,1])
      tbl[,1] <- as.POSIXct(strptime(tbl[,1], fmt), tz = "UTC")  # overwrite first column
      tbl
    })
  } else {
    fmt <- guess_datetime_format(esg_data[,1])
    esg_data[,1] <- as.POSIXct(strptime(esg_data[,1], fmt), tz = "UTC")
    esg_data
  }
}



# Helper function: filter  data by time window
filter_data_by_time <- function(data_table, t0, t1) {
  Time_data <- data_table$Time  # assumes 'Time' column was already created
  data_table[(Time_data >= t0) & (Time_data <= t1), ]
}

safe_minmax <- function(X, axis = c("row","col","global"), eps = 1e-9) {
  axis <- match.arg(axis)
  if (axis == "global") {
    mn <- min(X, na.rm=TRUE); mx <- max(X, na.rm=TRUE)
    rng <- ifelse(abs(mx-mn) < eps, 1, mx-mn)
    return( (X - mn) / rng )
  } else if (axis == "row") {
    mn <- apply(X, 1, min, na.rm=TRUE)
    mx <- apply(X, 1, max, na.rm=TRUE)
    rng <- pmax(mx - mn, eps)
    return( (X - mn) / rng )             # mn/mx are recycled by row
  } else { # "col"
    mn <- apply(X, 2, min, na.rm=TRUE)
    mx <- apply(X, 2, max, na.rm=TRUE)
    rng <- pmax(mx - mn, eps)
    return( sweep(sweep(X, 2, mn, "-"), 2, rng, "/") )
  }
}



append_tables <- function(model, t) {
  
  base_path <- sprintf("%s/%s/%s", model$Mainfolder, "Trading_Models", model$model_name_full)
  first_time <- (t == model$t_start_index)
  
  # helper to avoid repeating arguments
  write_block <- function(x, file, append = !first_time) {
    write.table(x, file = file,
                append = append, sep = ";", dec = ".",
                row.names = FALSE, col.names = first_time)
  }
  
  #============= Add values to tables  =============
  write_block(model$x_ar[t:(t+model$t_hold-1), ], sprintf("%s/x_ar.txt", base_path))
  write_block(model$x_br[t:(t+model$t_hold-1), ], sprintf("%s/x_br.txt", base_path))
  write_block(model$x_bh[t:(t+model$t_hold-1), ], sprintf("%s/x_bh.txt", base_path))
  write_block(model$x_ew[t:(t+model$t_hold-1), ], sprintf("%s/x_ew.txt", base_path))
  
  write_block(model$gamma[t, , drop = FALSE], sprintf("%s/gamma.txt", base_path))
  write_block(model$cost[t, , drop = FALSE], sprintf("%s/cost.txt", base_path))
  write_block(model$weights[t, , drop = FALSE], sprintf("%s/weights.txt", base_path))
  write_block(model$gamma_ew[t, , drop = FALSE], sprintf("%s/gamma_ew.txt", base_path))
  write_block(model$cost_ew[t, , drop = FALSE], sprintf("%s/cost_ew.txt", base_path))
  
  #============= ESG tables =============
  if (!is.null(model$Esg) && model$Esg_type != "none") {
    if (is.list(model$x_esg)) {
      for (i in seq_along(model$x_esg)) {
        file_name <- sprintf('%s/x_esg_%d.txt', base_path, i)
        write_block(model$x_esg[[i]][t:(t + model$t_hold - 1), , drop = FALSE], file_name)
      }
    } else {
      file_name <- sprintf('%s/x_esg.txt', base_path)
      write_block(model$x_esg[t:(t + model$t_hold - 1), , drop = FALSE], file_name)
    }
  }
}


