Normalize <- function(Y, tm, tM, type = 0, ...) {
  # Extract optional arguments
  args <- list(...)
  
  I <- ncol(Y)
  T <- nrow(Y)
  
  Ym <- rep(0, I)
  YM <- rep(0, I)
  
  Yn <- matrix(0, nrow = T, ncol = I)

  if (type == 0) {
    for (i in 1:I) {
      Ym[i] <- min(Y[, i])
      YM[i] <- max(Y[, i])
      
      Yn[, i] <- tm + (Y[, i] - Ym[i]) * (tM - tm) / (YM[i] - Ym[i])
    }
  } else if (type == 1) {
    for (i in 1:I) {
      Ym[i] <- args[[1]][1]
      YM[i] <- args[[1]][2]
      
      Yn[, i] <- tm + (Y[, i] - Ym[i]) * (tM - tm) / (YM[i] - Ym[i])
    }
  }
  
  return(Yn)
}