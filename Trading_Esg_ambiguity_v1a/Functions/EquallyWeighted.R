EquallyWeighted <- function(
   x0,         # Initial holdings 
    w,          # Initial cash holding
    c          # Linear part of transaction cost
    )
{
  weigths <- rep( 1 , length(x0) )/length(x0);
  x <- weigths*sum(x0);

  # adjust portfolio by adding transaction costs
  
  cost     <- sum( c * abs( x - x0 ) ) 
  
  x_adj    <-   x - cost*( x / (sum(x) ) )
  # Turnover
  #gamma =  sum( abs( x0 - x_adj ) ) / sum( abs( x_adj ) ) ;
  gamma =  sum( abs( weigths - x0/sum(x0)  ) ) /2 ;
  
  Sol     <- list( Portfolio = x_adj , Weights = weigths , Turnover = gamma , Transcost = cost )
  return( Sol )              
  
}
