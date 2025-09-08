Table_Print = function( Table , model, t , model_name, table_name ){

  # model$dir_name
  # model$model_name_full
  # model$t_w
  
  #t1 <- ( t - model$t_w + 1 );

  #---------------------------------------------------------------------------
  # Print Table in .txt file  
  #---------------------------------------------------------------------------
  
  if (t == 1){ 
    
    table_temp <- cbind( as.character( model$Time[t] ) , Table )
    
    colnames( table_temp )[1] <- 'date'
    
    write.table( table_temp  , sprintf('%s/%s/%s/%s.txt', model$Mainfolder, 'Fan_Models', model_name, table_name ) ,
                 append = FALSE, sep = ";", dec = ".", row.names = TRUE, col.names = TRUE )
  }else{
    
    table_temp <- cbind( as.character(model$Time[t]) , Table )
    
    write.table( table_temp ,  sprintf('%s/%s/%s/%s.txt', model$Mainfolder , 'Fan_Models', model_name, table_name ) ,
                 append = TRUE, sep = ";", dec = ".",row.names = TRUE, col.names = FALSE )
  }
  
  

  
}