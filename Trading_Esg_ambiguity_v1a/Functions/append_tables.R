append_tables <- function(model,t) {

#============= Add values to tables  =============
write.table( list( model$x[ t : (t+t_hold-1 ),  ] )  ,  sprintf('%s/%s/%s/x.txt', model$Mainfolder , 'Trading_Models', model$model_name_full ) ,
             append = TRUE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE)

write.table( list( model$x_br[ (t+1): (t+t_hold ),] )  ,  sprintf('%s/%s/%s/model$x_br.txt', model$Mainfolder , 'Trading_Models', model$model_name_full ) ,
             append = TRUE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )

write.table( list( model$x_bh[ (t+1) : (t+t_hold ),  ] )  ,  sprintf('%s/%s/%s/model$x_bh.txt', Mainfolder, 'Trading_Models' , model$model_name_full ) ,
             append = TRUE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )

write.table( list( model$x_ew[ (t+1) : (t+t_hold ), ] )  ,  sprintf('%s/%s/%s/model$x_ew.txt', Mainfolder, 'Trading_Models' , model$model_name_full ) ,
             append = TRUE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )

# write.table( list( x_mk[ (t+1) : (t+t_hold ), ] )  ,  sprintf('%s/%s/%s/x_mk.txt', Mainfolder, 'Trading_Models' , model$model_name_full ) ,
#              append = TRUE, sep = ";", dec = ".", row.names = FALSE, col.names = FALSE )

write.table( list( model$gamma[ t,  ] ) ,  sprintf('%s/%s/%s/model$gamma.txt',  Mainfolder, 'Trading_Models',  model$model_name_full  ) ,
             append = TRUE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )

write.table( list( model$cost[ t, ]  ) ,  sprintf('%s/%s/%s/model$cost.txt',  Mainfolder, 'Trading_Models',  model$model_name_full   ) ,
             append = TRUE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )

write.table(  list( model$weights[ t,] ),  sprintf('%s/%s/%s/model$weights.txt',  Mainfolder, 'Trading_Models',  model$model_name_full   ) ,
              append = TRUE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )

write.table( list( model$gamma_ew[ t,  ] ) ,  sprintf('%s/%s/%s/model$gamma_ew.txt',  Mainfolder, 'Trading_Models',  model$model_name_full  ) ,
             append = TRUE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )

write.table( list ( model$cost_ew[ t ,  ] ) ,  sprintf('%s/%s/%s/model$cost_ew.txt',  Mainfolder, 'Trading_Models',  model$model_name_full   ) ,
             append = TRUE, sep = ";", dec = ".",row.names = FALSE, col.names = FALSE )


# Initialize ESG portfolio files
if (!is.null(model$Esg) && model$Esg_type != 'none') {
  
  # Path for saving
  base_path <- sprintf('%s/%s/%s', Mainfolder, 'Trading_Models', model$model_name_full)
  
  if (is.list(model$x_esg)) {
    # Multiple ESG datasets
    for (i in seq_along(model$x_esg)) {
      file_name <- sprintf('%s/x_esg_%d.txt', base_path, i)
      
      write.table( list(model$x_esg[[i]][t, ]), file = file_name, 
                   append = FALSE, sep = ";", dec = ".", row.names = FALSE, col.names = TRUE )
    }
    
  } else {
    # Single ESG dataset
    file_name <- sprintf('%s/x_esg.txt', base_path)
    write.table(  list(model$x_esg[t, ]), file = file_name,
                  append = FALSE, sep = ";", dec = ".", row.names = FALSE, col.names = TRUE )
  }
  
}

}