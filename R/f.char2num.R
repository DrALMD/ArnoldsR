#' Function to change a vector of strings into a vector of numerics
#' 
#' @param x vector of strings
#' 
#' @details 
#' This function is written since the vector of strings may also contain
#' an empty string "" or a space " ". These gives in the resulting numerical
#' vector NA's and these should be removed
#'  
#' @return numerical vector without NA
#' 
#' @examples 
#' f.char2num(c("", " "))                   # result : numeric(0)
#' y <- c("1", "1.1", "", "   ", 2)
#' f.char2num(y)                            # result : [1] 1.0 1.1 2.0
#' names(y) <- letters[1:5]
#' f.char2num(y)                            
#' # result
#'   a   b   e 
#' 1.0 1.1 2.0  
#' @export
f.char2num<- function(x){
	 nms <- names(x)
	 x <- as.numeric(x)
		y <- x[!is.na(x)]
		names(y) <- nms[!is.na(x)]
  return(y)
}