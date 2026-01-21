#' This function ...
#' 
#' @param x
#' @param y
#' 
#' @details 
#' 
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' 
#' @export
f.strsplit <-  function(x, split, remove.spaces.ok = TRUE){
	res <- strsplit(x, split)[[1]]
	if (remove.spaces.ok){
		res <- res[res != ""]
		res <- res[res != " "]
	}
	return(res)
}