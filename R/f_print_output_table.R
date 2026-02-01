#' Reads SPADE screen output file and prints the table
#' 
#' @param file.name string with the file name
#'
#' @return print some output in Rmd file
#' 
#' @examples 
#' to be made
#' @export


f_print_output_table <- function(file.name){
	output <- scan(file.name, what = "", sep ="\n")
	if (length(output) > 10){
		n.txt <- (1:length(output))[output == 
						"* * *  Statistics of observed and habitual intakes  * * *"]
		if (length(n.txt) > 0)
			output <- output[n.txt:length(output) ]
		n.txt <- (1:length(output))[substring(output, 1, 10) == "=========="]
		if (length(n.txt) > 0)
			output <- output[1:(n.txt-1)]
	}
	start <- gregexpr("Test_", file.name)[[1]][1]
	cat("Example", substring(file.name, start + 5, start + 9), 
			" SPADE version ", substring(file.name,start + 11,
					gregexpr(".txt", file.name)[[1]][1] - 1),"\n")
	print(data.frame(table = output), row.names = F)
	
	return(invisible())
}

