#' Function to print to three output device at once
#' 
#' @param txt string to be printed by cat(...)
#' @param object2print R object to be printed after the cat
#' @param where2print numerical, indicating to which device to print
#'                    where2print = 1 -> Console
#'                    where2print = 2 -> logbook (same as Console)
#'                    where2print = 3 -> TOTAL.out (long version = everything)
#' @param output.name in case where2print == 3 you can define the output file
#'                    default sink everything to TOTAL.out (complete filename)
#' @param append boolean, indicating if the text should be written after earlier
#'                    text, default append = TRUE, to complete the logging
#' @param close boolean, if the sink-files should be left open after writing,
#'                    default close = TRUE
#' @param width numerical positive number indicating the width of the line
#'                    to cat/print to.
#'
#' @details 
#' This functions is made to make three reports/logbook of a SPADE run
#' 1) is to the screen, this is the minimum of information 2) to the logbook
#' a txt file which contains the output of the screen, 3) the total output,
#' which was written in earlier version to the screen. The last txt file is
#' intended for the specialists to look for some specific output.
#' 
#' TO ROUND the digits in HI tables: use function f.round.table
#' 
#' Note that if (verbose) gives the possibility (e.g. during bootstrap) to
#' avoid printing to any device.
#' 
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' f.catSink("This is table of folate\n", obj = f.round.table(output,
#'    n.pred = 10, dgts.distr = 01, dgts.dri = 1), where2print = wh2pr)
#' @export
f.catSink <- function(txt = paste0(NULL), object2print = NULL, where2print = 3, 
	output.name = NULL, append = TRUE, close = TRUE , width = NULL, 
	digits = 7) {
	
	if (is.null(where2print))
		return(invisible())
	
	if (length(match(where2print, 1:3)) > 1 & !close)
		stop("f.catSink Printing to two files and close = FALSE is not allowed")
	
	if (!is.null(width)){
		width.old <- options()$width
		options(width = width)
		on.exit(options(width = width.old, add = TRUE))
	}
	
	for (ii_dev in where2print){
		switch(ii_dev,{
				###  Write to CONSOLE
				cat(txt)
				if (!is.null(object2print))
					print(object2print, digits = digits, width = width)
			} , {				
				###  Write to LOGBOOK.flnm open and close
				sink(file = LOGBOOK.flnm, append = append)
				# Next 2 lines are handy if there is a device which remains open 
				# caused by old cat() of print() statements
#				message(paste("LOGBOOK_1", sink.number()))  # should be 1
#				message(txt)
				cat(txt)
				if (!is.null(object2print)){
					print(object2print, digits = digits, width = width)
				}
				sink()	
#				message(paste("LOGBOOK_1", sink.number(),"\n")) # should be 0 (zero)
			} , {
				###  Write to DETAILS.flnm open and close
				if (is.null(output.name))
					output.name <- DETAILS.flnm
				sink(file = output.name, append = append)
				# Next 2 lines are handy if there is a device which remains open 
				# caused by old cat() of print() statements
#				message(paste("DETAILS_1", sink.number())) # should be 1
#				message(txt)
				cat(txt)
				if (!is.null(object2print))
					print(object2print, digits = digits, width = width)
				sink()	
#				message(paste("DETAILS_2", sink.number(),"\n")) # should be 0 (zero)
			}
		)		
	}
	return(invisible())
}


