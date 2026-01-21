#' Installs directy from Walweare the two packeges \code{rj} and \code{rj.gd}
#' 
#' @param x numeric vector
#' @param appear.time integer, indicating where to start if a string appears
#'                    more than one time
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' 
#' @export
f.print.screen <- function(path, file,  start = NULL, end = NULL,
	first.n.lines = NULL, last.n.lines = NULL, n.lines.before.start = 0,
	n.lines.before.end = 1, keep = FALSE, appear.time = 1){
	txt <- scan(paste0(path,"/", file), what = "", sep = "\n",
		blank.lines.skip = FALSE, quiet = T)
	#
	# extra variable keep = FALSE : print (to manual)
	#                keep = TRUE  : return txt 
	#                       txt <- f.print.screen(..., keep = TRUE)
	n.txt <- length(txt)
	if(is.null(start))
		start.line = 0
	else {
		start.line <- which(substring(txt, 1, nchar(start)) == start) -
			n.lines.before.start
		
	}
	txt <- txt[start.line[appear.time] : n.txt]
	n.txt <- length(txt)
	if(is.null(end))
		end.line <- n.txt
	else
		end.line <- 
			which(substring(txt, 1, nchar(end)) == end) - n.lines.before.end
	txt <- txt[1:end.line[1]]
	if(!is.null(first.n.lines) & !is.null(last.n.lines))
		if(first.n.lines + last.n.lines < length(txt)){
			n.txt <- length(txt)
			txt <- c(txt[1 : first.n.lines], "...", 
				txt[(n.txt-last.n.lines) : n.txt])
		}
	
	#	lst <- substring(txt, 1, 5) == "====="
	#	if(sum(lst) > 0){
	#	    new <- txt[lst][1]
	#		txt[lst] <- substring(new, 1, (nchar(new) - 10))
	#	}
	if(txt[1] == "")
		while(txt[1] == "")
			txt <- txt[-1]
	if(!keep)
		write.table(data.frame(output = txt), 
			col.names = FALSE, row.names = FALSE, quote = FALSE)
	else
		return(data.frame(output = txt))
	return(invisible())
}

