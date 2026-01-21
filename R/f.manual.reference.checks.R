#' Installs directy from Walweare the two packeges \code{rj} and \code{rj.gd}
#' 
#' @param path            string with the path to the folder with Rmd file(s)
#' @param Rmd.files       character vector with the names of the Rmd files
#'                        default: Rmd.files = NULL, which means that all Rmd
#'                        files in path are used,                        
#'                        but user can also specify the Rmd files
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' 
#' @export
f.manual.reference.checks <- function(path = ".", Rmd.files = NULL, 
	Excel.table = NULL, output.name = "00_reference.check.txt"){
	
	if(is.null(Excel.table)){
		message("Look for Jave icon in task bar and choose your the Excel file...\n")
		Excel.table <- file.choose()
	}
	Excel.table <- 
		openxlsx::read.xlsx("N:\\git\\spade4_manual\\00_headers_info.xlsx", sheet = 1)
	
	if(is.null(Rmd.files))
		Rmd.files <- list.files(path = path, pattern = "\\.Rmd")
	#
	# eliminate file 'index.rmd'
	#
	if (!is.na(match("index.Rmd", Rmd.files)))
		Rmd.files <- Rmd.files[-match("index.Rmd", Rmd.files)]
	if (!is.na(match("01-Glossary_Preface.Rmd", Rmd.files)))
		Rmd.files <- Rmd.files[-match("01-Glossary_Preface.Rmd", Rmd.files)]
	
	references <- rep("", 1000)
	counter.ref <- 1
	
	for (ii in 1:length(Rmd.files)){
		message("\nFile :", Rmd.files[ii], "\n")
		# read file and select only the ones which start with # on first column
		tmp <- scan(Rmd.files[ii], what = "", sep = "\n") # read statement
		tmp <- tmp[regexpr("\\(#", tmp) > 0]
		if(length(tmp) > 0){
			references[counter.ref:(counter.ref + length(tmp) - 1)] <- tmp
			counter.ref <- counter.ref + length(tmp)
		}
	}
	counter.ref <- counter.ref - 1
	new.references <- rep("", 1000)
	new.counter <- 1
	extra.references <- rep("", 100)
	extra.counter <- 1
	
	for (ii in 1:counter.ref){
		tmp <- references[ii]
		lst.1 <- as.numeric(gregexpr("\\[", tmp)[[1]]) 
		
		if(lst.1[1] > 0){
			# May not exists! e.g. (##) in a sentence
			lst.2 <- as.numeric(gregexpr("\\(#", tmp)[[1]])
			lst.3 <- as.numeric(gregexpr("\\)", tmp)[[1]])
			
			if(length(lst.1) > length(lst.2)) # two [ and one (#
				lst.1 <- max(lst.1[lst.1 < lst.2])
			
			if(length(lst.2 > 0))
				for (jj in 1:length(lst.2)){ # two references on one line is possible
					lst.3e <- lst.3[jj][ lst.3[jj] > lst.2[jj] ][1]
					if(!is.null(lst.1[jj]) & !is.na(lst.3e)){
						if (lst.1[jj] < lst.3e)
							new.references[new.counter] <- substring(tmp, lst.1[jj], lst.3e)
						new.counter <- new.counter + 1
					}
				}
		} 
		#readline("Give enter for next")
	} 
	references <- new.references[1:(new.counter - 1)]
	# lower first letter because [Chapter nr] and [chapter nr] are both possible
 message("\n\nThe program checks if the ", length(references), " references",
		" agree with the codes of the chapters and sections...\n")
	references <- 
		paste0(tolower(substring(references, 1, 2)), substring(references, 3))
	##print(references)
	# Compare the references with the first sheet in the Excel file
	res <- match(references, Excel.table[, "reference"])
	if( sum(is.na(res)) > 0){
		message("The following references are not in the Excel list")
		print(references[is.na(res)])
		message("This can be due to start of sentence. Lowering the first character",
			" results in")
	} else
		message("All chapter/section references agree...\nThis is not ",
			"check if at each place, the right reference is given!")
	return(invisible())
}


