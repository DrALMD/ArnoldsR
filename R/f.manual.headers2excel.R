#' Function to put the headers in Rmd files in one folder into an Excel file
#' 
#' @param path            string with the path to the folder with Rmd file(s)
#' @param Rmd.files       character vector with the names of the Rmd files
#'                        default: Rmd.files = NULL, which means that all Rmd
#'                        files in path are used,                        
#'                        but user can also specify the Rmd files
#' @param strings2remove  character vector with hashtag strings to remove
#'                        see Details. If there are no such strings, specify
#'                        strings2remove = NULL
#' @param check           boolean, default: check = F, no manual check on the
#'                        hashtag strings, chech = T shows per chapter the
#'                        strings and the use can check,if they are all headers 
#'                        or if there are some R comments
#'                        check = F may cause mistakes in output, but is fast
#' @param nr.chapters     number of chapters, default = 12 (for the original
#'                        case) enables handling of appendices if needed
#' @param oneCHperfile    boolean, each file is one chapter, this enables that
#'                        all R comments with hashtag in first column can be
#'                        remove automatically, default oneCHperfile = T
#' @param output.name     string with the output name of the Excel file
#'                        default output.name = "00_headers_info.xlsx"
#'
#' @details The function reads all Rmd files (or user defined files) in path
#'  and selects all lines which start with a hashtag. If there are more files,
#'  with oneCHperfile = T, the function will remove all R comment lines
#'  if the start with a hashtag in the first column. Problems may arise, when
#'  after the last hashtag a tab (invisible) is wrtten instead of a space.
#'  Therefore, a vector with numbering is printed, to enable a visual check.
#'  E.g., 3., 3., 15, 3. means there is a problem after some headers
#'  This function assumes that there are 
#'  1 hashtag = chapter, 2 hashtags is section n.n and 3 # is n.n.n
#'  4 hashtags = appendix, 5 # is A.n and 6 # is A.n.n
#'  Argument strings2remove offers the option that some headers are not headers
#'  in the Table of Contents, but are used to define a special layout. These
#'  headers can be defined here, and the will be removed automatically.
#'  The Excel file contains: 1rst sheet the complete table and then per sheet
#'  one chapter or appendix
#' 
#'  RIVM, Arnold Dekkers, 2021-06-28
#' 
#' @return output.name, an Excel file with four columns called
#'         number = numbering of chapters/sections and appendices
#'         title = header text, 
#'         ref_code = the {#...} code after the header
#'         reference = [section x.y.z](#ref_for_xyz)
#' 
#' @examples 
#'   f.manual.headers2excel()
#' @export
f.manual.headers2excel <- function(path = ".", 	Rmd.files = NULL,
	strings2remove = c("######## Answer", "######## Explan"), 
	check = F, 	nr.chapters = 12, oneCHperfile = T, 
	output.name = "00_headers_info.xlsx"){
	
	if(is.null(Rmd.files))
		Rmd.files <- list.files(path = path, pattern = "\\.Rmd")
	#
	# eliminate file 'index.rmd'
	#
	if (!is.na(match("index.Rmd", Rmd.files)))
		Rmd.files <- Rmd.files[-match("index.Rmd", Rmd.files)]
	
	# headers = vector of lines that start with a hashtag
	# counter.headers is at beginning of each Rmd file new position in headers
	# with headers(1:(counter.headers-1)) already filled 
	headers <- rep("", 1000)
	counter.headers <- 1
	
	for (ii in 1:length(Rmd.files)){
		message("\nFile :", Rmd.files[ii], "\n")
		# read file and select only the ones which start with # on first column
		tmp <- scan(Rmd.files[ii], what = "", sep = "\n") # read statement
		tmp <- tmp[substring(tmp, 1, 1) == "#"]           # select the hashtags

		if (oneCHperfile){
			#
			# Remove all "# " as first two characters on a line, except the first
			# one, which is the one indicatingof the chapter header
			#
			lst.comment <- (1:length(tmp))[substring(tmp, 1, 2) == "# "]
			if(length(lst.comment) > 1)
				tmp <- tmp[-lst.comment[-1]]
			#
			# check = T: check if some comment lines are left
			#
			if(check)
				ans <- length(c(tmp, "NO")) # interaction for each Rmd file
			else
				ans <- 0  # no interaction
			while (ans > 0){
				ans <- menu(c(tmp, "NO"),, paste("\n >>> Are there no-header lines",
						"to be removed (0 = \"NO\", -1 = STOP) <<<"))
				if(ans == -1)
					stop("Bye, you asked to stop...")
				if (ans == length(tmp) + 1)
					ans <- 0
				if (ans > 0) {
					tmp <- tmp[-ans]
				}
			}		
		} else {
			warning("No R comments lines are removed, so output will be wrong.")
		}
		headers[counter.headers:(counter.headers + length(tmp) - 1)] <- tmp
		counter.headers <- counter.headers + length(tmp)
	}
	
	headers <- headers[1:(counter.headers-1)]
	#
	# It is possible to have ###### for layout only
	# without being a header, so remove them, see strings2remove
	#
	if(length(strings2remove) > 0)
		for (ii in 1:length(strings2remove)){
			nstr <- nchar(strings2remove[ii])
			lst <- substring(headers, 1, nchar(strings2remove[ii])) == strings2remove[ii]
			if(sum(lst) > 0){
				cat(">>> ", strings2remove[ii], "to be removed = ", sum(lst),"\n")
				headers <- headers[!lst]
			}
		}
	
	# df.header will be the data frame with the results
	n.headers <- length(headers)
	split.nr <- regexpr(" ", headers)
	df.header <- data.frame(
		number    = as.character(split.nr - 1) ,      # counts number of #
		title     = substring(headers, split.nr + 1), # Remove # from title (column 2)
		ref_code  = "empty",  # to be removed if data frame is (almost) ready
		reference = "empty")  # to be removed if data frame is (almost) ready
	
	# Construct the chapter/appendix/section numbering
	nr.1 <-	nr.2 <- nr.3 <- 0
	for (ii in 1:n.headers){
		# Check if reference ref_code in title and put into $ref_code
		cd <- regexpr("\\{#", df.header[ii, 2])[1]
		if(cd > 0){			
			df.header[ii, "ref_code"]  <- substring(df.header[ii, "title"], cd) 
			df.header[ii, "title"] <- substring(df.header[ii, "title"], 1, cd - 2)
		}
		# Construct the chapter/section numbering
		switch (as.numeric(df.header[ii, 1]),
			{ # 1 hashtag           1
				nr.1 <- nr.1 + 1 ; nr.2 <- nr.3 <- 0
				df.header[ii, 1] <- as.character(nr.1)
			} ,
			{ # 2 hashtags          1.1.
				if(as.numeric(df.header[ii, 1])){
					nr.2 <- nr.2 + 1 ; nr.3 <- 0
					df.header[ii, 1] <- paste0(nr.1, ".", nr.2)
				}
			}, 						
			{ # 3 hashtags          1.1.1
				if(as.numeric(df.header[ii, 1])){
					nr.3 <- nr.3 + 1
					df.header[ii, 1] <- paste0(nr.1, ".", nr.2, ".", nr.3)
				}
			} ,
			{ # 4 hashtag APPENDIX  A
				if(nr.1 == nr.chapters)
					nr.1 <- 0
				nr.1 <- nr.1 + 1 ; nr.2 <- nr.3 <- 0
				df.header[ii, 1] <- LETTERS[nr.1]
			} ,
			{ # 5 hashtags APPENDIX  A.1
				if(as.numeric(df.header[ii, 1])){
					nr.2 <- nr.2 + 1 ; nr.3 <- 0
					df.header[ii, 1] <- paste0(LETTERS[nr.1], ".", nr.2)
				}
			}, 						
			{ # 6 hashtags APPENDIX  A.1.1
				if(as.numeric(df.header[ii, 1])){
					nr.3 <- nr.3 + 1
					df.header[ii, 1] <- paste0(LETTERS[nr.1], ".", nr.2, ".", nr.3)
				}
			}
		)
	}
	
	# Make ref_code ready for the author by changing {} into () " +$"= white spaces
	df.header[, "ref_code"] <- gsub("\\{", "(", df.header[, "ref_code"])
	df.header[, "ref_code"] <- gsub("\\}", ")", df.header[, "ref_code"])
	df.header[, "ref_code"] <- gsub("\\) +$", ")", df.header[, "ref_code"])

	# Make complete reference code for author, first everything to [section
	df.header[, "reference"] <- 
		paste0("[section ", df.header[, "number"], "]",		df.header[, "ref_code"])
	
	# Set df.head[, "numbers"] without a "." to chapter or (if there are) appendix
	lst <- regexpr("\\.", df.header[, "number"]) # -1 for chapters/appendices
	lst <- (1:length(lst))[lst == -1]
	df.header[lst[1:nr.chapters], "reference"] <-
		gsub("section", "chapter", df.header[lst[1:nr.chapters], "reference"])
	if(length(lst) > nr.chapters){
		lst <- lst[(nr.chapters+1)]:nrow(df.header)
		df.header[lst, "reference"] <-
			gsub("section", "appendix", df.header[lst, "reference"])
	}
	# Remove text in ref_code and reference which contains empty
	df.header[regexpr("empty", df.header[, "ref_code"]) > 0, "ref_code"] <- ""
	df.header[regexpr("empty", df.header[, "reference"]) > 0, "reference"] <- ""
	
	# Two times as.numeric() will be used, which gives NA for "." in string or
	# LETTERS, we just need this property to distinghuis between numbers and chars
	oldwarn <- getOption("warn")
	options(warn = -1)
	on.exit(options(warn = oldwarn))
	
	# Remove Preface 
	lst <- grep("Preface", df.header[, "title"])
	if(length(lst) > 0)
		df.header <- df.header[-lst,]
	
	# Next block is needed to check (by eye of the user) if the numbering is okay 
	# see details and 
	numbering <- substring(df.header[, 1], 1, 2)
	print(numbering)
	message("Look carefully at this vector:\nall numbers/LETTERS should be in ",
		"continuous increasing order.\nIf this is not the case, the last hashtag ",
		"could be followed by a tab instead of a space.")
	
	# One sheet per chapter / appendix
	nrs <- nrs.chap <- as.character(1 : nr.chapters)
	
	# Check if there are appendices
	lst.app <- match(LETTERS, substring(numbering, 1, 1)) # app = appendix
	if (sum(!is.na(lst.app)) == 0) {
		# There are no appendices
		nrs.app <- NULL
		sheet.names <- paste("Ch ", nrs.chap)
	} else {
		# There are appendices
		lst.app <- lst.app[!is.na(lst.app)]
		nrs.app <- unique(substring(numbering[lst.app], 1, 1))
		nrs.app <- unique(substring(numbering[lst.app], 1, 1))
		nrs <- c(nrs.chap, nrs.app)
		sheet.names <- c(paste("Ch ", nrs.chap), paste("App", nrs.app))
	}
	sheet.names <- c(paste("Ch ", nrs.chap), paste("App", nrs.app))
	# remove empty rows
 df.header <- df.header[df.header[, 1] != "",]
	
	# Prepare writing the results to Excel
	wb <- openxlsx::createWorkbook()
	openxlsx::addWorksheet(wb, sheetName = "Complete list")
	openxlsx::writeDataTable(wb, sheet = "Complete list", x = df.header, 
		withFilter = F)
	openxlsx::setColWidths(wb, sheet = 1, cols = 1:4, widths = c(9, rep("auto",3)))
	
	for (ii in length(nrs) : 1){ # Start with end because of 10, 11, 12,
		openxlsx::addWorksheet(wb, sheetName = sheet.names[ii])
		switch(nchar(nrs[ii]),
			lst <- substring(df.header[, 1], 1, 1) == nrs[ii],
			lst <- substring(df.header[, 1], 1, 2) == nrs[ii]
		)
		openxlsx::writeDataTable(wb, sheet = sheet.names[ii], x = df.header[lst,], 
			withFilter = F)
		df.header <- df.header[!lst, ] # in this way 1 is only 1 and not 10, 11, 12
		openxlsx::setColWidths(wb, sheet = sheet.names[ii], cols = 1:4,
			widths = c(9, rep("auto",3)))
	}
	
	openxlsx::worksheetOrder(wb) <- c(1, (1 + length(nrs)) : 2)
	openxlsx::saveWorkbook(wb, paste0(path, "/", output.name), overwrite = TRUE)
	
	return(invisible())
}


