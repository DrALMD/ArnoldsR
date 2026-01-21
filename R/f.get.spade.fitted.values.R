#' Function to get the values of a SPADE fit (1-part only for the moment).
#' @param x numeric vector
#' @param y numeric vector
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' 
#' @export
f.get.spade.fitted.values <- function(path, SPADE.folder, file, digits = 3,
	open.excel.ok = TRUE){
	
	if (length(grep("pdf", file)) > 0)
		SPsubfolder <- "/1_plots/"
	else if (length(grep("logbook", file)) > 0 || length(grep("details", file)) > 0)
		SPsubfolder <- "/2_logbooks/"
	if (length(grep("xlsx", file)) > 0)
		SPsubfolder <- "/3_excel_tables/"
	
	if (is.null(path))
		file.name <- paste0(SPADE.folder, SPsubfolder,  file)
	else
		file.name <- paste0(path, "/", SPADE.folder, SPsubfolder,  file)
	txt <<- txt <- scan(file.name, what = "", sep = "\n", blank.lines.skip = FALSE, 
		quiet = T)
	
	if(txt[7] == "f.spade.subgroups"){
		if(txt[grep("factors and their levels", txt) + 1] == "sex")
			n.res <- 2
		else
			stop("Only case sex only is programmed")
	} else
		n.res <- 1
	
	# extract lambda
	nobs.ndx <- grep("      Number of observations", txt)
	if (length(nobs.ndx) != n.res)
		stop("Number of results doesntt agree with number of analysis ")
	res <- data.frame(
		n.obs = rep(-9, max(n.res, 2)),
		lambda = rep(-9, max(n.res, 2)),
		with.var = rep(-9, max(n.res, 2)),
		betw.var = rep(-9, max(n.res, 2)),
		ratio.var = rep(-9, max(n.res, 2)),
		intercept = rep(-9, max(n.res, 2)),
		coef_p = rep(-9, max(n.res, 2)),
		fp_p = rep(" ", max(n.res, 2)),
		coef_q = rep(-9, max(n.res, 2)),
		fp_q = rep(" ", max(n.res, 2))
	)
	
	for (ii in 1:n.res){
		if (ii == 1)
			zzz <<- ana.txt <- txt[1 : (nobs.ndx[2] - 1)]
		else
			ana.txt <- txt[-(1 : (nobs.ndx[2] - 2))]	
		
		tmp <- ana.txt[grep("      Number of observations", ana.txt)]
		res[ii, "n.obs"] <- f.char2num(	f.strsplit(tmp,	split = ":")[2])
		
		# lambda (fitted OR fixed!)
		tmp <- substring(
			ana.txt[grep("Fit of Box-Cox transformation parameter", ana.txt) + 2], 2)
		tmp <- f.char2num(	f.strsplit(tmp,	split = " "))
		nms <- ana.txt[grep("Fit of Box-Cox transformation parameter", ana.txt) + 1]
		if(length(tmp) == 2) #Fixed case
			names(tmp) <- f.strsplit(nms, split = " ")[1:2]
		else # Fitted case
			names(tmp) <- f.strsplit(nms, split = " ")
		res[ii, "lambda"] <- round(tmp["lambda"], digits = digits)
		
# within-individual variance
		tmp <- ana.txt[grep("within-individual variance", ana.txt)]
		res[ii, "with.var"] <- 
			round(as.numeric(f.strsplit(tmp, split = "=") [2]) , digits = digits)
		
# between-individual variance
		tmp <- ana.txt[grep("between-individual variance", ana.txt)]
		res[ii,"betw.var"] <- 
			round(as.numeric(f.strsplit(tmp, split = "=") [2]), digits = digits)
		
# ratio var.inner/var.between
		tmp <- ana.txt[grep("ratio var.inner/var.between", ana.txt)]
		res[ii,"ratio.var"] <- 
			round(as.numeric(f.strsplit(tmp, split = "=") [2]), digits = digits)
		
		
		n.tmp <- grep("Fixed effects:", ana.txt)[1]
		tmp <<- tmp <- ana.txt[(n.tmp + 2) : (n.tmp + 4)]

		# It is possible that there are spaces in the third item/formula of
		# the fractional polynomial model. So, omit these spaces, before splitting
		# the third term
		last.right.brace3 <- max(gregexpr(")", tmp[3])[[1]])
		tmp.formula <- substring(tmp[3], 1, last.right.brace3)
		tmp.formula <- gsub(" ", "", tmp.formula)
		tmp[3] <- paste0(tmp.formula, substring(tmp[3], 1 + last.right.brace3))
		
		tmp1 <- f.strsplit(tmp[1], split = " ") 
		if (tmp1[1] == "(Intercept)")
			res[ii, "intercept"] <- round(as.numeric(tmp1[2]), digits = digits)
		else 
			stop("Error in reading intercept of fixed effects")
		
		tmp2 <- f.strsplit(tmp[2], split = " ") 
		if (substring(tmp2[1], 1, 1) == "I" ){
			res[ii, "fp_p"] <- tmp2[1]
			res[ii, "coef_p"] <- round(as.numeric(tmp2[2]), digits = digits)
		} else if (substring(tmp2[1], 1, 3) == "log" ) {
			res[ii, "fp_p"] <- tmp2[1]
			if (tmp2[1] != "")
				res[ii, "coef_p"] <- round(as.numeric(tmp2[2]), digits = digits)
		}
		
		
		if (tmp[3] != ""){
			tmp3 <- f.strsplit(tmp[3], split = " ") 
			if (substring(tmp3[1], 1, 1) == "I" ){
				res[ii, "fp_q"] <- tmp3[1]
				res[ii, "coef_q"] <- round(as.numeric(tmp3[2]), digits = digits)
			}
		}
	}
	
	res[res == -9] <- NA
	nms <- names(res)
	res <- res[1:n.res, ]
	names(res) <- nms
	
	if (open.excel.ok){
		wb <- createWorkbook()
		addWorksheet(wb, sheetName = "SPADE.FIT")
		writeData(wb, sheet = 1, x = res,colNames = TRUE, rowNames = TRUE)
		saveWorkbook(wb, "fitted_parameters.xlsx", overwrite = TRUE) 
		openxlsx::openXL("fitted_parameters.xlsx")
		return(invisible())
	} else {
		return(res)
	}
}