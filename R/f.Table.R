#' Installs directy from Walweare the two packeges \code{rj} and \code{rj.gd}
#' 
#' @param x numeric vector
#' @param y numeric vector
#'
#' @return description of what the function returns (side effects??)
#' 
#' @examples 
#' 
#' @export
f.Table <- function (xlsx_name, sheet, digits = 2){ 
	out <- openxlsx::read.xlsx(paste0(SPADE.OUTPUT.PATH, 
			"\\2_excel_tables\\", xlsx_name), sheet = sheet)
	row.nms <- out[,1]
	out <- round(out[, -1], digits = digits)
	dimnames(out)[[1]] <- row.nms
	return(out)
}