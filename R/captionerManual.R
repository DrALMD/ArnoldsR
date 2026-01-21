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

captionerManual <- function (prefix = "Figure", auto_space = TRUE, levels = 1, 
	type = NULL, infix = ".") 
{
#
#  function captioner from pacakge captioner with 3 spaces after number
#
	check_class(prefix, "character")
	check_class(auto_space, "logical")
	check_class(levels, "numeric")
	check_class(infix, "character")
	if (is.null(type)) {
		type <- c(rep("n", times = levels))
	}
	else if (length(type) < levels) {
		type[(length(type) + 1):levels] <- "n"
	}
	else if (length(type) > levels) {
		type <- type[1:levels]
	}
	if (!all(type %in% c("n", "c", "C"))) {
		stop("Invalid 'type' value used.  Expecting 'n', 'c', or 'C'.")
	}
	if (auto_space) {
		prefix <- paste(prefix, " ")
	}
	force(levels)
	force(prefix)
	force(infix)
	OBJECTS <- list(name = NULL, caption = NULL, number = list(list()))
	OBJECTS$number[[1]][which(type == "n")] <- 1
	OBJECTS$number[[1]][which(type == "c")] <- "a"
	OBJECTS$number[[1]][which(type == "C")] <- "A"
	function(name, caption = "", display = "full", level = FALSE, 
		cite = FALSE, num = FALSE) {
		if (level > levels) {
			stop("Level too large.")
		}
		objects <- OBJECTS
		if (any(objects$name == name)) {
			obj_ind <- match(name, objects$name)
			if (objects$caption[obj_ind] == "") {
				objects$caption[obj_ind] <- caption
			}
			else {
				caption <- objects$caption[obj_ind]
			}
		}
		else {
			obj_ind <- length(objects$name) + 1
			if (length(objects$number) == length(objects$name)) {
				if (level) {
					objects$number[[obj_ind]] <- 
						increment(objects$number[[obj_ind -	1]], level)
				}
				else {
					objects$number[[obj_ind]] <- 
						increment(objects$number[[obj_ind - 1]], levels)
				}
			}
			objects$name[obj_ind] <- name
			objects$caption[obj_ind] <- caption
		}
		assign("OBJECTS", objects, envir = parent.env(environment()))
		obj_num <- paste(objects$number[[obj_ind]], collapse = infix)
		if (cite) {
			.Deprecated(new = "display", old = "cite")
			return(paste0(prefix, obj_num))
		}
		if (num) {
			.Deprecated(new = "display", old = "num")
			return(obj_num)
		}
		if (display == FALSE) {
			return(invisible())
		}
		else if (display == "full" || display == "f") {
			## A Caption has a Title (e.g. Figure 3) and a 
			## Give Title nr  italic, 9 pt and Caption style regular 8 pt
			## works only on characters, not applicable for paragraph
			if(prefix == "Figure")
				return(paste0(
						"<span custom-style=\"CapFig1\">", 
						prefix, obj_num, "</span> ", 
						"<span custom-style=\"CapFig2\">", caption, "</span>"))
			else
				return(paste0(
						"<span custom-style=\"CapTab1\">", 
						prefix, obj_num, "</span> ", 
						"<span custom-style=\"CapTab2\">", caption, "</span>"))
		}
		else if (display == "cite" || display == "c") {
			return(paste0(prefix, obj_num))
		}
		else if (display == "num" || display == "n") {
			return(obj_num)
		}
		else {
			warning("Invalid display mode used.  Caption was still saved.")
			return(invisible())
		}
	}
}


