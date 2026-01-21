#' The function estimates for each individual in the sample the so called
#' \emph{individual habitual intake}
#' 
#' @param param_1 explanation_1
#' @param param_2 explanation_2
#' @param param_3 explanation_3
#'
#' @return description of what the function returns (side effects??)
#' @examples 
#' function call
#' @export
f.spadeIndiv <- function (frml.ia, frml.if = "no.if", data, min.age , max.age,		
	sex.label, seed = NULL, weights.name = NULL, dgts = 3,
	spade.output.path = SPADE.OUTPUT.PATH, output.name = NULL,	verbose = TRUE)
{
#
# run the f.spade with option backtrans.nr==0, so no backtransformation 
# is carried out, load the model results and take the relevant values
# muAge are the expectations for mu for each age
#
	if (frml.if != "no.if")
		stop("f.spadeIndiv is only for daily intakes, so only frml.if = \"no.if\".")
	frml.ia.char <- as.character(frml.ia)
	names.used <- frml.ia.char[3]
	y.var.name <- frml.ia.char[2]
	
	output.name <- paste0("spadeIndiv_", output.name)
	
	f.spade(
		frml.ia      = frml.ia,
		frml.if      = "no.if",
		data         = data,
		min.age      = min.age,
		max.age      = max.age, 
		sex.label    = sex.label,
		seed         = seed,
		weights.name = weights.name,
		backtrans.nr = 0,
		dgts         = dgts, 
		output.name        = output.name,
		spade.output.path  = spade.output.path,
		save.last.spade.ok = TRUE)
	
	lambda  <- .Last_spade$lambda
	sigma2b <- .Last_spade$var.between.ia
	sigma2w <- .Last_spade$var.inner.ia
	muAge   <- .Last_spade$fitted.nu.ia
	names(muAge) <- nms <- paste0("age_", sort(unique(data[, "age"])))
	
	dtInt <- f.select(data, min.age = min.age, max.age = max.age, 
		sex = sex.label)[, c("id", "age", "sex", y.var.name)]
	dtInt["transIntake"] <- 
		SPADE.RIVM:::f.boxcox(dtInt[, y.var.name], lambda = lambda)
	dtIndiv <- SPADE.RIVM:::f.data.one.obs.pp(dtInt)
	
	dtIndiv[, "transIntake"] <- tapply(dtInt[, "transIntake"], dtInt[,"id"], mean)
	muAll <- mean(dtIndiv[, "transIntake"])
	dtIndiv["muAge"] <- 0
	for (ii in 1:length(nms))
		dtIndiv[dtIndiv[, "age"] == as.numeric(substring(nms[ii], 5)), "muAge"] <- 
			muAge[ii]
	# Check if there is an age with muAge ==0
	if (sum(dtIndiv[, "muAge"] == 0) > 0)
		stop("The are persons with muAge = 0! This is not allowed")
	
	ww <- sqrt(sigma2b / (sigma2b + sigma2w / 2) )
	dtIndiv[, "transUsualIntake"] <- 
		ww * dtIndiv[, "muAge"] + (1-ww) * dtIndiv[, "transIntake"]
	
	plot(dtIndiv[, "age"], dtIndiv[, "transIntake"],
		main = paste("Plot of transformed intakes against age for", y.var.name,
			"\nred dots are the fitted mean intakes per age"),
		xlab = "age", ylab = "transformed intakes", type = "n")
	points(dtIndiv[, "age"], dtIndiv[, "transIntake"], cex = 0.8)
	points(dtIndiv[, "age"], dtIndiv[, "muAge"], pch = "@", col = "red")
	if(verbose)
		readline("Give return to continue")
	
	densOne <- density(dtIndiv[, "transIntake"])
	densTwo <- density(dtIndiv[, "transUsualIntake"])
	plot(c(densOne$x, densTwo$x), c(densOne$y, densTwo$y), type = "n",
		main = paste("TRANSFORMED", y.var.name, "intakes,", sex.label, " ", min.age,
			"-", max.age, "(yr)"), xlab = "transformed intakes",	ylab = "density")
	lines(densOne, col = "red")
	lines(densTwo, col = "blue")
	legend("topright", legend = c("Transf. Original int."," ",
			"Transformed indiv. usual int."), col = c("red","white","blue"), lwd = 3,
		cex = 0.8)
	
	dtIndiv[, "UsualIntake"] <- 
		SPADE.RIVM::f.gauss.quad(dtIndiv[, "transUsualIntake"],
			sqrt(sigma2b + sigma2w), lambda)
	cat("\n\nComparison of original and modeled overall mean\n\n")
	print(data.frame(
			meanOriginalIntakes        = mean(dtInt[, y.var.name]),
			meanIndividualUsualIntakes = mean(dtIndiv[, "UsualIntake"]),
			perc.RelDifference         =
				100 * (mean(dtIndiv[, "UsualIntake"]) - mean(dtInt[, y.var.name]))/
				mean(dtInt[, y.var.name])))
	cat("\n\nEstimations for model parameters\n\n")
	print(data.frame(lambda = lambda, betweenVariance = sigma2b, 
			withinVariance = sigma2w))
	cat("\n\n\nmean per age of transformed intakes\n\n")
	print(round(muAge,digits=dgts))
	
	dens3 <- density(dtInt[,y.var.name])
	dens4 <- density(dtIndiv[, "UsualIntake"])
	dev.new()
	plot(c(dens3$x,dens4$x),c(dens3$y,dens4$y), type = "n",
		main=paste(y.var.name, sex.label, min.age, "-", max.age,"(yr)"),
		xlab = "intakes",	ylab = "density")
	lines(dens3, col = "red")
	lines(dens4, col = "blue")
	legend("topright", legend = c("Orig. intakes"," ",
			"Indiv. usual intakes"),col=c("red","white","blue"), lwd = 3, cex = 0.8)
	names(dtIndiv) [7:8] <- c("transIndivUsualInt", "IndivUsualInt")
	return(dtIndiv)
}