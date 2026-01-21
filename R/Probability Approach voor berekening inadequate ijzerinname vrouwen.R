###############################################################################
## Met dit script kan berekend worden welk deel van de vrouwen in de vruchtbare 
# leeftijd een inname onder de ijzernorm heeft
## SPADE maakt gebruik van de EAR cut-point methode om dit te berekenen. 
# Deze methode vereist een normale behoefte verdeling
## De behoefteverdeling voor vrouwen in de vruchtbare leeftijd is echter scheef. 
# Daarom moet de probability approach (PA) gebruikt worden
## In dit script wordt het aandeel vrouwen met een ijzerinname onder de norm 
# berekend op basis van de volledige behoefteverdeling voor ijzer van EFSA zoals 
# beschreven in het artikel van Marjolein (wordt nog gepubliceerd)
## Script door Marjolein de Jong
## Oktober 2023
################################################################################

#### Alle gebruikelijke inname arrays inladen (je werkt dus niet met excel output) ####

##Inladen habitual intakes - SEX ONLY, TREND en subgroepen
if(FALSE){  ### Met deze constructie wordt dit script NIET gerund by maken package
	path <- paste0("S:/VCPGRID/NUT/output_boot/output_822023/4_r_binaries/")
	
	data <- c("NUT2019_fe_sex_only", 
		"NUT2019_fe_TREND_sex_only", 
		"NUT2012_fe_TREND_sex_only", 
		"NUT2007_fe_TREND_sex_only", 
		"NUT2019_fe_sex&edu3",
		"NUT2019_fe_sex&bmi2",
		"NUT2019_fe_sex&urb3",
		"NUT2019_fe_sex&reg4")
	
	for (jj in 1:length(data)){
		try(
			load(paste0(path,
					paste0("boot_spade3SUB_", data[jj], "_p__array.bin"))))}
	
#Arrays zijn ingeladen als een lijst voor alle verschillende tabbladen van de 
#SPADE output. Naam wijzigen van lijst
	HI_fe_2019_SEX_ONLY <- boot_spade3SUB_NUT2019_fe_sex_only_p__array
	HI_fe_2019_TREND <- boot_spade3SUB_NUT2019_fe_TREND_sex_only_p__array
	HI_fe_2012_TREND <- boot_spade3SUB_NUT2012_fe_TREND_sex_only_p__array
	HI_fe_2007_TREND <- boot_spade3SUB_NUT2007_fe_TREND_sex_only_p__array
	HI_fe_2019_SEX_EDU <- `boot_spade3SUB_NUT2019_fe_sex&edu3_p__array`
	HI_fe_2019_SEX_BMI <- `boot_spade3SUB_NUT2019_fe_sex&bmi2_p__array`
	HI_fe_2019_SEX_URB <- `boot_spade3SUB_NUT2019_fe_sex&urb3_p__array`
	HI_fe_2019_SEX_REG <- `boot_spade3SUB_NUT2019_fe_sex&reg4_p__array`
	
#Selecteer het juiste 'tabblad' voor de inname uit voeding:
	Women_HIfdALL_2019_SEX_ONLY <- HI_fe_2019_SEX_ONLY[["p_fe_w"]][["Women_HIfdALL"]]
	Women_HIfdALL_2019_TREND <- HI_fe_2019_TREND[["p_fe_w_trend"]][["Women_HIfdALL"]]
	Women_HIfdALL_2012_TREND <- HI_fe_2012_TREND[["p_fe_w_trend"]][["Women_HIfdALL"]]
	Women_HIfdALL_2007_TREND <- HI_fe_2007_TREND[["p_fe_w_trend"]][["Women_HIfdALL"]]
	Women_HIfdALL_2019_SEX_EDU1 <- HI_fe_2019_SEX_EDU[["p_fe_w"]][["Women edu3=1_HIfdALL"]]
	Women_HIfdALL_2019_SEX_EDU2 <- HI_fe_2019_SEX_EDU[["p_fe_w"]][["Women edu3=2_HIfdALL"]]
	Women_HIfdALL_2019_SEX_EDU3 <- HI_fe_2019_SEX_EDU[["p_fe_w"]][["Women edu3=3_HIfdALL"]]
	Women_HIfdALL_2019_SEX_BMI1 <- HI_fe_2019_SEX_BMI[["p_fe_w"]][["Women bmi2=1_HIfdALL"]]
	Women_HIfdALL_2019_SEX_BMI2 <- HI_fe_2019_SEX_BMI[["p_fe_w"]][["Women bmi2=2_HIfdALL"]]
	Women_HIfdALL_2019_SEX_URB1 <- HI_fe_2019_SEX_URB[["p_fe_w"]][["Women urb3=1_HIfdALL"]]
	Women_HIfdALL_2019_SEX_URB2 <- HI_fe_2019_SEX_URB[["p_fe_w"]][["Women urb3=2_HIfdALL"]]
	Women_HIfdALL_2019_SEX_URB3 <- HI_fe_2019_SEX_URB[["p_fe_w"]][["Women urb3=3_HIfdALL"]]
	Women_HIfdALL_2019_SEX_REG1 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=1_HIfdALL"]]
	Women_HIfdALL_2019_SEX_REG2 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=2_HIfdALL"]]
	Women_HIfdALL_2019_SEX_REG3 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=3_HIfdALL"]]
	Women_HIfdALL_2019_SEX_REG4 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=4_HIfdALL"]]
	
#Selecteer het juiste 'tabblad' voor de inname uit voeding+supplementen:
	Women_HItotALL_2019_SEX_ONLY <- HI_fe_2019_SEX_ONLY[["p_fe_w"]][["Women_HItotALL"]]
	Women_HItotALL_2019_TREND <- HI_fe_2019_TREND[["p_fe_w_trend"]][["Women_HItotALL"]]
	Women_HItotALL_2012_TREND <- HI_fe_2012_TREND[["p_fe_w_trend"]][["Women_HItotALL"]]
	Women_HItotALL_2007_TREND <- HI_fe_2007_TREND[["p_fe_w_trend"]][["Women_HItotALL"]]
	Women_HItotALL_2019_SEX_EDU1 <- HI_fe_2019_SEX_EDU[["p_fe_w"]][["Women edu3=1_HItotALL"]]
	Women_HItotALL_2019_SEX_EDU2 <- HI_fe_2019_SEX_EDU[["p_fe_w"]][["Women edu3=2_HItotALL"]]
	Women_HItotALL_2019_SEX_EDU3 <- HI_fe_2019_SEX_EDU[["p_fe_w"]][["Women edu3=3_HItotALL"]]
	Women_HItotALL_2019_SEX_BMI1 <- HI_fe_2019_SEX_BMI[["p_fe_w"]][["Women bmi2=1_HItotALL"]]
	Women_HItotALL_2019_SEX_BMI2 <- HI_fe_2019_SEX_BMI[["p_fe_w"]][["Women bmi2=2_HItotALL"]]
	Women_HItotALL_2019_SEX_URB1 <- HI_fe_2019_SEX_URB[["p_fe_w"]][["Women urb3=1_HItotALL"]]
	Women_HItotALL_2019_SEX_URB2 <- HI_fe_2019_SEX_URB[["p_fe_w"]][["Women urb3=2_HItotALL"]]
	Women_HItotALL_2019_SEX_URB3 <- HI_fe_2019_SEX_URB[["p_fe_w"]][["Women urb3=3_HItotALL"]]
	Women_HItotALL_2019_SEX_REG1 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=1_HItotALL"]]
	Women_HItotALL_2019_SEX_REG2 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=2_HItotALL"]]
	Women_HItotALL_2019_SEX_REG3 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=3_HItotALL"]]
	Women_HItotALL_2019_SEX_REG4 <- HI_fe_2019_SEX_REG[["p_fe_w"]][["Women reg4=4_HItotALL"]]
	
#Hou alleen de rij met de vrouwen 18-50 jaar
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_ONLY) == "(17,50]")
	Women_HIfdALL_2019_SEX_ONLY_1850 <- Women_HIfdALL_2019_SEX_ONLY[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_TREND) == "(17,50]")
	Women_HIfdALL_2019_TREND_1850 <- Women_HIfdALL_2019_TREND[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2012_TREND) == "(17,50]")
	Women_HIfdALL_2012_TREND_1850 <- Women_HIfdALL_2012_TREND[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2007_TREND) == "(17,50]")
	Women_HIfdALL_2007_TREND_1850 <- Women_HIfdALL_2007_TREND[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_EDU1) == "(17,50]")
	Women_HIfdALL_2019_SEX_EDU1_1850 <- Women_HIfdALL_2019_SEX_EDU1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_EDU2) == "(17,50]")
	Women_HIfdALL_2019_SEX_EDU2_1850 <- Women_HIfdALL_2019_SEX_EDU2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_EDU3) == "(17,50]")
	Women_HIfdALL_2019_SEX_EDU3_1850 <- Women_HIfdALL_2019_SEX_EDU3[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_BMI1) == "(17,50]")
	Women_HIfdALL_2019_SEX_BMI1_1850 <- Women_HIfdALL_2019_SEX_BMI1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_BMI2) == "(17,50]")
	Women_HIfdALL_2019_SEX_BMI2_1850 <- Women_HIfdALL_2019_SEX_BMI2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_URB1) == "(17,50]")
	Women_HIfdALL_2019_SEX_URB1_1850 <- Women_HIfdALL_2019_SEX_URB1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_URB2) == "(17,50]")
	Women_HIfdALL_2019_SEX_URB2_1850 <- Women_HIfdALL_2019_SEX_URB2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_URB3) == "(17,50]")
	Women_HIfdALL_2019_SEX_URB3_1850 <- Women_HIfdALL_2019_SEX_URB3[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_REG1) == "(17,50]")
	Women_HIfdALL_2019_SEX_REG1_1850 <- Women_HIfdALL_2019_SEX_REG1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_REG2) == "(17,50]")
	Women_HIfdALL_2019_SEX_REG2_1850 <- Women_HIfdALL_2019_SEX_REG2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_REG3) == "(17,50]")
	Women_HIfdALL_2019_SEX_REG3_1850 <- Women_HIfdALL_2019_SEX_REG3[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HIfdALL_2019_SEX_REG4) == "(17,50]")
	Women_HIfdALL_2019_SEX_REG4_1850 <- Women_HIfdALL_2019_SEX_REG4[row_index,, , drop = FALSE]
	
	row_index <- which(rownames(Women_HItotALL_2019_SEX_ONLY) == "(17,50]")
	Women_HItotALL_2019_SEX_ONLY_1850 <- Women_HItotALL_2019_SEX_ONLY[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_TREND) == "(17,50]")
	Women_HItotALL_2019_TREND_1850 <- Women_HItotALL_2019_TREND[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2012_TREND) == "(17,50]")
	Women_HItotALL_2012_TREND_1850 <- Women_HItotALL_2012_TREND[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2007_TREND) == "(17,50]")
	Women_HItotALL_2007_TREND_1850 <- Women_HItotALL_2007_TREND[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_EDU1) == "(17,50]")
	Women_HItotALL_2019_SEX_EDU1_1850 <- Women_HItotALL_2019_SEX_EDU1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_EDU2) == "(17,50]")
	Women_HItotALL_2019_SEX_EDU2_1850 <- Women_HItotALL_2019_SEX_EDU2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_EDU3) == "(17,50]")
	Women_HItotALL_2019_SEX_EDU3_1850 <- Women_HItotALL_2019_SEX_EDU3[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_BMI1) == "(17,50]")
	Women_HItotALL_2019_SEX_BMI1_1850 <- Women_HItotALL_2019_SEX_BMI1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_BMI2) == "(17,50]")
	Women_HItotALL_2019_SEX_BMI2_1850 <- Women_HItotALL_2019_SEX_BMI2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_URB1) == "(17,50]")
	Women_HItotALL_2019_SEX_URB1_1850 <- Women_HItotALL_2019_SEX_URB1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_URB2) == "(17,50]")
	Women_HItotALL_2019_SEX_URB2_1850 <- Women_HItotALL_2019_SEX_URB2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_URB3) == "(17,50]")
	Women_HItotALL_2019_SEX_URB3_1850 <- Women_HItotALL_2019_SEX_URB3[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_REG1) == "(17,50]")
	Women_HItotALL_2019_SEX_REG1_1850 <- Women_HItotALL_2019_SEX_REG1[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_REG2) == "(17,50]")
	Women_HItotALL_2019_SEX_REG2_1850 <- Women_HItotALL_2019_SEX_REG2[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_REG3) == "(17,50]")
	Women_HItotALL_2019_SEX_REG3_1850 <- Women_HItotALL_2019_SEX_REG3[row_index,, , drop = FALSE]
	row_index <- which(rownames(Women_HItotALL_2019_SEX_REG4) == "(17,50]")
	Women_HItotALL_2019_SEX_REG4_1850 <- Women_HItotALL_2019_SEX_REG4[row_index,, , drop = FALSE]
	
	####Berekenen van de prevalence of iron inadequacy dmv Beaton's Probability Approach ####
# Eerst EFSA volldige info over ijzerverliezen en requirement verwerken
# We hebben van EFSA de volledige verdeling van ijzerverliezen gekregen. Deze moet nog omgerekend worden naar ijzerbehoefte verdeling
	
# Inladen data (randomly generated values of the iron losses):
	EFSA_losses <- read.csv("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/Extra data van EFSA/iron_losses_EFSA.csv")
# Hieruit alle percentielen berekenen die we nodig hebben (P0, P0.01, P0.02 .. P99.98, P99.99, P100)
	EFSA_percentiles <- data.frame(
		Percentile=seq(0, 1, 0.001),
		iron_loss=quantile(EFSA_losses$iron_loss, probs = seq(0, 1, 0.001))
	)
	print(EFSA_percentiles)
	
# Calculate the requirement, based on an absorption of 18%
# En de curve moet omgedraaid worden, want bij een hogere inname, is juist een lagere kans. Dit staat nu onder probability
	library(dplyr)
# Create the new dataframe by adding a variable
	EFSA_requirement <- EFSA_percentiles %>%
		mutate(iron_req = (iron_loss / 0.18),
			probability = (1-Percentile))
	
# Print the new dataframe
	print(EFSA_requirement)
# Plot the EFSA requirement
	plot(EFSA_requirement$iron_req, EFSA_requirement$probability)
# Check: bij P50 moet de requirement 7.3 zijn:
	print(EFSA_requirement$iron_req[EFSA_requirement$probability == 0.5]) #klopt
# en wat is de hoogste inname?
	print(EFSA_requirement$iron_req[EFSA_requirement$probability == 0]) #25.228
# en wat is de laagste inname?
	print(EFSA_requirement$iron_req[EFSA_requirement$probability == 1]) #0.005
	
# Met deze info is een functie voor de Probabilty Approach gemaakt, zie hieronder
# De functie hiervoor inladen: f.calc.prev.FULL.ci.R 
	source("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/Probability Approach ijzer/f.calc.prev.FULL.ci.R")
	
# Functie toepassen op gebruikelijke inname uit voeding, voeding+supp voor alle subgroepen en trend
# Met deze stap bereken je dus de prevalentie door middel van de Probabilty Approach
# Dmv de functie wordt de prevalentie + LB en UB berekend
	Prev_Women_HIfdALL_2019_SEX_ONLY_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_ONLY_1850)
	Prev_Women_HIfdALL_2019_TREND_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_TREND_1850)
	Prev_Women_HIfdALL_2012_TREND_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2012_TREND_1850)
	Prev_Women_HIfdALL_2007_TREND_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2007_TREND_1850)
	Prev_Women_HIfdALL_2019_SEX_EDU1_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_EDU1_1850)
	Prev_Women_HIfdALL_2019_SEX_EDU2_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_EDU2_1850)
	Prev_Women_HIfdALL_2019_SEX_EDU3_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_EDU3_1850)
	Prev_Women_HIfdALL_2019_SEX_BMI1_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_BMI1_1850)
	Prev_Women_HIfdALL_2019_SEX_BMI2_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_BMI2_1850)
	Prev_Women_HIfdALL_2019_SEX_URB1_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_URB1_1850)
	Prev_Women_HIfdALL_2019_SEX_URB2_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_URB2_1850)
	Prev_Women_HIfdALL_2019_SEX_URB3_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_URB3_1850)
	Prev_Women_HIfdALL_2019_SEX_REG1_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_REG1_1850)
	Prev_Women_HIfdALL_2019_SEX_REG2_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_REG2_1850)
	Prev_Women_HIfdALL_2019_SEX_REG3_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_REG3_1850)
	Prev_Women_HIfdALL_2019_SEX_REG4_1850 <- f.calc.prev.FULL.ci(Women_HIfdALL_2019_SEX_REG4_1850)
	
	Prev_Women_HItotALL_SEX_ONLY_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_ONLY_1850)
	Prev_Women_HItotALL_2019_TREND_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_TREND_1850)
	Prev_Women_HItotALL_2012_TREND_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2012_TREND_1850)
	Prev_Women_HItotALL_2007_TREND_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2007_TREND_1850)
	Prev_Women_HItotALL_2019_SEX_EDU1_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_EDU1_1850)
	Prev_Women_HItotALL_2019_SEX_EDU2_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_EDU2_1850)
	Prev_Women_HItotALL_2019_SEX_EDU3_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_EDU3_1850)
	Prev_Women_HItotALL_2019_SEX_BMI1_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_BMI1_1850)
	Prev_Women_HItotALL_2019_SEX_BMI2_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_BMI2_1850)
	Prev_Women_HItotALL_2019_SEX_URB1_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_URB1_1850)
	Prev_Women_HItotALL_2019_SEX_URB2_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_URB2_1850)
	Prev_Women_HItotALL_2019_SEX_URB3_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_URB3_1850)
	Prev_Women_HItotALL_2019_SEX_REG1_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_REG1_1850)
	Prev_Women_HItotALL_2019_SEX_REG2_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_REG2_1850)
	Prev_Women_HItotALL_2019_SEX_REG3_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_REG3_1850)
	Prev_Women_HItotALL_2019_SEX_REG4_1850 <- f.calc.prev.FULL.ci(Women_HItotALL_2019_SEX_REG4_1850)
	
# Titel van de rijen aanpassen zodat we de data kunnen samenvoegen en je weet welke rij bij welke dataset hoort
	rownames(Prev_Women_HIfdALL_2019_SEX_ONLY_1850) <- "Prev_Women_HIfdALL_2019_SEX_ONLY_1850"
	rownames(Prev_Women_HIfdALL_2019_TREND_1850) <- "Prev_Women_HIfdALL_2019_TREND_1850" 
	rownames(Prev_Women_HIfdALL_2012_TREND_1850) <-  "Prev_Women_HIfdALL_2012_TREND_1850"
	rownames(Prev_Women_HIfdALL_2007_TREND_1850) <-  "Prev_Women_HIfdALL_2007_TREND_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_EDU1_1850) <- "Prev_Women_HIfdALL_2019_SEX_EDU1_1850" 
	rownames(Prev_Women_HIfdALL_2019_SEX_EDU2_1850) <-  "Prev_Women_HIfdALL_2019_SEX_EDU2_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_EDU3_1850) <-  "Prev_Women_HIfdALL_2019_SEX_EDU3_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_BMI1_1850) <-  "Prev_Women_HIfdALL_2019_SEX_BMI1_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_BMI2_1850) <-  "Prev_Women_HIfdALL_2019_SEX_BMI2_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_URB1_1850) <-  "Prev_Women_HIfdALL_2019_SEX_URB1_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_URB2_1850) <-  "Prev_Women_HIfdALL_2019_SEX_URB2_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_URB3_1850) <-  "Prev_Women_HIfdALL_2019_SEX_URB3_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_REG1_1850) <-  "Prev_Women_HIfdALL_2019_SEX_REG1_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_REG2_1850) <-  "Prev_Women_HIfdALL_2019_SEX_REG2_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_REG3_1850) <- "Prev_Women_HIfdALL_2019_SEX_REG3_1850"
	rownames(Prev_Women_HIfdALL_2019_SEX_REG4_1850) <-  "Prev_Women_HIfdALL_2019_SEX_REG4_1850"
	
	rownames(Prev_Women_HItotALL_SEX_ONLY_1850) <-  "Prev_Women_HItotALL_SEX_ONLY_1850"
	rownames(Prev_Women_HItotALL_2019_TREND_1850) <-  "Prev_Women_HItotALL_2019_TREND_1850"
	rownames(Prev_Women_HItotALL_2012_TREND_1850) <-  "Prev_Women_HItotALL_2012_TREND_1850"
	rownames(Prev_Women_HItotALL_2007_TREND_1850) <-  "Prev_Women_HItotALL_2007_TREND_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_EDU1_1850) <-  "Prev_Women_HItotALL_2019_SEX_EDU1_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_EDU2_1850) <-  "Prev_Women_HItotALL_2019_SEX_EDU2_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_EDU3_1850) <- "Prev_Women_HItotALL_2019_SEX_EDU3_1850" 
	rownames(Prev_Women_HItotALL_2019_SEX_BMI1_1850) <-  "Prev_Women_HItotALL_2019_SEX_BMI1_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_BMI2_1850) <-  "Prev_Women_HItotALL_2019_SEX_BMI2_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_URB1_1850) <-  "Prev_Women_HItotALL_2019_SEX_URB1_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_URB2_1850) <-  "Prev_Women_HItotALL_2019_SEX_URB2_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_URB3_1850) <- "Prev_Women_HItotALL_2019_SEX_URB3_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_REG1_1850) <-  "Prev_Women_HItotALL_2019_SEX_REG1_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_REG2_1850) <-  "Prev_Women_HItotALL_2019_SEX_REG2_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_REG3_1850) <-  "Prev_Women_HItotALL_2019_SEX_REG3_1850"
	rownames(Prev_Women_HItotALL_2019_SEX_REG4_1850) <-  "Prev_Women_HItotALL_2019_SEX_REG4_1850"
	
# Alles samenvoegen in 1 dataset
	totaal_prev_fe_women_PA <-rbind(Prev_Women_HIfdALL_2019_SEX_ONLY_1850,
		Prev_Women_HIfdALL_2019_TREND_1850,
		Prev_Women_HIfdALL_2012_TREND_1850,
		Prev_Women_HIfdALL_2007_TREND_1850,
		Prev_Women_HIfdALL_2019_SEX_EDU1_1850, 
		Prev_Women_HIfdALL_2019_SEX_EDU2_1850,
		Prev_Women_HIfdALL_2019_SEX_EDU3_1850,
		Prev_Women_HIfdALL_2019_SEX_BMI1_1850,
		Prev_Women_HIfdALL_2019_SEX_BMI2_1850,
		Prev_Women_HIfdALL_2019_SEX_URB1_1850,
		Prev_Women_HIfdALL_2019_SEX_URB2_1850,
		Prev_Women_HIfdALL_2019_SEX_URB3_1850,
		Prev_Women_HIfdALL_2019_SEX_REG1_1850,
		Prev_Women_HIfdALL_2019_SEX_REG2_1850,
		Prev_Women_HIfdALL_2019_SEX_REG3_1850,
		Prev_Women_HIfdALL_2019_SEX_REG4_1850,
		Prev_Women_HItotALL_SEX_ONLY_1850,
		Prev_Women_HItotALL_2019_TREND_1850,
		Prev_Women_HItotALL_2012_TREND_1850,
		Prev_Women_HItotALL_2007_TREND_1850,
		Prev_Women_HItotALL_2019_SEX_EDU1_1850,
		Prev_Women_HItotALL_2019_SEX_EDU2_1850,
		Prev_Women_HItotALL_2019_SEX_EDU3_1850, 
		Prev_Women_HItotALL_2019_SEX_BMI1_1850,
		Prev_Women_HItotALL_2019_SEX_BMI2_1850,
		Prev_Women_HItotALL_2019_SEX_URB1_1850,
		Prev_Women_HItotALL_2019_SEX_URB2_1850,
		Prev_Women_HItotALL_2019_SEX_URB3_1850,
		Prev_Women_HItotALL_2019_SEX_REG1_1850,
		Prev_Women_HItotALL_2019_SEX_REG2_1850,
		Prev_Women_HItotALL_2019_SEX_REG3_1850,
		Prev_Women_HItotALL_2019_SEX_REG4_1850)
# AFRONDEN OP 1 DECIMAAL!
	library(dplyr)
	totaal_prev_fe_women_PA <- totaal_prev_fe_women_PA %>%                   # Using dplyr functions
		mutate_if(is.numeric,
			round,
			digits = 1)
	View(totaal_prev_fe_women_PA)
	
# Wegschrijven naar excel
	library(openxlsx)
	write.xlsx(totaal_prev_fe_women_PA, file="R:/Projecten/V050042 Voeding-monitoring/3. GD_VCP2019/3.d Analyse/nutrients/output/Ijzer_vrouwen/Probability approach schattingen ijzer vrouwen 18_50.xlsx", rowNames=TRUE)
	
}