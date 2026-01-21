
if(FALSE){  ### Met deze constructie wordt dit script NIET gerund by maken package
	
	library(SPADE.RIVM)
	library(sas7bdat)
	library(openxlsx)
	library(dplyr)
	
	#### Inladen DRI datasets ####
	EAR_EFSA <- read.xlsx("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/DRIs/EAR_PW.xlsx")
	EAR_EFSA2 <- read.xlsx("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/DRIs/EAR_fe.xlsx")
	EAR_IoM <- read.xlsx("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/DRIs/EAR_fe_IoM.xlsx")
	
	#### Berekening gebruikelijke innames uit voeding - puntschatting ####
#Inladen dataset
	DNFCS1216_food <- read.sas7bdat("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SAS/Nieuw berekende datasets/cons_food_nut_per_day_spade.sas7bdat")
	
	names(DNFCS1216_food)
	names(DNFCS1216_food)[1] <- "id"
	names(DNFCS1216_food)<- tolower(names(DNFCS1216_food))
	names(DNFCS1216_food)
	
#dataset aanmaken enkel vrouwen vruchtbare leeftijd
	DNFCS1216_chbage <- DNFCS1216_food [DNFCS1216_food$chbage == 1, ] #848 waarnemingen, dus 424 vrouwen vr leeftijd
	
#Berekening ijzerinname uit voeding
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade(frml.ia = as.formula(paste(nms[ii]," ~ fp(age)")), 
				frml.if = "no.if",
				data = DNFCS1216_chbage,
				min.age = 20,
				max.age = 45,
				sex.label = "female",
				weights.name = "w_demog_season_wk_wknd",
				age.classes = c(19,45),
				EAR.names = c("EAR_EFSA", "EAR_EFSA2"),
				seed=20180524,
				#prb = seq(0, by = 0.005, to = 1), 
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				output.name = paste0("DNFCS1216_chbage_f_1_79_PW_", nms[ii], "_P_extra"),
				spade.output.path ="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Puntschattingen/"
			))}
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade.bootstrap(FUN=f.spade, 
				frml.ia = as.formula(paste(nms[ii]," ~ fp(age)")), 
				frml.if = "no.if",
				data = DNFCS1216_chbage,
				min.age = 20,
				max.age = 45,
				sex.label = "female",
				weights.name = "w_demog_season_wk_wknd",
				age.classes = c(19,45),
				EAR.names = c("EAR_EFSA", "EAR_EFSA2"),
				seed=20180524,
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				n.boot = 200,
				output.name = paste0("DNFCS1216_food_f_1_79_PW_", nms[ii], "_P_extra"),
				spade.output.path ="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Bootstrap/"
			))}
	
#Toetsen aan de norm van het IoM (EAR cut-point)
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade(frml.ia = as.formula(paste(nms[ii]," ~ fp(age)")), 
				frml.if = "no.if",
				data = DNFCS1216_chbage,
				min.age = 20,
				max.age = 45,
				sex.label = "female",
				weights.name = "w_demog_season_wk_wknd",
				age.classes = c(19,45),
				EAR.names = c("EAR_IoM"),
				seed=20180524,
				#prb = seq(0, by = 0.005, to = 1), 
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				output.name = paste0("DNFCS1216_chbage_f_1_79_PW_", nms[ii], "_P_extra_IoM"),
				spade.output.path ="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Puntschattingen/"
			))}
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade.bootstrap(FUN=f.spade, 
				frml.ia = as.formula(paste(nms[ii]," ~ fp(age)")), 
				frml.if = "no.if",
				data = DNFCS1216_chbage,
				min.age = 20,
				max.age = 45,
				sex.label = "female",
				weights.name = "w_demog_season_wk_wknd",
				age.classes = c(19,45),
				EAR.names = c("EAR_IoM"),
				seed=20180524,
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				n.boot = 200,
				output.name = paste0("DNFCS1216_food_f_1_79_PW_", nms[ii], "_P_extra_IoM"),
				spade.output.path ="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Bootstrap/"
			))}
	################################
	
	#### Berekening gebruikelijke innames uit voeding + supplementen - puntschatting ####
#Inladen dataset
	DNFCS1216_foodsup <- read.sas7bdat("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SAS/Nieuw berekende datasets/cons_food_supp_nut_per_day_spade.sas7bdat")
	
	names(DNFCS1216_foodsup)
	names(DNFCS1216_foodsup)[1] <- "id"
	names(DNFCS1216_foodsup)<- tolower(names(DNFCS1216_foodsup))
	names(DNFCS1216_foodsup)
	
#dataset aanmaken enkel vrouwen vruchtbare leeftijd
	DNFCS1216_fs_chbage <- DNFCS1216_foodsup [DNFCS1216_foodsup$chbage == 1, ]
	
#Voeding + supplementen - puntschatting 
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade3(frml.ia.nonsu = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts never-users 
				frml.if.nonsu = "no.if", # formula intake frequencies never-users 
				frml.ia.su = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts suppl-users 
				frml.if.su = "no.if", # formula intake frequencies suppl-users 
				frml.ia.supp = as.formula(paste0("s_", nms[ii]," ~ age + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				frml.if.supp = as.formula(paste0("s_", nms[ii], " ~ cs(age) + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				supp.user.name = paste0(nms[ii],"_user"), 
				only.users.ok = FALSE, # there are never-users and users of supplements present 
				data = DNFCS1216_fs_chbage, 
				min.age = 20, 
				max.age = 45, 
				EAR.names = c("EAR_EFSA", "EAR_EFSA2"),
				sex.label = "female", 
				seed = 20180524, 
				age.classes = c(19,45), 
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				weights.name = "w_demog_season_wk_wknd", 
				output.name = paste0("spade3_DNFCS1216_fs_chbage_", nms[ii], "_f_20_45_freq_extra"),
				spade.output.path = "R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Puntschattingen supplementen/"))}
	
#Voeding + supplementen - bootstrap
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade.bootstrap(FUN=f.spade3,
				frml.ia.nonsu = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts never-users 
				frml.if.nonsu = "no.if", # formula intake frequencies never-users 
				frml.ia.su = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts suppl-users 
				frml.if.su = "no.if", # formula intake frequencies suppl-users 
				frml.ia.supp = as.formula(paste0("s_", nms[ii]," ~ age + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				frml.if.supp = as.formula(paste0("s_", nms[ii], " ~ cs(age) + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				supp.user.name = paste0(nms[ii],"_user"), 
				only.users.ok = FALSE, # there are never-users and users of supplements present 
				data = DNFCS1216_fs_chbage, 
				min.age = 20, 
				max.age = 45, 
				EAR.names = c("EAR_EFSA", "EAR_EFSA2"),
				sex.label = "female", 
				seed = 20180524, 
				age.classes = c(19,45), 
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				n.boot = 200,
				weights.name = "w_demog_season_wk_wknd", 
				output.name = paste0("spade3_DNFCS1216_fs_chbage_", nms[ii], "_f_20_45_freq_extra"),
				spade.output.path = "R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Bootstrap supplementen/"))}
	
#Toetsen aan de norm van IoM (EAR cut-point)
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade3(frml.ia.nonsu = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts never-users 
				frml.if.nonsu = "no.if", # formula intake frequencies never-users 
				frml.ia.su = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts suppl-users 
				frml.if.su = "no.if", # formula intake frequencies suppl-users 
				frml.ia.supp = as.formula(paste0("s_", nms[ii]," ~ age + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				frml.if.supp = as.formula(paste0("s_", nms[ii], " ~ cs(age) + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				supp.user.name = paste0(nms[ii],"_user"), 
				only.users.ok = FALSE, # there are never-users and users of supplements present 
				data = DNFCS1216_fs_chbage, 
				min.age = 20, 
				max.age = 45, 
				EAR.names = c("EAR_IoM"),
				sex.label = "female", 
				seed = 20180524, 
				age.classes = c(19,45), 
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				weights.name = "w_demog_season_wk_wknd", 
				output.name = paste0("spade3_DNFCS1216_fs_chbage_", nms[ii], "_f_20_45_freq_extra_IoM"),
				spade.output.path = "R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Puntschattingen supplementen/"))}
	
#Voeding + supplementen - bootstrap
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(f.spade.bootstrap(FUN=f.spade3,
				frml.ia.nonsu = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts never-users 
				frml.if.nonsu = "no.if", # formula intake frequencies never-users 
				frml.ia.su = as.formula(paste(nms[ii]," ~ fp(age)")), # formula intake amounts suppl-users 
				frml.if.su = "no.if", # formula intake frequencies suppl-users 
				frml.ia.supp = as.formula(paste0("s_", nms[ii]," ~ age + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				frml.if.supp = as.formula(paste0("s_", nms[ii], " ~ cs(age) + ffq_mult_win + ffq_mult_rest + ffq_multmin_win + ffq_multmin_rest + ffq_", nms[ii], "_win + ffq_", nms[ii], "_rest")), 
				supp.user.name = paste0(nms[ii],"_user"), 
				only.users.ok = FALSE, # there are never-users and users of supplements present 
				data = DNFCS1216_fs_chbage, 
				min.age = 20, 
				max.age = 45, 
				EAR.names = c("EAR_IoM"),
				sex.label = "female", 
				seed = 20180524, 
				age.classes = c(19,45), 
				prb = c(0, 0.25, 1:99, 99.75, 100)/100,
				n.boot = 200,
				weights.name = "w_demog_season_wk_wknd", 
				output.name = paste0("spade3_DNFCS1216_fs_chbage_", nms[ii], "_f_20_45_freq_extra_IoM"),
				spade.output.path = "R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Bootstrap supplementen/"))}
	############################
	
	##### Sensitiviteits analyse, wat als de ijzerinnameverdeling in de populatie veel lager is? ######
	
#Dataset aanpassen op 5 manieren: -10%, -20%, -30%, -40%, -50%
	DNFCS1216_chbage10 <- DNFCS1216_chbage
	DNFCS1216_chbage10$fe <- DNFCS1216_chbage$fe*0.90
	DNFCS1216_chbage20 <- DNFCS1216_chbage
	DNFCS1216_chbage20$fe <- DNFCS1216_chbage$fe*0.80
	DNFCS1216_chbage30 <- DNFCS1216_chbage
	DNFCS1216_chbage30$fe <- DNFCS1216_chbage$fe*0.70
	DNFCS1216_chbage40 <- DNFCS1216_chbage
	DNFCS1216_chbage40$fe <- DNFCS1216_chbage$fe*0.60
	DNFCS1216_chbage50 <- DNFCS1216_chbage
	DNFCS1216_chbage50$fe <- DNFCS1216_chbage$fe*0.50
	
#Berekening gebruikelijke ijzerinname uit voeding voor lagere innameniveaus
	nms <- c("fe")
	data <- c("DNFCS1216_chbage10", "DNFCS1216_chbage20", "DNFCS1216_chbage30", "DNFCS1216_chbage40", "DNFCS1216_chbage50")
	for (jj in 1: length(data)){
		for (ii in 1:length(nms)){
			try(f.spade(frml.ia = as.formula(paste(nms[ii]," ~ fp(age)")), 
					frml.if = "no.if",
					data = data[jj],
					min.age = 20,
					max.age = 45,
					sex.label = "female",
					weights.name = "w_demog_season_wk_wknd",
					age.classes = c(19,45),
					EAR.names = c("EAR_EFSA", "EAR_IoM"),
					seed=20180524,
					#prb = seq(0, by = 0.005, to = 1), 
					prb = c(0, 0.25, 1:99, 99.75, 100)/100,
					output.name = paste0(data[jj],"_f_1_79_PW_", nms[ii], "_P_extra"),
					spade.output.path ="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Puntschattingen/"
				))}}
	
	nms <- c("fe")
	data <- c("DNFCS1216_chbage10", "DNFCS1216_chbage20", "DNFCS1216_chbage30", "DNFCS1216_chbage40", "DNFCS1216_chbage50")
	for (jj in 1: length(data)){
		for (ii in 1:length(nms)){
			try(f.spade.bootstrap(FUN=f.spade, 
					frml.ia = as.formula(paste(nms[ii]," ~ fp(age)")), 
					frml.if = "no.if",
					data = data[jj],
					min.age = 20,
					max.age = 45,
					sex.label = "female",
					weights.name = "w_demog_season_wk_wknd",
					age.classes = c(19,45),
					EAR.names = c("EAR_EFSA", "EAR_IoM"),
					seed=20180524,
					prb = c(0, 0.25, 1:99, 99.75, 100)/100,
					n.boot = 200,
					output.name = paste0(data[jj],"_f_1_79_PW_", nms[ii], "_P_extra"),
					spade.output.path ="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/SPADE/Bootstrap/"
				))}}
	##################################################
	
	#### Alle gebruikelijke inname arrays inladen ####
# Want voor om de functie voor de Probability Approach te kunnen gebruiken, heb je de arrays nodig 
	
#Inladen habitual intakes - uit voeding
	path <- paste0("R:/Projecten/V050043 Voeding-onderzoek/",
		"3. MB_Voedingsnormen/2021//evaluatie inname en status zwangere vrouwen/",
		"Analyses/SPADE/Bootstrap/4_r_binaries/")
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(
			load(paste0(path,
					paste0("boot_spade_DNFCS1216_food_f_1_79_PW_", nms[ii], "_P_extra_array.bin"))))}
	
	HI_fe_boot200 <- boot_spade_DNFCS1216_food_f_1_79_PW_fe_P_extra_array
	
#Inladen habitual intakes - uit voeding + supplementen
	path <- paste0("R:/Projecten/V050043 Voeding-onderzoek/",
		"3. MB_Voedingsnormen/2021//evaluatie inname en status zwangere vrouwen/",
		"Analyses/SPADE/Bootstrap supplementen/4_r_binaries/")
	nms <- c("fe")
	for (ii in 1:length(nms)){
		try(
			load(paste0(path,
					paste0("boot_spade3_DNFCS1216_fs_chbage_", nms[ii], "_f_20_45_freq_extra_array.bin"))))}
	
	HI_fe_supp_boot200 <- boot_spade3_DNFCS1216_fs_chbage_fe_f_20_45_freq_extra_array$HItotALL
	
#Inladen habitual intakes - uit voeding scenario's
	
	path <- paste0("R:/Projecten/V050043 Voeding-onderzoek/",
		"3. MB_Voedingsnormen/2021//evaluatie inname en status zwangere vrouwen/",
		"Analyses/SPADE/Bootstrap/4_r_binaries/")
	
	data <- c("DNFCS1216_chbage10", "DNFCS1216_chbage20", "DNFCS1216_chbage30", "DNFCS1216_chbage40", "DNFCS1216_chbage50")
	nms <- c("fe")
	for (jj in 1:length(data)){
		for (ii in 1:length(nms)){
			try(
				load(paste0(path,
						paste0("boot_spade_", data[jj], "_f_1_79_PW_", nms[ii], "_P_extra_array.bin"))))}}
	
	HI_fe_boot10 <- boot_spade_DNFCS1216_chbage10_f_1_79_PW_fe_P_extra_array
	HI_fe_boot20 <- boot_spade_DNFCS1216_chbage20_f_1_79_PW_fe_P_extra_array
	HI_fe_boot30 <- boot_spade_DNFCS1216_chbage30_f_1_79_PW_fe_P_extra_array
	HI_fe_boot40 <- boot_spade_DNFCS1216_chbage40_f_1_79_PW_fe_P_extra_array
	HI_fe_boot50 <- boot_spade_DNFCS1216_chbage50_f_1_79_PW_fe_P_extra_array
	
	
	##### EFSA volldige info over ijzerverliezen en requirement verwerken #####
#We hebben van EFSA de volledige verdeling van ijzerverliezen gekregen. Deze moet nog omgerekend worden naar ijzerbehoefte verdeling
	
#Inladen data (randomly generated values of the iron losses):
	EFSA_losses <- read.csv("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/Extra data van EFSA/iron_losses_EFSA.csv")
#Hieruit alle percentielen berekenen die we nodig hebben (P0, P0.01, P0.02 .. P99.98, P99.99, P100)
	EFSA_percentiles <- data.frame(
		Percentile=seq(0, 1, 0.001),
		iron_loss=quantile(EFSA_losses$iron_loss, probs = seq(0, 1, 0.001))
	)
	print(EFSA_percentiles)
	
#Calculate the requirement, based on an absorption of 18%
#En de curve moet omgedraaid worden, want bij een hogere inname, is juist een lagere kans. Dit staat nu onder probability
	library(dplyr)
# Create the new dataframe by adding a variable
	EFSA_requirement <- EFSA_percentiles %>%
		mutate(iron_req = (iron_loss / 0.18),
			probability = (1-Percentile))
	
# Print the new dataframe
	print(EFSA_requirement)
#Plot the EFSA requirement
	plot(EFSA_requirement$iron_req, EFSA_requirement$probability)
#Check: bij P50 moet de requirement 7.3 zijn:
	print(EFSA_requirement$iron_req[EFSA_requirement$probability == 0.5]) #klopt
#en wat is de hoogste inname?
	print(EFSA_requirement$iron_req[EFSA_requirement$probability == 0]) #25.228
#en wat is de laagste inname?
	print(EFSA_requirement$iron_req[EFSA_requirement$probability == 1]) #0.005
	
	##Wegschrijven naar excel voor supplementary table in artikel
#Eerst percentielen juist aanpassen, want stonden nog niet als getallen tussen 0 en 100
	EFSA_requirement2 <- EFSA_requirement %>%
		mutate(Percentile = (Percentile*100))
#Dan daadwerkelijk wegschrijven
	library(writexl)
	write_xlsx(EFSA_requirement2,"R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/IJzer verliezen en requirement FULL EFSA.xlsx")
	
#Nu hebben we de volledige verdeling. Deze moet gekoppeld worden aan een inname, om de probability op inadequate intake te berekenen
#want: bijv bij een ijzerinname van 7.3 is de kans 0.5. Hoe zit dit voor alle innames in de NL bevolking?
# Create a function for calculating the probability for a given x
	calculateprob <- function(x) {
		approx(EFSA_requirement$iron_req, EFSA_requirement$probability, xout = x)$y
	}
	
# Test the function with a specific x value
	print(calculateprob(c(0.0051, 3, 5, 7.3, 9, 20, 25.227))) #0.99998, 0.893, 0.730, 0.501, 0.341, 0.527, 0.0000006
	
	###### PROBABILITY APPROACH ######
#Dan kunnen we nu de prevalence of inadequacy berekenen met de probability approach op 2 manieren:
#1. Gebruik maken van de volledige behoefteverdeling van EFSA en geen aanname doen over de vorm van de verdeling
#2. IoM methode
	
	#### 1. PA BEREKENING MET FULL REQUIREMENT DISTRIBUTION EFSA #####
	### Calculate the prevalence of inadequate intake based on the FULL requirement distribution of EFSA
# Calculateprob functie van hierboven zit verwerkt in de functie 
# f.calc.prev.FULL.ci waarin je vanuit de SPADE bootstrap array direct de 
# prevalence of inadequate iron intake kan berekenen en de 95%CI krijgt.
	
#f.calc.prev.FULL.ci functie inladen
	source("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/Probability Approach ijzer/f.calc.prev.FULL.ci.R")
#Functie toepassen op gebruikelijke inname uit voeding, voeding+supp en alle scenario's
	Prev_FULL_HI_fe_boot200<-f.calc.prev.FULL.ci(HI_fe_boot200)
	rownames(Prev_FULL_HI_fe_boot200) <- "prev_FULL_food"
	Prev_FULL_HI_fe_supp_boot200<-f.calc.prev.FULL.ci(HI_fe_supp_boot200)
	rownames(Prev_FULL_HI_fe_supp_boot200) <- "prev_FULL_foodsupp"
	Prev_FULL_HI_fe_boot10<-f.calc.prev.FULL.ci(HI_fe_boot10)
	rownames(Prev_FULL_HI_fe_boot10) <- "prev_FULL_food10"
	Prev_FULL_HI_fe_boot20<-f.calc.prev.FULL.ci(HI_fe_boot20)
	rownames(Prev_FULL_HI_fe_boot20) <- "prev_FULL_food20"
	Prev_FULL_HI_fe_boot30<-f.calc.prev.FULL.ci(HI_fe_boot30)
	rownames(Prev_FULL_HI_fe_boot30) <- "prev_FULL_food30"
	Prev_FULL_HI_fe_boot40<-f.calc.prev.FULL.ci(HI_fe_boot40)
	rownames(Prev_FULL_HI_fe_boot40) <- "prev_FULL_food40"
	Prev_FULL_HI_fe_boot50<-f.calc.prev.FULL.ci(HI_fe_boot50)
	rownames(Prev_FULL_HI_fe_boot50) <- "prev_FULL_food50"
	
#Alle datasets bevatten nu de prevalentie puntschatting en het 95% CI
#Datasets samenvoegen tot 1 dataset
	
#Alle nutrienten samenvoegen in 1 dataframe
	totaal_prev_FULL_fe <-rbind(Prev_FULL_HI_fe_boot200, 
		Prev_FULL_HI_fe_supp_boot200, 
		Prev_FULL_HI_fe_boot10, 
		Prev_FULL_HI_fe_boot20,
		Prev_FULL_HI_fe_boot30,
		Prev_FULL_HI_fe_boot40,
		Prev_FULL_HI_fe_boot50)
#AFRONDEN OP 1 DECIMAAL!
	library(dplyr)
	totaal_prev_FULL_fe <- totaal_prev_FULL_fe %>%                   # Using dplyr functions
		mutate_if(is.numeric,
			round,
			digits = 1)
	View(totaal_prev_FULL_fe)
	
	### Voor de calculation example in de supplementary materials van het artikel de 
#   probability voor elke inname van elk percentiel berekenen (P0.25, P1, .. P99, P99.75)
	
	calculation_example<-calculateprob(c(3.772921829,4.520006173,4.976676136,5.272927827,5.482667808,5.657564299,5.816623361,5.958265718,6.085671957,6.196388195,6.309636521,6.415618681,6.516702813,6.599331834,6.688593126,6.778028403,6.860511997,6.93282007,7.015384883,7.085415471,7.155658366,7.2249677,7.289963474,7.35718129,7.423677145,7.488952434,7.548027767,7.612266229,7.680062331,7.737884951,7.802264343,7.860592615,7.922090649,7.98217506,8.038787271,8.101011941,8.155244278,8.217734556,8.274915668,8.33101986,8.384819258,8.442893384,8.501832695,8.561717687,8.618817473,8.673663906,8.729055255,8.783961868,8.839085303,8.89441435,8.950873534,9.004476411,9.063316431,9.119806198,9.175903701,9.232837335,9.291659725,9.348307977,9.406748091,9.46728462,9.530467913,9.591449803,9.655122802,9.715579965,9.781130639,9.848296673,9.911072263,9.977797538,10.04774564,10.11591614,10.18882375,10.25582659,10.32570151,10.3973079,10.46838849,10.55030881,10.62834346,10.71383021,10.79262725,10.87635591,10.9651257,11.06052145,11.15761209,11.26141969,11.36752824,11.48375988,11.59018849,11.72491279,11.8538683,11.99409479,12.14298351,12.31936196,12.49585429,12.6992106,12.90576146,13.17213124,13.49093321,13.8654443,14.39904963,15.25986905,16.83564402))
	
#Wegschrijven naar excel
	library(openxlsx)
	write.xlsx(calculation_example,file="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/Probability Approach ijzer/probability per percentiel ijzer.xlsx")
	
	##############################################################
	
	#### 2. PA BEREKENING MET IOM approach ####
	### Calculate the prevalence of inadequate intake based on the method of the IOM
# CalculateprobIOM functie zit verwerkt in de functie f.calc.prev.IOM.ci waarin 
# je vanuit de SPADE bootstrap array direct de prevalence of inadequate iron 
# intake kan berekenen en de 95%CI krijgt mbv de IOM methode.
	
# IOM heeft probabilities afgeleid voor ijzerinnames tussen bepaalde waardes
# Deze kan je vinden in tabel I-7 van 'Institute of Medicine Panel on 
# Micronutrients, Dietary Reference Intakes for Vitamin A, Vitamin K, Arsenic, 
# Boron, Chromium, Copper, Iodine, Iron, Manganese, Molybdenum, Nickel, Silicon,
# Vanadium, and Zinc. 2001, Washington (DC): National Academies Press (US).'
	
#f.calc.prev.IOM.ci.R functie inladen
	source("R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/Probability Approach ijzer/f.calc.prev.IOM.ci.R")
#Functie toepassen op gebruikelijke inname uit voeding, voeding+supp en alle scenario's
	Prev_IOM_HI_fe_boot200<-f.calc.prev.IOM.ci(HI_fe_boot200)
	rownames(Prev_IOM_HI_fe_boot200) <- "prev_IOM_food"
	Prev_IOM_HI_fe_supp_boot200<-f.calc.prev.IOM.ci(HI_fe_supp_boot200)
	rownames(Prev_IOM_HI_fe_supp_boot200) <- "prev_IOM_foodsupp"
	Prev_IOM_HI_fe_boot10<-f.calc.prev.IOM.ci(HI_fe_boot10)
	rownames(Prev_IOM_HI_fe_boot10) <- "prev_IOM_food10"
	Prev_IOM_HI_fe_boot20<-f.calc.prev.IOM.ci(HI_fe_boot20)
	rownames(Prev_IOM_HI_fe_boot20) <- "prev_IOM_food20"
	Prev_IOM_HI_fe_boot30<-f.calc.prev.IOM.ci(HI_fe_boot30)
	rownames(Prev_IOM_HI_fe_boot30) <- "prev_IOM_food30"
	Prev_IOM_HI_fe_boot40<-f.calc.prev.IOM.ci(HI_fe_boot40)
	rownames(Prev_IOM_HI_fe_boot40) <- "prev_IOM_food40"
	Prev_IOM_HI_fe_boot50<-f.calc.prev.IOM.ci(HI_fe_boot50)
	rownames(Prev_IOM_HI_fe_boot50) <- "prev_IOM_food50"
	
#Alle datasets bevatten nu de prevalentie puntschatting en het 95% CI
#Datasets samenvoegen tot 1 dataset
	
#Alle nutrienten samenvoegen in 1 dataframe
	totaal_prev_IOM_fe <-rbind(Prev_IOM_HI_fe_boot200, 
		Prev_IOM_HI_fe_supp_boot200, 
		Prev_IOM_HI_fe_boot10, 
		Prev_IOM_HI_fe_boot20,
		Prev_IOM_HI_fe_boot30,
		Prev_IOM_HI_fe_boot40,
		Prev_IOM_HI_fe_boot50)
#AFRONDEN OP 1 DECIMAAL!
	library(dplyr)
	totaal_prev_IOM_fe <- totaal_prev_IOM_fe %>%                   # Using dplyr functions
		mutate_if(is.numeric,
			round,
			digits = 1)
	View(totaal_prev_IOM_fe)
	
	###################################################
	
	#### ALLE PROBABILITY SCHATTINGEN SAMENVOEGEN IN 1 DATASET EN WEGSCHRIJVEN NAAR EXCEL
	totaal_prev_ALL_fe <-rbind(totaal_prev_FULL_fe, totaal_prev_IOM_fe)
	
#Convert rownames to columns
	totaal_prev_ALL_fe$variable <- rownames(totaal_prev_ALL_fe)
	
	library(openxlsx)
	write.xlsx(totaal_prev_ALL_fe,file="R:/Projecten/V050043 Voeding-onderzoek/3. MB_Voedingsnormen/2021/evaluatie inname en status zwangere vrouwen/Analyses/Probability method schattingen via R_ijzer.xlsx", rowNames=TRUE)
	
	
	################################# EINDE #######################################
}