 ######################################################################
# R on the open on demand R-server at the RIVM                    
# https://rivm-ood-l01p.rivm.ssc-campus.nl/
 ######################################################################
# rs1.rivm.nl ... rs4.rivm.nl  met persoonlijke map
# BINNEN Rstudio "/rivm/s/dekkersa/dekkersa.Rproj
# Dit is in WINDOWS map "S:\R\dekkersa"
######################################################################
# INSTALLING SPADE.RIVM from the source files in GITLAB
remotes::install_git("https://gitl01-int-p.rivm.nl/dekkersa/spade.rivmnwcore", 
	ref = "Branch_maintenance_by_Arnold", dependencies = TRUE)

# INSTALLING MIA.RIVM from the source files in GITLAB
remotes::install_git(
	"https://gitlab.rivm.nl/samsonl/Multiplex_Immunoassay_Analysis.git", 
	subdir = "drLumi", dependencies = TRUE)
remotes::install_git(
	"https://gitlab.rivm.nl/samsonl/Multiplex_Immunoassay_Analysis.git", 
	subdir = "MIA.RIVM", dependencies = TRUE)

#
# This file contains a number of handy tips of R commands
#

#
# Make a named vector with function setNames(object, nm)
#
setNames(object = 1:3, nm = letters[1:3])
#
# Get version number of a packages
#
packageVersion("SPADE.RIVM")

n# Change in version number "." into "_" (no dots in output names)
#
gsub("\\.", "_", packageVersion("SPADE.RIVM"))

# Sort the objects in memory by decreasing size
sort( sapply(ls(),function(x){format(object.size(x = get(x)), 
				standard = "legacy", units = "Mb")}), decreasing = TRUE) 

#---------------------------------------------------------------------------
#  Name of a data set from an function arguments
#---------------------------------------------------------------------------
as.character(substitute(eval(data)))[2]

#---------------------------------------------------------------------------
# Check of file xyz.xlsx nog open staat (ALS DEZE MAG WORDEN WEGGEHAALD)
#---------------------------------------------------------------------------
res <- try(!file.remove("xyz.xlsx", silent = T))
if(inherits(res, "try-error"))
	stop("\nPlease, close open Excel file with name: xyz.xlsx \n")

#---------------------------------------------------------------------------
# Combinatie twee factoren in e'e'n nieuwe
#---------------------------------------------------------------------------
new.factor <- interaction(factor1, factor2)

#---------------------------------------------------------------------------
# Plotten in Eclipse  gebruik dev.new() om iedere plot in eigen graphics
# scherm te maken
#---------------------------------------------------------------------------
dev.new() 

#---------------------------------------------------------------------------
# Ask for variables in frml.ia
#---------------------------------------------------------------------------
all.vars()

#---------------------------------------------------------------------------
# Split string on character "/", e.g "men / women" becomes c("men","women")
#---------------------------------------------------------------------------
strsplit("men / women", split = " / ")[[1]]
strsplit(c("men + women", as.character(~ girls + boys)[2]), split = " \\+ ")
unlist(strsplit(
		c("men + women", as.character(~ girls + boys)[2]), split = " \\+ "))
#---------------------------------------------------------------------------
# Take from "(123, 456]" second part as numeric: 456
#---------------------------------------------------------------------------
yrs <- c("(2,5]","(22,25]", "(1123, 1125]") # moet worden #[1]    5   25 1125
as.numeric(gsub("\\]", "", gsub("\\(([0-9]+)," , "", yrs)))

#---------------------------------------------------------------------------
# Ask for last change data of external files in "../Bestanden voor SIM" 
#---------------------------------------------------------------------------
tmp <- dir("../Bestanden voor SIM", full = TRUE)
file.info(tmp)$mtime

#---------------------------------------------------------------------------
# Saving data outside R to save memory and workspace
# https://www.r-bloggers.com/2019/05/how-to-save-and-load-datasets-in-r-an-overview/
#---------------------------------------------------------------------------
 saveRDS(obj, file.name, compress = FALSE) 
 obj <- readRDS(file.name)
# saveRDS and readRDS 
# are the easiest to use, for each time only ONE object and you have to
# assign the result to an object
# With save and load you can can save more objects and read them in with
# their own names. This can be very confusing
#---------------------------------------------------------------------------

###----------------------------------------------------------------------------
### >>> openxlsx <<<   >>> openxlsx <<<   >>> openxlsx  <<<   >>> openxlsx <<<
###
### 1.2 Basic Workbook
###   require(ggplot2)
###
### >>> openxlsx <<<   >>> openxlsx <<<   >>> openxlsx  <<<   >>> openxlsx <<<
###----------------------------------------------------------------------------
wb <- createWorkbook()
modifyBaseFont(wb, fontSize = 10, fontName = "Arial Narrow")

addWorksheet(wb, sheetName = "Motor Trend Car Road Tests", gridLines = FALSE)
addWorksheet(wb, sheetName = "Iris", gridLines = FALSE)

#---------------------------------------------------------------------------
### sheet 1 freeze first row
#---------------------------------------------------------------------------
writeDataTable(wb, sheet = 1, x = mtcars,
	colNames = TRUE, rowNames = TRUE,
	tableStyle = "TableStyleLight9", withFilter = FALSE)
setColWidths(wb, sheet = 1, cols = "A", widths = 18)

#---------------------------------------------------------------------------
### write iris data.frame as excel table
#---------------------------------------------------------------------------
writeDataTable(wb, sheet = 2, iris, startCol = "K", startRow = 2)
qplot(data=iris, x = Sepal.Length, y= Sepal.Width, colour = Species)
insertPlot(wb, 2, xy=c("B", 16)) ## insert plot at cell B16

### save to working directory
###----------------------------------------------------------------------------
### >>> openxlsx <<<   >>> openxlsx <<<   >>> openxlsx  <<<   >>> oopenxlsx <<<
###----------------------------------------------------------------------------