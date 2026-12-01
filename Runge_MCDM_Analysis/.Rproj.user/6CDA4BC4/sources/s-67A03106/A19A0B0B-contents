###  Build Interative Parallel Coordinate Plot for Runge Et Al (2015) Glen Canyon Dam Adaptive Management Alternatives
###  Also show a matrix correlation plot for all 2x2 combinations of objectives
#
#  Read in Table 7 (Full Consequence table) and plot in interactive parallel coordinates.
#
# David Rosenberg
# Utah State University
# david.rosenberg@usu.edu
# November 11, 2026

#Clear the workspace
rm(list = ls())

# Load the relevant packages
load.lib <- c("plotly", "readxl", "RColorBrewer", "dplyr", "ggplot2", "crosstalk", "gclus")
# Then we select only the packages that aren't currently installed.
install.lib <- load.lib[!load.lib %in% installed.packages()]
# And finally we install the missing packages, including their dependency.
for(lib in install.lib) install.packages(lib,dependencies=TRUE)
# After the installation process completes, we load all packages.
sapply(load.lib,require,character=TRUE)


# Read CSV into R Dataframe
RungeAlternatives <- read.csv(file="RungeTable7.csv", 
                               header=TRUE, 
                                
                               stringsAsFactors=FALSE,
                               sep=",")

# Drop the first column
RungeVars <- names(RungeAlternatives)
myvars <- names(RungeAlternatives) %in% c(RungeVars[1])
RungeNumeric <- RungeAlternatives[!myvars]

#Add a variable for the alternative number
#RungeNumeric$AltLetter <- substr(RungeAlternatives$Strategy,1,1)
#Hard coding. How to convert from letter to number for a variable?
RungeNumeric$AltNum <- c(1,2,2,3,3,3,3,4,4,4,4,5,5,5,5,5,5,6,7)

##Again hard code. Axis labels.
RungeVarsAbrev <- c('HB Chub','HBC Suit.', "RBT Catch", "RBT Emig.",
                    "RBT Qual.",
                    "Wind Tr.", "GC Flow", "Time Off Riv.",
                    "Power Gen.", "Power Cap.", "Camp Area",
                    "Flow Fluct.", "GC Raft",  "Rip. Veg.",
                    "Sand Load",  "Marsh" , "Mech. Rem.",
                    "Trout Flow", "Alter.")

#Axis labels with objective number to help keep track
RungeVarsAbrevWithNums <- c('1. HB Chub','2. HBC Suit.', "3. RBT Catch", "4. RBT Emig.",
                    "5. RBT Qual.",
                    "6. Wind Tr.", "7. GC Flow", "8. Time Off Riv.",
                    "9. Power Gen.", "10. Power Cap.", "11. Camp Area",
                    "12. Flow Fluct.", "13. GC Raft",  "14. Rip. Veg.",
                    "15. Sand Load",  "16. Marsh" , "17. Mech. Rem.",
                    "18. Trout Flow", "Alter.")

RungeAlts <- c('A-No action', 'B-Increase hydropower', 'C-Condition dependent adaptive', 'D-Combined (C+E)','E-Resource targeted condition dependent','F-More natural flow', 'G-Steady flows')

# Flip the 4, 7, 13, 17, and 18th variables where desired is a low value
cColsToFlip <- c(4,7,13,17,18)
RungeNumericFlip <- RungeNumeric
RungeNumericFlip[,cColsToFlip] <- -RungeNumeric[,cColsToFlip]
RungeVarsAbrevFlip <- RungeVarsAbrevWithNums
#RungeVarsAbrevFlip[cColsToFlip] <- paste0("-",RungeVarsAbrev[cColsToFlip],"")

#Calculate mins and maxes
mins <- floor(apply(RungeNumericFlip,2,min))
maxes <- ceiling(apply(RungeNumericFlip,2,max))

##Calculate mins and maxes
#mins <- apply(RungeNumericFlip,2,min)
#maxes <- apply(RungeNumericFlip,2,max)

p1 <- RungeNumericFlip %>%
  plot_ly(type = 'parcoords',
          #line = list(color='blue'),
          line = list(color =  ~AltNum,
  #        line = list(color =  ~Alter.,
                      colorscale = 'Viridis', #Jet',
                      showscale = FALSE,
                      reversescale = TRUE,
                      cmin = 1,
                      cmax = 7),
                    #  cmin = 1, cmax = 7,
                   # Colorscale is not working. Would like a scale that shows the color and scenario letter.   
                   #   showscale = TRUE,
                  #    colorscale = list(c(1,'black'),c(2,'red'),c(3,'blue'),c(4,'blue4'),c(5,'chartreuse'),c(6,'green'),c(7,'orange') )),
                #      colorscale = list(c(1,'black'),c(2,'red'),c(3,'black'),c(4,'black'),c(5,'black'),c(6,'black'),c(7,'black') )),

          dimensions = list(
            list(range = c(mins[1],maxes[1]),
                 label = RungeVarsAbrevFlip[1], values =  ~Humpback.Chub,
                 tickvals= c(mins[1],maxes[1])),
            list(range = c(mins[2],maxes[2]),
                 label = RungeVarsAbrevFlip[2], values = ~Temp.Suit,
                 tickvals= c(mins[2],maxes[2])),
            list(range = c(mins[3],maxes[3]),
                 label = RungeVarsAbrevFlip[3], values =  ~Rainbow.Trout.Catch,
                 tickvals= c(mins[3],maxes[3])),
            list(range = c(mins[4],maxes[4]),
                 label = RungeVarsAbrevFlip[4], values = ~Rainbow.Trout.Emigrate,
                 tickvals= c(mins[4],maxes[4])),
            list(range = c(mins[5],maxes[5]),
                 tickvals = c(mins[5],maxes[5]),
                 label = RungeVarsAbrevFlip[5], values = ~Rainbow.Trout.Quality),
            list(range = c(mins[6],maxes[6]),
                 tickvals = c(mins[6],maxes[6]),
                 label = RungeVarsAbrevFlip[6], values = ~Wind.Transport.Sediment.Index),
            list(range = c(mins[7],maxes[7]),
                 tickvals = c(mins[7],maxes[7]),
                 label = RungeVarsAbrevFlip[7], values = ~Grand.Canyon.Flow.Index),
            list(range = c(mins[8],maxes[8]),
                 tickvals= c(mins[8],maxes[8]),
                 label = RungeVarsAbrevFlip[8], values = ~Time.off.River.Index),
            list(range = c(mins[9],maxes[9]),
                 tickvals = c(mins[9],maxes[9]),
                 label = RungeVarsAbrevFlip[9], values = ~Power.Generation),
            list(range = c(mins[10],maxes[10]),
                 tickvals = c(mins[10],maxes[10]),
                 label = RungeVarsAbrevFlip[10], values = ~Power.Cap.),
            list(range = c(mins[11],maxes[11]),
                 tickvals = c(mins[11],maxes[11]),
                 label = RungeVarsAbrevFlip[11], values = ~Camp.Area.Index),
            list(range = c(mins[12],maxes[12]),
                 tickvals = c(mins[12],maxes[12]),
                 label = RungeVarsAbrevFlip[12], values = ~Fluctuation.Index),
            list(range = c(mins[13],maxes[13]),
                 tickvals = c(mins[13],maxes[13]),
                 label = RungeVarsAbrevFlip[13], values = ~GC.Raft),
            list(range = c(mins[14],maxes[14]),
                 tickvals = c(mins[14],maxes[14]),
                 label = RungeVarsAbrevFlip[14], values = ~Riparian.Veg..Index),
            list(range = c(mins[15],maxes[15]),
                 tickvals = c(mins[15],maxes[15]),
                 label = RungeVarsAbrevFlip[15], values = ~Sand.Load.Index),
            list(range = c(mins[16],maxes[16]),
                 tickvals = c(mins[16],maxes[16]),
                 label = RungeVarsAbrevFlip[16], values = ~Marsh),
            list(range = c(mins[17],maxes[17]),
                 tickvals = c(mins[17],maxes[17]),
                 label = RungeVarsAbrevFlip[17], values = ~Mechanical.Removal),
            list(range = c(mins[18],maxes[18]),
                 tickvals = c(mins[18],maxes[18]),
                 label = RungeVarsAbrevFlip[18], values = ~Trout.Manage.Flow),
            #Add the alternative number at the end for help interpreting
            list(range = c(mins[19],maxes[19]),
                 tickvals = c(mins[19],maxes[19]),
                 label = RungeVarsAbrev[19], values = ~AltNum)
#                 label = RungeVarsAbrev[19], values = ~Alter.)
  
            )
         )


print (p1)

#Get the blue color bar
pBlues <- brewer.pal(9,"Blues")

# Show another matrix correlation plot (18 x 18)
# Calculate correlation matrix for variables
# Approach #1 from https://www.r-bloggers.com/scatter-plot-matrices-in-r/

#Set the column names 
names(RungeNumeric) <- RungeVarsAbrevWithNums

corMatrix <- cor(RungeNumeric[,1:18])

# # Approach #2 from https://www.r-bloggers.com/scatter-plot-matrices-in-r/
# #pairs(RungeNumeric[,1:18], upper.panel = NULL)
# pairs(RungeNumeric[,1:18])

# Approach #4 https://www.statmethods.net/graphs/scatterplot.html. Scatter matrix color coding panels that are highly correlated
# Scatterplot Matrices from the glus Package

## Using all columns - objectives
corMatrixAbs <- abs(corMatrix) # get correlations
dta.col <- dmat.color(corMatrixAbs, colors = c(pBlues[1], pBlues[3], pBlues[5])) # get colors

#Keep column order as is
dta.o <- c(1:18) #order.single(corMatrixAbs)
cpairs(RungeNumeric, dta.o, panel.colors=dta.col, gap=.2, oma = c(2, 2, 2, 2),
       main="Correlation Matrix of Glen Canyon Dam Adaptive Management Objectives\n(Darkest Blue = Highest correlation, Lightest Blue = Lowest Correlation)", upper.panel = NULL) 

## Using some columns and removing altnerative 6
# Remove alternative #6 (F-Steady flow) and keep 14 columns (prune)
# 1, 2, 6, 7, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18  
RungeNumericPrune <- RungeNumeric[, c(1, 2, 6, 7, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18)] %>% filter(RungeNumeric$Alter. != 6)

# Replot the scatter plot
corMatrixPrune <- abs(cor(RungeNumericPrune))
#dta.col <- dmat.color(corMatrixPrune) # get colors
dta.col <- dmat.color(corMatrixPrune, colors = c(pBlues[1], pBlues[3], pBlues[5])) # get colors

#Keep column order as is
dta.o <- c(1:(ncol(RungeNumericPrune))) #order.single(corMatrixAbs)
cpairs(RungeNumericPrune, dta.o, panel.colors=dta.col, gap=.2, oma = c(2, 2, 2, 2),
       main="Scatter Matrix showing corelations of Glen Canyon Dam Adaptive Management Objectives\n(Darkest Blue = Highest correlation, Lightest Blue = Lowest Correlation)", upper.panel = NULL) 

