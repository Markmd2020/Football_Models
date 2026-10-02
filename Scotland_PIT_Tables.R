######Point In Time Feature Tables Scotland####

#Load libraries
library(worldfootballR)
library(rvest)
library(psych)
library(tidyverse)

#SPL Analysis
spl_data <- read.csv('https://www.football-data.co.uk/mmz4281/2627/SC0.csv')
head(spl_data)

# Select variables for inclusion in the analysis.
soc_dat <- spl_data[,c("Date","HomeTeam","AwayTeam","FTHG","FTAG",
                      "FTR","HS","AS","HST","AST","HC","AC")]

# Add some new derived variables
soc_dat["HPts"] <- 0 # This creates the new column to store home team points per match 
soc_dat["APts"] <- 0 # This creates the new column to store away team points per match 

for(i in 1:nrow(soc_dat)){
  if(soc_dat$FTR[i] == "H"){soc_dat$HPts[i] <- 3}
  if(soc_dat$FTR[i] == "A"){soc_dat$APts[i] <- 3}
  if(soc_dat$FTR[i] == "D") {soc_dat$HPts[i] <- 1}
  if(soc_dat$FTR[i] == "D") {soc_dat$APts[i] <- 1}
}

# Rename variables
colnames(soc_dat)[colnames(soc_dat) == 'FTHG'] <- 'HG'
colnames(soc_dat)[colnames(soc_dat) == 'FTAG'] <- 'AG'
colnames(soc_dat)[colnames(soc_dat) == 'FTR'] <- 'Result'

# Inspect data
head(soc_dat)

# Create user-defined function ‘feature.Calc’
feature.Calc <- function(df, team){
  Hmatches <- df[df$HomeTeam == team,] # This selects the target team's home matches.
  Amatches <- df[df$AwayTeam == team,] # This selects the target team's away matches.
  all <- rbind.data.frame(Hmatches,Amatches)
  n <- nrow(all) # Number of matches
  
  # Create empty vectors to store results.
  x <- numeric(n)
  GF <- x; GA <- x; SF <- x; SA <- x; STF <- x; STA <- x;
  CF <- x; CA <- x; Pts <- x;
  
  # Goals for
  for(i in 1:n){
    if(all$HomeTeam[i] == team){GF[i] <- all$HG[i]}
    else {GF[i] <- all$AG[i]}
  }
  
  # Goals against
  for(i in 1:n){
    if(all$HomeTeam[i] == team){GA[i] <- all$AG[i]}
    else {GA[i] <- all$HG[i]}
  }
  
  # Shots for
  for(i in 1:n){
    if(all$HomeTeam[i] == team){SF[i] <- all$HS[i]}
    else {SF[i] <- all$AS[i]}
  }
  
  # Shots against
  for(i in 1:n){
    if(all$HomeTeam[i] == team){SA[i] <- all$AS[i]}
    else {SA[i] <- all$HS[i]}
  }
  
  # Shots on target for
  for(i in 1:n){
    if(all$HomeTeam[i] == team){STF[i] <- all$HST[i]}
    else {STF[i] <- all$AST[i]}
  }
  
  # Shots on target against
  for(i in 1:n){
    if(all$HomeTeam[i] == team){STA[i] <- all$AST[i]}
    else {STA[i] <- all$HST[i]}
  }
  
  # Corners for
  for(i in 1:n){
    if(all$HomeTeam[i] == team){CF[i] <- all$HC[i]}
    else {CF[i] <- all$AC[i]}
  }
  
  # Corners against
  for(i in 1:n){
    if(all$HomeTeam[i] == team){CA[i] <- all$AC[i]}
    else {CA[i] <- all$HC[i]}
  }
  
  # Points awarded
  for(i in 1:n){
    if(all$HomeTeam[i] == team){Pts[i] <- all$HPts[i]}
    else {Pts[i] <- all$APts[i]}
  }
  
  Pld <- matrix(1,n,1) # Vector containing matches played
  GD <- GF-GA
  TG <- GF+GA
  TSRF <- SF/(SF+SA)
  TSRA <- SA/(SF+SA)
  
  feats <- cbind.data.frame(Pld,GF,GA,GD,TG,SF,SA,STF,STA,TSRF,TSRA,CF,CA,Pts)
  featsSums <- colSums(feats)
  featsRes <- featsSums
  nOb <- nrow(feats)
  featsRes[10] <- featsSums[10]/nOb # This compute the average TSRF.
  featsRes[11] <- featsSums[11]/nOb # This computes the average TSRA.
  return(round(featsRes,2))
}

# Apply the ‘feature.Calc’ function to Celtic and Rangers

Celtic.features <- feature.Calc(soc_dat, "Celtic")
print(Celtic.features)

Rangers.features <- feature.Calc(soc_dat, "Rangers")
print(Rangers.features)

# Now we apply the ‘feature.Calc’ function to all the teams in the EPL.
Teams <- unique(soc_dat$HomeTeam)
Teams <- sort(Teams) # Put them in alphabetical order
nTeams <- length(Teams) # Number of teams
print(Teams)

featureRes <- matrix(NA,nTeams,14)
for(i in 1:nTeams){
  featureRes[i,] <- feature.Calc(soc_dat, Teams[i])
}

# Compile feature table results
featureTab <- cbind.data.frame(Teams, featureRes)
colnames(featureTab) <- c("Team","Pld","GF","GA","GD","TG","SF","SA","STF",
                          "STA","TSRF","TSRA","CF","CA","Pts")
print(featureTab)

featureTab %>%
  arrange(desc(TSRF))

#Applying Pythagorean Theorem For Predictions
EoStab <- featureTab

# Specify value of coefficients (based on SPL)
a = 2.78
b = 1.24
c = 1.24
d = 1.25

# Compute key metrics.
pygFrac <- ((EoStab$GF^b)/((EoStab$GF^c)+(EoStab$GA^d)))
pygPts <- a * pygFrac * EoStab$Pld
pygDiff <- EoStab$Pts - pygPts

# Round to specified decimal places
pygFrac <- round(pygFrac, 3)
pygPts <- round(pygPts, 2)
pygDiff <- round(pygDiff, 2)

# Compile table
pygtab <- cbind.data.frame(EoStab, pygFrac, pygPts, pygDiff)
print(pygtab)

# Evaluate correlation between the Pythagorean expected points and actual points achieved.
cor.test(pygtab$Pts, pygtab$pygPts)

# Produce scatter plot
plot(pygtab$Pts, pygtab$pygPts, col = "black", pch=21, xlab="EPL points", 
     ylab = "Pythagorean points")
abline(lm(pygtab$pygPts ~ pygtab$PTS), lty=1)


#Pythagorean Theorem Function
pythag_pred <- function(PLD,GF,GA,PTS,nGames){
  
  # Coefficients (NB. These can be fine tuned to suit the particular league.)
  a = 2.78
  b = 1.24
  c = 1.24
  d = 1.25
  
  # Compute key metrics
  pythag_frac <- (GF^b)/((GF^c)+(GA^d))
  pythag_pts <- a * pythag_frac * PLD
  pythag_diff <- PTS - pythag_pts
  points_avail <- (nGames - PLD)*3
  pred_pts <- pythag_frac * a * (nGames - PLD)
  pred_total <- PTS + pred_pts
  pythag_total <- pythag_pts + pred_pts
  results <- round(c(PLD,GF,GA,PTS,pythag_frac,pythag_pts,pythag_diff,points_avail,
                     pred_pts,pred_total,pythag_total),1) # Creates results vector
  return(results)
}

pythag_pred <- function(PLD,GF,GA,PTS,nGames){
  
  # Coefficients (NB. These can be fine tuned to suit the particular league.)
  a = 2.78
  b = 1.24
  c = 1.24
  d = 1.25
  
  # Compute key metrics
  pythag_frac <- (GF^b)/((GF^c)+(GA^d))
  pythag_pts <- a * pythag_frac * PLD
  pythag_diff <- PTS - pythag_pts
  points_avail <- (nGames - PLD)*3
  pred_pts <- pythag_frac * a * (nGames - PLD)
  pred_total <- PTS + pred_pts
  pythag_total <- pythag_pts + pred_pts
  results <- round(c(PLD,GF,GA,PTS,pythag_frac,pythag_pts,pythag_diff,points_avail,
                     pred_pts,pred_total,pythag_total),1) # Creates results vector
  return(results)
}

# Create empty matrix to store the results
nTeams <- 12 # Number of teams in SPL
nGames <- 38# Computes total number of games each team plays in a season.
predPTS <- matrix(NA, nTeams, 11) # Creates a [20 x 11] empty matrix populated with NA

part_tab <- featureTab

# Populate the empty matrix by applying the ‘pythag_pred’ function using a ‘for loop’.
for(i in 1:nTeams){
  predPTS[i,] <- pythag_pred(part_tab$Pld[i], part_tab$GF[i],
                             part_tab$GA[i], part_tab$Pts[i], nGames)
}

var_names <- c("PLD","GF","GA","PTS","PythagFrac","PythagPTS",
               "PythagDiff","AvailPTS","PredPTS","PredTot","PythagTot")

# Compile results and display them.
Pred_EoSPTS <- cbind.data.frame(part_tab$Team, round(predPTS,0))
colnames(Pred_EoSPTS) <- c("Club", var_names)

Pred_EoSPTS%>%
  arrange(desc(PredTot)) 


