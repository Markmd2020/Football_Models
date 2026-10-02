######Using Shots Ratio to predict PL####

#Load libraries
library(worldfootballR)
library(rvest)
library(psych)
library(tidyverse)

#PL Analysis
pl_data <- read.csv('https://www.football-data.co.uk/mmz4281/2526/E0.csv')
head(pl_data)

# Select variables for inclusion in the analysis.
soc_dat <- pl_data[,c("Date","HomeTeam","AwayTeam","FTHG","FTAG",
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

# Apply the ‘feature.Calc’ function to Manchester City and Arsenal

Arsenal.features <- feature.Calc(soc_dat, "Arsenal")
print(Arsenal.features)

unique(soc_dat$HomeTeam)

Man_City.features <- feature.Calc(soc_dat, "Man City")
print(Man_City.features)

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

class(featureTab)

featureTab <- featureTab%>%
                mutate(pct_points_available=Pts/114)

#Explore correlation
cor(featureTab$TSRF,featureTab$pct_points_available)

#Create function to predict ptc_points_available
pct_points_func <- function(c, GF, GA){
  GF^c / (GF^c + GA^c)
}

#KL Divergece for percentage points
KL_pct <- function(c, GF, GA, pct_points_actual){
  
  # Model predictions
  q <- pct_points_func(c, GF, GA)
  
  # Normalise to a probability distribution
  q <- q / sum(q)
  p <- pct_points_actual / sum(pct_points_actual)
  
  # Numerical stabilisation
  eps <- 1e-12
  p_safe <- pmax(p, eps)
  q_safe <- pmax(q, eps)
  
  sum(p_safe * log(p_safe / q_safe))
}


#Setup parameters
GF <- featureTab$GF
GA <- featureTab$GA
pct_points_actual <- featureTab$pct_points_available

result <- optim(
  par = 1,                         # initial guess for c
  fn = KL_pct,
  GF = GF,
  GA = GA,
  pct_points_actual = pct_points_actual,
  method = "L-BFGS-B",
  lower = 0.0001,                  # c must be > 0
  upper = 10                       # optional upper bound
)

c_opt <- result$par

#Apply predictions
featureTab$pct_points_pred <- pct_points_func(
  c = c_opt,
  GF = featureTab$GF,
  GA = featureTab$GA
) 

#Assess model predictions
cor(round(featureTab$pct_points_pred*114,0),featureTab$Pts)


