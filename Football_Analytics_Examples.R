#####Example: Download data from multiple seasons####

#Load libraries
library(worldfootballR)
library(rvest)
library(psych)
library(elo)
library(qgraph)
library(igraph)
library(MASS)
library(lsr)


# Load data from Internet (all variables)
EPL2020_dat <- read.csv('https://www.football-data.co.uk/mmz4281/2021/E0.csv')

rm(list=ls())  # Clear existing variables and data from the workspace. 

# Download results from website for the 5 seasons 2016-2020.
seasons <- c(rep("1617",1), rep("1718",1), rep("1819",1), rep("1920",1), rep("2021",1))

division <- c(rep(c("E0"),5)) # NB. "E0" is the EPL and 5 refers to the number of seasons

urls = paste(seasons, division, sep="/")
urls = paste("https://www.football-data.co.uk/mmz4281", urls, sep="/")

# Load all the data using a loop and selecting just a few variables.
download_data = NULL
for(i in 1:length(urls)){
  temp = read.csv(urls[i])
  temp = temp[,c("Div","Date","HomeTeam","AwayTeam","FTHG","FTAG","FTR")]
  download_data = rbind(download_data, temp)
}

# Inspect data frame
head(download_data,10) # This displays the first 10 rows.
tail(download_data,10) # This displays the last 10 rows.

######Retrieve transfer data
tran_window <- read_html("https://en.wikipedia.org/wiki/Transfer_window")

# Create CSS selector
css_selector <- ".wikitable"

# Scrape table and convert it to a data frame
tw_df <- as.data.frame(tran_window %>%
                         html_element(css = css_selector) %>%
                         html_table(fill=TRUE))

print(tw_df)


#######Example Augment Football Season Data
rm(list = ls())    # This clears all variables from the workspace

# Load data (NB. Here we select just the first 16 variables).
EPL2020_data <- head(read.csv('https://www.football-data.co.uk/mmz4281/2021/E0.csv'),380)[,1:16]

# Inspect data
names(EPL2020_data)

# Create a working data frame
dat <- EPL2020_data[,c("Date","HomeTeam","AwayTeam","FTHG","FTAG",
                       "FTR","HS","AS","HST","AST")]   # This creates a working data frame
head(dat) # Displays first six rows of dat

# Create new variables populated with NAs and zeros, in which to store the derived metrics.
dat["GD"] <- NA # Creates a new column for goal difference populated with NAs
dat["TG"] <- NA # Creates a new column for total goals scored populated with NAs
dat["HTSR"] <- NA # Creates a home team shots ratio variable populated with NAs
dat["ATSR"] <- NA # Creates a away team shots ratio variable populated with NAs 
dat["HPts"] <- 0 # Creates a home team points variable populated with zeros
dat["APts"] <- 0 # Creates an away team points variable populated with zeros

# Populate the variables
dat$GD <- dat$FTHG - dat$FTAG
dat$TG <- dat$FTHG + dat$FTAG
dat$HTSR <- round(dat$HS/(dat$HS+dat$AS),3)  # Here we round to 3 decimal places 
dat$ATSR <- round(dat$AS/(dat$AS+dat$HS),3)  # Here we round to 3 decimal places

# Compute home and away points awarded per match
for(i in 1:nrow(dat)){
  if(dat$FTR[i] == "H"){dat$HPts[i] <- 3}
  if(dat$FTR[i] == "A"){dat$APts[i] <- 3}
  if(dat$FTR[i] == "D") {dat$HPts[i] <- 1}
  if(dat$FTR[i] == "D") {dat$APts[i] <- 1}
}

# Rename variables
colnames(dat)[colnames(dat) == 'FTHG'] <- 'HG'
colnames(dat)[colnames(dat) == 'FTAG'] <- 'AG'
colnames(dat)[colnames(dat) == 'FTR'] <- 'Result'

# Display augmented data frame
head(dat)

#######Creating Point In Time (PIT) tables using feature engineering#### 

rm(list = ls())    # Clears all variables from the workspace

# Load data
fb_data <- head(read.csv('https://www.football-data.co.uk/mmz4281/2021/E0.csv'),98)[,1:20]

# Select variables for inclusion in the analysis.
soc_dat <- fb_data[,c("Date","HomeTeam","AwayTeam","FTHG","FTAG",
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

# Apply the ‘feature.Calc’ function to Tottenham and Manchester City.

Tot.features <- feature.Calc(soc_dat, "Tottenham")
print(Tot.features)

MC.features <- feature.Calc(soc_dat, "Man City")
print(MC.features)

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

###Example Pythagores Theorem###
# Pythagorean expected points function. 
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

# Specify input parameters

# Compute the total number of matches played.
nTeams <- 20 # Number of teams in EPL
nGames <- (nTeams-1)*2 # Computes the total number of games each team plays in a season.

# Specify the teams performance so far.
PLD <- 10 # Number of games played
GF <- 22 # Number of goals scored
GA <- 17 # Number of goals conceded
PTS <- 21 # Number of points achieved

# Apply the ‘pythag_pred’ function 
pred_res <- pythag_pred(PLD,GF,GA,PTS,nGames)
var_names <- c("PLD","GF","GA","PTS","PythagFrac","PythagPTS",
               "PythagDiff","AvailPTS","PredPTS","PredTot","PythagTot")
Liv_pred10 <-cbind.data.frame(var_names, pred_res)
print(Liv_pred10)

###Dixons Cole Model Example###
rm(list = ls())    # Clears all variables from the workspace

# Import historical match data
mydata <- head(read.csv('https://www.football-data.co.uk/mmz4281/1819/E0.csv'),380)

# Inspect data
names(mydata)

# We select the following variables for inclusion in a working data frame called ‘dat’.
#	Date = Match date (dd/mm/yy)
#	HomeTeam = Home team
#	AwayTeam = Away team
#	FTHG = Full time home team goals
#	FTAG = Full time away team goals
#	FTR = Full time result (H=Home Win, D=Draw, A=Away Win)
#	PSH = Decimal odds for a home win as computed by Pinnacle
#	PSH = Decimal odds for a draw as computed by Pinnacle
#	PSH = Decimal odds for a away win as computed by Pinnacle

dat <- mydata[,c("Date","HomeTeam","AwayTeam","FTHG","FTAG","FTR","PSH","PSD","PSA")] 
names(dat)

# Rename column names
colnames(dat)[colnames(dat) == 'FTHG'] <- 'Hgoals'
colnames(dat)[colnames(dat) == 'FTAG'] <- 'Agoals'
colnames(dat)[colnames(dat) == 'FTR'] <- 'Result'
colnames(dat)[colnames(dat) == 'PSH'] <- 'HWodds'
colnames(dat)[colnames(dat) == 'PSD'] <- 'Dodds'
colnames(dat)[colnames(dat) == 'PSA'] <- 'AWodds'

# Display the first six rows of dat
head(dat)

# Produce table of home and away goal frequencies
n <- nrow(dat)

# Select variables for inclusion in model
build.dat <- dat[1:370,2:5] # Select the first 370 matches and variables 2-5 for analysis.

# Rename variables
names(build.dat)[names(build.dat) == 'HomeTeam'] <- 'Home'
names(build.dat)[names(build.dat) == 'AwayTeam'] <- 'Away'
names(build.dat)

# Put data into long-form
long_dat <- rbind(
  data.frame(Home = 1,
             Team = build.dat$Home,
             Opponent = build.dat$Away,
             Goals = build.dat$Hgoals),
  data.frame(Home = 0,
             Team = build.dat$Away,
             Opponent = build.dat$Home,
             Goals = build.dat$Agoals))

# Inspect long-form data
head(long_dat)
tail(long_dat)

# Build Poisson model
pois.mod <- glm(Goals ~ Home + Team + Opponent, family=poisson(link=log), data=long_dat)
summary(pois.mod)

# Review remining matches
remain_matches <- dat[371:380,1:5]
print(remain_matches)

# Apply Poisson model to predict match result
# Specify teams
HTeam <- "Burnley"
ATeam <- "Arsenal"

# Predict expected (average) goals.
# Home Team
Hgoals.exp <- predict(pois.mod, data.frame(Home=1, Team=HTeam, Opponent=ATeam), type="response")
print(Hgoals.exp)

# Away Team
Agoals.exp <- predict(pois.mod, data.frame(Home=0, Team=ATeam, Opponent=HTeam), type="response")
print(Agoals.exp)

# Compute probability matrix
max_goals <- 8  # This specifies the maximum number of goals to be scored.
#prob.mat <- round(dpois(0:max_goals, Hgoals.exp) %o% dpois(0:max_goals, Agoals.exp),4)
#print(prob.mat)

prob.mat <- round(dpois(0:max_goals, Hgoals.exp) %*% t(dpois(0:max_goals, Agoals.exp)),4)
print(prob.mat)

# Compute probability matrix
max_goals <- 8  # This specifies the maximum number of goals to be scored.
#prob.mat <- round(dpois(0:max_goals, Hgoals.exp) %o% dpois(0:max_goals, Agoals.exp),4)
#print(prob.mat)

prob.mat <- round(dpois(0:max_goals, Hgoals.exp) %*% t(dpois(0:max_goals, Agoals.exp)),4)
print(prob.mat)

# Compute probabilities
# Home win
sum(prob.mat[lower.tri(prob.mat)]) # Sum of lower triangle is the probability of a home win.

# Draw
sum(diag(prob.mat)) # Sum of diagonal is the probability of a draw.

# Away win
sum(prob.mat[upper.tri(prob.mat)]) # Sum of upper triangle is the probability of an away win

#Now we add Dixon Coles Adjustment
# Fit model
expected <- fitted(pois.mod)

# Compile and display fitted results
exp.dat <- cbind.data.frame(long_dat, expected)
head(exp.dat)
tail(exp.dat)

# Create home.exp and away.exp vectors
home.exp <- expected[1:nrow(build.dat)]
away.exp <- expected[(nrow(build.dat)+1):(nrow(build.dat)*2)]

# Inspect these vectors
head(home.exp)
tail(away.exp)

# Construct user-defined function is called ‘Tau’
tau <- Vectorize(function(x, y, lambda, mu, rho){
  if (x == 0 & y == 0){return(1 - (lambda*mu*rho))
  } else if (x == 0 & y == 1){return(1 + (lambda*rho))
  } else if (x == 1 & y == 0){return(1 + (mu*rho))
  } else if (x == 1 & y == 1){return(1 - rho)
  } else {return(1)}
})

# Construct user-defined function called ‘logLike’
logLike <- function(y1, y2, lambda, mu, rho=0){
  sum(log(tau(y1, y2, lambda, mu, rho)) + log(dpois(y1, lambda)) + log(dpois(y2, mu)))
} # Here, y1 is the home goals and y2 is the away goals.

# Construct user-defined function 'optRho'
optRho <- function(par){
  rho <- par[1]
  logLike(build.dat$Hgoals, build.dat$Agoals, home.exp, away.exp, rho)
}

# Run optimization process using the Broyden–Fletcher–Goldfarb–Shanno (BFGS) algorithm
res <- optim(par=c(0.1), fn=optRho, control=list(fnscale=-1), method='BFGS')
Rho <- res$par # This is the optimum value of rho.
print(Rho)

# Adjust to the match probability matrices 
HT <- "Burnley"  # Home team
AT <- "Arsenal"  # Away team

# Expected goals home
lambda <- predict(pois.mod, data.frame(Home=1, Team=HT, Opponent=AT), type='response')

# Expected goals away
mu <- predict(pois.mod, data.frame(Home=0, Team=AT, Opponent=HT), 
              type='response')

# Display results
print(lambda)
print(mu)

# Compute the raw probability matrix without the Dixin-Coles adjustment.
maxgoal <- 8 
prob_mat1 <- dpois(0:maxgoal, lambda) %*% t(dpois(0:maxgoal, mu))
print(round(prob_mat1,4)) # This is the unadjusted probability matrix

# Apply the Dixon-Coles adjustment by computing a [2 x 2] scaling matrix
scale_mat <- matrix(tau(c(0,1,0,1), c(0,0,1,1), lambda, mu, Rho), nrow=2)
prob_mat2 <- prob_mat1 # Makes copy of raw probability matrix
prob_mat2[1:2, 1:2] <- prob_mat1[1:2, 1:2] * scale_mat # Replaces original values
print(round(prob_mat2,4)) # This is the adjusted probability matrix

# Compute the probabilities of the various match outcomes. 
# Home win
sum(prob_mat2[lower.tri(prob_mat2)]) # Sum of lower triangle is probability of a home win.

# Draw
sum(diag(prob_mat2)) # Sum of diagonal is probability of a draw.

# Away win
sum(prob_mat2[upper.tri(prob_mat2)]) # Sum of upper triangle is probability of an away win

####Passing Network Theory#####
# Load the data
Spain <- read.csv("C:/Data/Football_Data/Spain_2010_WC_final.csv", sep=",")
Netherlands <- read.csv("C:/Data/Football_Data/Netherlands_2010_WC_final.csv", sep=",")

# Display the data
print(Spain)
print(Netherlands)

# Create the adjacency matrices
# Make Spain team 1 (T1) and Netherlands team 2 (T2)
T1 <- Spain
T2 <- Netherlands
dim(T1)

adj.T1 <- as.matrix(T1[1:14,2:15])
adj.T2 <- as.matrix(T2[1:14,2:15])

dim(adj.T1)

#Produce passing network graphs
q.T1 <- qgraph(adj.T1, edge.color="black")  # Spanish passing network
title("Spain", adj=0.1, line=-1)

# Netherlands
q.T2 <- qgraph(adj.T2, edge.color="black")  # Dutch passing network
title("Netherlands", adj=0.8, line=-1)

#Another approach
g.T1 <- graph_from_adjacency_matrix(adj.T1, weighted=TRUE)
plot(g.T1, vertex.color = "white", vertex.label.color = "black", layout=layout.kamada.kawai)
title("Spain", adj=0.2, line=-1)

g.T2 <- graph_from_adjacency_matrix(adj.T2, weighted=TRUE)
plot(g.T2, vertex.color = "white", vertex.label.color = "black", layout=layout.kamada.kawai)
title("Netherlands", adj=0.8, line=-1)

#Calculate Network Theory Charts
# Spain
nv.T1 <- vcount(g.T1) # Number of vertices
ne.T1 <- ecount(g.T1) # Number of edges
den.T1 <- graph.density(g.T1) # Graph density
dia.T1 <- diameter(g.T1) # Diameter of graph
apl.T1 <- average.path.length(g.T1) # Average path length
res.T1 <- c(nv.T1, ne.T1, den.T1, dia.T1, apl.T1) # Combine into vector

# Netherlands
nv.T2 <- vcount(g.T2) # Number of vertices
ne.T2 <- ecount(g.T2) # Number of edges
den.T2 <- graph.density(g.T2) # Graph density
dia.T2 <- diameter(g.T2) # Diameter of graph
apl.T2 <- average.path.length(g.T2) # Average path length
res.T2 <- c(nv.T2, ne.T2, den.T2, dia.T2, apl.T2) # Combine into vector

# Compile descriptive statistics for the graphs
results <- round(cbind.data.frame(res.T1,res.T2),2)
colnames(results) <- c("Spain","Netherlands")
rownames(results) <- c("Number of vertices","Number of edges","Graph density",
                       "Graph diameter","Average path length")
print(results)

# Spain
outdeg.qT1 <- centrality(q.T1)$OutDegree
indeg.qT1 <- centrality(q.T1)$InDegree
between.qT1 <- centrality(q.T1)$Betweenness
close.qT1 <- centrality(q.T1)$Closeness
players.qT1 <- cbind.data.frame(outdeg.qT1,indeg.qT1,between.qT1,round(close.qT1,3))
colnames(players.qT1) <- c("OutDegrees","InDegrees","Betweenness","Closeness")
print(players.qT1)

# Netherlands
outdeg.qT2 <- centrality(q.T2)$OutDegree
indeg.qT2 <- centrality(q.T2)$InDegree
between.qT2 <- centrality(q.T2)$Betweenness
close.qT2 <- centrality(q.T2)$Closeness
players.qT2 <- cbind.data.frame(outdeg.qT2,indeg.qT2,between.qT2,round(close.qT2,3))
colnames(players.qT2) <- c("OutDegrees","InDegrees","Betweenness","Closeness")
print(players.qT2)

# Comparison between the results for the two teams.
res.qT1 <- colSums(players.qT1)
res.qT2 <- colSums(players.qT2)
res <- rbind(res.qT1,res.qT2)
rownames(res) <- c("Spain","Netherlands")
print(res)

# Spain
nodes.T1 <- V(g.T1)$name # Names of Spanish players
pr.T1 <- page_rank(g.T1, directed = TRUE)$vector
auth.T1 <- authority.score(g.T1)$vector
players.gT1 <- round(cbind.data.frame(pr.T1,auth.T1),3)
rownames(players.gT1) <- nodes.T1
colnames(players.gT1) <- c("PageRank","Authority")
print(players.gT1)

# Netherlands
nodes.T2 <- V(g.T2)$name # Names of Spanish players
pr.T2 <- page_rank(g.T2, directed = TRUE)$vector
auth.T2 <- authority.score(g.T2)$vector
players.gT2 <- round(cbind.data.frame(pr.T2,auth.T2),3)
rownames(players.gT2) <- nodes.T2
colnames(players.gT2) <- c("PageRank","Authority")
print(players.gT2) 

###Ranking Models###

#Create synthetic data
rm(list = ls())    # Clears all variables from the workspace

# First we create the results for a mini-soccer league competition.
match1 <- c("Team A","Team E",3,2,"H") # Team A v Team E (score: 3-2)
match2 <- c("Team B","Team F",1,1,"D") # Team B v Team F (score: 1-1)
match3 <- c("Team C","Team G",5,2,"H") # Team C v Team G (score: 5-2)
match4 <- c("Team D","Team H",0,1,"A") # Team D v Team H (score: 0-1)
match5 <- c("Team E","Team D",2,3,"A") # Team E v Team D (score: 2-3)
match6 <- c("Team F","Team C",2,1,"H") # Team F v Team C (score: 2-1)
match7 <- c("Team G","Team B",0,0,"D") # Team G v Team B (score: 0-0)
match8 <- c("Team H","Team A",1,3,"A") # Team H v Team A (score: 1-3)
match9 <- c("Team A","Team F",4,2,"H") # Team A v Team F (score: 4-2)
match10 <- c("Team G","Team D",2,2,"D") # Team G v Team D (score: 2-2)

mini <- rbind.data.frame(match1,match2,match3,match4,match5,
                         match6,match7,match8,match9,match10)
colnames(mini) <- c("HomeTeam","AwayTeam","HG","AG","Results")
mini$HG <- as.numeric(mini$HG) # Convert to integers.
mini$AG <- as.numeric(mini$AG) # Convert to integers.
print(mini)

# Assign numerical values to individual teams
HT <- as.factor(mini$HomeTeam)
levels(HT) <- 1:length(levels(HT))
HT <- as.numeric(HT)  

AT <- as.factor(mini$AwayTeam)
levels(AT) <- 1:length(levels(AT))
AT <- as.numeric(AT) 

# Create new matrix
X <- cbind(HT,AT,mini[,3:4])

# Now we harvest team names and collate them into a vector
teams <- unique(mini$HomeTeam)
teams <- sort(teams)
n <- length(teams)

# Populate adjacency matrix with weights
adj1 <- matrix(0,n,n)
adj2 <- matrix(0,n,n)
p <- nrow(mini)

for (k in 1:p){
  i = X[k,1]
  j = X[k,2] 
  if (adj1[i,j] == 0){adj1[i,j] <- X[k,3]}
  if (adj2[j,i] == 0){adj2[j,i] <- X[k,4]}
}

adj.mat <- adj1+adj2
rownames(adj.mat) <- teams
colnames(adj.mat) <- teams
print(adj.mat) # NB. This adjacency matrix is asymmetrical, indicating a directional graph.

mini.graph1 <- qgraph(adj.mat, labels = teams, label.cex = 2, edge.labels = TRUE, 
                      edge.color="black", edge.label.cex = 2)  # Who-scored-against-who network
title("Goals scored", adj=0.5, line=3)

#Colley Ranking
# Create adjacency matrix
WPWadj.mat <- matrix(0,n,n) 

for (k in 1:p){
  i = X[k,1]
  j = X[k,2] 
  if (WPWadj.mat[j,i] == 0){WPWadj.mat[j,i] = 1}
  else {WPWadj.mat[j,i] = WPWadj.mat[j,i] + 1} 
  if (WPWadj.mat[i,j] == 0){WPWadj.mat[i,j] = 1}
  else {WPWadj.mat[i,j] = WPWadj.mat[i,j] + 1} 
}

rownames(WPWadj.mat) <- teams
colnames(WPWadj.mat) <- teams
print(WPWadj.mat) # NB. This adjacency matrix is symmetric and not directional.

# Produce the Colley matrix
sumrowplus2 <- (rowSums(WPWadj.mat)) + 2    # Compute the sum of the rows
d <- diag(sumrowplus2)
C <- (-1*WPWadj.mat) + d  # This is the Colley matrix.
print(C)

# Create win-lose vector
homeResults <- table(mini$HomeTeam,mini$Result)
colnames(homeResults) <- c("HL","HD","HW")
print(homeResults)

awayResults <- table(mini$AwayTeam,mini$Result)
colnames(awayResults) <- c("AW","AD","AL")
print(awayResults)

# Compute win-lose vector
w <- homeResults[,3] + awayResults[,1]
l <- homeResults[,1] + awayResults[,3]
e <- matrix(1,n,1)
v <- e + 0.5*(w-l)
print(v) # This is the win-lose vector

Colley.r <- ginv(C) %*% v

# Compile team ratings
Colley.rat <- cbind.data.frame(teams, round(Colley.r,3))
colnames(Colley.rat) <- c("Team","Rating")
print(Colley.rat)

# Rank teams according to Colley rating score
Colley.temp <- Colley.rat[order(Colley.rat[,2]),]
Colley.rank <- Colley.temp[n:1,]
print(Colley.rank)

# Plot bar chart
teams <- Colley.rank$Team
Rating <- Colley.rank$Rating
par(las=2) # Makes text labels perpendicular to axis
barplot(Rating, horiz=TRUE, names.arg = teams, xlim=c(0,0.8), xlab="Rating")
title("Colley ratings of teams")

#Massey Rankings
# Create identify matrix x2
i2 <- diag(n)*2

# Create Massey matrix
M <- C - i2
print(M)

# Compute overall goal differences for each club
y <- matrix(0,n,1) 

for (i in 1:n){
  tempH <- mini[mini$HomeTeam == teams[i],]
  tempA <- mini[mini$AwayTeam == teams[i],]
  GFH <- sum(tempH$HG)
  GFA <- sum(tempA$AG)
  GAH <- sum(tempH$AG)
  GAA <- sum(tempA$HG)
  GF <- GFH+GFA
  GA <- GAH+GAA
  y[i] <- GF-GA
}

print(y) # This is the vector of goal differences

Massey.r <- ginv(M) %*% y

# Compile team ratings
Massey.rat <- cbind.data.frame(teams, round(Massey.r,3))
colnames(Massey.rat) <- c("Team","Rating")
print(Massey.rat)

# Rank teams according to Massey rating score
Massey.temp <- Massey.rat[order(Massey.rat[,2]),]
Massey.rank <- Massey.temp[n:1,]
print(Massey.rank)

#Elo Ranking
Elo.dat <- mini
nobs = nrow(Elo.dat) # Here nobs is the number of observations. 

Elo.dat["HTEP"] <- NA # That creates the new column for the home team Elo points
Elo.dat["ATEP"] <- NA # That creates the new column for the away team Elo points

for(i in 1:nobs){
  if(Elo.dat$Result[i] == "H"){Elo.dat$HTEP[i] <- 1; Elo.dat$ATEP[i] <- 0}
  else if(Elo.dat$Result[i] == "D"){Elo.dat$HTEP[i] <- 0.5; Elo.dat$ATEP[i] <- 0.5}
  else {Elo.dat$HTEP[i] <- 0; Elo.dat$ATEP[i] <- 1}
}

print(Elo.dat)

mini_EloMod <- elo.run(data = Elo.dat,
                       formula = HTEP ~ HomeTeam + AwayTeam, 
                       k=18.5, initial.elos=1200)

mini_EloRes <- mini_EloMod %>% as.data.frame()
print(mini_EloRes)

# Now we rank the teams.
rank.teams(mini_EloMod, ties.method = "min",)


#Effect size calculation

rm(list = ls())    # This clears all variables from the work space

# Country A
meanA <- 178 # Height in cm.
sdA <- 7 # Standard deviation in cm

# Country B
meanB <- 180 # Height in cm.
sdB <- 7 # Standard deviation in cm

npop <- 1000000 # Population size

# Create two vectors for each population (each npop long).
A <- rnorm(npop, meanA, sdA)
B <- rnorm(npop, meanB, sdB)

# Create table of descriptive statistics
CountryA <- c(mean(A),sd(A))
CountryB <- c(mean(B),sd(B))

results <- cbind.data.frame(CountryA,CountryB)
row.names(results) <- c("Mean","SD")
print(round(results,1))

# Specify sample size
nsamp <- 30

# 1000 simulations
nsim <- 1000
pval <- matrix(0,nsim,4)

set.seed(135) # Sets seed for reproducibility
for(i in 1:nsim){
  sampA <- sample(A,nsamp)
  sampB <- sample(B,nsamp)
  dh <- mean(sampB)-mean(sampA) # Difference in sample means (the effect)
  es <-cohensD(sampA, sampB) # Computes Cohen's d effect size
  t <- t.test(sampA,sampB, pair=FALSE) # Independent t-test
  pval[i,1] <- round(dh,2)
  pval[i,2] <- round(t$p.value,3)
  if(pval[i,2]<0.05){
    pval[i,3] <-1
  }
  pval[i,4] <- round(es,2)
}

# Display first six rows of pval
colnames(pval) <- c("DiffMeans","p-value","Significant","CohansD")
head(pval)

colMeans(pval)

# Display the mean absolute effect, p-value, and Cohen’s d results.
round(mean(pval[,1]),3) # Mean difference between the sample means
round(mean(pval[,2]),3) # Mean computed p-value
round(mean(pval[,4]),3) # Mean effect size (Cohen's d)

# Compute percentage of significant results
sig.perc <- (sum(pval[,3])/nsim)*100
print(sig.perc)

# Display histogram
p_values <- pval[,2]
hist(p_values,100)
abline(v=0.05, lty=2, lwd=2) 

#Retrieve recent leagues
epl <- read.csv('https://www.football-data.co.uk/mmz4281/2627/E0.csv')
spl <- read.csv('https://www.football-data.co.uk/mmz4281/2627/SC0.csv')
laliga <- read.csv('https://www.football-data.co.uk/mmz4281/2627/SP1.csv')