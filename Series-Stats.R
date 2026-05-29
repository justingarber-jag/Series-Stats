#Turn off echo in console: source("~/Series-Stats.R", echo = TRUE)

# Database for all potential team names inputted
NameDatabase <- list(
  # AL East
  "BAL" = c("BALTIMORE", "ORIOLES", "BALTIMORE ORIOLES", "O'S"),
  "BOS" = c("BOSTON","RED SOX", "BOSTON RED SOX"),
  "NYY" = c("YANKEES","NEW YORK YANKEES", "YANKS", "NY YANKEES"),
  "TBR" = c("TAMPA BAY", "RAYS", "TAMPA BAY RAYS", "TB", "TB RAYS"),
  "TOR" = c("TORONTO", "BLUE JAYS", "TORONTO BLUE JAYS"),
  # AL Central
  "CHW" = c("WHITE SOX", "CHICAGO WHITE SOX"),
  "CLE" = c("CLEVELAND", "GUARDIANS", "CLEVELAND GUARDIANS"),
  "DET" = c("DETROIT", "TIGERS", "DETROIT TIGERS"),
  "KCR" = c("KANSAS CITY", "ROYALS", "KANSAS CITY ROYALS", "KC", "KC ROYALS"),
  "MIN" = c("MINNESOTA", "TWINS", "MINNESOTA TWINS", "MINNY"),
  # AL West
  "ATH" = c("ATHLETICS", "A'S"),
  "HOU" = c("HOUSTON", "ASTROS", "HOUSTON ASTROS", "STROS"),
  "LAA" = c("ANGELS", "LOS ANGELES ANGELS", "LA ANGELS"),
  "SEA" = c("SEATTLE", "MARINERS", "SEATTLE MARINERS"),
  "TEX" = c("TEXAS", "RANGERS", "TEXAS RANGERS"),
  # NL East
  "ATL" = c("ATLANTA", "BRAVES", "ATLANTA BRAVES"),
  "MIA" = c("MIAMI", "MARLINS", "MIAMI MARLINS"),
  "NYM" = c("METS", "NEW YORK METS", "NY METS"),
  "PHI" = c("PHILADELPHIA", "PHILLIES", "PHILADELPHIA PHILLIES", "PHILLY", "PHILS"),
  "WSN" = c("WASHINGTON", "NATIONALS", "WASHINGTON NATIONALS", "NATS"),
  # NL Central
  "CHC" = c("CUBS", "CHIGAGO CUBS", "CUBBIES"),
  "CIN" = c("CINCINNATI", "REDS", "CINCINNATI REDS", "CINCY"),
  "MIL" = c("MILWAUKEE", "BREWERS", "MILWAUKEE, BREWERS", "BREW CREW"),
  "PIT" = c("PITTSBURGH", "PIRATES", "PITTSBURGH PIRATES", "BUCCOS", "BUCS", "PITT"),
  "STL" = c("ST. LOUIS", "ST LOUIS", "SAINT LOUIS", "CARDINALS", "STL CARDINALS", "ST. LOUIS CARDINALS", "ST LOUIS CARDINALS", "SAINT LOUIS CARDINALS", "CARDS"),
  # NL West
  "ARI" = c("ARIZONA", "DIAMONDBACKS", "ARIZONA DIAMONDBACKS", "D-BACKS", "DBACKS", "ARIZONA DBACKS", "ARIZONA D-BACKS", "AZ"),
  "COL" = c("COLORADO", "ROCKIES", "COLORADO ROCKIES"),
  "LAD" = c("DODGERS", "LA DODGERS", "LOS ANGELES DODGERS"),
  "SDP" = c("SAN DIEGO", "PADRES", "SAN DIEGO PADRES", "SD PADRES", "SD"),
  "SFG" = c("SAN FRANCISCO", "SAN FRAN", "GIANTS", "SAN FRANCISO GIANTS", "SAN FRAN GIANTS", "SF", "SF GIANTS")
)

# Function to standardize the team name from the input and returns 3 letter abbreviation
Abbr <- function(TeamName){
  if(TeamName %in% names(NameDatabase)){
    return(TeamName)
  }
  for(abbr in names(NameDatabase)){
    if(TeamName %in% NameDatabase[[abbr]]){
      return(abbr)
    }
  }
  return(NA)
}

# Error for teams not in the database
ValidTeam <- function(Input){
  result <- NA
  while(is.na(result)){
    result <- Abbr(Input)
    if(is.na(result)) {
      Input <- toupper(readline(prompt = "ERROR, not recognized. Team: "))
    }
  }
  return(result)
}

# Error for ballparks not in the database
ValidBallpark <- function(Input, Team, Opponent){
  Home <- NA
  while(is.na(Home) || !(Home %in% c(Team, Opponent))){
    Home <- BallparkDatabase[Input]
    if(is.na(Home)) {
      Input <- toupper(readline(prompt = "ERROR, not recognized. Ballpark: "))
    }   
    else if(!(Home %in% c(Team, Opponent))){
      Input <- toupper(readline(prompt = "ERROR, irrelevant input. Ballpark: "))
    }
  }
  return(Home)
}

# Function to verify if outcome exists 
TrueOC <- function(Input){
  if(Input == "KL"){Input <- "\uA4D8"}
  if(Input %in% unlist(Outcome)){
    return(Input)
  }
  return(NA)
}

# Error for outcomes not in the database
ValidOutcome <- function(Input){
  result <- NA
  while(is.na(result)){
    result <- TrueOC(Input)
    if(is.na(result)){
      Input <- toupper(readline(prompt = "ERROR, not recognized. Re-enter result for respective PA: "))
    }
  }
  return(result)
}

# Serves no purpose currently
MLB <- list(
  AL = list(
    ALEast = list("BAL", "BOS", "NYY", "TBR", "TOR"),
    ALCentral = list("CHW", "CLE", "DET", "KCR", "MIN"),
    ALWest = list("ATH", "HOU", "LAA", "SEA", "TEX")
  ),
  NL = list(
    NLEast = list("ATL", "MIA", "NYM", "PHI", "WSN"),
    NLCentral = list("CHC", "CIN", "MIL", "PIT", "STL"),
    NLWest = list("ARI", "COL", "LAD", "SDP", "SFG")
  )
)

# Database to associate team names with their respective ballpark
BallparkDatabase <- c(
  # AL East
  "CAMDEN YARDS" = "BAL", "ORIOLE PARK" = "BAL", "FENWAY PARK" = "BOS", "YANKEE STADIUM" = "NYY", "TROPICANA FIELD" = "TBR", "ROGERS CENTRE" = "TOR",
  # AL Central
  "RATE FIELD" = "CHW", "PROGRESSIVE FIELD" = "CLE", "COMERICA PARK" = "DET", "KAUFFMAN STADIUM" = "KCR", "TARGET FIELD" = "MIN",
  # AL West
  "SUTTER HEALTH PARK" = "ATH", "DAIKIN PARK" = "HOU", "ANGEL STADIUM" = "LAA", "T-MOBILE PARK" = "SEA", "GLOBE LIFE FIELD" = "TEX",
  # NL East
  "TRUIST PARK" = "ATL", "LOANDEPOT PARK" = "MIA", "CITI FIELD" = "NYM", "CITIZENS BANK PARK" = "PHI", "NATIONALS PARK" = "WSN",
  # NL Central
  "WRIGLEY FIELD" = "CHC","GREAT AMERICAN BALL PARK" = "CIN", "AMERICAN FAMILY FIELD" = "MIL", "PNC PARK" = "PIT", "BUSCH STADIUM" = "STL",
  # NL West
  "CHASE FIELD" = "ARI", "COORS FIELD" = "COL", "DODGER STADIUM" = "LAD", "PETCO PARK" = "SDP", "ORACLE PARK" = "SFG"
)

# Function to ask the PAs for the player
Individualized <- function(length, Player, VorAT, Opponent){
  
  Game <- numeric(length)
  
  for(i in 1:length){
    GamePA <- as.numeric(readline(prompt = paste0(Player, " PAs in Game ", i, " ", VorAT, Opponent, ": ")))
    Game[i] <- GamePA
  }
  return(Game)
}        

# Question - Team
InitialTeam <- toupper(readline(prompt = "Team: "))
Team <- ValidTeam(InitialTeam)

#Question - Opponent
InitialOpponent <- toupper(readline(prompt = "Opponent: "))
Opponent <- ValidTeam(InitialOpponent)

#Question - Ballpark (followed by declaring the series home or away)
InitialBallpark <- toupper(readline(prompt = "Ballpark: "))
Home <- ValidBallpark(InitialBallpark, Team, Opponent)
VorAT <- ifelse(Team == Home, "v", "@")

#Question - Series Length
Length <- as.numeric(readline(prompt = paste0("Number of games ", VorAT, Opponent, ": ")))

#Question - Player
Player <- readline(prompt = "Player: ")

# Function to format statistics appropriately
BBformat <- function(stat) {
  decimal <- sprintf("%.3f", stat)
  return(sub("^0", "", decimal))
}

#Records a string of PAs from each game of the series
PAs <- Individualized(Length, Player, VorAT, Opponent)

#Records a string of outcomes for each PA
Flyouts <- paste0("F", 1:9)
Lineouts <- paste0("L", 1:9)
Popouts <- paste0("P", 1:9)
Groundouts <- paste0("G", 1:9)

# Database for all potential outcomes for a PA
Outcome <- list(
  Hits = c("1B", "2B", "3B", "HR"),
  FreePasses = c("BB", "HBP", "IBB"),
  Sacrifices = c("SF", "SAC"),
  ReachedOnly = c("ROE", "FC"),
  Outs = c(Flyouts, Lineouts, Popouts, Groundouts, "K", "\uA4D8", "GIDP", "TP"),
  Interference = c("CI")
)

# Records all outcomes from each PA in an entire series
SeriesPAOutcomes <- list()
for(i in 1:Length){
  PAsInGame <- PAs[i]
  GamePAOutcomes <- character(PAsInGame)
  for(PA in 1:PAsInGame){
    InitialPAResult <- toupper(readline(prompt = paste0("Result of ", Player, "'s PA ", PA, " from Game ", i, ": ")))
    PAResult <- ValidOutcome(InitialPAResult)
    GamePAOutcomes[PA] <- PAResult
  }
  SeriesPAOutcomes[[i]] <- GamePAOutcomes
}

# Declares and accumulates ABs for the player throughout the series
AB <- c(Outcome$Hits, Outcome$ReachedOnly, Outcome$Outs)
PAsRaw <- unlist(SeriesPAOutcomes)
EveryPA <- factor(PAsRaw, levels = unlist(Outcome))
TotalABs <- sum(EveryPA %in% AB)
TotalPAs <- length(EveryPA)

# Calculates the BA for the player for the series
TotalHits <- sum(EveryPA %in% Outcome$Hits)
BA <- TotalHits / TotalABs
cat(Player, "'s BA ", VorAT, Opponent, ": ", BBformat(BA), "\n", sep = "")

# Calculates the OBP for the player for the series
OnBase <- c(Outcome$Hits, Outcome$FreePasses)
OnBaseTotal <- sum(EveryPA %in% OnBase)
TotalFreePasses <- sum(EveryPA %in% Outcome$FreePasses)
TotalSFs <- sum(EveryPA == "SF")
OBPdenominator <- TotalABs + TotalFreePasses + TotalSFs
OBP <- OnBaseTotal / OBPdenominator
cat(Player, "'s OBP ", VorAT, Opponent, ": ", BBformat(OBP), "\n", sep = "")

# Calculates the TB and SLG% for the player for the series
TotalSingles <- sum(EveryPA == "1B")
TotalDoubles <- sum(EveryPA == "2B")
TotalTriples <- sum(EveryPA == "3B")
TotalHRs <- sum(EveryPA == "HR")
TotalBBs <- sum(EveryPA == "BB")
TotalHBPs <- sum(EveryPA == "HBP")
TotalIBBs <- sum(EveryPA == "IBB")
TB <- (1 * TotalSingles) + (2 * TotalDoubles) + (3 * TotalTriples) + (4 * TotalHRs)
SLG <- TB/TotalABs
cat(Player, "'s SLG% ", VorAT, Opponent, ": ", BBformat(SLG), "\n", sep = "")

# Slash Line
cat(Player, "'s slash line ", VorAT, Opponent, ": ", BBformat(BA), "/", BBformat(OBP), "/", BBformat(SLG), "\n", sep = "")

# Calculates the OPS for the player for the series
OPS <- OBP + SLG
cat(Player, "'s OPS ", VorAT, Opponent, ": ", BBformat(OPS), "\n", sep = "")

# Respective season weights for wOBA
library(readr)
wOBA_FIP_constants <- read_csv("Desktop/Series-Stats/wOBA & FIP constants.csv")
#2026 = 1, 2025 = 2, 2024 = 3, etc...
wOBAScale = wOBA_FIP_constants$wOBAScale[1]
wBB = wOBA_FIP_constants$wBB[1]
wHBP = wOBA_FIP_constants$wHBP[1]
w1B = wOBA_FIP_constants$w1B[1]
w2B = wOBA_FIP_constants$w2B[1]	
w3B = wOBA_FIP_constants$w3B[1]
wHR = wOBA_FIP_constants$wHR[1]

# Calculates the wOBA for the player for the series
wOBA <- ((TotalBBs * wBB) + (TotalHBPs * wHBP) + (TotalSingles * w1B) + (TotalDoubles * w2B) + (TotalTriples * w3B) + (TotalHRs * wHR)) / (TotalABs + TotalBBs + TotalHBPs + TotalSFs)

# References wOBA rules of thumb to rate the player's performance
ThumbValues <- c(0.400, 0.370, 0.340, 0.320, 0.310, 0.300, 0.290)
ThumbRatings  <- c("Excellent", "Great", "Above Average", "Average", "Below Average", "Poor", "Awful")
ClosestRating <- which.min(abs(wOBA - ThumbValues))
PlayerRating <- ThumbRatings[ClosestRating]
cat(Player, " was ", PlayerRating, " ", VorAT, Opponent, ", with a wOBA of ", BBformat(wOBA), "\n", sep = "")