# Turn off echo in console: source("~/Series-Stats.R", echo = FALSE)
Current <- 2026 # Needs to be updated at the commencement of the 2027 season along with data tables

# CSVs
library(readr)
wOBA_FIP_constants <- read_csv("wOBA & FIP constants.csv", show_col_types = FALSE)
MLB_yrly_avgs <- read_csv("MLB Yrly Avgs.csv", show_col_types = FALSE)
Park_Factors <- read_csv("Park Factors.csv", show_col_types = FALSE)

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
  "CHC" = c("CUBS", "CHICAGO CUBS", "CUBBIES"),
  "CIN" = c("CINCINNATI", "REDS", "CINCINNATI REDS", "CINCY"),
  "MIL" = c("MILWAUKEE", "BREWERS", "MILWAUKEE, BREWERS", "BREW CREW"),
  "PIT" = c("PITTSBURGH", "PIRATES", "PITTSBURGH PIRATES", "BUCCOS", "BUCS", "PITT"),
  "STL" = c("ST. LOUIS", "ST LOUIS", "SAINT LOUIS", "CARDINALS", "STL CARDINALS", "ST. LOUIS CARDINALS", "ST LOUIS CARDINALS", "SAINT LOUIS CARDINALS", "CARDS"),
  # NL West
  "ARI" = c("ARIZONA", "DIAMONDBACKS", "ARIZONA DIAMONDBACKS", "D-BACKS", "DBACKS", "ARIZONA DBACKS", "ARIZONA D-BACKS", "AZ"),
  "COL" = c("COLORADO", "ROCKIES", "COLORADO ROCKIES"),
  "LAD" = c("DODGERS", "LA DODGERS", "LOS ANGELES DODGERS"),
  "SDP" = c("SAN DIEGO", "PADRES", "SAN DIEGO PADRES", "SD PADRES", "SD"),
  "SFG" = c("SAN FRANCISCO", "SAN FRAN", "GIANTS", "SAN FRANCISCO GIANTS", "SAN FRAN GIANTS", "SF", "SF GIANTS")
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

# Error for ballparks not in the MODERN database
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

# Error for ballparks not in the ALL-TIME database
ValidBallparkAT <- function(Input, Team, Opponent, Year){
  Home <- NA
  while(is.na(Home)){
    Match <- BallparkDatabaseAT[BallparkDatabaseAT$Ballpark == Input & Year >= BallparkDatabaseAT$Debuted & Year <= BallparkDatabaseAT$FinalSeason, ]
    if(nrow(Match) == 0) {
      Input <- toupper(readline(prompt = "ERROR, not active or recognized for that season. Ballpark: "))
    }  else {
      MatchTeam <- (Match$Team[Match$Team %in% c(Team, Opponent)])
      if(length(MatchTeam) == 0){
        Input <- toupper(readline(prompt = "ERROR, irrelevant input. Ballpark: "))
      } else {
        Home <- MatchTeam[1]
      }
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

# Database to associate team names with their respective ballpark (MODERN)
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

# Database to associate team names with their respective ballpark (ALL-TIME)
BallparkDatabaseAT <- data.frame(
  Ballpark = c(
    # AL East
    "MEMORIAL STADIUM", "CAMDEN YARDS", "ORIOLE PARK", "ORIOLE PARK AT CAMDEN YARDS", 
    "FENWAY PARK",
    "POLO GROUNDS", "YANKEE STADIUM", "YANKEE STADIUM I", "YANKEE STADIUM II", 
    "TROPICANA FIELD", 
    "EXHIBITION STADIUM", "ROGERS CENTRE",
    # AL Central
    "SOUTH SIDE PARK", "COMISKEY PARK", "RATE FIELD", 
    "LEAGUE PARK", "CLEVELAND STADIUM", "JACOBS FIELD", "PROGRESSIVE FIELD",
    "TIGER STADIUM", "COMERICA PARK", 
    "MUNICIPAL STADIUM", "KAUFFMAN STADIUM", 
    "METROPOLITAN STADIUM", "METRODOME", "TARGET FIELD",
    # AL West
    "OAKLAND COLISEUM", "SUTTER HEALTH PARK", 
    "ASTRODOME", "DAIKIN PARK", 
    "ANGEL STADIUM", 
    "KINGDOME", "T-MOBILE PARK", 
    "ARLINGTON STADIUM", "GLOBE LIFE PARK", "GLOBE LIFE FIELD",
    # NL East
    "ATLANTA STADIUM", "FULTON COUNTY STADIUM", "ATLANTA-FULTON COUNTY STADIUM", "TURNER FIELD", "TRUIST PARK", 
    "SUN LIFE STADIUM", "LOANDEPOT PARK",
    "SHEA STADIUM", "CITI FIELD", 
    "BAKER BOWL", "CONNIE MACK STADIUM", "VETERANS STADIUM", "CITIZENS BANK PARK", 
    "RFK STADIUM", "NATIONALS PARK",
    # NL Central
    "WRIGLEY FIELD", 
    "PALACE OF THE FANS", "CROSLEY FIELD", "CINERGY FIELD", "GREAT AMERICAN BALL PARK", 
    "MILWAUKEE COUNTY STADIUM", "AMERICAN FAMILY FIELD", 
    "FORBES FIELD", "THREE RIVERS STADIUM", "PNC PARK",
    "ROBISON FIELD", "SPORTSMAN'S PARK", "BUSCH STADIUM I", "BUSCH STADIUM II", "BUSCH STADIUM III", "BUSCH STADIUM",
    # NL West
    "CHASE FIELD", 
    "MILE HIGH STADIUM", "COORS FIELD",
    "EBBETS FIELD", "LA COLISEUM", "LOS ANGELES COLISEUM", "L.A. COLISEUM", "DODGER STADIUM",
    "QUALCOMM STADIUM", "PETCO PARK",
    "POLO GROUNDS", "SEALS STADIUM", "CANDLESTICK PARK", "ORACLE PARK"
  ),
  Team = c(
    # AL East
    "BAL", "BAL", "BAL", "BAL", "BOS", "NYY", "NYY", "NYY", "NYY", "TBR", "TOR", "TOR",  
    # AL Central
    "CHW", "CHW", "CHW", "CLE", "CLE", "CLE", "CLE", "DET", "DET", "KCR", "KCR", "MIN", "MIN", "MIN",
    # AL West
    "ATH", "ATH", "HOU", "HOU", "LAA", "SEA", "SEA", "TEX", "TEX", "TEX",
    # NL East
    "ATL", "ATL", "ATL", "ATL", "ATL", "MIA", "MIA", "NYM", "NYM", "PHI", "PHI", "PHI", "PHI", "WSN", "WSN",
    # NL Central
    "CHC", "CIN", "CIN", "CIN", "CIN", "MIL", "MIL", "PIT", "PIT", "PIT", "STL", "STL", "STL", "STL", "STL", "STL",
    # NL West
    "ARI", "COL", "COL", "LAD", "LAD", "LAD", "LAD", "LAD", "SDP", "SDP", "SFG", "SFG", "SFG", "SFG"
  ),
  Debuted = c(
    # AL East
    1954, 1992, 1992, 1992, 1912, 1912, 1923, 1923, 2009, 1998, 1977, 1989, 
    # AL Central
    1900, 1910, 1991, 1890, 1932, 1994, 2007, 1912, 2000, 1969, 1973, 1961, 1982, 2010,
    # AL West
    1968, 2025, 1965, 2000, 1966, 1977, 1999, 1972, 1994, 2020,
    # NL East
    1966, 1966, 1966, 1997, 2017, 1993, 2012, 1964, 2009, 1887, 1938, 1971, 2004, 2005, 2008,
    # NL Central
    1916, 1884, 1912, 1970, 2003, 1970, 2001, 1909, 1970, 2001, 1899, 1920, 1920, 1966, 2006, 1920,
    # NL West
    1998, 1993, 1995, 1913, 1958, 1958, 1958, 1962, 1969, 2004, 1911, 1958, 1960, 1997
  ),
  FinalSeason = c(
    # AL East
    1991, Inf, Inf, Inf, Inf, 1922, Inf, 2008, Inf, Inf, 1989, Inf, 
    # AL Central
    1910, 1990, Inf, 1931, 1993, 2007, Inf, 1999, Inf, 1972, Inf, 1981, 2009, Inf, 
    # AL West
    2024, 2027, 1999, Inf, Inf, 1999, Inf, 1993, 2019, Inf, 
    # NL East
    1996, 1996, 1996, 2016, Inf, 2011, Inf, 2008, Inf, 1938, 1970, 2003, Inf, 2007, Inf, 
    # NL Central
    Inf, 1911, 1970, 2002, Inf, 2000, Inf, 1970, 2000, Inf, 1920, 1965, 1965, 2005, Inf, Inf,
    # NL West
    Inf, 1994, Inf, 1957, 1961, 1961, 1961, Inf, 2003, Inf, 1957, 1959, 1996, Inf
  )
)

# Function to ask the PAs for the player
PlayerPAs <- function(length, Player, VorAT, Opponent){
  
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

# Question - Opponent
InitialOpponent <- toupper(readline(prompt = "Opponent: "))
Opponent <- ValidTeam(InitialOpponent)

# Question - Season
InputYear <- readline(prompt = "Year (Press enter for current season): ")
Season <- ifelse(InputYear == "", Current, as.numeric(InputYear))
RowSeason <- (Current + 1) - Season

# Question - Ballpark (followed by declaring the series home or away)
InitialBallpark <- toupper(readline(prompt = "Ballpark : "))
if(Season == Current){
  Home <- ValidBallpark(InitialBallpark, Team, Opponent)
} else { 
  Home <- ValidBallparkAT(InitialBallpark, Team, Opponent, Season)
}
VorAT <- ifelse(Team == Home, "v", "@")

# Question - Series Length
Length <- as.numeric(readline(prompt = paste0("Number of games ", VorAT, Opponent, ": ")))

# Question - Player
Player <- readline(prompt = "Player: ")

# Function to format statistics appropriately
BBformat <- function(stat) {
  decimal <- sprintf("%.3f", stat)
  return(sub("^0", "", decimal))
}

# Records a string of PAs from each game of the series
PAs <- PlayerPAs(Length, Player, VorAT, Opponent)

# Records a string of outcomes for each PA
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
    InitialPAResult <- toupper(readline(prompt = paste0("Result of ", Player, "'s Game ", i, " PA ", PA, ": ")))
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

# Calculates the OBP for the player for the series
OnBase <- c(Outcome$Hits, Outcome$FreePasses)
OnBaseTotal <- sum(EveryPA %in% OnBase)
TotalFreePasses <- sum(EveryPA %in% Outcome$FreePasses)
TotalSFs <- sum(EveryPA == "SF")
OBPdenominator <- TotalABs + TotalFreePasses + TotalSFs
OBP <- OnBaseTotal / OBPdenominator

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

# Slash Line
cat(Player, "'s slash line ", VorAT, Opponent, ": ", BBformat(BA), "/", BBformat(OBP), "/", BBformat(SLG), "\n", sep = "")

# Calculates the OPS for the player for the series
OPS <- OBP + SLG

# Calculates the OPS+ for the player for the series
YearColumn <- as.character(Season)
OPSplus <- round(100 * ((OBP/MLB_yrly_avgs$OBP[RowSeason] + SLG/MLB_yrly_avgs$SLG[RowSeason] - 1) * 100)/ ParkFactor)
if(!(Team %in% Park_Factors$Team) || !(YearColumn %in% names (Park_Factors))){
  cat(Player, "'s OPS ", VorAT, Opponent, ": ", BBformat(OPS), "\n", sep = "")
} else {
  ParkFactor <- Park_Factors[[YearColumn]][Park_Factors$Team == Team]
}
if(is.na(ParkFactor)){
  cat(Player, "'s OPS ", VorAT, Opponent, ": ", BBformat(OPS), "\n", sep = "")
} else {
  cat(Player, " had a ", BBformat(OPS), " OPS ", VorAT, Opponent, " with a ", OPSplus, " OPS+", "\n", sep = "")
}

# Respective season weights for wOBA
wOBALeauge = wOBA_FIP_constants$wOBA[RowSeason]
wOBAScale = wOBA_FIP_constants$wOBAScale[RowSeason]
wBB = wOBA_FIP_constants$wBB[RowSeason]
wHBP = wOBA_FIP_constants$wHBP[RowSeason]
w1B = wOBA_FIP_constants$w1B[RowSeason]
w2B = wOBA_FIP_constants$w2B[RowSeason]	
w3B = wOBA_FIP_constants$w3B[RowSeason]
wHR = wOBA_FIP_constants$wHR[RowSeason]
LeagueRperPA = wOBA_FIP_constants$`R/PA`[RowSeason]

# Calculates the wOBA for the player for the series
wOBA <- ((TotalBBs * wBB) + (TotalHBPs * wHBP) + (TotalSingles * w1B) + (TotalDoubles * w2B) + (TotalTriples * w3B) + (TotalHRs * wHR)) / (TotalABs + TotalBBs + TotalHBPs + TotalSFs)

# References wOBA rules of thumb to rate the player's performance
ThumbValues <- c(0.400, 0.370, 0.340, 0.320, 0.310, 0.300, 0.290)
ThumbRatings  <- c("Excellent", "Great", "Above Average", "Average", "Below Average", "Poor", "Awful")
ClosestRating <- which.min(abs(wOBA - ThumbValues))
PlayerRating <- ThumbRatings[ClosestRating]
cat(Player, " was ", PlayerRating, " ", VorAT, Opponent, ", with a wOBA of ", BBformat(wOBA), "\n", sep = "")

# Calculates the wRC for the player for the series
# wRC = (((wOBA-League wOBA)/wOBA Scale)+(League R/PA))*PA
wRC <- round((((wOBA - wOBALeauge) / wOBAScale) + LeagueRperPA) * TotalPAs)
cat(Player, "'s wRC ", VorAT, Opponent, ": ", wRC, "\n", sep = "")

# Calculates the wRC+ for the player for the series
wRCplus <- round((((((wOBA - wOBALeauge) / wOBAScale) + LeagueRperPA) + (LeagueRperPA - ((ParkFactor / 100) * LeagueRperPA))) / LeagueRperPA ) * 100)
if(!(Team %in% Park_Factors$Team) || !(YearColumn %in% names (Park_Factors))){
  cat(Player, "'s wRC ", VorAT, Opponent, ": ", wRC, "\n", sep = "")
} else {
  ParkFactor <- Park_Factors[[YearColumn]][Park_Factors$Team == Team]
}
if(is.na(ParkFactor)){
  cat(Player, "'s wRC ", VorAT, Opponent, ": ", wRC, "\n", sep = "")
} else {
  cat(Player, " had a ", wRC, " wRC ", VorAT, Opponent, " with a ", wRCplus, " wRC+", "\n", sep = "")
}

#maybe WAR?
