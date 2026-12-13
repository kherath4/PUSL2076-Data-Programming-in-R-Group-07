install.packages("tidyverse")   
install.packages("tidyquant")   
install.packages("quantmod")    
install.packages("xts")       
install.packages("zoo")         
install.packages("corrplot")  
install.packages("cluster")     
install.packages("mclust")      
install.packages("caTools")

library(tidyverse)
library(tidyquant)
library(quantmod)
library(xts)
library(zoo)
library(corrplot)
library(cluster)
library(mclust)
library(caTools)

dir.create("data",            showWarnings = FALSE)
dir.create("data/raw",        showWarnings = FALSE)   
dir.create("data/processed",  showWarnings = FALSE) 
dir.create("outputs",         showWarnings = FALSE)
dir.create("outputs/figures", showWarnings = FALSE)   
dir.create("outputs/tables",  showWarnings = FALSE)   

list.files()

tech    <- c("AAPL", "MSFT", "ORCL", "IBM",  "INTC", "CSCO")

comm    <- c("T",    "VZ",   "CMCSA","DIS",  "OMC",  "TTWO")
discr   <- c("HD",   "MCD",  "NKE",  "LOW",  "SBUX", "GPC")
staples <- c("PG",   "KO",   "PEP",  "WMT",  "CL",   "KMB")
energy  <- c("XOM",  "CVX",  "COP",  "SLB",  "OXY",  "HAL")
finance <- c("JPM",  "BAC",  "WFC",  "GS",   "AXP",  "USB")
health  <- c("JNJ",  "PFE",  "MRK",  "ABT",  "UNH",  "AMGN")
indust  <- c("CAT",  "GE",   "HON",  "UPS",  "MMM",  "BA")
materi  <- c("APD",  "ECL",  "SHW",  "NEM",  "FCX",  "NUE")

realest <- c("SPG",  "PLD",  "AMT",  "PSA",  "WELL", "O")
utils   <- c("DUK",  "SO",   "D",    "AEP",  "EXC",  "NEE")

sector_names <- c("Technology", "Communication", "Cons. Discretionary",
                  "Cons. Staples", "Energy", "Financials", "Health Care",
                  "Industrials", "Materials", "Real Estate", "Utilities")

universe <- data.frame(
  sector = rep(sector_names, each = 6),
  ticker = c(tech, comm, discr, staples, energy, finance,
             health, indust, materi, realest, utils),
  stringsAsFactors = FALSE
)

View(universe)              
head(universe, 10)        
nrow(universe)              
table(universe$sector)      
sum(duplicated(universe$ticker))   


market_symbol <- "SPY"

# Crisis events (train window vs test windows)
events <- data.frame(
  event       = c("GFC 2008",   "COVID 2020", "Bear 2022"),
  train_start = c("2004-01-01", "2015-01-01", "2017-01-01"),
  train_end   = c("2007-09-30", "2019-12-31", "2021-12-31"),
  test_start  = c("2007-10-09", "2020-02-19", "2022-01-03"),
  test_end    = c("2009-03-09", "2020-04-30", "2022-10-14"),
  stringsAsFactors = FALSE
)
events
events$event[2]       
events[2, ]

#Settings
start_date   <- "2004-01-01"  
end_date     <- "2024-12-31"   
trading_days <- 252            
k_default    <- 11             
n_sim        <- 1000 

write.csv(universe, "data/universe.csv", row.names = FALSE)
write.csv(events,   "data/events.csv",   row.names = FALSE)

cat("Setup finished:", nrow(universe), "stocks,",
    length(unique(universe$sector)), "sectors,",
    nrow(events), "crisis events\n")
