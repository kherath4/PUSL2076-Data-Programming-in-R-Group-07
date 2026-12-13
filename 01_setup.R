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