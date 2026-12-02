#messing around
library(readr)
library(dplyr)
library(ggplot2); theme_set(theme_bw(base_size = 15))
library(broom)
library(performance)

# data was in the same folder as the script file, variable is called tumorgrowth
load("tumorgrowth.RData")

#the correct formula then is (size end over size start) to the power of one over
#days passed minus one or (Vend/Vstart)^(1/days) - 1

#(vEnd/vStart)^(1/(daysE-daysS)) - 1
#(85/41.8)^(1/(3-0)) - 1

# 1 is treatment group
# CTR D R D+R
# 2 is treatment group
# 3 is mouse ID
# 4 is day of measurement
# 5 is tumor size
growthRatesCNTRL <- data.frame(mouseID = integer(), growthRate = numeric(), measurement = integer())
growthRatesD <- data.frame(mouseID = integer(), growthRate = numeric(), measurement = integer())
growthRatesR <- data.frame(mouseID = integer(), growthRate = numeric(), measurement = integer())
growthRatesDR <- data.frame(mouseID = integer(), growthRate = numeric(), measurement = integer())

vEnd <- 0
vStart <- 0
daysE <- 0
daysS <- 0
for (x in 1:length(tumorgrowth$ID)){
  if (tumorgrowth[x,1] == '1.CTR'){
    vStart = vEnd
    vEnd = tumorgrowth[x,5]
    daysS = daysE
    daysE = tumorgrowth[x,4]
    if (vStart != 0 && daysE != 0){
      rate <- (vEnd/vStart)^(1/(daysE-daysS)) - 1
      newRow <- data.frame(mouseID = tumorgrowth[x,3], growthRate = rate)
      growthRatesCNTRL <- rbind(growthRatesCNTRL, newRow)
    }
  } 
  if (tumorgrowth[x,1] == '2.D'){
    vStart = vEnd
    vEnd = tumorgrowth[x,5]
    daysS = daysE
    daysE = tumorgrowth[x,4]
    if (vStart != 0 && daysE != 0){
      rate <- (vEnd/vStart)^(1/(daysE-daysS)) - 1
      newRow <- data.frame(mouseID = tumorgrowth[x,3], growthRate = rate)
      growthRatesD <- rbind(growthRatesD, newRow)
    }
  }
  if (tumorgrowth[x,1] == '3.R'){
    vStart = vEnd
    vEnd = tumorgrowth[x,5]
    daysS = daysE
    daysE = tumorgrowth[x,4]
    if (vStart != 0 && daysE != 0){
      rate <- (vEnd/vStart)^(1/(daysE-daysS)) - 1
      newRow <- data.frame(mouseID = tumorgrowth[x,3], growthRate = rate)
      growthRatesR <- rbind(growthRatesR, newRow)
    }
  }
  if (tumorgrowth[x,1] == '4.D+R'){
    vStart = vEnd
    vEnd = tumorgrowth[x,5]
    daysS = daysE
    daysE = tumorgrowth[x,4]
    if (vStart != 0 && daysE != 0){
      rate <- (vEnd/vStart)^(1/(daysE-daysS)) - 1
      newRow <- data.frame(mouseID = tumorgrowth[x,3], growthRate = rate)
      growthRatesDR <- rbind(growthRatesDR, newRow)
    }
  }
}

plotgrowthRatesCNTRL <- growthRatesCNTRL |> group_by(mouseID) |> mutate(measurement = row_number()) |> ungroup()
plotgrowthRatesD <- growthRatesD |> group_by(mouseID) |> mutate(measurement = row_number()) |> ungroup()
plotgrowthRatesR <- growthRatesR |> group_by(mouseID) |> mutate(measurement = row_number()) |> ungroup()
plotgrowthRatesDR <- growthRatesDR |> group_by(mouseID) |> mutate(measurement = row_number()) |> ungroup()

ggplot(plotgrowthRatesCNTRL, aes(x = measurement, y = growthRate, color = factor(mouseID))) + geom_line() + geom_point()
ggplot(plotgrowthRatesD, aes(x = measurement, y = growthRate, color = factor(mouseID))) + geom_line() + geom_point()
ggplot(plotgrowthRatesR, aes(x = measurement, y = growthRate, color = factor(mouseID))) + geom_line() + geom_point()
ggplot(plotgrowthRatesDR, aes(x = measurement, y = growthRate, color = factor(mouseID))) + geom_line() + geom_point()

#finding the growth rate of tumors between each reading in order to see how
#growth might change over the course of the study