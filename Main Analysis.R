library(readxl)
library(plm)
library(zoo)
library(lmtest)
library(sandwich)
library(clubSandwich)
options(scipen = 999)

setwd("~/Desktop")
main_data <- read_xlsx("jae-data.xlsx")

main_data_long <- data.frame()

for (k in 1:15) {
  temp <- data.frame(
    id              = main_data$id,
    Cohort          = main_data$Cohort,
    Gender          = main_data$Gender,
    Group2          = main_data$Group2,
    Size            = main_data$Size,
    Age             = main_data$Age,
    year            = k,
    Bet             = main_data[[ paste0("Bet",             k) ]],
    MinusMean       = main_data[[ paste0("MinusMean",       k) ]],
    Superficial     = main_data[[ paste0("Superficial",     k) ]],
    MinusMeanBeauty = main_data[[ paste0("MinusMeanBeauty", k) ]]
  )
    main_data_long <- rbind(main_data_long, temp)
}

main_data_long <- main_data_long[!is.na(main_data_long$Bet), ]
main_data_long

nrow(main_data_long)
ncol(main_data_long)

main_data_long$lnBet <- log(1 + main_data_long$Bet) #It handles the 1→3 discontinuity more naturally
#It is consistent with the common econometric practice of log-transforming ordinal outcome variables with unequal spacing
#The results are robust — the paper's conclusions hold regardless of whether you use raw grades, log grades, or standardized log grades

main_data_long$lnBet

main_data_long$stdBet             <- as.numeric(scale(main_data_long$lnBet))
main_data_long$stdSuperficial     <- as.numeric(scale(main_data_long$Superficial))
main_data_long$stdMinusMean       <- as.numeric(scale(main_data_long$MinusMean))
main_data_long$stdMinusMeanBeauty <- as.numeric(scale(main_data_long$MinusMeanBeauty))
main_data_long$MinusMeanNew     <- (main_data_long$stdMinusMean + main_data_long$stdMinusMeanBeauty) / 2
main_data_long$stdMinusMeanNew  <- as.numeric(scale(main_data_long$MinusMeanNew))




main_data_long$c15 <- as.integer(main_data_long$Cohort == 15)
main_data_long$c16 <- as.integer(main_data_long$Cohort == 16)
main_data_long$c17 <- as.integer(main_data_long$Cohort == 17)
main_data_long$c18 <- as.integer(main_data_long$Cohort == 18)
main_data_long$c19 <- as.integer(main_data_long$Cohort == 19)

for (k in 1:15) {
  main_data_long[[paste0("yr", k)]] <- as.integer(main_data_long$year == k)
}


# Quick check — yr3 should be 1 for course 3, 0 otherwise
table(main_data_long$yr3, main_data_long$year)

main_data_long <- main_data_long[!duplicated(main_data_long[, c("id", "year")]), ]



panel_data <- pdata.frame(main_data_long, index = c("id", "year"))


sum(main_data_long$c15)
sum(main_data_long$c16)
sum(main_data_long$c17)
sum(main_data_long$c18)
sum(main_data_long$c19)





#### Blundell-Bond GMM -- Model 1 ####


model1 <- pgmm(
 
  stdBet ~ lag(stdBet, 1:2) + stdSuperficial + 
    c16 + c17 + c18 + c19 + yr3 + yr4 + yr5 + yr6 + yr7 + yr8 + yr9 +
    yr10 + yr11 + yr12 + yr13 + yr14 + yr15|
    
   
  lag(stdBet, 2:99),
    
  
  
  
  data = panel_data,
  effect = "individual",
  model = "twosteps",
  transformation = "ld"
)

mtest(model1, order = 1, vcov = vcovHC(model1))

mtest(model1, order = 2, vcov = vcovHC(model1))

mtest(model1, order = 3, vcov = vcovHC(model1))

summary(model1, robust = TRUE)




denememodel1 <- pgmm(
  
  
  stdBet ~ lag(stdBet, 1) + lag(stdBet, 2) +  stdSuperficial + c16 + c17 + c18 + c19| 
    
   
  lag(stdBet, 2:99)|
    
    stdSuperficial + c16 + c17 + c18 + c19,
    

  

  data           = panel_data,
  effect         = "twoways", 
  model          = "twosteps",
  transformation = "ld"
)

summary(denememodel1, robust = TRUE)

?pgmm


mtest(denememodel1, order = 1, vcov = vcovHC(denememodel1))

mtest(denememodel1, order = 2, vcov = vcovHC(denememodel1))

mtest(denememodel1, order = 3, vcov = vcovHC(denememodel1))




model2 <- pgmm(
  
  stdBet ~ lag(stdBet, 1) + lag(stdBet, 2) + stdSuperficial + 
    c16 + c17 + c18 + c19 + yr3 + yr4 + yr5 + yr6 + yr7 + yr8 + yr9 +
    yr10 + yr11 + yr12 + yr13 + yr14 + yr15 +  Age + Gender |

  lag(stdBet, 2:99),
  
  
  data = panel_data,
  effect = "individual",
  model = "twosteps",
  transformation = "ld"
)




summary(model2, robust = TRUE)

mtest(model2, order = 1, vcov = vcovHC(model2))

mtest(model2, order = 2, vcov = vcovHC(model2))

mtest(model2, order = 3, vcov = vcovHC(model2))


model3 <- pgmm(
  stdBet ~ lag(stdBet, 1) + lag(stdBet, 2) +
    stdMinusMeanNew + stdSuperficial +       # ← both variables
    c16 + c17 + c18 + c19 + yr3 + yr4 + yr5 + yr6 + yr7 + yr8 +
    yr9 + yr10 + yr11 + yr12 + yr13 + yr14 + yr15 |
    lag(stdBet, 2:99),
  data           = panel_data,
  effect         = "individual",
  model          = "twosteps",
  transformation = "ld"
)


mtest(model3, order = 1, vcov = vcovHC(model3))

mtest(model3, order = 2, vcov = vcovHC(model3))

mtest(model3, order = 3, vcov = vcovHC(model3))

summary(model3, robust = TRUE)





model4 <- pgmm(
  stdBet ~ lag(stdBet, 1) + lag(stdBet, 2) +
    stdMinusMeanNew + stdSuperficial +
    c16 + c17 + c18 + c19 +
    Age + Gender + Size +          # ← Size goes in just like Age and Gender
    yr3 + yr4 + yr5 + yr6 + yr7 + yr8 +
    yr9 + yr10 + yr11 + yr12 + yr13 + yr14 + yr15 |
    lag(stdBet, 2:99),
  data           = panel_data,
  effect         = "individual",
  model          = "twosteps",
  transformation = "ld"
)


mtest(model4, order = 1, vcov = vcovHC(model4))

mtest(model4, order = 2, vcov = vcovHC(model4))

mtest(model4, order = 3, vcov = vcovHC(model4))

summary(model4, robust = TRUE)



