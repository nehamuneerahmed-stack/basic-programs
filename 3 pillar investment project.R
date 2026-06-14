##__________________3-Pillar Investment Decision Framework_________________________________


#-----------------------------------STEP:01------------------------------------------------
#_____________________________STOCK DATA IMPORT____________________________________________

library(quantmod)   # for stock data


# Adjusted close prices, from 2021-01-01 to today

getSymbols("AAPL",from="2021-01-01")
getSymbols("MSFT",from="2021-01-01")

# Extract adjusted closing prices and remove missing values
aapl_price=na.omit(Cl(AAPL))
msft_price=na.omit(Cl(MSFT))

# PILLAR 1: Risk–Return Analysis (Past Behavior)______________________________________________

#-----------------------------------STEP:02---------------------------------------------
#_____________________________ RETURN CALCULATION_______________________________________

# Daily log returns: ln(P_t / P_{t-1})
# ROC = Rate of Change| type="continuous"=log return formula: ln(P_t/P_t-1)
aapl_daily_return=na.omit(ROC(aapl_price,type="continuous"))
msft_daily_return=na.omit(ROC(msft_price,type="continuous"))

# Annualized return: mean daily return × 252 trading days
# 252 = number of trading days in a year
aapl_return_annual=mean(aapl_daily_return)*252
msft_return_annual=mean(msft_daily_return)*252


#-----------------------------------STEP:03---------------------------------------------
#_____________________________ RISK CALCULATION_______________________________________

# Daily risk = standard deviation of daily returns
aapl_risk_daily=sd(aapl_daily_return)
msft_risk_daily=sd(msft_daily_return)
# Annualized risk (volatility): daily sd × sqrt(252)
aapl_risk_annual=aapl_risk_daily*sqrt(252)
msft_risk_annual=msft_risk_daily*sqrt(252)


#-----------------------------------STEP:04---------------------------------------------
#_____________________________ _____RESULTS_______________________________________

cat("______________RESULTS ______________\n")
cat("Apple - Annual Return:",round(aapl_return_annual*100,2),"%")
cat("Apple - Annual Risk  :",round(aapl_risk_annual*100,2),"%")
cat("Microsoft - Annual Return:",round(msft_return_annual*100,2),"%")
cat("Microsoft - Annual Risk  :",round(msft_risk_annual*100,2),"%")


#----------------------------------------STEP:05---------------------------------------------
#__________________________________STOCK TREND GRAPH_______________________________________


#FOR DAILY RETURNS

#tail(,252) gives last 1 year of data
aapl_dates=tail(index(aapl_price),252)
msft_dates=tail(index(msft_price),252)

# Plot last 1 year of daily returns for both stocks on same graph
plot(aapl_dates,tail(aapl_daily_return, 252),type="l", col="blue", lwd=1.8,main="Daily Returns Comparison",xlab="Days",ylab="Return")
lines(msft_dates,tail(msft_daily_return,252),col="red", lwd=1.8)
legend("topright",legend=c("Apple","Microsoft"),col=c("blue","red"),lwd=1.8)


#for Risk

risk_values=c("APPLE"=aapl_risk_annual,"MICROSOFT"= msft_risk_annual)

# Barplot of annual risk 
BP_risk=barplot(height=risk_values,col=c("blue","red"),main="Annual Risk Comparison",ylab="Risk (Volatility)")
text(BP_risk,risk_values,labels=round(risk_values,2),pos = 1)


# RISK vs RETURN GRAPH

# Multiply by 100 to convert decimals to percentages for plotting
risk_values=c("Apple"=aapl_risk_annual, "Microsoft"=msft_risk_annual)*100 
return_values=c("Apple"=aapl_return_annual, "Microsoft"=msft_return_annual)*100 

plot(risk_values,return_values,col=c("blue","red"),main="Risk vs Return (Annual)",xlab="Annual Risk (%)",
     ylab="Annual Return (%)",xlim = c(0,50),ylim = c(0,50))

#label
text(risk_values,return_values,labels=c("APPLE","MICROSOFT"),pos=2.5,cex = 0.7)
#Vertical lines to X-axis (Risk axis)
segments(risk_values, return_values, risk_values, 0,col="gray")
# Horizontal lines to Y-axis (Return axis)
segments(risk_values, return_values,0,return_values,col="gray")
grid()



#PILLAR 2: Expected Future Price (Short-term projection)_______________________________________________________________________

#-----------------------------------STEP:06------------------------------------------------------------------------------------
#___________________________ ESTIMATED FUTURE PRICE PREDICTION (USING MEAN RETURNS) ___________________________________________

#FV=PV(1+R)^t , t=1 day | R=average daily return | PV=todays price

avg_daily_return_aapl=mean(aapl_daily_return)
avg_daily_return_msft=mean(msft_daily_return)

pv_apple=as.numeric(last(aapl_price))
pv_microsoft=as.numeric(last(msft_price))

# Predict next day price using average historical daily return
FV_apple=pv_apple*(1+avg_daily_return_aapl)
FV_microsoft=pv_microsoft*(1+avg_daily_return_msft)

cat("Next day prediction Apple:",FV_apple)
cat("Next day prediction Microsoft:",FV_microsoft)  


#PILLAR 3: Intrinsic Value (Fundamental comparison)


#----------------------------------STEP:07------------------------------------------------------
#_______________________________ MARKET PRICE__________________________________________

# last()=most recent price

market_price_apple=as.numeric(last(aapl_price))
market_price_microsoft=as.numeric(last(msft_price))
cat("Apple Market Value:",market_price_apple,"\n")
cat("Microsoft Market Value:",market_price_microsoft,"\n")

#----------------------------------STEP:08------------------------------------------------------
#___________________________DCF (for intrinsic value)__________________________________________

dcf=function(){
  
  # Starting point=todays actual market price
  base_cf_aapl=market_price_apple
  base_cf_msft=market_price_microsoft
  
  # Growth = historical mean return (here last 3 year)
  growth_aapl=mean(tail(aapl_daily_return,756))*252
  growth_msft=mean(tail(msft_daily_return,756))*252
  
  # DISCOUNT RATE → live 10-Year Treasury from Yahoo
  # ^TNX=10-year US Treasury bond yield | updated daily
  getSymbols("^TNX",from="2021-01-01")
  tnx_rate=as.numeric(last(na.omit(Cl(TNX))))/100
  # +0.06=equity risk premium (extra return demanded for stock risk vs safe bond)
  D_rate_aapl=tnx_rate+0.06
  D_rate_msft=tnx_rate+0.06
  
  # Future cashflows (3 years)
  # Project price forward 1, 2, 3 years using growth rate
  cf1_aapl=base_cf_aapl*(1+growth_aapl)
  cf2_aapl=base_cf_aapl*(1+growth_aapl)^2
  cf3_aapl=base_cf_aapl*(1+growth_aapl)^3
  
  cf1_msft=base_cf_msft*(1+growth_msft)
  cf2_msft=base_cf_msft*(1+growth_msft)^2
  cf3_msft=base_cf_msft*(1+growth_msft)^3
  
  # DCF
  intrinsic_aapl<<-((cf1_aapl/(1+D_rate_aapl)^1 )+(cf2_aapl/(1+D_rate_aapl)^2) +(cf3_aapl/(1+D_rate_aapl)^3))/3
  intrinsic_msft<<-((cf1_msft/(1+D_rate_msft)^1)+(cf2_msft/(1+D_rate_msft)^2)+(cf3_msft/(1+D_rate_msft)^3))/3
  
  cat("Apple Intrinsic:",intrinsic_aapl,"\n")
  cat("Microsoft Intrinsic:",intrinsic_msft,"\n")
}
dcf()


#------------------------------------STEP:9------------------------------------------------------
#___________________________________ DECISON___________________________________________

# Compare intrinsic value vs market price to decide BUY / SELL / HOLD

print("FOR APPLE BUY/SELL DECISION") 

if (intrinsic_aapl>market_price_apple){
  decision_APPLE="BUY APPLE"
  print(decision_APPLE)
}else if(intrinsic_aapl<market_price_apple){
  decision_APPLE="SELL APPLE"
  print(decision_APPLE)
}else{
  decision_APPLE="HOLD APPLE"
  print(decision_APPLE)
}
print("FOR MICROSOFT BUY/SELL DECISION")
if (intrinsic_msft>market_price_microsoft){
  decision_MSFT="BUY MICROSOFT"
  print(decision_MSFT)
}else if(intrinsic_msft<market_price_microsoft){
  decision_MSFT="SELL MICROSOFT"
  print(decision_MSFT)
}else{
  decision_MSFT="HOLD MICROSOFT"
  print(decision_MSFT)
}

#------------------------------------------STEP:10------------------------------------------------------
#___________________________________ COMPARISON DECISON___________________________________________

# Final comparison: which stock is the better investment overall
if(decision_APPLE=="BUY APPLE" && decision_MSFT=="BUY MICROSOFT"){
  cat("BOTH INVESTMENT ARE EQUAL")
}else if ( decision_APPLE=="SELL APPLE" && decision_MSFT=="SELL MICROSOFT"){
  cat("Both are Similar : (SELL)")
}else if( decision_APPLE=="BUY APPLE" && decision_MSFT=="SELL MICROSOFT"){
  cat("Better Investement : APPLE")
}else if( decision_APPLE=="SELL APPLE" && decision_MSFT=="BUY MICROSOFT"){
  cat("Better Investement : MICROSOFT")
}else if(decision_APPLE=="BUY APPLE" && decision_MSFT=="HOLD MICROSOFT"){
  cat("Better Investement :APPLE")
}else if( decision_APPLE=="HOLD APPLE" && decision_MSFT=="BUY MICROSOFT"){
  cat("Better Investment : MICROSOFT")
}else{
  cat("BOTH ARE SAME : (HOLD)")
}