
########Install the relevant packages

library(TTR)
library(zoo)
library(xts)
library(quantmod)
library(anytime)
library(car)
library(PerformanceAnalytics)
library(foreach)
library(FinancialInstrument)
library(tidyverse)
library(tidyquant) 
library(timeSeries)
library(dplyr)


###This segment of code demonstrates basic download/processing of data
####Download Amazon data
AMZN<-getSymbols(Symbols= c("AMZN"), src= "yahoo",
                 from="2010-12-31", to="2020-12-31",auto.assign=F)

####Examine the initial and last few heads of the data
head(AMZN)
tail(AMZN)
###Examine the class of the data
class(AMZN)


#Examine the dimensions of the data
dim(AMZN)
##Brief overview of data
glimpse(AMZN)
str(AMZN)

##########Visualize the data
par(mfrow=c(1,1)) ####create 1*1 plotting window

plot(AMZN$AMZN.Close)  #plot the closing price


###Visualize four plots in one window
##Weekly, monthly, Quarterly, and Annual

par(mfrow=c(2,2)) ##create 2*2 closing window

AMZN_Weekly= to.weekly(AMZN) ##Convert daily series to weekly
plot(AMZN_Weekly$AMZN.Close)  ##plot weekly closing prices



AMZN_Monthly= to.monthly(AMZN) ##Convert daily to monthly 
plot(AMZN_Monthly$AMZN.Close) ## Plot monthly



AMZN_Qtrly= to.quarterly(AMZN)  ##Convert daily to quarterly 
plot(AMZN_Qtrly$AMZN.Close)     ##Plot Qtrly



AMZN_Yrly= to.yearly(AMZN)   ##Convert daily to yearly
plot(AMZN_Yrly$AMZN.Close)    ##Plot yearly


######################################
##Create OHLC data
##OHLC data is employed in technical analysis
##############################OHLC
head(AMZN_Monthly) ##visualize the head
OHLC=AMZN_Monthly[, c(-6)]  ##remove 6th column that is adjusted close prices
head(OHLC)
AMZN.ohlc<-as.quantmod.OHLC(OHLC,
col.names=c("Open","High","Low","Close","Volume")) ###create amazon OHLC+volume data

head(AMZN.ohlc) #examine the initial few elements of the data

##Visualize the OHLC data with chartseries command
chartSeries(AMZN.ohlc, theme="white", name="AMZN OHLC") 

chartSeries(AMZN.ohlc, theme="black", name="AMZN OHLC")

#############################################################
##practice download and visualize Nifty data

NIFTY<-getSymbols("^NSEI",from="2010-12-31", 
               to="2020-12-31",auto.assign=F)


NIFTY=na.omit(NIFTY)
##############################Work with Nifty
NIFTY_Monthly= to.monthly(NIFTY)

plot(NIFTY_Monthly$NIFTY.Close)

OHLC=NIFTY_Monthly[, c(-6)]
head(OHLC)
NIFTY.ohlc<-as.quantmod.OHLC(OHLC,col.names=c("Open","High","Low","Close","Volume"))

chartSeries(NIFTY.ohlc, theme="white", name="NIFTY OHLC")
#############################################################
######Download the data Amazon, Niftyy, Google, and apple

AMZN<-getSymbols("AMZN",from="2010-12-31", to="2020-12-31",auto.assign=F)
head(AMZN)
NIFTY<-getSymbols("^NSEI",from="2010-12-31", to="2020-12-31",auto.assign=F)
head(NIFTY)
GOOG<-getSymbols("GOOG",from="2010-12-31", to="2020-12-31",auto.assign=F)
head(GOOG)
AAPL<-getSymbols("AAPL",from="2010-12-31", to="2020-12-31",auto.assign=F)
head(AAPL)
#####################################################
#Create a comined closing price object for all the four series
##for further analysis

Closing= cbind.zoo(AMZN$AMZN.Close,NIFTY$NSEI.Close, 
  GOOG$GOOG.Close, AAPL$AAPL.Close ) ##combine all the closing prices
colnames(Closing)=c("AMZN.Close", "NSEI.Close", 
     "GOOG.Close", "AAPL.Close") ##give column names to the object
Closing=na.omit(Closing) ##remove NA observations


head(Closing)
###############################################
####Create return object for all the four series and combine it

##These are continuous (log returns on daily series)
AMZN_Return= dailyReturn(AMZN$AMZN.Close, type="log") 
NIFTY_Return= dailyReturn(NIFTY$NSEI.Close, type="log")
GOOG_Return= dailyReturn(GOOG$GOOG.Close, type="log")
AAPL_Return= dailyReturn(AAPL$AAPL.Close, type="log")


###Combine all the return objects to create one return object
Return= cbind.zoo(AMZN=AMZN_Return,NIFTY=NIFTY_Return, 
                  GOOG=GOOG_Return, AAPL=AAPL_Return )
Return=na.omit(Return) ###remove NA observatins

head(Return)

###simple one line code to create return object
Ret=sapply(Closing, function(x) diff(log(x)))

head(Ret)
##############Visualize the return object created

par(mfrow=c(1,1)) ##create a 1*1 plotting window

densityPlot(Return$daily.returns.AMZN, 
lwd=2, col="red", main="Density", 
ylab="", xlab="" , ylim=c(0,50))  #plot density plot for Amzn

lines(density(Return$daily.returns.NIFTY) ##add density plot of Nifty 
  , lwd=2,  col="blue")
lines(density(Return$daily.returns.GOOG),
    lwd=2,  col="green") ##add density plot of Google
lines(density(Return$daily.returns.AAPL),
  lwd=2,  col="black") ##add density plot of Apple
legend("topright", c("AMZN","NIFTY", "GOOG", "AAPL"),
fill=c("red", "blue", "Green", "Black")) ##Add legends


####Tail behavior
densityPlot(Return$daily.returns.AMZN, 
            lwd=2, col="red", main="Density", 
            ylab="", xlab="" , ylim=c(0,8), xlim=c(-0.01, -0.1)) ## plot only the
#left tail of the density from -0.01 to -0.1

lines(density(Return$daily.returns.NIFTY)
      , lwd=2,  col="blue") ##add density plot of Nifty
lines(density(Return$daily.returns.GOOG),
      lwd=2,  col="green")#add density plot of Google 
lines(density(Return$daily.returns.AAPL),
      lwd=2,  col="black") ##add density plot of apple
legend("topleft", c("AMZN","NIFTY", "GOOG", "AAPL"),
       fill=c("red", "blue", "Green", "Black")) ##add legends


##################Comparison with Normal
par(mfrow=c(2,2))

##Superimpose normal with Amazn
densityPlot(Return$daily.returns.AMZN, lwd=2, col="red",
main="Density AMZN vs Normal (Black)", 
ylab="", xlab="" , ylim=c(0,40)) ###plot Amazn
##generate a normal distribution with same mean and std dev as Amzn
norm=rnorm(n=10000, mean=mean(Return$daily.returns.AMZN),
           sd=sd(Return$daily.returns.AMZN))  
###super impose normal with amazn
lines(density(norm), lwd=2,  col="black") 

#######################
###Superimpose nifty with normal

#Plot nifty
densityPlot(Return$daily.returns.NIFTY, lwd=2, 
    col="blue", main="Density NIFTY vs Normal (Black)",
    ylab="", xlab="" , ylim=c(0,40))

####generate a normal distribution
##with same mean and std dev as Nitfy
norm=rnorm(n=10000, mean=mean(Return$daily.returns.NIFTY), 
      sd=sd(Return$daily.returns.NIFTY))

###super impose normal with Nifty
lines(density(norm), lwd=2,  col="black")

###Superimpose goog with normal
#plot Goog-
densityPlot(Return$daily.returns.GOOG, lwd=2, col="green", 
    main="Density GOOG vs Normal (Black)", ylab="", xlab="" , ylim=c(0,40))
##generate a normal distribution with same mean and std dev as Google
norm=rnorm(n=10000, mean=mean(Return$daily.returns.GOOG), sd=sd(Return$daily.returns.GOOG))
lines(density(norm), lwd=2,  col="black")

###Suuperimpose AAPl  with normal
densityPlot(Return$daily.returns.AAPL, lwd=2, col="yellow",
  main="Density AAPL vs Normal (Black)", ylab="", xlab="" , ylim=c(0,40))
##generate a normal distribution with same mean and std dev as apple
norm=rnorm(n=10000, mean=mean(Return$daily.returns.AAPL), sd=sd(Return$daily.returns.AAPL))
###super impose normal with Apple
lines(density(norm), lwd=2,  col="black")



#################################################Focus of lower tail
###Lower tail density distribution

par(mfrow=c(2,2))  ##create 2*2 plotting window


####Amzn with normal focus on lower tail 
densityPlot(Return$daily.returns.AMZN, lwd=2, col="red", main="Density AMZN vs Normal (Black)",
  ylab="", xlab="" , ylim=c(0,5), xlim=c(-0.001,-0.2))
norm=rnorm(n=10000, mean=mean(Return$daily.returns.AMZN), sd=sd(Return$daily.returns.AMZN))
lines(density(norm), lwd=2,  col="black")


####Nifty with normal focus on lower tail 
densityPlot(Return$daily.returns.NIFTY, lwd=2, col="blue", main="Density NIFTY vs Normal (Black)",
  ylab="", xlab="" , ylim=c(0,2), xlim=c(-0.01,-0.2))
norm=rnorm(n=10000, mean=mean(Return$daily.returns.NIFTY), sd=sd(Return$daily.returns.NIFTY))
lines(density(norm), lwd=2,  col="black")

####Google with normal focus on lower tail 
densityPlot(Return$daily.returns.GOOG, lwd=2, col="green",
main="Density GOOG vs Normal (Black)", ylab="", xlab="" ,
ylim=c(0,2), xlim=c(-0.001,-0.2))
norm=rnorm(n=10000, mean=mean(Return$daily.returns.GOOG),
           sd=sd(Return$daily.returns.GOOG))
lines(density(norm), lwd=2,  col="black")


####Apple with normal focus on lower tail 
densityPlot(Return$daily.returns.AAPL, lwd=2, col="yellow", 
  main="Density AAPL vs Normal (Black)", ylab="", xlab="" ,
  ylim=c(0,2), xlim=c(-0.001,-0.2))
norm=rnorm(n=10000, mean=mean(Return$daily.returns.AAPL),
           sd=sd(Return$daily.returns.AAPL))
lines(density(norm), lwd=2,  col="black")


################Convert into cummulative index returns: 
##holding period performance analysis 


par(mfrow=c(1,1))###create 1X1 plottign window

#Compute cummulative increase in wealth (or wealth)= Pt/P0
Closing$AMZN.idx=Closing$AMZN.Close/as.numeric(Closing$AMZN.Close[1])
Closing$NIFTY.idx=Closing$NSEI.Close/as.numeric(Closing$NSEI.Close[1])
Closing$GOOG.idx=Closing$GOOG.Close/as.numeric(Closing$GOOG.Close[1])
Closing$AAPL.idx=Closing$AAPL.Close/as.numeric(Closing$AAPL.Close[1])

##Convert Closing timeseries object to dataframe object
Closing_DF=as.data.frame(Closing)

##Add date to dataframe object
Closing_DF$Date= as.Date(index(Closing))
head(Closing_DF)
tail(Closing_DF)
head(Closing_DF)
###Plot amazon Index
plot( Closing_DF$Date,Closing_DF$AMZN.idx,type="l",
      xlab="Date",
      ylab="Value of Investment ($)",
      col="black",
      lty=1,
      lwd=2,
      main="Value of $1 Investment in
 AMZN, NIFTY, GOOG, and APPLE
 December 31, 2010 - December 31, 2020")


###Add Nifty Index to the plot
lines(Closing_DF$Date, Closing_DF$NIFTY.idx,type="l",
      col="red",
       lty=2,
       lwd=2)

###Add Google Index to the plot
 lines(x=Closing_DF$Date, y=Closing_DF$GOOG.idx,
         col="green",
         lty=2,
         lwd=2)
 
 ###Add Google Apple to the plot
 lines(x=Closing_DF$Date, y=Closing_DF$AAPL.idx,
        col="blue",
         lty=1,
         lwd=2)

 ####Add index line at 5
 abline(h=5,lwd=2,col="yellow")

###Add legend
legend("topleft",
           c("AMZN","NIFTY","GOOG","AAPL"),
          col=c("black","red","green","blue"),
           lty=c(2,2,1,1),
           lwd=c(1,1,1,2),fill=c("black","red","green","blue"))



#################################Visualize and compare the performance of
## all the stocks individually on 2*2 plotting window
####OMA: outer margins

par(oma=c(0,0,4,0))
par(mfrow=c(2,2))


###Main plot Amazon
plot(x=Closing_DF$Date, xlab="",y=Closing_DF$AMZN.idx,
      ylab="", type="l", col="black", main="Amazon Stock")
lines(x=Closing_DF$Date,y=Closing_DF$NIFTY.idx,col="gray")
 lines(x=Closing_DF$Date,y=Closing_DF$GOOG.idx,col="gray")
lines(x=Closing_DF$Date,y=Closing_DF$AAPL.idx,col="gray",lwd=2)


###Main plot Nifty
plot(x=Closing_DF$Date, xlab="",y=Closing_DF$NIFTY.idx,
     ylab="", type="l", col="black", main="NIFTY Stock")

lines(x=Closing_DF$Date,y=Closing_DF$AMZN.idx,col="gray")
lines(x=Closing_DF$Date,y=Closing_DF$GOOG.idx,col="gray")
lines(x=Closing_DF$Date,y=Closing_DF$AAPL.idx,col="gray",lwd=2)



###Main plot Google
plot(x=Closing_DF$Date, xlab="",y=Closing_DF$GOOG.idx,
     ylab="", type="l", col="black", main="GOOG Stock")
lines(x=Closing_DF$Date,y=Closing_DF$AMZN.idx,col="gray")
lines(x=Closing_DF$Date,y=Closing_DF$NIFTY.idx,col="gray")
lines(x=Closing_DF$Date,y=Closing_DF$AAPL.idx,col="gray",lwd=2)


###Main plot Apple
plot(x=Closing_DF$Date, xlab="",y=Closing_DF$AAPL.idx,
     ylab="", type="l", col="black", main="AAPL Stock")
lines(x=Closing_DF$Date,y=Closing_DF$AMZN.idx,col="gray")
lines(x=Closing_DF$Date,y=Closing_DF$NIFTY.idx,col="gray")
lines(x=Closing_DF$Date,y=Closing_DF$GOOG.idx,col="gray",lwd=2)

#Add title to the plot
title1="Value of $1 Invested in Amazon, IBM, Yahoo, and the Market"     
title2="December 31, 2014 - December 31, 2020"     
title(main=paste0(title1,"\n",title2),outer=T)

#########Technical analysis for algorithmic trading###################################################################

################Moving average MA analysis
##creation of moving average prices with one day closing price

AMZN_MA50=rollmeanr(na.omit(Closing$AMZN.Close),k=50) #50 day moving average price
AMZN_MA200=rollmeanr(na.omit(Closing$AMZN.Close),k=200) #200 Moving average price
AMZN_MA500=rollmeanr(na.omit(Closing$AMZN.Close),k=500) #500 day moving average price

##combine all the MA price objects
AMZN_MA= cbind.zoo(Closing$AMZN.Close,AMZN_MA50,AMZN_MA200, AMZN_MA500)

colnames(AMZN_MA)=c("AMZN.Close", "AMZN_MA50", 
    "AMZN_MA200", "AMZN_MA500") ###Add column names
AMZN_MA=na.omit(AMZN_MA) ## Remove NA observations
head(AMZN_MA)

##Basic Plot MA plot
par(mfrow=c(1,1)) ##create 1*1 plotting window

##Ploting prices
plot(x=index(AMZN_MA),
        xlab="Date",
        y=AMZN_MA$AMZN.Close,
        ylab="Price ($)",
        type="l",col="black",
        main="Amazon - Simple Moving Average
+ January 1, 2014 - December 31, 2020", lwd=2)

##add 50 day MA
 lines(x=index(AMZN_MA),y=AMZN_MA$AMZN_MA50,col="red", lwd=2)
 
##addd 200 day MA
 lines(x=index(AMZN_MA),y=AMZN_MA$AMZN_MA200,lty=2,col="green", lwd=2)
 lines(x=index(AMZN_MA),y=AMZN_MA$AMZN_MA500,lty=3,col="blue", lwd=2)
 
 #Add legend
  legend("topleft", c("Amazon Price","50-Day MA","200-Day MA","500-Day MA"),
         lty=c(1,1,2, 3),    col=c("black","red","green","blue"), 
         lwd=c(2,2,2, 2))


  ###Using simple chartseries plots to add price+50+200 day SMA

  chartSeries(AMZN$AMZN.Close,name= "Amazon Closing Price",
        theme="white", TA=c(addSMA(n=c(50,200))))
  zoomChart("2019::2020")
  
  
  
  #############BOllinger bands (BBs)#################################################################################################
AMZN_MA20=rollmeanr(na.omit(Closing$AMZN.Close),k=20) ##20 day sma prices
  
AMZN_SD=rollapply(na.omit(Closing$AMZN.Close),width=20,FUN=sd,fill=NA) ##20 day SD series
  
AMZN_BB= cbind(AMZN.Close=na.omit(Closing$AMZN.Close),AMZN_MA20,AMZN_SD)##Combine price, MA, and SD series
  
colnames(AMZN_BB)= c("AMZN.Close", "AMZN_MA20", "AMZN_SD") ##Add column names
  AMZN_BB=na.omit(AMZN_BB) ##remove NAs
  head(AMZN_BB)

  ##Add upper and lower bands to BB
  AMZN_BB$UB= AMZN_BB$AMZN_MA20+2*AMZN_BB$AMZN_SD
  AMZN_BB$LB= AMZN_BB$AMZN_MA20-2*AMZN_BB$AMZN_SD

##Step by step plotting of bollinger bands
  #####Plot prices
  plot(x=index(AMZN_BB),
        xlab="Date",
        y=AMZN_BB$AMZN.Close,
        ylab="Price ($)",
        type="l",
        lwd=1,
        main="Amazon - Bollinger Bands (20 days, 2 deviations)
           January 1, 2013 - December 31, 2013", col="black")
  
  ##add moving average line
  lines(x=index(AMZN_BB),y=AMZN_BB$AMZN_MA20,lty=2, col="blue")
  
  ##add upper and lower band to BB plot
   lines(x=index(AMZN_BB),y=AMZN_BB$UB,col="red")
   
   lines(x=index(AMZN_BB),y=AMZN_BB$LB,col="green")
   
   #add legends
   legend("topleft", c("Amazon Price","20-Day Moving Average","Upper Band","Lower Band"),
            lty=c(1,2,1,1),
            lwd=c(3,1,1,1),
           col=c("black","blue","red","green")) 
  
  
##################zoom in a particular date segment of bollinger band
   ##select the date range
  range.x =as.Date(c("2019-01-01", "2019-12-31"))

##Plot prices in the selected date range
plot(x=index(AMZN_BB),xlab="Date",y=AMZN_BB$AMZN.Close,ylab="Price ($)",xlim=range.x,ylim=range.y,type="l",lwd=1,main="Amazon - Bollinger Bands (20 days, 2 deviations) January 1, 2013 - December 31, 2013", col="black")
   
#Add moving average lines in the selected date range
lines(x=index(AMZN_BB),xlim=range.x,y=AMZN_BB$AMZN_MA20,lty=2, col="blue")
   
   #####Add upper lower bands on the plot
   lines(x=index(AMZN_BB),xlim=range.x,,y=AMZN_BB$UB,col="red")
   lines(x=index(AMZN_BB),xlim=range.x,y=AMZN_BB$LB,col="green")
   
   ###Add legend to the plot
   legend( "bottomright", c("Amazon Price","20-Day Moving Average","Upper Band","Lower Band"),
           lty=c(1,2,1,1),
           lwd=c(3,1,1,1),
           col=c("black","blue","red","green",cex=0.2)) 
   
  
  ######step-by step plotting of Relative Strength index######################################################RSI
   
###Create price difference series for amazon
Delta= diff(Closing$AMZN.Close)

##Create UP and Down price indicater 1, when price rises and 0 when price falls
UP= ifelse(Delta>0,1,0)

Down=   ifelse(Delta<0,1,0)

###Combined price object with up down and delta
AMZN_RSI= cbind(AMZN.Close=Closing$AMZN.Close,Delta, UP, Down)   

##Add column names
colnames(AMZN_RSI)=c("AMZN.Close", "Delta", "UP", "Down")
head(AMZN_RSI)

##Assign up and down balues
AMZN_RSI$UP_Value= AMZN_RSI$AMZN.Close*AMZN_RSI$UP

AMZN_RSI$Down_Value= AMZN_RSI$AMZN.Close*AMZN_RSI$Down

head(AMZN_RSI)
###Create 14 day moving average of up values
AMZN_RSI$UP_Avg= rollapply(AMZN_RSI$UP_Value,width=14,FUN=mean,fill=NA,na.rm=TRUE)
###Create 14 day moving average of down values
AMZN_RSI$Down_Avg= rollapply(AMZN_RSI$Down_Value,width=14,FUN=mean,fill=NA,na.rm=TRUE)

AMZN_RSI= na.omit(AMZN_RSI) ## Remove NAs

###Create relative strength (RS) measure
AMZN_RSI$RS=AMZN_RSI$UP_Avg/AMZN_RSI$Down_Avg 


###Compute RSI indicator
AMZN_RSI$RSI=100-100/(1+AMZN_RSI$RS)



######################Visualize RSI indicator
#plot RSI Indicator
title1<-"Amazon - Relative Strength Index"
plot(x=index(AMZN_RSI),
        xlab="Date",
        y=AMZN_RSI$RSI,
        ylab="RSI (14-Day Moving Average)",
        ylim=c(0,100),
        type="l",
        main=paste(title1))

##Add 30/70 range lines for singla generation
abline(h=c(30,70),lty=2, col="red", lwd=2)


###########################Focus on specific dates
##select the date range
range.x =as.Date(c("2020-01-01", "2020-12-31"))

##plot in the selected date range
title1<-"Amazon - Relative Strength Index"
title2<-"January 2020 - December 2020"
plot(x=index(AMZN_RSI),
     xlab="Date",xlim= range.x,
     y=AMZN_RSI$RSI,
     ylab="RSI (14-Day Moving Average)",
     ylim=c(0,100),
     type="l",
     main=paste(title1,"\n",title2))

##add upper and lower signal generation line
abline(h=c(30,70),lty=2, col="red", lwd=2)

#################################Part 2: Algorithmic Trading: advance plotting

###Downloading Apple and Microsoft data
AAPL<-getSymbols("AAPL",from="2010-12-31", to="2020-12-31",auto.assign=F)
head(AAPL)
MSFT<-getSymbols("MSFT",from="2010-12-31", to="2020-12-31",auto.assign=F)
head(MSFT)

#working with the downloaded data objects
#To extract columns, we use Op, Hi, Lo, Cl, Vo and Ad

Open <- Op(AAPL)   #Open Price
High <- Hi(AAPL)    # High price
Low <- Lo(AAPL)  # Low price
Close<- Cl(AAPL)   #Close Price
Volume <- Vo(AAPL)   #Volume
AdjClose <- Ad(AAPL) # Adjusted close


#Besides prices, very often we are interested in the trading volume. 
#Moreover, we would like to find volume over time: weekly, monthly, quarterly and yearly. 
#We can use apply and sum to calculate the rolling sum of volume to each distinct period.

WeekVoYa<- apply.weekly(Vo(AAPL),sum)
# sum from Monday to Friday
MonthVoYa <- apply.monthly(Vo(AAPL),sum)
# sum to month
QuarterVoYa <- apply.quarterly(Vo(AAPL),sum)
# sum to quarter
YearVoYa <- apply.yearly(Vo(AAPL),sum)
# sum to year
WeekVoYa<- apply.weekly(Vo(AAPL),sum)
# sum from Monday to Friday
MonthVoYa <- apply.monthly(Vo(AAPL),sum)
# sum to month
QuarterVoYa <- apply.quarterly(Vo(AAPL),sum)
# sum to quarter
YearVoYa <- apply.yearly(Vo(AAPL),sum)
# sum to year
###############################Plot price volume using chartseries

##Line plot
##Simple line plot using chart-series
chartSeries(AAPL,
            type="line",
            subset='2010-05::2020-06',
            theme=chartTheme('white'))
#zoom over a time window
zoomChart("2019-01-01::2019-12-30")

##matschstick chart
chartSeries(AAPL,
            type="auto",
            subset='2010-05::2020-06',
            theme=chartTheme('white'))
#zoom over a time window
zoomChart("2019-01-01::2019-012-30")

##Chartseries default
chartSeries(AAPL,
            subset='2010-05::2020-06',
            theme=chartTheme('white'))
#zoom over a time window
zoomChart("2019-01-01::2019-012-30")

##Bar plot
chartSeries(AAPL,
            type="bar",
            subset='2010-05::2020-06',
            theme=chartTheme('white'))
zoomChart("2019-01-01::2019-012-30")

##Match stick
chartSeries(AAPL,
            type="matchsticks",
            subset='2010-05::2020-06',
            theme=chartTheme('white'))
#zoom over a time window
zoomChart("2019-01-01::2019-012-30")

##Candle stick
chartSeries(AAPL,
            type="candlesticks",
            subset='2010-05::2020-06',
            theme=chartTheme('white'))
zoomChart("2019-01-01::2019-012-30")



?chartSeries

###################adding technical iindicator
##with TTR


#Computing Moving Average indicators and plotting
sma <-SMA(Cl(AAPL),n=20)
head(sma,n=5)
plot(sma, main="20-day SMA")
#Computing Exponential moving average
ema <-EMA(Cl(AAPL),n=20)
head(ema,n=5)
plot(ema, main="20-day EMA")

#Plot price series with sma and ema
 MA=cbind(Cl(AAPL), sma, ema) ##create combined data object
 MA=na.omit(MA) #remove NAs
 
 ##plot MA
 plot(MA, main="20-day Closing price with SMA and EMA", col=c("red", "green", "blue"))

 
 ##Zoom on the plot year 2019
  plot(MA["2019-01-01::2019-12-30"], main="20-day Closing price with SMA and EMA",
      col=c("red", "green", "blue"))
 
 
 ###Bollinger band
##create bb series for plotting  wit 2SD and 20 day MA
bb <-BBands(Cl(AAPL),sd=2, n=20)
head(bb,n=5)
##plot BB
plot(bb, main="Bolinger Bands")


#####

#Momentum
#We calculate and plot 2-day momentum based on closing price of AAPL.
M <- momentum(Cl(AAPL), n=2)
head (M,n=5)
head(AAPL)
plot(M)

###ROC: rate of change indicator for 2 day
ROC <- ROC(Cl(AAPL),n=2)
# 2-day ROC
head(ROC,n=5)
plot(ROC)


#MACD: compute and [lot MACD indciateor with 12 date fast, 26 day slow, and 9 day signla generation]
macd <- MACD(Cl(AAPL), nFast=12, nSlow=26,
             nSig=9, maType=SMA)
tail(macd,n=5)
plot(macd)



###RSI: Compute and plot 14 day RSI
rsi = RSI(Cl(AAPL), n=14)
tail(rsi,n=5)
plot(rsi)



#####Plot technical trading indicators using chartseries function

##Moving average plots

#Charting SMA
#We use the function addSMA() to put

chartSeries(AAPL,
            subset='2010-05::2020-01',
            theme=chartTheme('white'))
addSMA(n=30,on=1,col = "blue")
addSMA(n=200,on=1,col = "red")
zoomChart("2019-01-01::2019-12-30")

#Charting EMA
#We use the function addEMA() to put
#Charting EMA
chartSeries(AAPL,
            subset='2010-05::2020-01',
            theme=chartTheme('white'))
addEMA(n=30,on=1,col = "blue")
addEMA(n=200,on=1,col = "red")
zoomChart("2019-01-01::2019-12-30")

#Charting Bollinger band
chartSeries(AAPL,
            subset='2010-05::2020-01',
            theme=chartTheme('white'))
addBBands(n=20,sd=2)
zoomChart("2019-01-01::2019-12-30")

#Charting Momentum
chartSeries(AAPL,
            subset='2010-05::2020-01',
            theme=chartTheme('white'))
addMomentum(n=1)
addMomentum(n=5)
zoomChart("2019-01-01::2019-12-30")

#Charting ROC
chartSeries(AAPL,
            subset='2010-05::2020-01',
            theme=chartTheme('white'))
addROC(n=7)
addROC(n=14)
zoomChart("2019-01-01::2019-12-30")

#Charting MACD
chartSeries(AAPL,
            subset='2010-05::2020-01',
            theme=chartTheme('white'))
addMACD(fast=12,slow=26,signal=9,type="EMA")
zoomChart("2019-01-01::2019-12-30")


#Charting RSI
chartSeries(AAPL,
            subset='2010-05::2020-01',
            theme=chartTheme('white'))
addRSI(n=14,maType="EMA")
addRSI(n=28,maType="EMA")
zoomChart("2019-01-01::2019-12-30")


###Complex- add more inddicattors

chartSeries(AAPL, theme = "white")
addTA(sma, col = "darkblue")##sma
addTA(ema, col = "darkblue")##ema
addTA(ROC, col = "darkblue")##ROC
######




#Simple Candlestick chart 
chartSeries(AAPL, type = "candle", subset = "last 1 month", 
            theme = "white")    


#Add technical indicators SMA, EMA, BB bands, momentum
chartSeries(AAPL, type = "candle", subset = "last 6 month", 
            theme = "white",
            TA = c(addSMA(5), addEMA(10)))    
addBBands()    
addMomentum(n = 5)    
#######################################
#################################################

####Chartseries with diff SMAs

chartSeries(AAPL,
            subset='2019-01::2019-12',
            theme=chartTheme('white')
)
addSMA(n=30,on=1,col = "blue")
addSMA(n=200,on=1,col = "red")    



####Chartseries with diff EMAs
chartSeries(AAPL,
            subset='2019-01::2019-12',
            theme=chartTheme('white'))
addEMA(n=30,on=1,col = "blue")
addEMA(n=200,on=1,col = "red")


## Bollinger band


chartSeries(AAPL,
            subset='2019-01::2019-12',
            theme=chartTheme('white'))
addBBands(n=20,sd=2)    



## Momentum

chartSeries(AAPL,
            subset='2019-01::2019-12',
            theme=chartTheme('white'))
addMomentum(n=1)



##Rate of Change (ROC)
chartSeries(AAPL,
            subset='2019-01::2019-12',
            theme=chartTheme('white'))
addROC(n=7)    

#MACD Plot
# We use MACD function in TTR package:

chartSeries(AAPL,
            subset='2019-01::2019-12',
            theme=chartTheme('white'))
addMACD(fast=12,slow=26,signal=9,type="EMA")    


chartSeries(AAPL,
            subset='2019-01::2019-12',
            theme=chartTheme('white'))
addRSI(n=14,maType="EMA")    


#Complex Chart with BB, RSI, and MACD
chartSeries(AAPL,
            subset='2019-01-01::2019-12-01',
            theme=chartTheme('white'))    

addBBands(n=20,sd=2)
addRSI(n=14,maType="EMA")    
addMACD(fast=12,slow=26,signal=9,type="EMA")    


################################################
###############################################################
##use of ggplot

library(quantmod)
library(data.table)
library(ggplot2)
library(tidyquant)  

##Download and process thee data
GE=getSymbols('GE',src = 'yahoo', from="2010-12-31", 
           to="2020-12-31",auto.assign=F)    
stock <- as.data.table(GE)
names(stock)[1] <- c('Date')

tail(stock)    

##Plot ggplot for volume bars
ggplot(stock,aes(x=Date, y=GE.Volume/1000000))+
  geom_bar(aes(fill=GE.Volume/1000000),stat = 'identity')+
  labs(title = 'GE Volume chart (in million)',
       y = 'Volume in million')+
  theme(legend.position = 'None')


#plot closing price with 30 and 90 day MAs
ggplot(stock,aes(x=Date, y=GE.Close))+
  coord_x_date(xlim = c('2019-01-01','2020-09-23'))+
  geom_line()+
  geom_ma(color = "blue",size = 1, n = 30, 
          show.legend = TRUE)+
  geom_ma(color = "green",size = 1, n = 90, show.legend = TRUE)+
  labs(title = 'General Electric (GE) Bar Chart',
       subtitle = '30 and 90 Day SMA -for the year 2019 ',
       y = 'Closing Price')+
  ylim(c(25,100))







#plot clossing price bolinger bands with 30 daty SMA, SD=2, 
ggplot(stock,aes(x=Date, y=GE.Close,
                 open = GE.Open, high = GE.High, low = GE.Low, 
                 close = GE.Close))+
  geom_line()+
  coord_x_date(xlim = c('2019-01-01','2020-09-23'))+ 
  ylim(c(25,100))+
  geom_bbands(ma_fun = SMA, sd = 2, n = 30, linetype = 5)


###Plot RSI
#Relative Strength Index (RSI)

stock$rsi <- RSI(stock$GE.Close, n=14)
ggplot(stock,aes(x=Date, y=rsi, open = GE.Open, high = GE.High, low = GE.Low, 
                 close = GE.Close))+
  geom_line()+
  geom_hline(yintercept= 30, linetype = 'dashed', color = 'red')+
  geom_hline(yintercept= 70, linetype = 'dashed', color = 'green')+
  labs(title = 'GE Relative Strength Index (RSI)')+
  coord_x_date(xlim = c('2020-01-01','2020-09-23'))


##Candle stick plot
ggplot(stock,aes(x=Date, y=GE.Close,
                 open = GE.Open, high = GE.High, low = GE.Low, 
                 close = GE.Close
                ))+
   coord_x_date(xlim = c('2019-01-01','2019-09-23'))+ 
  ylim(c(25,100))+
  geom_candlestick()