library(readxl)
dados<-read_excel("C:/Users/catar/MEGA/IST/MMA/4_ano_2_semestre/STem/Project/1979-2005 DataSet.xlsx", col_names=TRUE)
summary(dados)
#serie=xts(dados[,2:8],order.by=as.Date(dados$Date))
#serie=timeSeries(dados[,2:8],charvec = dados$Date)
serie=ts(dados[,2:8],start=c(1979,1,1), frequency=365.25)

plot.ts(serie,plot.type="multiple",col='deepskyblue3', main="Séries Temporais")
summary(serie)

for (i in 1:7){
y=stl(serie[,i],s.window="periodic")
plot(y)}

acf(y$time.series[,3])
ARMA=auto.arima(y$time.series[,3])
arimaorder(ARMA)

ndiffs(serie[,1]) #d-trend
nsdiffs(serie[,1]) #D-seasonality
dif=diff(serie,365.25)
plot(dif)

par(mfrow=c(1,2))
acf(serie[,1], main='Series Fur', lag.max = 730.5)
pacf(serie[,1], main='Series Fur')

test=ur.df(serie[,1],type="none",lags=12)
summary(test)

test1=ur.df(dif[,1],type="none",lags=0)
summary(test1)

fit <- tbats(serie[,1])
seasonal <- !is.null(fit$seasonal)
