library(readxl)
library(forecast)
library(urca)
library(tseries)
Dados <- read_excel("C:/Users/user/Desktop/IST/Ano IV/Series Temporais/1979.xlsx")

##################FUR#####################################
## 1. Analise dos dados
mean(Dados$Fur)
plot(Dados$Fur, type="l")
tseriesfur=ts(data=Dados$Fur,start=c(1979,1), end=c(2005,365), frequency = 365)
yfur=stl(tseriesfur,s.window="periodic")
yfur
plot(yfur)

par(mfrow=c(1,3))
acf(tseriesfur, lag.max=100, main="FUR ACF") #tails off
pacf(tseriesfur, lag.max=100, main="FUR PACF") #pico para lag 1 mas mantém valores questionaveis até lag 7

#Testes para existencia de tendencia, sazonalidade ou estacionariedade
ndiffs(tseriesfur, alpha=0.01,max.d=100) #igual a zero. nao tem trend. d=0
nsdiffs(tseriesfur,max.D=1000) #nao tem sazonalidade. D=0
results=ur.df(tseriesfur,type="none", lags=100)
summary(results)  #rejeitamos a hipotese de raiz unitária - logo, temos estacionariedade (acho que a conclusão da estacionariedade é so para AR)
testeest=adf.test(tseriesfur,k=0) 
testeest #p-value < 0.01


##2. Modelos ARIMA a testar
fitfur <- auto.arima(tseriesfur,max.p=10,max.q=10,d=0,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(2,0,2) AIC=122240.4   AICc=122240.4   BIC=122276.4
fit1<-fitfur
fit1
plot(fit1) #raizes AR e MA dentro do circulo unitario > o modelo nao e causal nem invertivel
fit2<-arima(tseriesfur, order=c(7,0,0))
fit2


##3. Ajuste do modelo
upper <- fitted(fit1) + 1.96*sqrt(fit1$sigma2)
lower <- fitted(fit1) - 1.96*sqrt(fit1$sigma2)

par(mfrow=c(1,1))
plot(tseriesfur, type="n", ylim=range(lower,upper))
lines(tseriesfur) #dados originais
lines(fitted(fit1),col='cyan') #ARIMA(2,0,2)
out <- (tseriesfur < lower | tseriesfur > upper)
points(time(tseriesfur)[out], tseriesfur[out], pch=19) #pontos que estao fora do intervalo de confiança a 95%


##4. Análise dos resíduos
resid<-residuals(fit1)
mean(resid) #1.16894
acf(resid, lag.max=10)
qqnorm(resid)
qqline(resid,col='red') #residuos nao aparentam verificar normalidade
par(mar = rep(3, 4))
tsdiag(fit1,gof.lag=50)
#Teste Box-Ljung para a correlacao entre residuos
Box.test(resid,lag=10, type="Ljung") #p-value = 0.5212
Box.test(resid,lag=50, type="Ljung") #p-value = 0.003654


#5.Previsão + IC95
forecast(fit1, h=4, level=95)
plot(forecast(fit1, h=100, level=95))





######################HOR###########################
## 1. Analise dos dados
mean(Dados$Hor)
plot(Dados$Hor, type="l")
tserieshor=ts(data=Dados$Hor,start=c(1979,1), end=c(2005,365), frequency = 365)
plot(tserieshor)
yhor=stl(tserieshor,s.window="periodic")
yhor
plot(yhor)

par(mfrow=c(1,2))
acf(tserieshor, lag.max=100, main="HOR ACF") #tails off
pacf(tserieshor, lag.max=100, main="HOR PACF") #pico para lag 2 lags lag 3 e 4?

#Testes para existencia de tendencia, sazonalidade ou estacionariedade
ndiffs(tserieshor,max.d=1000) #d=1 !!!!!!!
nsdiffs(tserieshor,max.D=1000) #nao tem sazonalidade. D=0
results=ur.df(tserieshor,type="none", lags=100)
summary(results)  #rejeitamos a hipotese de raiz unitária - logo, temos estacionariedade (acho que a conclusão da estacionariedade é so para AR)
testeest=adf.test(tserieshor,k=0) 
testeest #p-value < 0.01


##2. Modelos ARIMA a testar
fithor <- auto.arima(tserieshor,max.p=10,max.q=10,d=0, ic="aicc", stepwise=FALSE)
#ARIMA(4,0,1) AIC=125082.5   AICc=125082.5   BIC=125125.7
fit1<-fithor
fit1
plot(fit1) #raizes AR e MA dentro do circulo unitario > o modelo nao e causal nem invertivel
fithor <- auto.arima(tserieshor,max.p=10,max.q=10,max.d=1, ic="aicc", stepwise=FALSE) #estranhamente, pior modelo
fithor2
#ARIMA(2,1,3) AIC=125118.1   AICc=125118.1   BIC=125161.3


##3. Ajuste do modelo
upper <- fitted(fit1) + 1.96*sqrt(fit1$sigma2)
lower <- fitted(fit1) - 1.96*sqrt(fit1$sigma2)

par(mfrow=c(1,1))
plot(tserieshor, type="n", ylim=range(lower,upper))
lines(tserieshor) #dados originais
lines(fitted(fit1),col='cyan') #ARIMA(2,0,2)
out <- (tserieshor < lower | tserieshor > upper)
points(time(tserieshor)[out], tserieshor[out], pch=19) #pontos que estao fora do intervalo de confiança a 95%


##4. Análise dos resíduos
resid<-residuals(fit1)
mean(resid) #0.9157498
acf(resid, lag.max=10)
qqnorm(resid)
qqline(resid,col='red') #residuos nao aparentam verificar normalidade
par(mar = rep(3, 4))
tsdiag(fit1,gof.lag=50)
#Teste Box-Ljung para a correlacao entre residuos
Box.test(resid,lag=10, type="Ljung") #p-value = 0.3217
Box.test(resid,lag=50, type="Ljung") #p-value = 0.01112


#5.Previsão + IC95
forecast(fit1, h=4, level=95)
plot(forecast(fit1, h=100, level=95))





######################OLA###########################
## 1. Analise dos dados
mean(Dados$Ola)
plot(Dados$Ola, type="l")
tseriesola=ts(data=Dados$Ola,start=c(1979,1), end=c(2005,365), frequency = 365)
yola=stl(tseriesola,s.window="periodic")
yola
plot(yola)

par(mfrow=c(1,2))
acf(tseriesola, lag.max=100, main="OLA ACF") #tails off
pacf(tseriesola, lag.max=100, main="OLA PACF") #pico para lag 2 lags lag 3 e 4?

#Testes para existencia de tendencia, sazonalidade ou estacionariedade
ndiffs(tseriesola,max.d=10) #igual a zero. nao tem trend. d=0
nsdiffs(tseriesola,max.D=1000) #nao tem sazonalidade. D=0
results=ur.df(tseriesola,type="none", lags=100)
summary(results)  #rejeitamos a hipotese de raiz unitária - logo, temos estacionariedade (acho que a conclusão da estacionariedade é so para AR)
testeest=adf.test(tseriesola,k=0) 
testeest #p-value < 0.01


##2. Modelos ARIMA a testar
fitola <- auto.arima(tseriesola,max.p=10,max.q=10,d=0,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(3,0,0) AIC=108899.4   AICc=108899.4   BIC=108928.2
fitola
fit1<-fitola
plot(fit1) #raizes AR e MA dentro do circulo unitario > o modelo nao e causal nem invertivel
fitola2 <- auto.arima(tseriesola,max.p=5,max.q=5,d=1,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(1,1,2) AIC=109087.1   AICc=109087.1   BIC=109115.9 

##3. Ajuste do modelo
upper <- fitted(fit1) + 1.96*sqrt(fit1$sigma2)
lower <- fitted(fit1) - 1.96*sqrt(fit1$sigma2)

par(mfrow=c(1,1))
plot(tseriesola, type="n", ylim=range(lower,upper))
lines(tseriesola) #dados originais
lines(fitted(fit1),col='cyan') #ARIMA(2,0,2)
out <- (tseriesola < lower | tseriesola > upper)
points(time(tseriesola)[out], tseriesola[out], pch=19) #pontos que estao fora do intervalo de confiança a 95%


##4. Análise dos resíduos
resid<-residuals(fit1)
mean(resid) #0.3200325
acf(resid, lag.max=10)
qqnorm(resid)
qqline(resid,col='red') #residuos nao aparentam verificar normalidade
par(mar = rep(3, 4))
tsdiag(fit1,gof.lag=50)
#Teste Box-Ljung para a correlacao entre residuos
Box.test(resid,lag=10, type="Ljung") #p-value = 0.2384
Box.test(resid,lag=50, type="Ljung") #p-value = 0.007773


#5.Previsão + IC95
forecast(fit1, h=4, level=95)
plot(forecast(fit1, h=100, level=95))





######################STO###########################
## 1. Analise dos dados
mean(Dados$Sto)
plot(Dados$Sto, type="l")
tseriessto=ts(data=Dados$Sto,start=c(1979,1), end=c(2005,365), frequency = 365)
ysto=stl(tseriessto,s.window="periodic")
ysto
plot(ysto)

par(mfrow=c(1,2))
acf(tseriessto, lag.max=100, main="STO ACF") #tails off
pacf(tseriessto, lag.max=100, main="STO PACF") #pico para lag 2 lags lag 3 e 4?

#Testes para existencia de tendencia, sazonalidade ou estacionariedade
ndiffs(tseriessto,max.d=10) #igual a zero. nao tem trend. d=0
nsdiffs(tseriessto,max.D=1000) #nao tem sazonalidade. D=0
results=ur.df(tseriessto,type="none", lags=0)
summary(results)  #rejeitamos a hipotese de raiz unitária - logo, temos estacionariedade (acho que a conclusão da estacionariedade é so para AR)
testeest=adf.test(tseriessto, k=0) 
testeest #p-value < 0.01


##2. Modelos ARIMA a testar
fitsto <- auto.arima(tseriessto,max.p=10,max.q=10,d=0,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(2,0,3) AIC=98790.2   AICc=98790.21   BIC=98833.38
fit1<-fitsto
plot(fit1) #raizes AR e MA dentro do circulo unitario > o modelo nao e causal nem invertivel
fitsto2 <- auto.arima(tseriessto,max.p=10,max.q=10,d=1,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(1,1,3) AIC=98964.81   AICc=98964.82   BIC=99000.79

##3. Ajuste do modelo
upper <- fitted(fit1) + 1.96*sqrt(fit1$sigma2)
lower <- fitted(fit1) - 1.96*sqrt(fit1$sigma2)

par(mfrow=c(1,1))
plot(tseriessto, type="n", ylim=range(lower,upper))
lines(tseriessto) #dados originais
lines(fitted(fit1),col='cyan') #ARIMA(2,0,2)
out <- (tseriessto < lower | tseriessto > upper)
points(time(tseriessto)[out], tseriessto[out], pch=19) #pontos que estao fora do intervalo de confiança a 95%


##4. Análise dos resíduos
resid<-residuals(fit1)
mean(resid) #0.2630973
acf(resid, lag.max=10)
qqnorm(resid)
qqline(resid,col='red') #residuos nao aparentam verificar normalidade
par(mar = rep(3, 4))
tsdiag(fit1,gof.lag=50)
#Teste Box-Ljung para a correlacao entre residuos
Box.test(resid,lag=10, type="Ljung") #p-value = 0.02973
Box.test(resid,lag=3, type="Ljung") #p-value = 0.5657


#5.Previsão + IC95
forecast(fit1, h=4, level=95)
plot(forecast(fit1, h=100, level=95))





######################GED###########################
## 1. Analise dos dados
mean(Dados$Ged)
plot(Dados$Ged, type="l")
tseriesged=ts(data=Dados$Ged,start=c(1979,1), end=c(2005,365), frequency = 365)
yged=stl(tseriesged,s.window="periodic")
yged
plot(yged)

par(mfrow=c(1,2))
acf(tseriesged, lag.max=100, main="GED ACF") #tails off
pacf(tseriesged, lag.max=100, main="GED PACF") #pico para lag 2 lags lag 3 e 4?

#Testes para existencia de tendencia, sazonalidade ou estacionariedade
ndiffs(tseriesged, max.d=10) #igual a zero. nao tem trend. d=0
nsdiffs(tseriesged,max.D=1000) #nao tem sazonalidade. D=0
results=ur.df(tseriesged,type="none", lags=0)
summary(results)  #rejeitamos a hipotese de raiz unitária - logo, temos estacionariedade (acho que a conclusão da estacionariedade é so para AR)
testeest=adf.test(tseriesged,k=0) 
testeest #p-value < 0.01


##2. Modelos ARIMA a testar
fitged <- auto.arima(tseriesged,max.p=10,max.q=10,max.d=1,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(2,0,2) AIC=126755.4   AICc=126755.4   BIC=126791.4
fit1<-fitged
plot(fit1) #raizes AR e MA dentro do circulo unitario > o modelo nao e causal nem invertivel


##3. Ajuste do modelo
upper <- fitted(fit1) + 1.96*sqrt(fit1$sigma2)
lower <- fitted(fit1) - 1.96*sqrt(fit1$sigma2)

par(mfrow=c(1,1))
plot(tseriesged, type="n", ylim=range(lower,upper))
lines(tseriesged) #dados originais
lines(fitted(fit1),col='cyan') #ARIMA(2,0,2)
out <- (tseriesged < lower | tseriesged > upper)
points(time(tseriesged)[out], tseriesged[out], pch=19) #pontos que estao fora do intervalo de confiança a 95%


##4. Análise dos resíduos
resid<-residuals(fit1)
mean(resid) #0.3526074
acf(resid, lag.max=10)
qqnorm(resid)
qqline(resid,col='red') #residuos nao aparentam verificar normalidade
par(mar = rep(3, 4))
tsdiag(fit1,gof.lag=50)
#Teste Box-Ljung para a correlacao entre residuos
Box.test(resid,lag=10, type="Ljung") #p-value = 0.8588
Box.test(resid,lag=50, type="Ljung") #p-value = 0.05357


#5.Previsão + IC95
forecast(fit1, h=4, level=95)
plot(forecast(fit1, h=100, level=95))





######################KUN###########################
## 1. Analise dos dados
mean(Dados$Kun)
plot(Dados$Kun, type="l")
tserieskun=ts(data=Dados$Kun,start=c(1979,1), end=c(2005,365), frequency = 365)
ykun=stl(tserieskun,s.window="periodic")
ykun
plot(ykun)

par(mfrow=c(1,2))
acf(tserieskun, lag.max=100, main="KUN ACF") #tails off
pacf(tserieskun, lag.max=100, main="KUN PACF") #pico para lag 2 lags lag 3 e 4?

#Testes para existencia de tendencia, sazonalidade ou estacionariedade
ndiffs(tserieskun,max.d=10) #igual a zero. nao tem trend. d=0
nsdiffs(tserieskun,max.D=1000) #nao tem sazonalidade. D=0
results=ur.df(tserieskun,type="none", lags=0)
summary(results)  #rejeitamos a hipotese de raiz unitária - logo, temos estacionariedade (acho que a conclusão da estacionariedade é so para AR)
testeest=adf.test(tserieskun, k=0) 
testeest #p-value < 0.01


##2. Modelos ARIMA a testar
fitkun <- auto.arima(tserieskun,max.p=10,max.q=10,max.d=1,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(1,0,3) AIC=116692.5   AICc=116692.5   BIC=116728.4
fitkun2 <- auto.arima(tserieskun,max.p=10,max.q=10,max.d=1,D=0, ic="aicc", stepwise=FALSE)
#
fit1<-fitkun
plot(fit1) #raizes AR e MA dentro do circulo unitario > o modelo nao e causal nem invertivel


##3. Ajuste do modelo
upper <- fitted(fit1) + 1.96*sqrt(fit1$sigma2)
lower <- fitted(fit1) - 1.96*sqrt(fit1$sigma2)

par(mfrow=c(1,1))
plot(tserieskun, type="n", ylim=range(lower,upper))
lines(tserieskun) #dados originais
lines(fitted(fit1),col='cyan') #ARIMA(2,0,2)
out <- (tserieskun < lower | tserieskun > upper)
points(time(tserieskun)[out], tserieskun[out], pch=19) #pontos que estao fora do intervalo de confiança a 95%


##4. Análise dos resíduos
resid<-residuals(fit1)
mean(resid) #0.5560252
acf(resid, lag.max=10)
qqnorm(resid)
qqline(resid,col='red') #residuos nao aparentam verificar normalidade
par(mar = rep(3, 4))
tsdiag(fit1,gof.lag=50)
#Teste Box-Ljung para a correlacao entre residuos
Box.test(resid,lag=10, type="Ljung") #p-value = 0.5099
Box.test(resid,lag=50, type="Ljung") #p-value = 0.007018


#5.Previsão + IC95
forecast(fit1, h=4, level=95)
plot(forecast(fit1, h=100, level=95))





######################RAT###########################
## 1. Analise dos dados
mean(Dados$Rat)
plot(Dados$Rat, type="l")
tseriesrat=ts(data=Dados$Rat,start=c(1979,1), end=c(2005,365), frequency = 365)
yrat=stl(tseriesrat,s.window="periodic")
yrat
plot(yrat)

par(mfrow=c(1,3))
acf(tseriesrat, lag.max=100, main="RAT ACF") #tails off
pacf(tseriesrat, lag.max=100, main="RAT PACF") #pico para lag 2 lags lag 3 e 4?

#Testes para existencia de tendencia, sazonalidade ou estacionariedade
ndiffs(tseriesrat,max.d=100) #igual a zero. nao tem trend. d=0
nsdiffs(tseriesrat,max.D=1000) #nao tem sazonalidade. D=0
results=ur.df(tseriesrat,type="none", lags=0)
summary(results)  #rejeitamos a hipotese de raiz unitária - logo, temos estacionariedade (acho que a conclusão da estacionariedade é so para AR)
testeest=adf.test(tseriesrat, k=0) 
testeest #p-value < 0.01


##2. Modelos ARIMA a testar
fitrat <- auto.arima(tseriesrat,max.p=6,max.q=6,max.d=1,D=0, ic="aicc", stepwise=FALSE)
#ARIMA(1,0,3) AIC=120281   AICc=120281   BIC=120317
fit1<-fitrat
plot(fit1) #raizes AR e MA dentro do circulo unitario > o modelo nao e causal nem invertivel


##3. Ajuste do modelo
upper <- fitted(fit1) + 1.96*sqrt(fit1$sigma2)
lower <- fitted(fit1) - 1.96*sqrt(fit1$sigma2)

par(mfrow=c(1,1))
plot(tseriesrat, type="n", ylim=range(lower,upper))
lines(tseriesrat) #dados originais
lines(fitted(fit1),col='cyan') #ARIMA(2,0,2)
out <- (tseriesrat < lower | tseriesrat > upper)
points(time(tseriesrat)[out], tseriesrat[out], pch=19) #pontos que estao fora do intervalo de confiança a 95%


##4. Análise dos resíduos
resid<-residuals(fit1)
mean(resid) #0.8471202
acf(resid, lag.max=10)
qqnorm(resid)
qqline(resid,col='red') #residuos nao aparentam verificar normalidade
par(mar = rep(3, 4))
tsdiag(fit1,gof.lag=50)
#Teste Box-Ljung para a correlacao entre residuos
Box.test(resid,lag=10, type="Ljung") #p-value = 0.5099
Box.test(resid,lag=50, type="Ljung") #p-value = 0.007018


#5.Previsão + IC95
forecast(fit1, h=4, level=95)
plot(forecast(fit1, h=100, level=95))
