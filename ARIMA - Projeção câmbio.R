install.packages("forecast")
install.packages("lmtest")
install.packages("tseries")

library(forecast)
library(lmtest)
library(tseries)

vetor_cambio <- ts(TRABALHO_DE_ANÁLISE_DE_CONJUNTURA$Câmbio, 
                   frequency = 12,
            start = 1995)

vetor_cambio <- na.omit(vetor_cambio)



ggtsdisplay(vetor_cambio)

Acf(vetor_cambio)

Pacf(vetor_cambio)

adf.test(vetor_cambio)

### p = ACf; q = PACF; d = adf.test

###Câmbio

##essa função a é de ordem c(p,d,q)
arima_cambio <- arima(vetor_cambio, order = c(5,1,1) )


summary(arima_cambio)

previsao_cambio <- forecast(arima_cambio, h = 30)

summary(previsao_cambio)


plot(previsao_cambio)



###FBCF


vetor_investimento <- ts(TRABALHO_DE_ANÁLISE_DE_CONJUNTURA$`Indicador Ipea de FBCF - com ajuste sazonal`,
                         frequency = 12,
                   start = 1996)



ggtsdisplay(vetor_investimento)



adf.test(vetor_investimento)

arima_investimento <- arima(vetor_investimento, order = c(6,4,4) )


summary(arima_investimento)

previsao_investimento <- forecast(arima_investimento, h = 16)

summary(previsao_investimento)


plot(previsao_investimento)








