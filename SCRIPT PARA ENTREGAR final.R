#Script FINAL FINAL

library('R2jags')
setwd("D:/Temporal/Documents/MMOTL SERVICIO SOCIAL/BAYES")

#Datos
k <- read.csv("D1_scored.csv")
k_items <- ncol(k) 
k_per <- nrow(k) 
datos_jags <- list('k', "k_items", "k_per")

#modelo


write('model{
      
      #prior sobre theta
      for(p in 1:k_per){
      theta[p]~dnorm(0,1)}
      
      #prior sobre beta  
      for (i in 1:k_items){
      beta[i]~dnorm(0,1)
      }
      
      #prior sobre alfa
      for (i in 1:k_items){
      alfa[i]~dnorm(0,1) T(0,)
      }
      
      #prior sobre gamma
      for(i in 1:k_items){
      gamma[i]~dbeta(1,1)      
      }
      
      #Distribucion de los datos
      for (p in 1:k_per){
      for (i in 1:k_items){
      k[p,i]~dbern(gamma[i]+(1-gamma[i])*((exp(alfa[i]*(theta[p]-beta[i])))/(1+exp(alfa[i]*(theta[p]-beta[i])))))
      }
      }
      }','modeloestimacion3parametros')


parametros <- c('theta','beta','alfa','gamma')

#Calculo de los parametros
posteriores3parametros<-jags( 
  data=datos_jags, 
  #inits=iniciales, 
  parameters.to.save=parametros, 
  model.file='modeloestimacion3parametros', 
  n.chains=3, 
  n.iter=5000, 
  n.burnin=0, 
  n.thin=1, 
  DIC=T) 

traceplot(posteriores3parametros)

posteriores3parametros

save(posteriores3parametros, file = 'Resultados estimacion 3 parametros')
load('Resultados estimacion 3 parametros')

#extraccion de los parametros

theta3p<-posteriores3parametros$BUGSoutput$sims.list$theta
beta3p <- posteriores3parametros$BUGSoutput$sims.list$beta
alfa3p <- posteriores3parametros$BUGSoutput$sims.list$alfa
gamma3p <- posteriores3parametros$BUGSoutput$sims.list$gamma

#CALCULO Y GRAFICA DE LAS THETAS

plot(NULL,xlim=c(-5.3,5.3),ylim=c(0,2))
max_thetas3p <- NULL
for(p in 1:dim(theta3p)[2]){
  hist(theta3p[,p],breaks=seq(-6,6,length.out = 100),plot=F)->ht
  dns3p <- density(theta3p[,p])
  lines(ht$mids,ht$density)
  points(dns3p$x[which.max(dns3p$y)],
         dns3p$y[which.max(dns3p$y)],col='blue')
  max_thetas3p[p] <-        dns3p$x[which.max(dns3p$y)]
}


Thetas3PFinal <- max_thetas3p
hist(habilidades_sujetos, breaks = 1000, col='green')

#cCALCULO DE LAS BETAS
plot(NULL,xlim=c(-5.3,5.3),ylim=c(0,6))
for(b in 1:dim(nds$beta)[2]){
  hist(nds$beta[,b],breaks=seq(-6,6,length.out = 100),plot=F)->ht
  lines(ht$mids,ht$density,col='blue')
}
plot(NULL,xlim=c(-5.3,5.3),ylim=c(0,5))
max_betas3p <- NULL
for(p in 1:dim(theta3p)[2]){
  hist(beta3p[,p],breaks=seq(-6,6,length.out = 100),plot=F)->ht
  dns3p <- density(beta3p[,p])
  lines(ht$mids,ht$density)
  points(dns3p$x[which.max(dns3p$y)],
         dns3p$y[which.max(dns3p$y)],col='blue')
  max_betas3p[p] <-        dns3p$x[which.max(dns3p$y)]
}

betas3pFinal <- max_betas3p



#Aqui estoy pidiendo que tras sacar la funcion d densidad de beta en cada item me diga el punto
#de X en el que Y es el mas alto (el valor posible con mayor densidad para obtener
#el valor del parametro mas probable)
#esto es aplicable  a todos los parametros

#PD: no hice un ciclo FOR como en theta porque al adaptarlo a los demas parametros me arrojaba un solo valor 
#en lugar de los 15 valores de Beta/Gamma/Alfa

densidadbeta1<-density(beta3p[,1]);densidadbeta1$x[which.max(densidadbeta1$y)] 
densidadbeta1<-density(beta3p[,2]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,3]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,4]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,5]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,6]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,7]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,8]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,9]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,10]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,11]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,12]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,13]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,14]);densidadbeta1$x[which.max(densidadbeta1$y)]
densidadbeta1<-density(beta3p[,15]);densidadbeta1$x[which.max(densidadbeta1$y)]

#Calculo de las ALFAS ----------------------------------------
plot(NULL,xlim=c(-5.3,5.3),ylim=c(0,5))
for(a in 1:dim(alfa3p)[2]){
  hist(alfa3p[,a],breaks=seq(-6,6,length.out = 100),plot=F)->at
  lines(at$mids,at$density,col='green')
}
dev.off()
densidadalfa<-density(alfa3p[,1]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,2]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,3]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,4]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,5]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,6]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,7]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,8]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,9]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,10]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,11]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,12]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,13]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,14]);densidadalfa$x[which.max(densidadalfa$y)]
densidadalfa<-density(alfa3p[,15]);densidadalfa$x[which.max(densidadalfa$y)]

#calculo de las Gammas-------------------------------------------------------
plot(NULL,xlim=c(-5.3,5.3),ylim=c(0,8.5))
for(g in 1:dim(gamma3p)[2]){
  hist(gamma3p[,g],breaks=seq(-6,6,length.out = 100),plot=F)->gt
  lines(gt$mids,gt$density,col='red')
}

densidadgamma<-density(gamma3p[,1]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,2]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,3]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,4]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,5]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,6]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,7]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,8]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,9]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,10]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,11]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,12]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,13]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,14]);densidadgamma$x[which.max(densidadgamma$y)]
densidadgamma<-density(gamma3p[,15]);densidadgamma$x[which.max(densidadgamma$y)]




#________________________________________________________________________________
#MODELO DE RASCH
library('R2jags')
setwd("D:/Temporal/Documents/MMOTL SERVICIO SOCIAL/BAYES")

#Datos
k <- read.csv("D1_scored.csv")
k_items <- ncol(k) 
k_per <- nrow(k) 
datos_jags <- list('k', "k_items", "k_per")

#modelo
write('model{ 
      
      #prior sobre theta
      for(p in 1:k_per){
      theta[p]~dnorm(0,1)
      } 
      
      #prior sobre beta  
      for (i in 1:k_items){
      beta[i]~dnorm(0,1)
      }
      
      #distribucion de los datos
      for(p in 1:k_per){
      for(i in 1:k_items){
      k[p,i]~dbern((exp(theta[p]-beta[i]))/(1+exp(theta[p]-beta[i])))
      }
      }
      }','modeloestimacion3parametros')

#parametros a recuperar
parametros<- c('theta','beta')

#Valores iniciales
#iniciales<-list( 
#list(theta=.2), #.2
#list(theta=.8), #.8
#list(theta=.5)   #.5
#)

#Calculo de los parametros
posterioresrasch<-jags( 
  data=datos_jags, 
  #inits=iniciales, 
  parameters.to.save=parametros, 
  model.file='modeloestimacionparametros', 
  n.chains=3, 
  n.iter=5000, 
  n.burnin=1000, 
  n.thin=1, 
  DIC=T) 

#resultados
traceplot(posterioresrasch)

posterioresrasch
save(posterioresrasch, file = "resultado modelo de Rasch")
load('posterioresrasch')

#Extraccion de los valores de los parametros
theta<-posterioresrasch$BUGSoutput$sims.list$theta
beta <- posterioresrasch$BUGSoutput$sims.list$beta

#obtener valores y grafica de theta
nds <- posterioresrasch$BUGSoutput$sims.list
summary(as.numeric(nds$theta))
plot(NULL,xlim=c(-5.3,5.3),ylim=c(0,1))
max_thetas <- NA
for(p in 1:dim(theta)[2]){
  hist(theta[,p],breaks=seq(-6,6,length.out = 100),plot=F)->ht
  dns <- density(theta[,p])
  lines(ht$mids,ht$density)
  points(dns$x[which.max(dns$y)],
         dns$y[which.max(dns$y)],col='blue')
  max_thetas[p] <-        dns$x[which.max(dns$y)]
}

thetasRaschfinales <- max_thetas

#obtener grafica y valores de beta
plot(NULL,xlim=c(-5.3,5.3),ylim=c(0,5))
max_betas <- NA
for(p in 1:dim(beta)[2]){ beta
  hist(beta[,p],breaks=seq(-6,6,length.out = 100),plot=F)->ht
  dns <- density(beta[,p])
  lines(ht$mids,ht$density)
  points(dns$x[which.max(dns$y)],
         dns$y[which.max(dns$y)],col='blue')
  max_betas[p] <-        dns$x[which.max(dns$y)]
}
betasRaschFinal<- max_betas

#Relacion entre parametros de Rasch y 3 parametros

#parametro beta
plot(betas3pFinal,betasRaschFinal, pch= 18)

plot(Thetas3PFinal,thetasRaschfinales)

summary(thetasRaschfinales)
summary(Thetas3PFinal)
summary(betas3pFinal)
summary(betasRaschFinal)