#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#------------------------------------------TAREA FINAL ANALISIS BAYESIANO--------------------------------------
#Clase Analisis de Datos I. 
#Profesor jose Luis Baroja. 
#Alumno Manuel Mario Olivera Toro López
# ESTIMACION DE PARAMETROS THETA Y BETA EN MODELO DE RASCH UTILIZANDO METODOS BAYESIANOS

library('R2jags')
setwd("C:/Users/ManuelMario/Documents/SEPTIMO SEMESTRE PSICOLOGIA/ANALISIS BAYESIANO")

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
      }','modeloestimacionparametros')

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
  n.iter=150, 
  n.burnin=0, 
  n.thin=1, 
  DIC=T) 

#resultados
traceplot(posterioresrasch)

#cuando no quieras correr todo 

load("REsultados posteriores analisis MArio 876thetas 5Betas 5000Iteraciones")


posterioresrasch

#Extraccion de los valores de los parametros
theta<-posterioresrasch$BUGSoutput$sims.list$theta
beta <- posterioresrasch$BUGSoutput$sims.list$beta

#descripcion de theta. Para obtener las thetas individuales se utuiliza el codigo [,n]
min(theta)
max(theta)
mean(theta)
sd(theta)
View(theta)
dim(theta)
hist(theta)

#descripcion de beta.Para obtener las betas individuales se utuiliza el codigo [,n]
min(beta)
max(beta)
mean(beta)
sd(beta)
dim(beta)  #por que salieron 12000 datos para cada beta y theta


#Ejemplo de ver Beta individualmente
hist(beta[,1],breaks=5000,col='black',xlim=c(-.5,.5),axes = TRUE)
range(beta[,1])
max(beta[,1])

#ejemplo para ver theta individualmente
hist(theta[,23])
hist(beta[,14], breaks = 1000)

#ver todas las betas juntas
par(mfrow=c(3,5))
hist(beta[,1],col='black',xlim=c(-2,1))
hist(beta[,2],col="darkorange3",xlim=c(-2,1))
hist(beta[,3],col="darkseagreen2",xlim=c(-2,1))
hist(beta[,4],col="darksalmon" ,xlim=c(-2,1))
hist(beta[,5],col="deeppink1" ,xlim=c(-2,1))
hist(beta[,6],col="darkturquoise" ,xlim=c(-2,1))
hist(beta[,7],col="brown" ,xlim=c(-2,1))
hist(beta[,8],col="burlywood1",xlim=c(-2,1))
hist(beta[,9],col="chocolate4",xlim=c(-2,1))
hist(beta[,10],col="coral",xlim=c(-2,1))
hist(beta[,11],col="darkblue" ,xlim=c(-2,1))
hist(beta[,12],col="darkgreen",xlim=c(-2,1))
hist(beta[,13],col="darkseagreen" ,xlim=c(-2,1))
hist(beta[,14],col="floralwhite",xlim=c(-2,1))
hist(beta[,15],col="gold",xlim=c(-2,1))


hist(beta,braks=100,col='red',xlim=c(0,1))

#RECUPERAR LAS 

plot(NULL,xlim=c(-5,5), ylim=c(0,15)) #Error in plot.window(...) : valor de 'ylim' no válido
n_part <- dim(theta)[876]
for (pp in 1:n_part){
  ht<- hist(theta[,pp],plot=F,freq = F)
  lines(ht$mids,ht$density)
  }

nds <- posterioresrasch$BUGSoutput$sims.list
summary(as.numeric(nds$theta))
plot(NULL,xlim=c(-5.3,5.3),ylim=c(-5,1))
max_thetas <- NA
for(p in 1:dim(nds$theta)[2]){
  hist(nds$theta[,p],breaks=seq(-6,6,length.out = 100),plot=F)->ht
  dns <- density(nds$theta[,p])
  lines(ht$mids,ht$density)
  points(dns$x[which.max(dns$y)],
         dns$y[which.max(dns$y)],col='blue')
  max_thetas[p] <-        dns$x[which.max(dns$y)]

}




for(b in 1:dim(nds$beta)[2]){
  hist(nds$beta[,b],breaks=seq(-6,6,length.out = 100),plot=F)->ht
  lines(ht$mids,-ht$density,col='red')
}



#dudas
#cómo obtengo el valor mas plausible para reportar la theta y la beta de cada sujeto e item respectivamente
#por que salieron 12000 casos para cada beta y theta
#metodo density distro
