set.seed(123)  
duration<-rgamma(1000,shape=1, scale = 1)
hist(duration,seq(0, 15, by = 0.1))
#cada restriccion de poblacion implica una condicion de momento
#por LLN el promedio muestral, converge en prob. a la esperanza poblacional y0
# IMPORTANTE: sea y un candidato (estimador), si restamos este candidato a la 
#esperanza condicional, esta diferencia debe ser 0 si y solo si y coincide con y0
#Luego el primer momento muestral es g1(y)=1/N sum_0^N(Yi-y)
# en este caso estamos suponiendo que scale=1 fija  por lo que el segundo momento lo
# podemos definir analogamente como g2(y)=1/N sum_0^N(Yi^2-y-y^2) (sale de VAR(Y))
# además debe ser cierto que la diferencia converge a 0 si y solo si y=y0

#DEFINIMOS LOS MOMENTOS

g1<-function(teta,y){
  y-teta
}
g2<-function(teta,y){
  y^2-teta^2-teta
}
g_vec<-function(teta,y){
  colMeans(cbind(g1(teta,y),g2(teta,y)))
}
f_obj<-function(teta){
  as.numeric(t(g_vec(teta,duration)) %*% diag(2) %*% g_vec(teta,duration))
}
optimizacion<-optimize(f_obj,interval = c(0.01,10))$minimum


#---------------------------------------------------------------------------
#tenemos el primer paso listo ahora calculemos W con 
o<-optimizacion
covar<-cov(cbind(g1(o,duration),g2(o,duration)))
W<-solve(covar)

f_obj_2<-function(teta){
  as.numeric(t(g_vec(teta,duration)) %*% W %*% g_vec(teta,duration))
}
optimizacion_2<-optimize(f_obj_2,interval = c(0.01,10))$minimum


o<-optimizacion_2
covar<-cov(cbind(g1(o,duration),g2(o,duration)))
W1<-solve(covar)
#COMPROBACION CON PACKETE PRO
library(gmm)

# g_mat debe ser una función que devuelva una matriz N x q (aquí N x 2)
g_mat <- function(teta, x) {
  cbind(x - teta[1], x^2 - teta[1]^2 - teta[1])
}

# GMM en dos etapas (por defecto type = "twoStep")
res_gmm <- gmm(g = g_mat, x = duration, t0 = 1)
res_gmm$coefficients


#------------------------------------------------------------------------------#

# SMM

#------------------------------------------------------------------------------#

#primero asumimos una forma funcional de los datos, por ejemplo log normal

# Yi=exp(mu+sigma*vi)
set.seed(123)
N=1000
vi<-rnorm(N,0,1)
mu0=2
sigma0=0.7

Y=exp(mu0+sigma0*vi) #como econometrista observo Y, nada más
# además suponemos una distribucion sobre vi N(0,1) por ejemplo

# SMM consiste en realizar simulaciones sobre el error y escribir una funcion de 
# los parametros dado los errores

R=seq(1,100,1)
draws<-NULL
for (i in R){
  draws<-cbind(draws,rnorm(N,0,1))
}
#ahora la funcion
Y_sim<-function(mu1,sigma1,r){
  exp(mu1+sigma1*r)
}
