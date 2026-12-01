pA <- 0.43
nA <- 500
alpha <- 0.05
z_alpha <- qnorm(1-alpha/2)
raiz <- sqrt(pA*(1-pA)/nA)
e <- z_alpha*raiz
c(pA-e,pA+e)

pB <- 0.42
nB <- 300
alpha <- 0.05
z_alpha <- qnorm(1-alpha/2)
raiz <- sqrt(pB*(1-pB)/nB)
e <- z_alpha*raiz
c(pB-e,pB+e)


X1 <- c(39.3,39.7,39.9,40,38.9,39.7,39.3)
X2 <- c(38.1,38,38.3,37.9,38.7,38.3,37)

n1 <- length(X1)
n2 <- length(X2)
alpha <- 0.1
mediaX1 <- mean(X1)
mediaX2 <- mean(X2)
s1 <- sqrt(var(X1))
s2 <- sqrt(var(X2))

sp <- sqrt(((n1-1)*s1^2+(n2-2)*s2^2)/(n1+n2-2))
raiz <- sqrt(1/n1+1/n2)
t_alpha <- qt(1-alpha/2,n1+n2-2)
e <- t_alpha*sp*raiz
c(mediaX2-mediaX1-e,mediaX2-mediaX1+e)

library(epitools)
binom.exact(15,20,0.95)

p_valor <- 1-pbinom(14,20,0.5)
p_valor


a <- c(29.5,31.3,28.5,29.1,30.9)
b <- c(29.98,29.3,28.42,34.5,32.5,33.3)

n1 <- length(a)
n2 <- length(b)

alpha <- 0.05
medA <- mean(a)
medB <- mean(b)

sA2 <- var(a)
sB2 <- var(b)

sp2 <- ((n1-1)*sA2+(n2-1)*sB2)/(n1+n2-2)
sp <- sqrt(sp2)
raiz <- sqrt(1/n1+1/n2)
t <- qt(1-alpha/2,n1+n2-2)
e <- t*sp*raiz
c(medA-medB-e,medA-medB+e)


t_contraste <- (medA-medB)/(sp*raiz)
t_contraste

p_valor <- pt(t_contraste,n1+n2-2)
p_valor
p_valor < alpha #FALSE => no se rechaza H_0, 
#no hay evidencia de que la ruta A sea más rápida que la B.

#Directamente en R con t.test, obtenemos p-valor, grados libertad y t_contraste
t.test(a,b,alternative="less",var.equal=TRUE,conf.level = 0.95)
#Para el intervalo de confianza usamos "two.sided"
t.test(a,b,alternative="two.sided",var.equal=TRUE,conf.level = 0.95)


#Contrastes no paramétricos
# Distribución de Poisson
xi <- c(0,1,2,3,4,5,6)
oi <- c(200,220,150,68,25,10,4)
n <- sum(oi) #total de la muestra
media <- sum(xi*oi)/n #aprox de lambda
pi <- dpois(xi,media) #P(X=xi), la última debería ser P(X>=6) 
#y hemos puesto P(X=6).
pi[7] <- 1-ppois(5,media) #P(X>=6)=1-P(X<6)=1-P(X<=5)
ei <- n*pi
#La última es menor que 5, por lo que sumo las últimas dos y quito una clase
oi[6] <- oi[6]+oi[7]
oi <- head(oi,-1)
ei[6] <- ei[6]+ei[7]
ei <- head(ei,-1)
estCon <- sum(oi^2/ei)-n
estCon
p_valor <- pchisq(estCon,4,lower.tail=FALSE)
p_valor < 0.05#FALSE => no podemos rechazar H0

#Dependencia e independencia
datos <- matrix(c(198,28,62,39,6,12,105,15,35),nrow=3,byrow=TRUE,
                dimnames = list(X=c("Ninguna","Sintomas","Infectado"),Y=c("Ninguna","Sintomas","Infectado")))
n <- sum(datos) #datos de la muestra
tabla <- as.table(datos)
tabla

alpha <- 0.05
esperados_ij <- function(x){
  res = matrix(rep(0,length(x)),ncol=ncol(x))
  for(i in 1:nrow(x)){
    for(j in 1:ncol(x)){
      res[i,j]= (margin.table(x,1)[i]*margin.table(x,2)[j])/sum(x)}}
  return(res)
}
eij <- esperados_ij(tabla) #producto de marginales, asumiendo que son indep
oij <- datos #lo que observamos en la muestra
chi_contraste <- sum(oij^2/eij)-n
chi_contraste
k <- 3 #número de filas
m <- 3 #número de columnas
gl <- (k-1)*(m-1) #grados de libertad
chi_alpha <- qchisq(alpha,gl,lower.tail=FALSE)
chi_alpha
#Comprobación:
chi_contraste < chi_alpha #TRUE => aceptamos H0 => son independientes