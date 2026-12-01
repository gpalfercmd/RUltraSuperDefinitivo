#>> =====================================================================================================
#>> TEMA 6 - INFERENCIA ESTADISTICA (estimacion, distribuciones muestrales, intervalos de confianza, contrastes)
#>> COMO BUSCAR EN EL EXAMEN:  Cmd+F  con el NOMBRE DEL CALCULO (ej. "intervalo de confianza para la media", "contraste para la varianza",
#>>   "bondad de ajuste", "independencia", "tamano muestral") y baja dentro de ese apartado hasta la forma que te toque:
#>>   sigma conocida / sigma desconocida n grande / t con datos / t con sumas / exacto binomial / aproximacion normal / sp / Welch ...
#>>   Cada calculo tiene TODAS sus formas juntas, debajo del titulo (linea FORMAS DE CALCULARLO). Nada esta centralizado por caso.
#>>   Tambien vale una ETIQUETA: arroba pegada a la palabra (ej. arroba + ic-media-t-datos, arroba + bondad-poisson): cada etiqueta aparece UNA sola vez en el archivo.
#>>   En Teoria las etiquetas empiezan por arroba + teoria-  y en Formulas por arroba + formula-  (tampoco se repiten).
#>>   ERRORES: encima de cada calculo hay una linea  #ERRORES POSIBLES:  que explica por que puede fallar. Cmd+F "ERRORES POSIBLES" las recorre todas.
#>>   INDICE: todos los titulos llevan un & pegado justo despues de los almohadillas. Cmd+F con esas dos teclas seguidas (# y &, sin espacio) recorre SOLO los titulos.
#>> CADA BLOQUE SE PUEDE EJECUTAR SUELTO: lleva su linea  #(requisitos: ...)  y sus datos ya puestos (los de un ejercicio de la relacion o de las
#>>   diapositivas). En el examen cambia SOLO las lineas de datos marcadas con  # <-  . Los datos de otros ejercicios estan comentados al lado.
#>> QUE CASO USAR (bloques CASO al principio; rellena SOLO el que te den):
#>>   CASO A = datos sueltos (vector x) | CASO B = solo resumen (n, media, s o sigma) | CASO C = sumas (n, suma x, suma x^2) | CASO D = tabla xi/ni
#>>   CASO E = tabla de INTERVALOS (L_inf, L_sup, ni) | CASO F = una proporcion (x exitos de n) | CASO G = dos muestras (x1, x2)
#>>   CASO H = resumenes de dos muestras (n1, m1, s1, n2, m2, s2) | CASO I = dos proporciones | CASO J = tabla de contingencia | CASO K = valores y frecuencias observadas (bondad de ajuste)
#>> MOODLE: los resultados se dan TRUNCADOS (no redondeados) a 4 decimales con  trunc4(...)  (primer apartado). Todos los bloques lo usan.
#>> DECISION SIEMPRE: p-valor < alpha (o estadistico en la region critica)  => se RECHAZA H0 ;  si no  => NO se rechaza H0 ("no hay evidencia de que ...").
#>> ESTRUCTURA (3 partes):  #&Tema 6 Comandos (codigo R)  |  #&Tema 6 Teoria (solo texto: 6.1, 6.2 ...)  |  #&Tema 6 Formulas (solo texto: F6.1, F6.2 ...)
#>> =====================================================================================================

#&Tema 6 Comandos ----

##&Truncar a 4 decimales (trunc4)----
#@trunc4-tema6 @truncar-cuatro-decimales @moodle-truncar @no-redondear
#ERRORES POSIBLES: trunc4 TRUNCA (corta) y no redondea: 0.77337 -> 0.7733 (round daria 0.7734); el +1e-9 evita que 0.12999999 (error de coma flotante) salga 0.1299
#(requisitos: nada; ejecutalo SIEMPRE el primero, todos los bloques lo usan)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales

##&CASO A: Datos sueltos (vector x)----
#@caso-a-datos-sueltos @vector-de-la-muestra @muestra-en-vector
#ERRORES POSIBLES: x debe ser numerico, sin NA ni texto; usa punto decimal (2.2) y no coma (2,2) como en el PDF: x <- c(2,2, 2,66) serian 4 datos distintos
#(requisitos: nada; rellena x. Despues usa los bloques 't con datos', 'IC varianza', 'contraste t'...)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)           # <- ejercicios 5 y 8 de la relacion
n <- length(x); xm <- mean(x); s <- sd(x); s2 <- var(x)                    # sd y var de R son las CUASI (dividen entre n-1)
trunc4(c(n = n, media = xm, cuasivarianza = s2, cuasidesviacion = s))

##&CASO B: Solo resumen (n, media y s o sigma)----
#@caso-b-solo-resumen @te-dan-n-media-y-s @resumen-de-una-muestra
#ERRORES POSIBLES: distingue sigma (de la POBLACION, "desviacion tipica poblacional" o "varianza 100" -> sigma = 10) de s (de la MUESTRA); si te dan la varianza haz sqrt()
#(requisitos: nada; rellena n, xm y s (o sigma))
n <- 50; xm <- 189000; s <- 80000                                          # <- auditor (diapositivas)
# n <- 144; xm <- 160; sigma <- 10                                         # ejercicio 7 (varianza 100 -> sigma = 10)
# n <- 36;  xm <- 53;  sigma <- 10                                         # contraste mu = 50 (diapositivas)
# n <- 16;  s <- 10.85                                                     # ejercicio 2 (no dan media)
# n <- 25;  sigma <- 1200                                                  # ejercicio 3
trunc4(c(n = n, media = xm, s = s))

##&CASO C: Te dan las sumas (n, suma de x, suma de x^2)----
#@caso-c-sumas @suma-x-y-suma-x2 @sumatorios-dados
#ERRORES POSIBLES: s2 = (suma x^2 - n*media^2)/(n-1): divide entre n-1 (cuasivarianza), no entre n; si sale negativa has copiado mal las sumas
#(requisitos: nada; rellena n, suma_x, suma_x2)
n <- 10; suma_x <- 24; suma_x2 <- 57.96                                    # <- condensadores (diapositivas)
xm <- suma_x / n
s2 <- (suma_x2 - n * xm^2) / (n - 1); s <- sqrt(s2)
trunc4(c(n = n, media = xm, cuasivarianza = s2, cuasidesviacion = s))

##&CASO D: Tabla xi / ni----
#@caso-d-tabla-xi-ni @tabla-discreta-tema6 @valores-con-frecuencias-tema6
#ERRORES POSIBLES: xi y ni con la misma longitud; n = sum(ni) (no length(xi)); con rep(xi, ni) ya puedes usar mean, var y sd
#(requisitos: nada; rellena xi y ni)
xi <- c(0, 1, 2, 3, 4, 5); ni <- c(10, 8, 12, 9, 7, 3)                      # <- estimacion puntual (diapositivas)
# xi <- c(0, 1, 2, 3, 4, 5, 6); ni <- c(200, 220, 150, 68, 25, 10, 4)      # contador Geiger
# xi <- c(0, 1, 2, 3, 4);       ni <- c(68, 25, 6, 1, 0)                   # lotes de 4 unidades
x <- rep(xi, ni); n <- sum(ni)
trunc4(c(n = n, media = mean(x), cuasivarianza = var(x)))

##&CASO E: Tabla de intervalos (L_inf, L_sup, ni)----
#@caso-e-intervalos @tabla-de-intervalos-tema6 @datos-agrupados-tema6
#ERRORES POSIBLES: intervalos consecutivos (L_sup de uno = L_inf del siguiente); la marca de clase es (L_inf+L_sup)/2; media y s salen APROXIMADAS (con marcas)
#(requisitos: nada; rellena L_inf, L_sup, ni_int)
L_inf <- c(0, 10, 20, 30, 40, 50, 60, 70, 80, 90)                          # <- ejercicio 9 (calificaciones)
L_sup <- c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100)
ni_int <- c(2, 30, 80, 145, 250, 245, 140, 75, 28, 5)
xi_int <- (L_inf + L_sup) / 2; n <- sum(ni_int)
xm <- sum(xi_int * ni_int) / n
s <- sqrt(sum(ni_int * (xi_int - xm)^2) / (n - 1))                          # cuasidesviacion con marcas de clase
trunc4(c(n = n, media = xm, cuasidesviacion = s))

##&CASO F: Una proporcion (x exitos de n)----
#@caso-f-una-proporcion @exitos-de-n @proporcion-dada
#ERRORES POSIBLES: si te dan un porcentaje (43 %) p_hat = 0.43 y x = p_hat*n; x debe ser entero entre 0 y n para el binomial exacto
#(requisitos: nada; rellena x_p y n_p)
x_p <- 15; n_p <- 20                                                        # <- moneda 15 caras de 20 (diapositivas)
# x_p <- 110; n_p <- 200                                                   # ejercicio 6 (moneda 200 lanzamientos)
# x_p <- 27;  n_p <- 150                                                   # ejercicio 4 (fruta infestada)
p_hat <- x_p / n_p
trunc4(c(x = x_p, n = n_p, p_hat = p_hat))

##&CASO G: Dos muestras (x1 y x2)----
#@caso-g-dos-muestras @dos-vectores @muestras-independientes-datos
#ERRORES POSIBLES: decide el orden: lo que te preguntan como "mu1 > mu2" fija quien es x1; si las muestras estan EMPAREJADAS (mismo individuo antes/despues) usa la forma 'Emparejadas'
#(requisitos: nada; rellena x1 y x2)
x1 <- c(29.5, 31.3, 28.5, 29.1, 30.9)                                       # <- ruta A (diapositivas)
x2 <- c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3)                               # <- ruta B
# x1 <- c(38.1, 38, 38.3, 37.9, 38.7, 38.3, 37); x2 <- c(39.3, 39.7, 39.9, 40, 38.9, 39.7, 39.3)   # ninos: despues / antes
# x1 <- c(14, 16, 18, 21, 22, 14); x2 <- c(12, 16, 19, 21, 21, 13)         # Alicante / Malaga
# x1 <- c(5.9, 6.6, 6.1, 6.5, 7, 6.6, 6.1, 6.1, 6, 6.3, 6.2, 5.9)          # fertilizante CON hierro
# x2 <- c(6, 5.7, 5.4, 5.4, 6, 5.7, 6.4, 6.5, 6.3, 6, 5.9, 6.3, 5.8)       # fertilizante SIN hierro
n1 <- length(x1); n2 <- length(x2)
trunc4(c(n1 = n1, media1 = mean(x1), s2_1 = var(x1), n2 = n2, media2 = mean(x2), s2_2 = var(x2)))

##&CASO H: Resumenes de dos muestras (n1, m1, s1, n2, m2, s2)----
#@caso-h-resumenes-dos-muestras @dos-medias-y-dos-desviaciones @sin-datos-dos-muestras
#ERRORES POSIBLES: s1 y s2 son DESVIACIONES (si te dan varianzas haz sqrt); si son sigma poblacionales usa la forma 'sigmas conocidas'
#(requisitos: nada; rellena los 6 valores. Aqui: resumen de Alicante / Malaga, calculado a partir de sus datos)
n1 <- 6; m1 <- 17.5; s1 <- sqrt(12.3)                                       # <- Alicante (resumen de sus datos)
n2 <- 6; m2 <- 17;   s2 <- sqrt(16.4)                                       # <- Malaga
trunc4(c(n1 = n1, m1 = m1, s1 = s1, n2 = n2, m2 = m2, s2 = s2))

##&CASO I: Dos proporciones----
#@caso-i-dos-proporciones @dos-porcentajes @barrios-a-y-b
#ERRORES POSIBLES: p1 y p2 en tanto por uno (43 % -> 0.43); n1 y n2 son los tamanos de cada muestra, no el total
#(requisitos: nada; rellena p1, n1, p2, n2)
p1 <- 0.43; n1 <- 500                                                       # <- barrio A (diapositivas)
p2 <- 0.42; n2 <- 300                                                       # <- barrio B
trunc4(c(p1 = p1, n1 = n1, p2 = p2, n2 = n2))

##&CASO J: Tabla de contingencia (dos caracteres)----
#@caso-j-tabla-contingencia @tabla-de-doble-entrada-tema6 @matriz-de-frecuencias-observadas
#ERRORES POSIBLES: matrix rellena por COLUMNAS salvo que pongas byrow = TRUE; nrow = numero de filas; comprueba sum(datos) = tamano de la muestra
#(requisitos: nada; rellena la matriz)
datos <- matrix(c(198, 28, 62,
                  39,  6,  12,
                  105, 15, 35), nrow = 3, byrow = TRUE,
                dimnames = list(Roya = c("Ninguna", "Sintomas", "Infectado"), Sarna = c("Ninguna", "Sintomas", "Infectado")))   # <- roya-sarna
# datos <- matrix(c(20, 0, 25, 5, 25, 25), nrow = 3, byrow = TRUE)         # deporte-depresion (filas: deportista, ocasional, sedentario)
tabla <- as.table(datos); tabla
sum(tabla)

##&CASO K: Valores y frecuencias observadas (bondad de ajuste)----
#@caso-k-frecuencias-observadas @oi-observadas @tabla-para-ajustar
#ERRORES POSIBLES: la ultima clase suele ser "k o mas": su probabilidad es la cola P(X >= k), no P(X = k)
#(requisitos: nada; rellena xi y oi)
xi <- c(0, 1, 2, 3, 4, 5, 6); oi <- c(200, 220, 150, 68, 25, 10, 4)       # <- contador Geiger (6 = "6 o mas")
# xi <- c(0, 1, 2, 3, 4); oi <- c(68, 25, 6, 1, 0)                         # lotes de 4 unidades
sum(oi)

##&Estimacion puntual----
#@estimacion-puntual @estimar-la-media @estimar-la-varianza @estimar-la-proporcion @estimador-puntual
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Con datos sueltos | Con tabla xi/ni (y poblacion N) | Poblacion finita (error tipico con factor) | Proporcion con exitos de n
#ERRORES POSIBLES: el estimador de sigma^2 es la cuasivarianza (n-1); con tabla n = sum(ni) y no N de la poblacion
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Con datos sueltos----
#@estimacion-puntual-datos-sueltos @x-barra-y-s2-de-un-vector
#ERRORES POSIBLES: el estimador de sigma^2 es la CUASIvarianza var(x) (entre n-1), no la varianza de la muestra (entre n)
#(requisitos: nada; datos del ejercicio 5)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)           # <- tus datos
trunc4(c(mu_estimada = mean(x), sigma2_estimada = var(x), sigma_estimada = sd(x)))

###&Con tabla xi/ni (y poblacion N)----
#@estimacion-puntual-tabla @estimacion-1500-estudiantes @proporcion-al-menos-dos
#ERRORES POSIBLES: n = sum(ni) = 49 (no 1500): N solo sirve para pasar la proporcion a numero de individuos (N * p_hat); "al menos 2" es xi >= 2
#(requisitos: nada; ejemplo de las diapositivas: problemas resueltos 0-5, N = 1500)
xi <- c(0, 1, 2, 3, 4, 5); ni <- c(10, 8, 12, 9, 7, 3)                      # <- tabla
N_pob <- 1500                                                               # <- tamano de la poblacion
n <- sum(ni)
p_hat <- sum(ni[xi >= 2]) / n                                               # <- condicion: al menos dos (31/49)
media <- sum(xi * ni) / n                                                   # 102/49
S2 <- sum(ni * (xi - media)^2) / (n - 1)                                    # cuasivarianza = n/(n-1) * varianza muestral
trunc4(c(n = n, p_hat = p_hat, total_estimado = N_pob * p_hat, media = media, cuasivarianza = S2))
x <- rep(xi, ni); trunc4(c(mean(x), var(x)))                                # comprobacion con mean y var

###&Poblacion finita (error tipico con factor)----
#@estimacion-poblacion-finita @factor-de-correccion-finita @sin-reemplazamiento
#ERRORES POSIBLES: el factor sqrt((N-n)/(N-1)) solo se usa si el muestreo es SIN reemplazamiento y N es finito; si n/N es muy pequeno el factor es casi 1
#(requisitos: nada; mismos datos de la tabla 0-5 con N = 1500)
xi <- c(0, 1, 2, 3, 4, 5); ni <- c(10, 8, 12, 9, 7, 3); N_pob <- 1500        # <- tus datos
n <- sum(ni); media <- sum(xi * ni) / n; S <- sqrt(sum(ni * (xi - media)^2) / (n - 1))
factor_finito <- sqrt((N_pob - n) / (N_pob - 1))
trunc4(c(error_tipico_infinita = S / sqrt(n), factor = factor_finito, error_tipico_finita = S / sqrt(n) * factor_finito))

###&Proporcion con exitos de n----
#@estimacion-proporcion-exitos @fruta-infestada-estimacion @lotes-p-estimada
#ERRORES POSIBLES: en una binomial B(m, p) con lotes de m unidades, p_hat = defectuosos / (m * numero de lotes), no defectuosos / numero de lotes
#(requisitos: nada; ejercicio 4a y lotes de 4 unidades)
x_p <- 27; n_p <- 150                                                       # <- ejercicio 4a
trunc4(c(p_hat_fruta = x_p / n_p))                                          # 0.18
xi <- c(0, 1, 2, 3, 4); oi <- c(68, 25, 6, 1, 0); m_lote <- 4               # <- lotes de 4 unidades
trunc4(c(p_hat_lotes = sum(xi * oi) / (m_lote * sum(oi))))                  # 40/400 = 0.1 (justifica p = 0.1)

##&Probabilidades de una normal (un individuo X)----
#@probabilidad-normal-individuo @pnorm-entre-dos-valores @porcentaje-que-funciona
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Mayor que | Entre dos valores
#ERRORES POSIBLES: pnorm usa la desviacion, no la varianza; un individuo usa sigma y la media muestral sigma/sqrt(n)
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Mayor que----
#@normal-mayor-que @p-x-mayor-que-14
#ERRORES POSIBLES: pnorm usa la DESVIACION (sd), no la varianza: varianza 16 -> sd = 4; P(X > a) = pnorm(a, ..., lower.tail = FALSE)
#(requisitos: nada; ejercicio 1a)
mu <- 12; sigma <- sqrt(16); a <- 14                                        # <- ejercicio 1a
trunc4(pnorm(a, mu, sigma, lower.tail = FALSE))                             # P(X > 14) = 0.3085

###&Entre dos valores----
#@normal-entre-dos-valores @condensadores-funcionan
#ERRORES POSIBLES: P(a <= X <= b) = pnorm(b) - pnorm(a) (el orden importa: b > a); multiplica por 100 si piden porcentaje
#(requisitos: nada; condensadores apartado 1)
mu <- 2.5; sigma <- 0.1; a <- 2.384; b <- 2.712                             # <- condensadores 1
prob <- pnorm(b, mu, sigma) - pnorm(a, mu, sigma)
trunc4(c(probabilidad = prob, porcentaje = 100 * prob))

##&Distribucion de la media muestral----
#@distribucion-media-muestral @media-muestral-normal @media-muestral-t
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Sigma conocida (normal) | Sigma desconocida (t de Student) | Poblacion finita
#ERRORES POSIBLES: sigma conocida -> normal con sigma/sqrt(n); sigma desconocida -> t con n-1 gl
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Sigma conocida (normal)----
#@media-muestral-sigma-conocida @reclamaciones-6-meses @varianza-de-la-media-muestral
#ERRORES POSIBLES: la desviacion de la media es sigma/sqrt(n) (no sigma); Var(X barra) = sigma^2/n
#(requisitos: nada; reclamaciones (diapositivas) y ejercicio 1b, 1c, 1d)
mu <- 6; sigma <- 2; n <- 25                                                # <- reclamaciones: X barra ~ N(6, 2/5)
trunc4(pnorm(6.3, mu, sigma / sqrt(n)))                                     # P(X barra <= 6.3) = 0.7733 truncado (0.77337: la diapositiva redondea 0.7734)
mu <- 12; sigma <- 4; n <- 9                                                # <- ejercicio 1
trunc4(c(P_media_mayor_14 = pnorm(14, mu, sigma / sqrt(n), lower.tail = FALSE),   # 1b: 0.0668
         var_media = sigma^2 / n, var_poblacion = sigma^2))                  # 1c: 16/9 = 1.7777
sigma^2 / n < sigma^2      # 1d: TRUE => la media muestral esta MENOS dispersa (Var(X)/n < Var(X)); ver Teoria 6.4

###&Sigma desconocida (t de Student)----
#@media-muestral-sigma-desconocida @particulas-agua @t-15-grados
#ERRORES POSIBLES: con s (de la muestra) se usa t con n-1 grados de libertad, no la normal; P(|X barra - mu| <= e) = P(|T| <= e/(s/sqrt(n)))
#(requisitos: nada; ejercicio 2 y codigo de las diapositivas con df = 15)
n <- 16; s <- 10.85; e <- 8                                                 # <- ejercicio 2
k <- e / (s / sqrt(n))                                                      # 2.9493
trunc4(c(k = k, probabilidad = pt(k, n - 1) - pt(-k, n - 1)))
probability <- pt(2.95, 15) - pt(-2.95, 15)                                  # diapositiva: P(-2.95 <= t15 <= 2.95)
cat("La probabilidad P(-2.95 <= t <= 2.95) es:", format(trunc4(probability), nsmall = 4), "\n")  # 0.9900 (format: comando extra (no visto en clase), solo para ver los 4 decimales)

###&Poblacion finita----
#@media-muestral-poblacion-finita @factor-finito-media
#ERRORES POSIBLES: solo sin reemplazamiento; la desviacion es sigma/sqrt(n) * sqrt((N-n)/(N-1))
#(requisitos: nada; ejemplo con los datos de reclamaciones suponiendo una plantilla N = 200 (cambia N))
mu <- 6; sigma <- 2; n <- 25; N_pob <- 200                                  # <- N_pob: tamano de la poblacion del enunciado
de <- sigma / sqrt(n) * sqrt((N_pob - n) / (N_pob - 1))
trunc4(c(desviacion_media = de, P_media_menor_6.3 = pnorm(6.3, mu, de)))

##&Distribucion de la cuasivarianza (chi-cuadrado)----
#@distribucion-cuasivarianza @chi-cuadrado-de-s2 @salarios-variabilidad
#ERRORES POSIBLES: (n-1)S^2/sigma^2 ~ chi2(n-1): usa sigma^2 (1200^2), no sigma; P(S^2 > c) = pchisq((n-1)c/sigma^2, n-1, lower.tail = FALSE)
#(requisitos: nada; ejercicio 3)
n <- 25; sigma <- 1200; c_s2 <- 2500                                        # <- ejercicio 3
chi <- (n - 1) * c_s2 / sigma^2
trunc4(c(chi = chi, P_S2_mayor = pchisq(chi, n - 1, lower.tail = FALSE)))   # 1.0000 (2500 es mucho menor que sigma^2 = 1440000)

##&Distribucion de la proporcion muestral----
#@distribucion-proporcion-muestral @p-hat-normal
#ERRORES POSIBLES: solo para n grande (n > 30); la desviacion es sqrt(p(1-p)/n) con la p de la POBLACION
#(requisitos: nada; ejemplo: moneda equilibrada p = 0.5 y n = 200 (ejercicio 6), probabilidad de que p_hat >= 0.55)
p <- 0.5; n <- 200; c_p <- 0.55                                             # <- p poblacional, n y valor
trunc4(pnorm(c_p, p, sqrt(p * (1 - p) / n), lower.tail = FALSE))

##&Intervalo de confianza para la media----
#@intervalo-de-confianza-para-la-media @ic-media @intervalo-media-poblacional
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Sigma conocida (z) | Sigma desconocida, n grande (z con s) | t con datos sueltos | t con sumas | Comprobacion con t.test
#ERRORES POSIBLES: elige z o t segun sigma conocida y n; bilateral usa alpha/2
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Sigma conocida (z)----
#@ic-media-sigma-conocida @ic-media-160-varianza-100 @ic-95-y-90
#ERRORES POSIBLES: z = qnorm(1 - alpha/2) (bilateral), no qnorm(1 - alpha); con varianza 100 sigma = 10
#(requisitos: nada; ejercicio 7 (95 % y 90 % a la vez))
xm <- 160; sigma <- 10; n <- 144                                            # <- ejercicio 7
conf <- c(0.95, 0.90)                                                       # <- niveles de confianza
alpha <- 1 - conf
z <- qnorm(1 - alpha / 2)
e <- z * sigma / sqrt(n)
trunc4(cbind(conf, inf = xm - e, sup = xm + e, amplitud = 2 * e))           # el del 90 % es mas estrecho (Teoria 6.6)

###&Sigma desconocida, n grande (z con s)----
#@ic-media-n-grande @ic-auditor
#ERRORES POSIBLES: solo si n > 30; si n <= 30 hay que usar t
#(requisitos: nada; auditor (diapositivas))
xm <- 189000; s <- 80000; n <- 50; alpha <- 0.05                             # <- auditor
e <- qnorm(1 - alpha / 2) * s / sqrt(n)
trunc4(c(inf = xm - e, sup = xm + e))

###&t con datos sueltos----
#@ic-media-t-datos @ic-media-ejercicio-5
#ERRORES POSIBLES: grados de libertad n-1; qt(1 - alpha/2, n-1); sd(x) ya es la cuasidesviacion
#(requisitos: nada; ejercicio 5)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)           # <- tus datos
alpha <- 0.05                                                               # <- 1 - confianza
n <- length(x); xm <- mean(x); s <- sd(x)
e <- qt(1 - alpha / 2, n - 1) * s / sqrt(n)
ic_t <- c(xm - e, xm + e); trunc4(ic_t)

###&t con sumas----
#@ic-media-t-sumas @ic-condensadores
#ERRORES POSIBLES: primero media = suma_x/n y s2 = (suma_x2 - n media^2)/(n-1); si el valor de referencia (2.5) cae dentro del IC es compatible con los datos
#(requisitos: nada; condensadores 2a)
n <- 10; suma_x <- 24; suma_x2 <- 57.96; alpha <- 0.05                      # <- condensadores 2a
xm <- suma_x / n; s <- sqrt((suma_x2 - n * xm^2) / (n - 1))
e <- qt(1 - alpha / 2, n - 1) * s / sqrt(n)
trunc4(c(media = xm, s = s, inf = xm - e, sup = xm + e))                     # 2.5 esta dentro => compatible con media 2.5

###&Comprobacion con t.test----
#@ic-media-t-test @t-test-una-muestra-ic
#ERRORES POSIBLES: para el IC usa alternative = "two.sided" (con "less"/"greater" da un intervalo infinito por un lado)
#(requisitos: nada; ejercicio 5)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)
trunc4(t.test(x, alternative = "two.sided", conf.level = 0.95)$conf.int)

##&Tamano muestral necesario----
#@tamano-muestral-necesario @cuantas-observaciones @observaciones-adicionales
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Para la media | Para la proporcion
#ERRORES POSIBLES: redondea siempre hacia arriba; el error E es la mitad de la amplitud del intervalo
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Para la media----
#@tamano-muestral-media @ejercicio-7-error-1-2
#ERRORES POSIBLES: n = (z sigma / E)^2 se redondea SIEMPRE hacia arriba; "adicionales" = n necesario - n que ya tienes
#(requisitos: nada; ejercicio 7, ultimo apartado)
sigma <- 10; E <- 1.2; alpha <- 0.05; n_actual <- 144                        # <- ejercicio 7
n_min <- (qnorm(1 - alpha / 2) * sigma / E)^2                                # 266.77
n_nec <- trunc(n_min) + 1                                                   # hacia arriba (si n_min fuera entero exacto, basta n_min)
# n_nec <- ceiling(n_min)                                                   # comando extra (no visto en clase): igual
trunc4(c(n_min = n_min, n_necesario = n_nec, adicionales = n_nec - n_actual))

###&Para la proporcion----
#@tamano-muestral-proporcion @error-maximo-proporcion
#ERRORES POSIBLES: si no conoces p usa p = 0.5 (el caso peor); n = z^2 p(1-p)/E^2 hacia arriba
#(requisitos: nada; ejemplo generico: error 0.03 al 95 % sin informacion previa)
p0 <- 0.5; E <- 0.03; alpha <- 0.05                                         # <- p estimada (o 0.5), error y alpha
n_min <- qnorm(1 - alpha / 2)^2 * p0 * (1 - p0) / E^2
trunc4(c(n_min = n_min, n_necesario = trunc(n_min) + 1))

##&Intervalo de confianza para la varianza (chi-cuadrado)----
#@intervalo-de-confianza-para-la-varianza @ic-varianza @ic-desviacion-tipica
#ERRORES POSIBLES: el extremo INFERIOR usa el cuantil GRANDE: (n-1)s2/qchisq(1-alpha/2, n-1); el superior (n-1)s2/qchisq(alpha/2, n-1); para sigma haz sqrt de los extremos
#(requisitos: nada; ejercicio 5)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)           # <- tus datos (o pon n y s2 directamente)
alpha <- 0.05
n <- length(x); s2 <- var(x)
ic_var <- c((n - 1) * s2 / qchisq(1 - alpha / 2, n - 1), (n - 1) * s2 / qchisq(alpha / 2, n - 1))
trunc4(c(var_inf = ic_var[1], var_sup = ic_var[2], sd_inf = sqrt(ic_var[1]), sd_sup = sqrt(ic_var[2])))

##&Intervalo de confianza para la proporcion----
#@intervalo-de-confianza-para-la-proporcion @ic-proporcion @ic-p-binomial
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Aproximacion normal (z) | Exacto (Clopper-Pearson con qf)
#ERRORES POSIBLES: z solo con n grande; con n pequeno usa el exacto
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Aproximacion normal (z)----
#@ic-proporcion-z @ic-barrios-a-y-b @ic-fruta-infestada
#ERRORES POSIBLES: solo para n grande; usa p_hat (no p0) dentro de la raiz; los extremos deben quedar entre 0 y 1
#(requisitos: nada; ejercicio 4b y barrios A y B (diapositivas), los tres a la vez)
p_hat <- c(fruta = 27 / 150, A = 0.43, B = 0.42)                            # <- proporciones muestrales
n <- c(150, 500, 300)                                                       # <- tamanos
alpha <- 0.05
e <- qnorm(1 - alpha / 2) * sqrt(p_hat * (1 - p_hat) / n)
trunc4(cbind(p_hat, inf = p_hat - e, sup = p_hat + e))                      # A [0.3866, 0.4733] ; B [0.3641, 0.4758]

###&Exacto (Clopper-Pearson con qf)----
#@ic-proporcion-exacto @ic-exacto-15-de-20 @clopper-pearson
#ERRORES POSIBLES: F_inf lleva gl (2(n-x+1), 2x) y F_sup (2(x+1), 2(n-x)): no los cambies de orden; si x = 0 el extremo inferior es 0 y si x = n el superior es 1; para n pequeno es mejor que la z
#(requisitos: nada; moneda 15 caras de 20)
x_p <- 15; n_p <- 20; conf <- 0.95                                          # <- exitos, n, confianza
a2 <- (1 - conf) / 2
F_inf <- qf(1 - a2, 2 * (n_p - x_p + 1), 2 * x_p)
F_sup <- qf(1 - a2, 2 * (x_p + 1), 2 * (n_p - x_p))
ic_exacto <- c(x_p / (x_p + (n_p - x_p + 1) * F_inf), (x_p + 1) * F_sup / (n_p - x_p + (x_p + 1) * F_sup))
trunc4(ic_exacto)                                                           # [0.5089, 0.9134]: todo a la derecha de 0.5 => p > 0.5

##&Intervalo de confianza para la diferencia de medias----
#@intervalo-de-confianza-diferencia-de-medias @ic-mu1-menos-mu2 @ic-dos-medias
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Sigmas conocidas (z) | Muestras grandes (z con s) | Varianzas iguales (sp) | Varianzas distintas (Welch) | Emparejadas (antes / despues) | Comprobacion con t.test
#ERRORES POSIBLES: elige el caso (sigmas conocidas, grandes, sp, Welch, emparejadas); el orden x1 - x2 fija el signo
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Sigmas conocidas (z)----
#@ic-diferencia-sigmas-conocidas @ic-dif-z-sigma
#ERRORES POSIBLES: dentro de la raiz van las VARIANZAS sigma1^2/n1 + sigma2^2/n2; el signo del IC depende del orden (x1 - x2)
#(requisitos: nada; ejemplo con el resumen de Alicante / Malaga tratando las desviaciones como sigmas conocidas: cambia por las de tu enunciado)
m1 <- 17.5; sigma1 <- sqrt(12.3); n1 <- 6                                   # <- media, sigma y n de la poblacion 1
m2 <- 17;   sigma2 <- sqrt(16.4); n2 <- 6                                   # <- de la poblacion 2
alpha <- 0.05
e <- qnorm(1 - alpha / 2) * sqrt(sigma1^2 / n1 + sigma2^2 / n2)
trunc4(c(inf = m1 - m2 - e, sup = m1 - m2 + e))

###&Muestras grandes (z con s)----
#@ic-diferencia-muestras-grandes @ic-dif-z-s
#ERRORES POSIBLES: solo si n1 + n2 > 30 y n1 parecido a n2; si no, usa sp o Welch con t
#(requisitos: nada; mismo resumen que arriba (cambia por el de tu enunciado))
m1 <- 17.5; s1 <- sqrt(12.3); n1 <- 6                                       # <- resumen muestra 1
m2 <- 17;   s2 <- sqrt(16.4); n2 <- 6                                       # <- resumen muestra 2
alpha <- 0.05
e <- qnorm(1 - alpha / 2) * sqrt(s1^2 / n1 + s2^2 / n2)
trunc4(c(inf = m1 - m2 - e, sup = m1 - m2 + e))

###&Varianzas iguales (sp)----
#@ic-diferencia-sp @ic-ruta-a-b @ic-temperatura-ninos
#ERRORES POSIBLES: sp2 = ((n1-1)s1^2 + (n2-1)s2^2)/(n1+n2-2): los DOS con (n-1) (tema6.R tenia (n2-2) por error); t con n1+n2-2 gl
#(requisitos: nada; ruta A/B 95 % y temperaturas de los 7 ninos 90 % (despues - antes))
ic_sp <- function(x1, x2, conf) {
  n1 <- length(x1); n2 <- length(x2); alpha <- 1 - conf
  sp <- sqrt(((n1 - 1) * var(x1) + (n2 - 1) * var(x2)) / (n1 + n2 - 2))
  e <- qt(1 - alpha / 2, n1 + n2 - 2) * sp * sqrt(1 / n1 + 1 / n2)
  c(sp = sp, inf = mean(x1) - mean(x2) - e, sup = mean(x1) - mean(x2) + e)
}
a <- c(29.5, 31.3, 28.5, 29.1, 30.9); b <- c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3)   # <- ruta A / ruta B
trunc4(ic_sp(a, b, 0.95))
antes <- c(39.3, 39.7, 39.9, 40, 38.9, 39.7, 39.3)                          # <- ninos: temperatura antes
despues <- c(38.1, 38, 38.3, 37.9, 38.7, 38.3, 37)                          # <- despues
trunc4(ic_sp(despues, antes, 0.90))     # [-1.9429, -1.0570] (diapositiva: [-1.9408, -1.0591], ver Teoria 6.13). No contiene 0 => baja la fiebre

###&Varianzas distintas (Welch)----
#@ic-diferencia-welch @ic-welch-f-grados
#ERRORES POSIBLES: f de las diapositivas = (...)^2/((s1^2/n1)^2/(n1+1) + (s2^2/n2)^2/(n2+1)) - 2; t.test usa otra version (con n-1) y sale algo distinto
#(requisitos: nada; ruta A / ruta B)
x1 <- c(29.5, 31.3, 28.5, 29.1, 30.9); x2 <- c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3)   # <- tus datos
alpha <- 0.05
n1 <- length(x1); n2 <- length(x2); v1 <- var(x1) / n1; v2 <- var(x2) / n2
f <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2                    # Welch (formula de clase)
e <- qt(1 - alpha / 2, f) * sqrt(v1 + v2)
trunc4(c(f = f, inf = mean(x1) - mean(x2) - e, sup = mean(x1) - mean(x2) + e))

###&Emparejadas (antes / despues)----
#@ic-diferencia-emparejadas @ic-datos-apareados
#ERRORES POSIBLES: solo si cada dato de x1 va con su pareja en x2 (mismo nino); se trabaja con d = x1 - x2 y t con n-1 gl
#(requisitos: nada; ninos antes / despues: alternativa si se consideran emparejados)
antes <- c(39.3, 39.7, 39.9, 40, 38.9, 39.7, 39.3); despues <- c(38.1, 38, 38.3, 37.9, 38.7, 38.3, 37)   # <- tus datos
alpha <- 0.10
d <- despues - antes; n <- length(d)
e <- qt(1 - alpha / 2, n - 1) * sd(d) / sqrt(n)
trunc4(c(inf = mean(d) - e, sup = mean(d) + e))
trunc4(t.test(despues, antes, paired = TRUE, conf.level = 0.90)$conf.int)    # comprobacion

###&Comprobacion con t.test----
#@ic-diferencia-t-test @t-test-dos-muestras-ic
#ERRORES POSIBLES: var.equal = TRUE es sp; var.equal = FALSE (por defecto) es Welch; para el IC alternative = "two.sided"
#(requisitos: nada; ruta A / ruta B y ninos)
a <- c(29.5, 31.3, 28.5, 29.1, 30.9); b <- c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3)
trunc4(t.test(a, b, alternative = "two.sided", var.equal = TRUE, conf.level = 0.95)$conf.int)
trunc4(t.test(c(38.1, 38, 38.3, 37.9, 38.7, 38.3, 37), c(39.3, 39.7, 39.9, 40, 38.9, 39.7, 39.3), var.equal = TRUE, conf.level = 0.90)$conf.int)

##&Intervalo de confianza para el cociente de varianzas (F)----
#@intervalo-de-confianza-cociente-de-varianzas @ic-sigma1-entre-sigma2 @ic-f-snedecor
#ERRORES POSIBLES: extremo inferior (s1^2/s2^2)/qf(1-alpha/2, n1-1, n2-1), superior (s1^2/s2^2)/qf(alpha/2, n1-1, n2-1); el orden de los gl importa; si contiene 1 => varianzas compatibles
#(requisitos: nada; fertilizante con hierro (1) / sin hierro (2))
x1 <- c(5.9, 6.6, 6.1, 6.5, 7, 6.6, 6.1, 6.1, 6, 6.3, 6.2, 5.9)            # <- muestra 1
x2 <- c(6, 5.7, 5.4, 5.4, 6, 5.7, 6.4, 6.5, 6.3, 6, 5.9, 6.3, 5.8)         # <- muestra 2
alpha <- 0.05
n1 <- length(x1); n2 <- length(x2); cociente <- var(x1) / var(x2)
trunc4(c(cociente = cociente, inf = cociente / qf(1 - alpha / 2, n1 - 1, n2 - 1), sup = cociente / qf(alpha / 2, n1 - 1, n2 - 1)))

##&Intervalo de confianza para la diferencia de proporciones----
#@intervalo-de-confianza-diferencia-de-proporciones @ic-p1-menos-p2
#ERRORES POSIBLES: muestras grandes; varianza p1(1-p1)/n1 + p2(1-p2)/n2; si el IC contiene 0 no hay diferencia significativa
#(requisitos: nada; barrios A y B)
p1 <- 0.43; n1 <- 500; p2 <- 0.42; n2 <- 300; alpha <- 0.05                 # <- barrios A y B
e <- qnorm(1 - alpha / 2) * sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
trunc4(c(inf = p1 - p2 - e, sup = p1 - p2 + e))                             # contiene 0 => no hay diferencia entre barrios

##&Contraste para la media----
#@contraste-para-la-media @test-media @hipotesis-sobre-mu
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Sigma conocida (z) | Sigma desconocida, n grande (z con s) | t con datos sueltos | t con sumas | Unilaterales (mayor / menor) | Comprobacion con t.test
#ERRORES POSIBLES: H1 decide bilateral o unilateral; z con sigma conocida o n > 30, t con n <= 30
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Sigma conocida (z)----
#@contraste-media-sigma-conocida @contraste-mu-50 @z-1-8
#ERRORES POSIBLES: bilateral: |z| > qnorm(1-alpha/2) y p-valor = 2*P(Z > |z|) (no olvides el 2)
#(requisitos: nada; contraste H0: mu = 50 (diapositivas))
xm <- 53; mu0 <- 50; sigma <- 10; n <- 36; alpha <- 0.05                     # <- datos
z <- (xm - mu0) / (sigma / sqrt(n))
z_crit <- qnorm(1 - alpha / 2)
p_valor <- 2 * pnorm(abs(z), lower.tail = FALSE)
trunc4(c(z = z, z_critico = z_crit, p_valor = p_valor))
abs(z) > z_crit      # FALSE => no se rechaza H0: no hay evidencia de que mu sea distinta de 50
p_valor < alpha      # FALSE => misma conclusion por p-valor

###&Sigma desconocida, n grande (z con s)----
#@contraste-media-n-grande @contraste-auditor
#ERRORES POSIBLES: con n > 30 se usa s en lugar de sigma y la normal; con n <= 30 seria t
#(requisitos: nada; auditor (diapositivas), H0: mu = 150000)
xm <- 189000; mu0 <- 150000; s <- 80000; n <- 50; alpha <- 0.05             # <- datos
z <- (xm - mu0) / (s / sqrt(n))
p_valor <- 2 * pnorm(abs(z), lower.tail = FALSE)
trunc4(c(z = z, z_critico = qnorm(1 - alpha / 2), p_valor = p_valor))
abs(z) > qnorm(1 - alpha / 2)    # TRUE => se rechaza H0: la media de las cuentas no es 150000

###&t con datos sueltos----
#@contraste-media-t-datos @contraste-media-no-es-2
#ERRORES POSIBLES: "la media NO es 2" es la H1 (bilateral): H0: mu = 2; p-valor = 2*P(T > |t|) con n-1 gl
#(requisitos: nada; ejercicio 8)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)           # <- tus datos
mu0 <- 2; alpha <- 0.05                                                     # <- valor de H0 y alpha
n <- length(x); t_est <- (mean(x) - mu0) / (sd(x) / sqrt(n))
t_crit <- qt(1 - alpha / 2, n - 1)
p_valor <- 2 * pt(abs(t_est), n - 1, lower.tail = FALSE)
trunc4(c(t = t_est, t_critico = t_crit, p_valor = p_valor))
p_valor < alpha      # TRUE => se rechaza H0: hay evidencia de que la media no es 2 (es mayor: 2.8048)

###&t con sumas----
#@contraste-media-t-sumas @contraste-condensadores-2-5
#ERRORES POSIBLES: "90 % de confianza" => alpha = 0.10 y bilateral usa qt(0.95, n-1)
#(requisitos: nada; condensadores 2b)
n <- 10; suma_x <- 24; suma_x2 <- 57.96; mu0 <- 2.5; alpha <- 0.10           # <- condensadores 2b
xm <- suma_x / n; s <- sqrt((suma_x2 - n * xm^2) / (n - 1))
t_est <- (xm - mu0) / (s / sqrt(n))
p_valor <- 2 * pt(abs(t_est), n - 1, lower.tail = FALSE)
trunc4(c(t = t_est, t_critico = qt(1 - alpha / 2, n - 1), p_valor = p_valor))
abs(t_est) > qt(1 - alpha / 2, n - 1)   # FALSE => no se rechaza H0: puede seguir siendo 2.5

###&Unilaterales (mayor / menor)----
#@contraste-media-unilateral @mu-mayor-que @mu-menor-que
#ERRORES POSIBLES: unilateral usa alpha entero (qnorm(1-alpha) o qt(1-alpha, n-1)); H1 lleva el signo estricto (> o <) y es lo que quieres probar
#(requisitos: nada; ejemplo con los datos del ejercicio 8: H1: mu > 2 y H1: mu < 2)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)
mu0 <- 2; alpha <- 0.05; n <- length(x)
t_est <- (mean(x) - mu0) / (sd(x) / sqrt(n))
trunc4(c(t = t_est, crit_mayor = qt(1 - alpha, n - 1), p_mayor = pt(t_est, n - 1, lower.tail = FALSE),   # H1: mu > mu0 (rechazo si t > crit)
         crit_menor = -qt(1 - alpha, n - 1), p_menor = pt(t_est, n - 1)))                                 # H1: mu < mu0 (rechazo si t < -crit)
# Con sigma conocida: lo mismo con pnorm/qnorm y z = (xm - mu0)/(sigma/sqrt(n))

###&Comprobacion con t.test----
#@contraste-media-t-test @t-test-mu
#ERRORES POSIBLES: mu = valor de H0; alternative = "two.sided" / "greater" / "less" segun H1
#(requisitos: nada; ejercicio 8)
x <- c(2.2, 2.66, 2.74, 3.41, 2.46, 2.96, 3.34, 2.16, 2.46, 2.71, 2.04, 3.74, 3.24, 3.92, 2.38,
       2.82, 2.2, 2.42, 2.82, 2.84, 4.22, 3.64, 1.77, 3.44, 1.53)
res <- t.test(x, mu = 2, alternative = "two.sided", conf.level = 0.95)
trunc4(c(t = unname(res$statistic), gl = unname(res$parameter), p_valor = res$p.value))

##&Errores de tipo I y II, potencia y p-valor----
#@errores-tipo-uno-y-dos @potencia-del-contraste @region-critica-binomial
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Error tipo I con binomial (region critica) | Error tipo II y potencia (media, z)
#ERRORES POSIBLES: alpha se calcula bajo H0 y beta bajo la media verdadera (H1)
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Error tipo I con binomial (region critica)----
#@error-tipo-uno-binomial @menos-hombres-que-mujeres
#ERRORES POSIBLES: alpha = P(rechazar H0 | H0 cierta): la region critica es el MAYOR c con P(X <= c) <= alpha (no el primero que pasa de alpha)
#(requisitos: nada; ejemplo de las diapositivas: H0: p = 0.5, H1: p < 0.5, 10 personas)
n <- 10; p0 <- 0.5; alpha <- 0.05                                           # <- datos
trunc4(c(P_X_menor_igual_2 = pbinom(2, n, p0), P_X_menor_igual_1 = pbinom(1, n, p0)))   # 0.0546 > 0.05 ; 0.0107 < 0.05
c_crit <- qbinom(alpha, n, p0); if (pbinom(c_crit, n, p0) > alpha) c_crit <- c_crit - 1
c_crit               # 1 => se rechaza H0 solo si hay 0 o 1 hombres

###&Error tipo II y potencia (media, z)----
#@error-tipo-dos-beta @potencia-uno-menos-beta
#ERRORES POSIBLES: beta se calcula con la media VERDADERA (mu1), no con mu0: P(no rechazar | mu = mu1); potencia = 1 - beta
#(requisitos: nada; contraste mu = 50 (sigma 10, n 36), suponiendo que la media real fuese mu1 = 53)
mu0 <- 50; mu1 <- 53; sigma <- 10; n <- 36; alpha <- 0.05                    # <- datos (mu1 = media real supuesta)
de <- sigma / sqrt(n); z <- qnorm(1 - alpha / 2)
beta <- pnorm(mu0 + z * de, mu1, de) - pnorm(mu0 - z * de, mu1, de)          # bilateral: region de aceptacion [mu0 - z de, mu0 + z de]
trunc4(c(alpha = alpha, beta = beta, potencia = 1 - beta))

##&Contraste para la varianza (chi-cuadrado)----
#@contraste-para-la-varianza @test-varianza @varianza-ha-aumentado
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Unilateral derecha (ha aumentado) | Bilateral e izquierda
#ERRORES POSIBLES: sigma0^2 es la varianza de H0 (desviacion al cuadrado); el lado de H1 fija la cola
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Unilateral derecha (ha aumentado)----
#@contraste-varianza-mayor @condensadores-varianza
#ERRORES POSIBLES: sigma0^2 = 0.1^2 = 0.01 (la desviacion al cuadrado); "98 %" => alpha = 0.02; critico qchisq(alpha, n-1, lower.tail = FALSE)
#(requisitos: nada; condensadores 2c: H0: sigma^2 <= 0.01, H1: sigma^2 > 0.01)
n <- 10; s2 <- (57.96 - 10 * 2.4^2) / 9; sigma0 <- 0.1; alpha <- 0.02        # <- condensadores 2c
chi <- (n - 1) * s2 / sigma0^2
chi_crit <- qchisq(alpha, n - 1, lower.tail = FALSE)
p_valor <- pchisq(chi, n - 1, lower.tail = FALSE)
trunc4(c(s2 = s2, chi = chi, chi_critico = chi_crit, p_valor = p_valor))
chi > chi_crit       # TRUE => se rechaza H0: la varianza ha aumentado

###&Bilateral e izquierda----
#@contraste-varianza-bilateral @contraste-varianza-menor
#ERRORES POSIBLES: bilateral: rechazo si chi < qchisq(alpha/2, n-1) o chi > qchisq(1-alpha/2, n-1); p-valor = 2 * min(cola izquierda, cola derecha)
#(requisitos: nada; mismos datos de condensadores con H1: sigma^2 distinta de 0.01 y H1: sigma^2 < 0.01)
n <- 10; s2 <- 0.04; sigma0 <- 0.1; alpha <- 0.02                           # <- datos
chi <- (n - 1) * s2 / sigma0^2
trunc4(c(chi = chi, crit_inf = qchisq(alpha / 2, n - 1), crit_sup = qchisq(1 - alpha / 2, n - 1),
         p_bilateral = 2 * min(pchisq(chi, n - 1), pchisq(chi, n - 1, lower.tail = FALSE)),
         crit_menor = qchisq(alpha, n - 1), p_menor = pchisq(chi, n - 1)))

##&Contraste para la proporcion----
#@contraste-para-la-proporcion @test-proporcion @moneda-sesgada
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Exacto binomial (p-valor) | Aproximacion normal (z) | Con IC exacto (qf)
#ERRORES POSIBLES: con n pequeno usa el exacto binomial; P(X >= x) = 1 - pbinom(x - 1, n, p0)
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Exacto binomial (p-valor)----
#@contraste-proporcion-exacto @moneda-15-de-20-p-valor @moneda-110-de-200-exacto
#ERRORES POSIBLES: P(X >= x) = 1 - pbinom(x - 1, n, p0) (ojo al x - 1); bilateral = 2 * la cola del lado del dato
#(requisitos: nada; moneda 15/20 (H1: p > 0.5) y ejercicio 6 (110/200, bilateral, 99 %))
x_p <- 15; n_p <- 20; p0 <- 0.5; alpha <- 0.05                              # <- moneda 15/20
p_valor <- 1 - pbinom(x_p - 1, n_p, p0)                                     # = pbinom(14, 20, 0.5, lower.tail = FALSE)
trunc4(p_valor)                                                             # 0.0206
p_valor < alpha      # TRUE => se rechaza H0: la moneda esta sesgada a favor de cara
x_p <- 110; n_p <- 200; p0 <- 0.5; alpha <- 0.01                             # <- ejercicio 6 (bilateral: "sesgada" = distinta de 0.5)
p_valor <- 2 * pbinom(x_p - 1, n_p, p0, lower.tail = FALSE)
trunc4(p_valor)
p_valor < alpha      # FALSE => no se rechaza H0: no hay evidencia de que la moneda este sesgada

###&Aproximacion normal (z)----
#@contraste-proporcion-z @z-2-5819
#ERRORES POSIBLES: las diapositivas usan p_hat dentro de la raiz (sqrt(p_hat(1-p_hat)/n)); muchos libros usan p0: el resultado cambia un poco; con n pequeno mejor el exacto
#(requisitos: nada; moneda 15/20 (unilateral) y ejercicio 6 (bilateral 99 %))
x_p <- 15; n_p <- 20; p0 <- 0.5; alpha <- 0.05                              # <- moneda 15/20
p_hat <- x_p / n_p
z <- (p_hat - p0) / sqrt(p_hat * (1 - p_hat) / n_p)
trunc4(c(z = z, z_critico = qnorm(1 - alpha), p_valor = pnorm(z, lower.tail = FALSE)))   # 2.5819 > 1.6448 ; p = 0.0049
x_p <- 110; n_p <- 200; p0 <- 0.5; alpha <- 0.01                             # <- ejercicio 6
p_hat <- x_p / n_p
z <- (p_hat - p0) / sqrt(p_hat * (1 - p_hat) / n_p)                          # version diapositivas (p_hat)
z0 <- (p_hat - p0) / sqrt(p0 * (1 - p0) / n_p)                               # version con p0
trunc4(c(z = z, z_con_p0 = z0, z_critico = qnorm(1 - alpha / 2), p_valor = 2 * pnorm(abs(z), lower.tail = FALSE)))
abs(z) > qnorm(1 - alpha / 2)   # FALSE => no se rechaza H0 con 99 %: no hay evidencia de sesgo

###&Con IC exacto (qf)----
#@contraste-proporcion-con-ic @ic-a-la-derecha-de-0-5
#ERRORES POSIBLES: si p0 queda FUERA del IC (1-alpha) se rechaza H0 bilateral; el IC exacto manual esta en 'Intervalo de confianza para la proporcion'
#(requisitos: nada; ejercicio 6 al 99 %)
x_p <- 110; n_p <- 200; conf <- 0.99                                        # <- datos
a2 <- (1 - conf) / 2
F_inf <- qf(1 - a2, 2 * (n_p - x_p + 1), 2 * x_p); F_sup <- qf(1 - a2, 2 * (x_p + 1), 2 * (n_p - x_p))
ic_ex6 <- c(x_p / (x_p + (n_p - x_p + 1) * F_inf), (x_p + 1) * F_sup / (n_p - x_p + (x_p + 1) * F_sup))
trunc4(ic_ex6)       # contiene 0.5 => no se rechaza H0

##&Contraste de igualdad de medias----
#@contraste-igualdad-de-medias @test-dos-medias @mu1-igual-mu2
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Sigmas conocidas (z) | Muestras grandes (z con s) | Varianzas iguales (sp) | Varianzas distintas (Welch) | Emparejadas | Comprobacion con t.test
#ERRORES POSIBLES: comprueba antes si las varianzas son iguales (F) para elegir sp o Welch; d0 = 0 salvo 'aumenta en d0'
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Sigmas conocidas (z)----
#@contraste-dos-medias-sigmas-conocidas @z-dos-medias-sigma
#ERRORES POSIBLES: z = (m1 - m2)/sqrt(sigma1^2/n1 + sigma2^2/n2); bilateral |z| > qnorm(1 - alpha/2)
#(requisitos: nada; resumen de Alicante / Malaga como si las sigmas fueran conocidas (cambia por tu enunciado))
m1 <- 17.5; sigma1 <- sqrt(12.3); n1 <- 6; m2 <- 17; sigma2 <- sqrt(16.4); n2 <- 6; alpha <- 0.05   # <- datos
z <- (m1 - m2) / sqrt(sigma1^2 / n1 + sigma2^2 / n2)
trunc4(c(z = z, crit_bilateral = qnorm(1 - alpha / 2), p_bilateral = 2 * pnorm(abs(z), lower.tail = FALSE),
         crit_mayor = qnorm(1 - alpha), p_mayor = pnorm(z, lower.tail = FALSE), p_menor = pnorm(z)))

###&Muestras grandes (z con s)----
#@contraste-dos-medias-muestras-grandes @z-dos-medias-s
#ERRORES POSIBLES: solo si n1 + n2 > 30 y n1 parecido a n2; con muestras pequenas usa sp o Welch
#(requisitos: nada; mismo resumen (cambia por tu enunciado))
m1 <- 17.5; s1 <- sqrt(12.3); n1 <- 6; m2 <- 17; s2 <- sqrt(16.4); n2 <- 6; alpha <- 0.05           # <- datos
z <- (m1 - m2) / sqrt(s1^2 / n1 + s2^2 / n2)
trunc4(c(z = z, p_bilateral = 2 * pnorm(abs(z), lower.tail = FALSE), p_mayor = pnorm(z, lower.tail = FALSE), p_menor = pnorm(z)))

###&Varianzas iguales (sp)----
#@contraste-dos-medias-sp @ruta-a-mas-rapida @alicante-mas-caliente @hierro-aumenta-produccion @hierro-aumenta-0-5
#ERRORES POSIBLES: t = (m1 - m2 - d0)/(sp sqrt(1/n1 + 1/n2)) con n1+n2-2 gl; d0 = 0 salvo "aumenta en 0.5" (d0 = 0.5); antes conviene comprobar varianzas iguales con F
#(requisitos: nada; ruta A/B, Alicante/Malaga y fertilizante (dos contrastes))
t_sp <- function(x1, x2, d0 = 0) {
  n1 <- length(x1); n2 <- length(x2)
  sp <- sqrt(((n1 - 1) * var(x1) + (n2 - 1) * var(x2)) / (n1 + n2 - 2))
  c(t = (mean(x1) - mean(x2) - d0) / (sp * sqrt(1 / n1 + 1 / n2)), gl = n1 + n2 - 2)
}
alpha <- 0.05
# Ruta A/B: H0: muA >= muB, H1: muA < muB (izquierda)
r <- t_sp(c(29.5, 31.3, 28.5, 29.1, 30.9), c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3))
p_valor <- pt(r["t"], r["gl"]); trunc4(c(r, p_valor = unname(p_valor), t_critico = -qt(1 - alpha, r["gl"])))   # t = -1.2264, gl 9, p = 0.1255 truncado (0.12557; t.test imprime 0.1256)
p_valor < alpha      # FALSE => no se rechaza H0: no hay evidencia de que la ruta A sea mas rapida que la B
# Alicante/Malaga: H0: muA <= muM, H1: muA > muM (derecha)
r <- t_sp(c(14, 16, 18, 21, 22, 14), c(12, 16, 19, 21, 21, 13))
p_valor <- pt(r["t"], r["gl"], lower.tail = FALSE); trunc4(c(r, p_valor = unname(p_valor)))
p_valor < alpha      # FALSE => no hay evidencia de que el agua de Alicante este mas caliente que la de Malaga
# Fertilizante: H0: mu_con <= mu_sin, H1: mu_con > mu_sin
con <- c(5.9, 6.6, 6.1, 6.5, 7, 6.6, 6.1, 6.1, 6, 6.3, 6.2, 5.9); sin <- c(6, 5.7, 5.4, 5.4, 6, 5.7, 6.4, 6.5, 6.3, 6, 5.9, 6.3, 5.8)
r <- t_sp(con, sin)
p_valor <- pt(r["t"], r["gl"], lower.tail = FALSE); trunc4(c(r, p_valor = unname(p_valor)))
p_valor < alpha      # TRUE => se rechaza H0: el hierro aumenta la produccion
# Fertilizante: H0: mu_con - mu_sin <= 0.5, H1: mu_con - mu_sin > 0.5
r <- t_sp(con, sin, d0 = 0.5)
p_valor <- pt(r["t"], r["gl"], lower.tail = FALSE); trunc4(c(r, p_valor = unname(p_valor)))
p_valor < alpha      # FALSE => no hay evidencia de que aumente en 0.5 Tm por parcela

###&Varianzas distintas (Welch)----
#@contraste-dos-medias-welch @t-welch-manual
#ERRORES POSIBLES: gl = f de Welch (formula de clase con n+1 y -2); t.test(var.equal = FALSE) usa la de Satterthwaite (n-1): gl algo distintos
#(requisitos: nada; ruta A/B con H1: muA < muB)
x1 <- c(29.5, 31.3, 28.5, 29.1, 30.9); x2 <- c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3)   # <- tus datos
n1 <- length(x1); n2 <- length(x2); v1 <- var(x1) / n1; v2 <- var(x2) / n2
f <- (v1 + v2)^2 / (v1^2 / (n1 + 1) + v2^2 / (n2 + 1)) - 2
t_w <- (mean(x1) - mean(x2)) / sqrt(v1 + v2)
trunc4(c(t = t_w, f = f, p_menor = pt(t_w, f), p_mayor = pt(t_w, f, lower.tail = FALSE), p_bilateral = 2 * pt(abs(t_w), f, lower.tail = FALSE)))

###&Emparejadas----
#@contraste-dos-medias-emparejadas @t-test-paired
#ERRORES POSIBLES: solo si los datos van por parejas (mismo mes, mismo individuo); es un contraste t de una muestra sobre d = x1 - x2
#(requisitos: nada; Alicante/Malaga tomando cada medicion bimensual como pareja (alternativa))
x1 <- c(14, 16, 18, 21, 22, 14); x2 <- c(12, 16, 19, 21, 21, 13)            # <- tus datos
d <- x1 - x2; n <- length(d)
t_d <- mean(d) / (sd(d) / sqrt(n))
trunc4(c(t = t_d, p_mayor = pt(t_d, n - 1, lower.tail = FALSE)))
trunc4(t.test(x1, x2, paired = TRUE, alternative = "greater")$p.value)       # comprobacion

###&Comprobacion con t.test----
#@contraste-dos-medias-t-test @t-test-less-var-equal
#ERRORES POSIBLES: el orden t.test(x1, x2) fija H1 (alternative "less" => mu1 < mu2); mu = d0 para "aumenta en 0.5"
#(requisitos: nada; ruta A/B y fertilizante)
a <- c(29.5, 31.3, 28.5, 29.1, 30.9); b <- c(29.98, 29.3, 28.42, 34.5, 32.5, 33.3)
res <- t.test(a, b, alternative = "less", var.equal = TRUE, conf.level = 0.95)
trunc4(c(t = unname(res$statistic), gl = unname(res$parameter), p_valor = res$p.value))
con <- c(5.9, 6.6, 6.1, 6.5, 7, 6.6, 6.1, 6.1, 6, 6.3, 6.2, 5.9); sin <- c(6, 5.7, 5.4, 5.4, 6, 5.7, 6.4, 6.5, 6.3, 6, 5.9, 6.3, 5.8)
trunc4(c(p_mejora = t.test(con, sin, alternative = "greater", var.equal = TRUE)$p.value,
         p_mejora_0.5 = t.test(con, sin, mu = 0.5, alternative = "greater", var.equal = TRUE)$p.value))

##&Contraste de igualdad de varianzas (F)----
#@contraste-igualdad-de-varianzas @test-dos-varianzas @cuadruplica-la-varianza
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Bilateral (sigma1 = sigma2) | Con cociente r (sigma1^2 = r sigma2^2)
#ERRORES POSIBLES: F = s1^2/s2^2 con (n1-1, n2-1) gl en ese orden
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Bilateral (sigma1 = sigma2)----
#@contraste-varianzas-bilateral @f-alicante-malaga
#ERRORES POSIBLES: F = s1^2/s2^2 con (n1-1, n2-1) gl; rechazo si F < qf(alpha/2, ...) o F > qf(1-alpha/2, ...)
#(requisitos: nada; Alicante / Malaga (paso previo para usar sp))
x1 <- c(14, 16, 18, 21, 22, 14); x2 <- c(12, 16, 19, 21, 21, 13); alpha <- 0.05   # <- tus datos
n1 <- length(x1); n2 <- length(x2); F_est <- var(x1) / var(x2)
f_inf <- qf(alpha / 2, n1 - 1, n2 - 1); f_sup <- qf(1 - alpha / 2, n1 - 1, n2 - 1)
p_valor <- 2 * min(pf(F_est, n1 - 1, n2 - 1), pf(F_est, n1 - 1, n2 - 1, lower.tail = FALSE))
trunc4(c(F = F_est, crit_inf = f_inf, crit_sup = f_sup, p_valor = p_valor))
F_est < f_inf | F_est > f_sup    # FALSE => no se rechaza H0: varianzas iguales (se puede usar sp)
trunc4(var.test(x1, x2)$p.value) # comando extra (no visto en clase): mismo p-valor

###&Con cociente r (sigma1^2 = r sigma2^2)----
#@contraste-varianzas-cociente @hierro-cuadruplica-varianza
#ERRORES POSIBLES: bajo H0 sigma1^2/sigma2^2 = r, el estadistico es (s1^2/s2^2)/r; "cuadruplica" => r = 4; mira que lado es H1
#(requisitos: nada; fertilizante: H0: sigma_con^2 <= 4 sigma_sin^2, H1: sigma_con^2 > 4 sigma_sin^2)
x1 <- c(5.9, 6.6, 6.1, 6.5, 7, 6.6, 6.1, 6.1, 6, 6.3, 6.2, 5.9)            # <- con hierro
x2 <- c(6, 5.7, 5.4, 5.4, 6, 5.7, 6.4, 6.5, 6.3, 6, 5.9, 6.3, 5.8)         # <- sin hierro
r_H0 <- 4; alpha <- 0.05                                                    # <- cociente de H0
n1 <- length(x1); n2 <- length(x2); F_est <- (var(x1) / var(x2)) / r_H0
trunc4(c(cociente_muestral = var(x1) / var(x2), F = F_est, crit_mayor = qf(1 - alpha, n1 - 1, n2 - 1),
         p_mayor = pf(F_est, n1 - 1, n2 - 1, lower.tail = FALSE),
         p_bilateral = 2 * min(pf(F_est, n1 - 1, n2 - 1), pf(F_est, n1 - 1, n2 - 1, lower.tail = FALSE))))
F_est > qf(1 - alpha, n1 - 1, n2 - 1)   # FALSE => no hay evidencia de que el hierro cuadruplique la varianza (el cociente muestral es 0.89)
trunc4(var.test(x1, x2, ratio = 4, alternative = "greater")$p.value)   # comando extra (no visto en clase)

##&Contraste de igualdad de proporciones----
#@contraste-igualdad-de-proporciones @test-dos-proporciones @p1-igual-p2
#ERRORES POSIBLES: bilateral: |E| > qnorm(1 - alpha/2) (la diapositiva pone "|E| > -z alpha": errata); unilateral E > qnorm(1-alpha) o E < -qnorm(1-alpha)
#(requisitos: nada; barrios A y B: H0: pA = pB)
p1 <- 0.43; n1 <- 500; p2 <- 0.42; n2 <- 300; alpha <- 0.05                 # <- datos
E <- (p1 - p2) / sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
trunc4(c(E = E, z_critico = qnorm(1 - alpha / 2), p_valor = 2 * pnorm(abs(E), lower.tail = FALSE)))
abs(E) > qnorm(1 - alpha / 2)    # FALSE => no hay evidencia de que el candidato tenga distinto apoyo en A y en B
# prop.test(c(215, 126), c(500, 300), correct = FALSE)   # comando extra (no visto en clase): usa p combinada, E algo distinto

##&Bondad de ajuste (chi-cuadrado)----
#@bondad-ajuste-tema6 @ajuste-de-distribucion @chi-cuadrado-ajuste
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Poisson | Binomial | Normal con datos en intervalos
#ERRORES POSIBLES: agrupa clases con ei < 5 y cuenta k despues; gl = k - m - 1
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Poisson----
#@bondad-poisson @contador-geiger
#ERRORES POSIBLES: la ultima clase ("6 o mas") es 1 - ppois(5, lambda); agrupa clases con ei < 5; gl = k - m - 1 con m = 1 (lambda estimada) y k contado DESPUES de agrupar
#(requisitos: nada; contador Geiger (diapositivas y tema6.R))
xi <- c(0, 1, 2, 3, 4, 5, 6); oi <- c(200, 220, 150, 68, 25, 10, 4)       # <- datos (ultimo = "6 o mas")
alpha <- 0.05
n <- sum(oi); lambda <- sum(xi * oi) / n                                    # 898/677
pi <- dpois(xi, lambda); pi[7] <- 1 - ppois(5, lambda)                      # P(X >= 6)
ei <- n * pi; trunc4(ei)                                                    # la ultima < 5 => agrupar las dos ultimas
oi[6] <- oi[6] + oi[7]; oi <- head(oi, -1)
ei[6] <- ei[6] + ei[7]; ei <- head(ei, -1)
k <- length(oi); m <- 1; g <- k - m - 1
chi <- sum(oi^2 / ei) - n
trunc4(c(lambda = lambda, chi = chi, gl = g, chi_critico = qchisq(alpha, g, lower.tail = FALSE), p_valor = pchisq(chi, g, lower.tail = FALSE)))
chi < qchisq(alpha, g, lower.tail = FALSE)   # TRUE => no se rechaza H0: se ajusta a una Poisson

###&Binomial----
#@bondad-binomial @lotes-b-4-0-1
#ERRORES POSIBLES: p estimada = sum(xi oi)/(N n) => m = 1 (si p te la dan fija, m = 0 y g = k - 1); ei < 5 hay que agruparlos (aqui las 3 ultimas)
#(requisitos: nada; lotes de 4 unidades: ajuste a B(4, 0.1))
xi <- c(0, 1, 2, 3, 4); oi <- c(68, 25, 6, 1, 0); N_bin <- 4; alpha <- 0.05 # <- datos
n <- sum(oi); p_est <- sum(xi * oi) / (N_bin * n)                           # 0.1
pi <- dbinom(xi, N_bin, p_est); ei <- n * pi; trunc4(ei)                    # 65.61 29.16 4.86 0.36 0.01
oi <- c(oi[1], oi[2], sum(oi[3:5])); ei <- c(ei[1], ei[2], sum(ei[3:5]))     # agrupa "2 o mas" (5.23 >= 5)
k <- length(oi); m <- 1; g <- k - m - 1
chi <- sum(oi^2 / ei) - n
trunc4(c(p = p_est, chi = chi, gl = g, chi_critico = qchisq(alpha, g, lower.tail = FALSE), p_valor = pchisq(chi, g, lower.tail = FALSE)))
chi < qchisq(alpha, g, lower.tail = FALSE)   # TRUE => no se rechaza H0: se ajusta a B(4, 0.1)
trunc4(c(gl_si_p_dada = k - 1, critico_si_p_dada = qchisq(alpha, k - 1, lower.tail = FALSE)))   # variante m = 0 (misma conclusion)

###&Normal con datos en intervalos----
#@bondad-normal-intervalos @calificaciones-normalidad
#ERRORES POSIBLES: estima mu y sigma con marcas de clase (m = 2); el primer intervalo va desde -Inf y el ultimo hasta +Inf (si no, las pi no suman 1); minimo 5 clases
#(requisitos: nada; ejercicio 9 (calificaciones))
L_inf <- c(0, 10, 20, 30, 40, 50, 60, 70, 80, 90); L_sup <- L_inf + 10      # <- intervalos
oi <- c(2, 30, 80, 145, 250, 245, 140, 75, 28, 5); alpha <- 0.05            # <- frecuencias
xi_int <- (L_inf + L_sup) / 2; n <- sum(oi)
mu_est <- sum(xi_int * oi) / n
s_est <- sqrt(sum(oi * (xi_int - mu_est)^2) / (n - 1))
pi <- pnorm(L_sup, mu_est, s_est) - pnorm(L_inf, mu_est, s_est)
pi[1] <- pnorm(L_sup[1], mu_est, s_est)                                     # (-Inf, 10]
pi[length(pi)] <- pnorm(L_inf[length(pi)], mu_est, s_est, lower.tail = FALSE)  # (90, +Inf)
ei <- n * pi; trunc4(ei)                                                    # todas >= 5 => no hay que agrupar
k <- length(oi); m <- 2; g <- k - m - 1
chi <- sum(oi^2 / ei) - n
trunc4(c(media = mu_est, s = s_est, chi = chi, gl = g, chi_critico = qchisq(alpha, g, lower.tail = FALSE), p_valor = pchisq(chi, g, lower.tail = FALSE)))
chi < qchisq(alpha, g, lower.tail = FALSE)   # resultado logico: TRUE => no se rechaza normalidad ; FALSE => no son normales

##&Independencia en tablas de contingencia (chi-cuadrado)----
#@independencia-tabla-contingencia @contraste-independencia @roya-sarna @deporte-depresion
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Esperados eij y estadistico | Comprobacion con chisq.test
#ERRORES POSIBLES: eij = total fila * total columna / n; gl = (k-1)(m-1)
#(requisitos: nada; cada forma de abajo lleva sus propios datos y se ejecuta suelta)

###&Esperados eij y estadistico----
#@esperados-eij @margin-table-esperados
#ERRORES POSIBLES: eij = (total fila i)(total columna j)/n; comprueba eij >= 5; gl = (k-1)(m-1) con k filas y m columnas
#(requisitos: nada; roya-sarna (diapositivas) y deporte-depresion)
esperados_ij <- function(x) {
  res <- matrix(rep(0, length(x)), ncol = ncol(x))
  for (i in 1:nrow(x)) for (j in 1:ncol(x)) res[i, j] <- margin.table(x, 1)[i] * margin.table(x, 2)[j] / sum(x)
  res
}
alpha <- 0.05
datos <- matrix(c(198, 28, 62, 39, 6, 12, 105, 15, 35), nrow = 3, byrow = TRUE)   # <- roya-sarna
tabla <- as.table(datos); n <- sum(tabla)
eij <- esperados_ij(tabla); trunc4(eij)
chi <- sum(datos^2 / eij) - n
gl <- (nrow(datos) - 1) * (ncol(datos) - 1)
trunc4(c(chi = chi, gl = gl, chi_critico = qchisq(alpha, gl, lower.tail = FALSE), p_valor = pchisq(chi, gl, lower.tail = FALSE)))
chi < qchisq(alpha, gl, lower.tail = FALSE)  # TRUE => no se rechaza H0: las enfermedades son independientes
datos <- matrix(c(20, 0, 25, 5, 25, 25), nrow = 3, byrow = TRUE)             # <- deporte-depresion
tabla <- as.table(datos); n <- sum(tabla)
eij <- esperados_ij(tabla); trunc4(eij)                                     # minimo 6 >= 5: vale
chi <- sum(datos^2 / eij) - n
gl <- (nrow(datos) - 1) * (ncol(datos) - 1)
trunc4(c(chi = chi, gl = gl, chi_critico = qchisq(alpha, gl, lower.tail = FALSE), p_valor = pchisq(chi, gl, lower.tail = FALSE)))
chi < qchisq(alpha, gl, lower.tail = FALSE)  # FALSE => se rechaza H0: la actividad deportiva y la depresion son dependientes

###&Comprobacion con chisq.test----
#@chisq-test-comprobacion @chi-cuadrado-con-r
#ERRORES POSIBLES: en tablas 2x2 chisq.test aplica correccion de Yates salvo correct = FALSE; con eij < 5 avisa
#(requisitos: nada; roya-sarna y deporte-depresion)
trunc4(chisq.test(matrix(c(198, 28, 62, 39, 6, 12, 105, 15, 35), nrow = 3, byrow = TRUE), correct = FALSE)$statistic)   # comando extra (no visto en clase)
trunc4(chisq.test(matrix(c(20, 0, 25, 5, 25, 25), nrow = 3, byrow = TRUE), correct = FALSE)$statistic)               # comando extra (no visto en clase)

#&Tema 6 Teoria ----
#>> =====================================================================================================
#>> TEMA 6 - TEORIA (SOLO TEXTO, NADA SE EJECUTA): definiciones, interpretacion, verdadero/falso, como razonar y concluir
#>> COMO BUSCAR: Cmd+F con  arroba + teoria-...  o con el nombre (p-valor, error de tipo II, nivel de confianza) o con  #&  para ver SOLO los titulos.
#>> Las formulas para hacer a papel estan en  #&Tema 6 Formulas  (F6.1, F6.2 ...).

##&6.1 Poblacion, muestra, muestreo e inferencia----
#@teoria-poblacion-muestra-t6 @teoria-muestreo-aleatorio-simple @teoria-tecnicas-de-muestreo
#ERRORES POSIBLES: confundir N (poblacion, puede ser infinito) con n (muestra); el M.A.S. del curso es CON reemplazamiento
#(requisitos: nada, solo texto)
# Se usa una muestra (n < N) porque examinar toda la poblacion es caro, destructivo o imposible (N infinito).
# MUESTRA de tamano n: vector (X1, ..., Xn) de elementos de la poblacion, con una probabilidad de ser seleccionado.
# INFERENCIA ESTADISTICA: metodos para elegir la muestra y para sacar conclusiones sobre la poblacion. Dos objetivos:
#   - ESTIMAR (un valor o un intervalo para mu, sigma^2, p ...)   - CONTRASTAR hipotesis (decidir si una afirmacion es falsa o no).
# MUESTREO ALEATORIO SIMPLE (M.A.S.): todos los elementos tienen la misma probabilidad de salir y se hace con reemplazamiento.
# Otras tecnicas: ESTRATIFICADO (poblacion no homogenea, se toma de cada estrato segun su tamano Ni y variabilidad),
#   POR CONGLOMERADOS (se eligen grupos enteros, p.ej. clases de un colegio), SISTEMATICO (regla fija: cada k-esimo elemento).
#   En todas hay que conocer la probabilidad de que un elemento entre en la muestra.

##&6.2 Estadisticos y estimadores: insesgado y de varianza minima----
#@teoria-estadistico-estimador @teoria-insesgado @teoria-varianza-minima
#ERRORES POSIBLES: decir que s_n^2 (entre n) es el estimador insesgado de sigma^2: el insesgado es la CUASIvarianza S^2 (entre n-1)
#(requisitos: nada, solo texto)
# ESTADISTICO: funcion de la muestra que da un numero; es a su vez una variable aleatoria (cambia con la muestra) y tiene distribucion.
# ESTIMADOR: estadistico que se usa para aproximar un parametro theta de la poblacion.
# Buenas propiedades: INSESGADO (centrado): E(estimador) = theta ;  VARIANZA MINIMA: entre los insesgados, el de menor varianza (mas preciso).
# Estimadores puntuales insesgados y de varianza minima:  mu -> X barra ;  sigma^2 -> S^2 (cuasivarianza) ;  p -> p_hat (proporcion muestral).
# La estimacion por INTERVALOS es mas informativa que la puntual porque indica el posible error.

##&6.3 Distribuciones muestrales: cuando normal, cuando t, cuando chi-cuadrado----
#@teoria-distribuciones-muestrales @teoria-cuando-usar-t @teoria-cuando-usar-chi
#ERRORES POSIBLES: usar la normal con s y n pequeno (hay que usar t); usar sigma en lugar de sigma/sqrt(n) para la media
#(requisitos: nada, solo texto)
# X barra con sigma CONOCIDA: normal N(mu, sigma/sqrt(n)) (exacta si la poblacion es normal).
# X barra con sigma DESCONOCIDA: (X barra - mu)/(S/sqrt(n)) sigue t de Student con n-1 gl. Si n >= 30 se aproxima por N(mu, S/sqrt(n)).
# Poblacion FINITA y sin reemplazamiento: se multiplica la desviacion por el factor sqrt((N-n)/(N-1)).
# S^2: (n-1)S^2/sigma^2 sigue chi-cuadrado con n-1 gl (poblacion normal).
# p_hat (n > 30): aproximadamente N(p, sqrt(p(1-p)/n)).
# La t tiene colas mas pesadas que la normal y se parece a ella cuando crecen los gl.

##&6.4 La media muestral esta menos dispersa que la poblacion (ejercicio 1d)----
#@teoria-media-menos-dispersa @teoria-ejercicio-1d
#ERRORES POSIBLES: comparar varianzas con probabilidades sueltas; la razon es Var(X barra) = sigma^2/n < sigma^2 para n > 1
#(requisitos: nada, solo texto)
# Ejercicio 1: Var(X) = 16 y Var(X barra) = 16/9 = 1.7777. Como 16/9 < 16, SI: la media muestral esta menos dispersa que la poblacion.
# Se ve tambien en las probabilidades: P(X > 14) = 0.3085 pero P(X barra > 14) = 0.0668 (la media se aleja menos de mu = 12).
# En general, cuanto mayor es n menos dispersa esta X barra (su desviacion sigma/sqrt(n) baja con la raiz de n).

##&6.5 Intervalo de confianza: nivel de confianza y de significacion----
#@teoria-intervalo-de-confianza @teoria-nivel-de-confianza @teoria-nivel-de-significacion
#ERRORES POSIBLES: decir "la probabilidad de que mu este en ESTE intervalo es 0.95": mu es fija; el 95 % se refiere al metodo (95 de cada 100 intervalos la contienen)
#(requisitos: nada, solo texto)
# Intervalo de confianza I = [Li, Ls] tal que P(Li <= theta <= Ls) = 1 - alpha, con 0 < alpha < 1.
# 1 - alpha = NIVEL DE CONFIANZA (p.ej. 0.95). alpha = NIVEL DE SIGNIFICACION (probabilidad de equivocarse al suponer que theta esta en el intervalo).
# Como elegir el IC de la media: sigma conocida -> z ; sigma desconocida y n > 30 -> z con s ; sigma desconocida y n <= 30 -> t con n-1 gl.
# IC de la varianza -> chi-cuadrado ; proporcion -> z (n grande) o exacto binomial (Clopper-Pearson con qf, n pequeno).
# Dos poblaciones: sigmas conocidas -> z ; n1+n2 > 30 -> z con s ; pequenas e iguales -> t con sp y n1+n2-2 gl ; pequenas y distintas -> Welch.
# Interpretar: si el IC de una DIFERENCIA no contiene 0 (o el de un COCIENTE no contiene 1) hay diferencia significativa a ese nivel.

##&6.6 Amplitud del intervalo: confianza y tamano muestral (ejercicio 7c)----
#@teoria-amplitud-del-intervalo @teoria-ejercicio-7c @teoria-mas-confianza-mas-ancho
#ERRORES POSIBLES: pensar que el IC del 90 % es "mejor" porque es mas estrecho: es mas preciso pero se equivoca mas veces (10 % frente a 5 %)
#(requisitos: nada, solo texto)
# Ejercicio 7: IC 95 % = [158.3666, 161.6333] (amplitud 3.2666) ; IC 90 % = [158.6292, 161.3707] (amplitud 2.7414).
# Comparacion: el del 90 % es mas ESTRECHO (mas preciso) pero con MENOS confianza; el del 95 % es mas fiable pero mas ancho. Ambos estan centrados en 160.
# Mas confianza => intervalo mas ancho. Mas n => intervalo mas estrecho (el error baja como 1/sqrt(n)).
# Para un error maximo E: n = (z sigma / E)^2 redondeado hacia arriba. Ejercicio 7: n = 267, es decir 267 - 144 = 123 observaciones adicionales.

##&6.7 Contraste de hipotesis: H0, H1, estadistico y region critica----
#@teoria-contraste-de-hipotesis @teoria-hipotesis-nula @teoria-region-critica
#ERRORES POSIBLES: poner en H0 lo que quieres demostrar: lo que quieres probar va en H1 (H0 lleva siempre la igualdad)
#(requisitos: nada, solo texto)
# PARAMETRICO: se conoce el tipo de distribucion pero no el parametro (p.ej. normal con mu desconocida). NO PARAMETRICO: no se supone la distribucion.
# Pasos: 1) fijar H0 y H1 y alpha ; 2) elegir el estadistico de contraste con distribucion conocida bajo H0 ; 3) calcular su valor con la muestra ;
#        4) region critica o p-valor ; 5) decidir y concluir con palabras del enunciado.
# H0 (hipotesis nula): se mantiene salvo evidencia en contra; lleva la igualdad (=, >= o <=). H1 (alternativa): lo que buscamos probar (distinto, <, >).
# BILATERAL: H1 con "distinto". UNILATERAL: H1 con < o > (H0 se escribe con la desigualdad no estricta contraria).
# REGION CRITICA (rechazo): valores del estadistico que llevan a rechazar H0. REGION DE ACEPTACION: el resto.
# No rechazar H0 NO demuestra que sea cierta: solo que no hay evidencia suficiente contra ella (se admite por simplicidad).

##&6.8 Errores de tipo I y II, potencia y p-valor----
#@teoria-error-tipo-uno @teoria-error-tipo-dos @teoria-p-valor
#ERRORES POSIBLES: confundir alpha (rechazar H0 siendo cierta) con beta (aceptar H0 siendo falsa); pensar que se pueden bajar los dos a la vez sin aumentar n
#(requisitos: nada, solo texto)
# ERROR DE TIPO I: rechazar H0 cuando es cierta. alpha = P(rechazar H0 | H0 cierta) = nivel de significacion.
# ERROR DE TIPO II: aceptar H0 cuando es falsa. beta = P(no rechazar H0 | H0 falsa). POTENCIA = 1 - beta.
# Se quiere alpha pequeno y potencia grande. Bajar uno sube el otro; la unica forma de bajar ambos es aumentar n (mas coste).
# P-VALOR: probabilidad, si H0 es cierta, de obtener un estadistico tan extremo o mas que el observado. Es el menor alpha con el que se rechazaria H0.
# DECISION: p-valor <= alpha (o estadistico en la region critica) => se rechaza H0 ; p-valor > alpha => no se rechaza H0.
# Ejemplo moneda 15/20: error tipo I = decir que esta sesgada siendo equilibrada; tipo II = decir que es equilibrada estando sesgada.

##&6.9 Que contraste usar (arbol de decision)----
#@teoria-que-contraste-usar @teoria-arbol-de-decision @teoria-elegir-test
#ERRORES POSIBLES: usar sp sin comprobar antes que las varianzas son iguales (contraste F); tratar como independientes datos emparejados
#(requisitos: nada, solo texto)
# UNA MUESTRA: media con sigma conocida -> z ; media con s y n > 30 -> z ; media con s y n <= 30 -> t (n-1) ; varianza -> chi-cuadrado (n-1) ;
#   proporcion -> binomial exacto (n pequeno) o z (n grande).
# DOS MUESTRAS: medias -> z (sigmas conocidas o muestras grandes) / t con sp (pequenas, varianzas iguales) / Welch (pequenas, distintas) /
#   t de la diferencia si estan emparejadas ; varianzas -> F (n1-1, n2-1) ; proporciones -> z con E.
# Para elegir entre sp y Welch: primero contraste F de igualdad de varianzas (si no se rechaza, sp).
# DATOS EN CLASES / TABLAS: se ajusta a una distribucion -> bondad de ajuste ; dos caracteres en tabla -> independencia (ambos chi-cuadrado).

##&6.10 Contrastes no parametricos: bondad de ajuste e independencia----
#@teoria-no-parametricos @teoria-bondad-de-ajuste @teoria-independencia-chi
#ERRORES POSIBLES: olvidar restar los parametros estimados en los gl (g = k - m - 1); contar k antes de agrupar; no agrupar clases con ei < 5
#(requisitos: nada, solo texto)
# No parametricos: no suponen distribucion; tienen menos potencia que los parametricos equivalentes (usan menos informacion).
# BONDAD DE AJUSTE: H0: los datos siguen la distribucion supuesta. ei = n pi. Estadistico suma (oi - ei)^2/ei = suma oi^2/ei - n.
#   Clases con ei < 5 se unen a las vecinas. gl = k - m - 1 (k clases finales, m parametros estimados: Poisson m = 1, binomial con N conocido m = 1, normal m = 2).
#   Si la distribucion es continua, al menos 5 clases. Para estimar: Poisson lambda = X barra ; binomial p = p_hat ; normal mu = X barra, sigma = S.
# INDEPENDENCIA: H0: los dos caracteres son independientes. eij = (total fila i)(total columna j)/n (deben ser >= 5). gl = (k-1)(m-1).
# En ambos se rechaza H0 si chi >= chi2(alpha; gl) (cola derecha).

##&6.11 Como concluir en el examen (frases)----
#@teoria-frases-de-examen @teoria-como-concluir @teoria-no-hay-evidencia
#ERRORES POSIBLES: decir "se acepta que H0 es cierta" o "queda demostrado": la conclusion correcta es "no hay evidencia suficiente para..."
#(requisitos: nada, solo texto)
# Se rechaza H0: "Con un nivel de significacion del 5 % hay evidencia de que <H1 con palabras del enunciado>".
# No se rechaza H0: "Con un nivel de significacion del 5 % no hay evidencia de que <H1>; no podemos rechazar que <H0>".
# Ruta A/B: p = 0.1256 > 0.05 => no hay evidencia de que la ruta A sea mas rapida que la B.
# Geiger: p = 0.0562 > 0.05 => no se rechaza que los datos sigan una Poisson (con alpha > 0.0562 si se rechazaria).
# Roya-sarna: chi = 0.1175 < 9.4877 => no hay interaccion entre las dos enfermedades (independientes).
# Deporte-depresion: chi = 20.6349 > 5.9914 => la actividad deportiva y la depresion estan relacionadas (dependientes).
# Condensadores: 2a IC [2.2569, 2.5430] contiene 2.5 ; 2b no se rechaza mu = 2.5 al 90 % ; 2c la varianza ha aumentado (chi = 36 > 19.6790).
# Fertilizante: el hierro aumenta la produccion (p = 0.0148) ; no hay evidencia de que la aumente en 0.5 Tm (p = 0.8952) ;
#   no hay evidencia de que cuadruplique la varianza (H1: > 4, p = 0.9905). Si se plantea bilateral (H0: = 4) se rechaza (p = 0.0188): la varianza NO se cuadruplica.
# Alicante/Malaga: varianzas iguales (F = 0.7628, p = 0.7736) y no hay evidencia de que el agua de Alicante este mas caliente (p = 0.4100 con sp).
# Ejercicio 9 (calificaciones): chi = 10.9558 < 14.0671 = chi2(0.05; 7), p = 0.1405 => no se rechaza que las calificaciones sean normales N(49.84, 16.0882).
# Ejercicio 6 (moneda 110/200, 99 %): p exacto = 0.1789, z = 1.4213 < 2.5758 => no hay evidencia de que la moneda este sesgada.
# Auditor: z = 3.4471 > 1.9599 => se rechaza que la media sea 150000 euros. Contraste mu = 50: z = 1.8 < 1.9599 (p = 0.0718) => no se rechaza.

##&6.12 Verdadero / falso rapidos----
#@teoria-verdadero-falso-t6 @teoria-vf-inferencia
#ERRORES POSIBLES: leer "p-valor grande" como prueba de H0; leer el 95 % como probabilidad sobre un intervalo ya calculado
#(requisitos: nada, solo texto)
# V: S^2 es estimador insesgado de sigma^2.                         F: la varianza muestral s_n^2 (entre n) es insesgada.
# V: Var(X barra) = sigma^2/n.                                      F: la t de Student se usa cuando sigma es conocida.
# V: a mayor confianza, IC mas ancho.                               F: a mayor n, IC mas ancho.
# V: p-valor < alpha => se rechaza H0.                              F: no rechazar H0 demuestra que H0 es cierta.
# V: alpha = P(error tipo I); potencia = 1 - beta.                  F: se pueden reducir alpha y beta a la vez sin cambiar n.
# V: si 0 no esta en el IC de mu1 - mu2, las medias difieren.        F: un IC del 95 % contiene mu con probabilidad 0.95 una vez calculado.
# V: en bondad de ajuste gl = k - m - 1.                            F: en independencia gl = k m - 1.
# V: los no parametricos tienen menos potencia.                     F: las clases con ei < 5 se eliminan (se AGRUPAN).

##&6.13 Erratas y diferencias detectadas en el material----
#@teoria-erratas-material @teoria-diferencias-diapositivas
#ERRORES POSIBLES: copiar sin mirar: estas son las diferencias encontradas al comprobar el material con R
#(requisitos: nada, solo texto)
# Diapositiva de igualdad de proporciones: pone "|E| > -z alpha" en el bilateral; lo correcto es |E| > z(alpha/2).
# tema6.R: en las temperaturas de los ninos sp usa (n2-2)*s2^2; lo correcto es (n2-1)*s2^2. Con (n2-2) sale [-1.9184, -1.0815].
# Temperaturas de los ninos (90 %): la diapositiva da [-1.940836, -1.059164]; con la formula de sp correcta sale [-1.9429, -1.0570]
#   (truncado a 4 decimales). La diferencia (unas dos milesimas en cada extremo) no se reproduce con sp, Welch ni datos emparejados: es de la diapositiva.
# Estimacion puntual: el PDF muestra "49/31" al extraer el texto; la proporcion correcta de "al menos dos" es 31/49 = 0.6326.
# Error tipo I del ejemplo de hombres: P(X <= 2) = 0.0546875; la diapositiva redondea a 0.0547 (truncado 0.0546).
# Ejercicio 3: con sigma = 1200, P(S^2 > 2500) = 1.0000 (2500 es muchisimo menor que sigma^2 = 1440000); el resultado es correcto tal cual esta el enunciado.
# Truncar frente a redondear: P(X barra <= 6.3) = 0.773372... -> truncado 0.7733 (la diapositiva redondea 0.7734);
#   ruta A/B p = 0.125574... -> truncado 0.1255 (t.test lo imprime redondeado 0.1256); moneda p = 0.020694... -> 0.0206.
# Contador Geiger: R da chi = 9.2092 y p = 0.0560; la diapositiva da 9.2097 y 0.0562 porque redondea las pi a 4 decimales antes de calcular ei.
#   El critico 9.4877 y la conclusion (no se rechaza Poisson) coinciden.
# Welch: la formula de clase (n+1 y -2) da gl distintos de los de t.test(var.equal = FALSE) (Satterthwaite, con n-1).

##&6.14 Estimacion puntual con N grande o pequena (que cambia y que no)----
#@teoria-estimador-segun-n-poblacion @teoria-n-grande-o-pequena @teoria-sesgo-poblacion-finita
#ERRORES POSIBLES: pensar que con N pequena cambia el estimador (sigue siendo X barra, S^2 y p_hat); confundir N (poblacion) con n (muestra)
#(requisitos: nada, solo texto)
# El ESTIMADOR PUNTUAL es el mismo sea N enorme o pequena: mu -> X barra ; sigma^2 -> S^2 (cuasivarianza, entre n-1) ; p -> p_hat = nA/n.
#   Ejemplo de las diapositivas (N = 1500): p_hat = 31/49, X barra = 102/49, S^2 = 2.3265. N solo sirve para pasar a numero de individuos: N * p_hat.
# Lo que cambia con N es la PRECISION (el error tipico), no el valor estimado:
#   - N enorme o muestreo CON reemplazamiento (el M.A.S. del curso): error tipico de la media = sigma/sqrt(n).
#   - N pequena y muestreo SIN reemplazamiento: se multiplica por el factor sqrt((N-n)/(N-1)) => error mas pequeno
#     (ya has visto una parte grande de la poblacion). Afecta a intervalos y distribuciones, no a la estimacion puntual.
# Matiz para verdadero/falso: S^2 es INSESGADO para sigma^2 con muestreo con reemplazamiento (o N infinita), que es lo que asume el tema.
#   En poblacion finita sin reemplazamiento E(S^2) = N/(N-1) * sigma^2: sesgo pequeno que desaparece cuando N es grande. p_hat es insesgado en ambos casos.
# No confundir N con n:  N (poblacion) solo cambia el factor de correccion ;
#   n (muestra) decide la distribucion: n <= 30 con sigma desconocida -> t en lugar de normal ; p_hat ~ normal solo si n > 30. Tampoco cambia el estimador puntual.

#&Tema 6 Formulas ----
#>> =====================================================================================================
#>> TEMA 6 - FORMULAS A PAPEL (SOLO TEXTO, NADA SE EJECUTA)
#>> COMO BUSCAR: Cmd+F con  arroba + formula-...  o con  #&  para ver SOLO los titulos.
#>> NOTACION: z(a) = cuantil que deja a la DERECHA a (qnorm(1-a)) ; t(a; g), chi2(a; g), F(a; g1, g2) igual (cola derecha), como en las diapositivas.
#>>   s = cuasidesviacion (n-1) ; sigma = desviacion poblacional ; p_hat = proporcion muestral.

##&F6.1 Estimadores puntuales----
#@formula-estimadores-puntuales @formula-cuasivarianza-t6 @formula-proporcion-muestral
#ERRORES POSIBLES: S^2 divide entre n-1; con tabla n = suma ni
#(requisitos: nada, solo texto)
# X barra = suma xi ni / n        S^2 = suma ni (xi - X barra)^2 / (n-1) = n/(n-1) s_n^2        p_hat = nA / n
# Con sumas: S^2 = (suma x^2 - n X barra^2)/(n-1).   Total estimado en una poblacion de N: N p_hat.

##&F6.2 Distribuciones de los estadisticos----
#@formula-distribucion-media @formula-distribucion-s2 @formula-distribucion-p-hat
#ERRORES POSIBLES: la desviacion de X barra es sigma/sqrt(n); el factor finito solo sin reemplazamiento
#(requisitos: nada, solo texto)
# X barra ~ N(mu, sigma/sqrt(n))   ;   (X barra - mu)/(S/sqrt(n)) ~ t(n-1)   ;   n >= 30: X barra ~ N(mu, S/sqrt(n))
# Finita: X barra ~ N(mu, sigma/sqrt(n) * sqrt((N-n)/(N-1)))   (o con S si n es grande)
# (n-1) S^2 / sigma^2 ~ chi2(n-1)      ;      p_hat ~ N(p, sqrt(p(1-p)/n))  (n > 30)
# Tipificar: P(X barra <= a) = P(Z <= (a - mu)/(sigma/sqrt(n))).

##&F6.3 Intervalos de confianza de una poblacion----
#@formula-ic-media @formula-ic-varianza @formula-ic-proporcion
#ERRORES POSIBLES: en el IC de la varianza los cuantiles van "cruzados" (el grande abajo)
#(requisitos: nada, solo texto)
# Media, sigma conocida:              x barra +- z(alpha/2) sigma/sqrt(n)
# Media, sigma desconocida, n > 30:   x barra +- z(alpha/2) s/sqrt(n)
# Media, sigma desconocida, n <= 30:  x barra +- t(alpha/2; n-1) s/sqrt(n)
# Varianza:                           [ (n-1)s^2 / chi2(alpha/2; n-1) , (n-1)s^2 / chi2(1-alpha/2; n-1) ]
# Proporcion:                         p_hat +- z(alpha/2) sqrt(p_hat(1-p_hat)/n)      (exacto: Clopper-Pearson con qf, ver F6.3b)
# F6.3b Exacto (Clopper-Pearson):     inf = x / (x + (n-x+1) F(alpha/2; 2(n-x+1), 2x))   sup = (x+1) F(alpha/2; 2(x+1), 2(n-x)) / (n-x + (x+1) F(alpha/2; 2(x+1), 2(n-x)))

##&F6.4 Intervalos de confianza de dos poblaciones----
#@formula-ic-diferencia-medias @formula-sp @formula-welch @formula-ic-cociente-varianzas @formula-ic-diferencia-proporciones
#ERRORES POSIBLES: sp lleva (n1-1) y (n2-1); Welch de clase lleva (n+1) y -2
#(requisitos: nada, solo texto)
# Sigmas conocidas:          (x1 - x2) +- z(alpha/2) sqrt(sigma1^2/n1 + sigma2^2/n2)
# Grandes (n1+n2 > 30):      (x1 - x2) +- z(alpha/2) sqrt(s1^2/n1 + s2^2/n2)
# Pequenas, iguales:         (x1 - x2) +- t(alpha/2; n1+n2-2) sp sqrt(1/n1 + 1/n2)     sp^2 = ((n1-1)s1^2 + (n2-1)s2^2)/(n1+n2-2)
# Pequenas, distintas:       (x1 - x2) +- t(alpha/2; f) sqrt(s1^2/n1 + s2^2/n2)      f = (s1^2/n1 + s2^2/n2)^2 / ( (s1^2/n1)^2/(n1+1) + (s2^2/n2)^2/(n2+1) ) - 2
# Cociente sigma1^2/sigma2^2:  [ (s1^2/s2^2)/F(alpha/2; n1-1, n2-1) , (s1^2/s2^2)/F(1-alpha/2; n1-1, n2-1) ]
# Diferencia de proporciones:  (p1 - p2) +- z(alpha/2) sqrt(p1(1-p1)/n1 + p2(1-p2)/n2)

##&F6.5 Tamano muestral----
#@formula-tamano-muestral @formula-n-para-error-e
#ERRORES POSIBLES: redondear hacia arriba siempre; con p desconocida usar 0.5
#(requisitos: nada, solo texto)
# Media:       n >= (z(alpha/2) sigma / E)^2          Proporcion:   n >= z(alpha/2)^2 p(1-p) / E^2
# Ejercicio 7: (1.96 * 10 / 1.2)^2 = 266.77 -> n = 267 -> 123 adicionales.

##&F6.6 Contrastes de una poblacion (regiones criticas)----
#@formula-contraste-media @formula-contraste-varianza @formula-contraste-proporcion
#ERRORES POSIBLES: bilateral usa alpha/2 y valor absoluto; unilateral alpha entero
#(requisitos: nada, solo texto)
# Media (sigma conocida):   z = (x - mu0)/(sigma/sqrt(n))   H1 <: z < -z(alpha) | H1 distinto: |z| > z(alpha/2) | H1 >: z > z(alpha)
# Media (s, n > 30):        igual con s en lugar de sigma
# Media (s, n <= 30):       t = (x - mu0)/(s/sqrt(n))       con t(alpha; n-1) o t(alpha/2; n-1)
# Varianza:                 chi = (n-1)s^2/sigma0^2         H1 <: chi < chi2(1-alpha; n-1) | distinto: fuera de [chi2(1-alpha/2), chi2(alpha/2)] | H1 >: chi > chi2(alpha; n-1)
# Proporcion:               z = (p_hat - p0)/sqrt(p_hat(1-p_hat)/n)   (diapositivas; otros textos usan p0 en la raiz)
# Exacto binomial:          p-valor (H1 >) = P(X >= x) = 1 - F(x-1) ; (H1 <) = P(X <= x) ; bilateral = 2 * la cola del dato
# p-valor normal:           H1 >: P(Z > z) ; H1 <: P(Z < z) ; distinto: 2 P(Z > |z|)

##&F6.7 Contrastes de dos poblaciones (regiones criticas)----
#@formula-contraste-dos-medias @formula-contraste-dos-varianzas @formula-contraste-dos-proporciones
#ERRORES POSIBLES: en proporciones el bilateral es |E| > z(alpha/2) (errata en la diapositiva)
#(requisitos: nada, solo texto)
# Medias:   estadistico = (x1 - x2 - d0) / (error tipico del caso: sigmas, s grandes, sp sqrt(1/n1+1/n2) o Welch) ; d0 = 0 salvo "aumenta en d0"
#           regiones: < -z(alpha) o -t(alpha; g) | |.| > z(alpha/2) o t(alpha/2; g) | > z(alpha) o t(alpha; g)   (g = n1+n2-2 o f)
# Varianzas: F = s1^2/s2^2   H1 <: F < F(1-alpha; n1-1, n2-1) | distinto: fuera de [F(1-alpha/2), F(alpha/2)] | H1 >: F > F(alpha; n1-1, n2-1)
#            Si H0 es sigma1^2 = r sigma2^2: F = (s1^2/s2^2)/r
# Proporciones: E = (p1 - p2)/sqrt(p1(1-p1)/n1 + p2(1-p2)/n2)   H1 <: E < -z(alpha) | distinto: |E| > z(alpha/2) | H1 >: E > z(alpha)

##&F6.8 Errores y potencia----
#@formula-error-tipo-uno @formula-beta-potencia
#ERRORES POSIBLES: beta se calcula con la media verdadera mu1
#(requisitos: nada, solo texto)
# alpha = P(rechazar H0 | H0 cierta)      beta = P(no rechazar H0 | H0 falsa)      potencia = 1 - beta
# Media bilateral con sigma conocida: beta = P( mu0 - z(alpha/2) sigma/sqrt(n) <= X barra <= mu0 + z(alpha/2) sigma/sqrt(n) | mu = mu1 )

##&F6.9 Bondad de ajuste----
#@formula-bondad-de-ajuste @formula-chi-ajuste @formula-grados-k-m-1
#ERRORES POSIBLES: k es el numero de clases DESPUES de agrupar
#(requisitos: nada, solo texto)
# chi = suma (oi - ei)^2/ei = suma oi^2/ei - n        ei = n pi        gl = k - m - 1        rechazo si chi >= chi2(alpha; gl)
# Poisson: pi = e^(-lambda) lambda^xi / xi!, lambda = X barra ; ultima clase 1 - suma de las anteriores
# Binomial B(N, p): pi = C(N, xi) p^xi (1-p)^(N-xi), p = suma xi oi / (N n)
# Normal: pi = F((L_sup - mu)/s) - F((L_inf - mu)/s), con la primera clase desde -infinito y la ultima hasta +infinito

##&F6.10 Independencia en tablas de contingencia----
#@formula-independencia-chi @formula-eij @formula-grados-k-1-m-1
#ERRORES POSIBLES: eij con los totales de fila y columna, no con las frecuencias de la casilla
#(requisitos: nada, solo texto)
# eij = oi. o.j / n        chi = suma suma (oij - eij)^2/eij = suma suma oij^2/eij - n        gl = (k-1)(m-1)
# Rechazo de independencia si chi >= chi2(alpha; (k-1)(m-1)).   Ejemplo 3x3: gl = 4, chi2(0.05; 4) = 9.4877 ; 3x2: gl = 2, chi2(0.05; 2) = 5.9914.
