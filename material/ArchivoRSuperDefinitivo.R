#>> =====================================================================================================
#>> COMO BUSCAR EN EL EXAMEN:  Cmd+F  con el NOMBRE DEL CALCULO (ej. "centro de gravedad", "covarianza", "mediana") y baja dentro de ese apartado
#>>   hasta la forma que te toque: Normal / Intervalo / con lm / CASO 5 (te dan las rectas)...
#>>   Cada calculo tiene TODAS sus formas juntas, debajo del titulo (linea FORMAS DE CALCULARLO). Nada esta centralizado por caso.
#>>   Tambien vale  @palabra  (ej. @centro-de-gravedad @correlacion): aparece una sola vez y te lleva al apartado.
#>>   ERRORES: encima de cada calculo hay una linea  #ERRORES POSIBLES:  que explica por que puede fallar (teoria). Cmd+F "ERRORES POSIBLES" las recorre todas.
#>>   INDICE: todos los titulos (apartados) llevan un & pegado justo despues de los almohadillas. Cmd+F con esas dos teclas seguidas (# y &, sin espacio) recorre SOLO los titulos con Enter.
#>> QUE CASO USAR (rellena SOLO el que te den):
#>>   CASO 1 = datos sueltos | CASO 2 = tabla xi / ni | CASO 3 = tabla de INTERVALOS | CASO 4 = tabla xi / fi (frecuencias RELATIVAS, con o sin N) | CASO 5 = INTERVALOS con fi   (bloques 'Normal' = 1,2,4 ; 'Intervalo' = 3,5)
#>> ESTRUCTURA DEL ARCHIVO (9 partes; cada una empieza con un marcador #& Tema N ...):  Tema 1 / 2 / 3 Comandos (codigo R)  |  Tema 1 / 2 / 3 Teoria (texto: definiciones, interpretaciones, V/F)  |  Tema 1 / 2 / 3 Formulas (texto: formulas a papel).
#>>   Teoria y Formulas estan al FINAL del archivo (despues del codigo del Tema 3). Tambien se busca con  @palabra  (puede repetirse en codigo, teoria y formulas: tu mismo Cmd+F te lleva al siguiente).
#>> =====================================================================================================

#&Tema 1 Comandos ----
##&CASO 1: Datos brutos sueltos----
#@datos-brutos-sueltos @datos-brutos @brutos-sueltos @brutos @vector-de-datos @lista-de-datos @c-de-datos @datos-individuales @datos-en-bruto @datos-originales @datos-sin-agrupar @datos-sin-tabla @datos-como-vector @x-igual-a-c @valores-de-la-muestra @vector-x @observaciones
#ERRORES POSIBLES: x debe ser un vector numerico (c(...)) sin NA ni texto; si hay NA, las medias y varianzas dan NA (usa na.rm = TRUE o quita esos datos)
x <- c(1, 3, 2, 2, 3, 1, 1, 2, 2, 4, 5, 3, 2, 1, 4, 3, 2, 5, 2, 1)

##&CASO 2: Tabla discreta (xi y ni)----
#@tabla-discreta @tabla-de-valores @variable-discreta @datos-en-tabla @tabla-de-frecuencias-dada @tabla-con-xi-y-ni @tabla-xi-ni @xi-y-ni @valores-y-frecuencias @xi-ni @distribucion-de-frecuencias-dada @valores-con-repeticiones
#ERRORES POSIBLES: xi y ni deben tener la misma longitud, ni >= 0 y sin NA; si no, rep(xi, ni) da error o repite mal los datos
xi <- c(1, 2, 3, 4, 5)
ni <- c(15, 12, 8, 4, 1)
x <- rep(xi, ni)

##&CASO 3: Tabla de intervalos dada por el examen (L_inf, L_sup y ni)----
#@tabla-de-intervalos-dada-por-el-examen @tabla-de-intervalos @tabla-con-intervalos @intervalos-dada @dada @examen
#ERRORES POSIBLES: L_inf y L_sup deben tener la misma longitud que ni_int, con L_sup > L_inf y los intervalos consecutivos; si no, marcas de clase y amplitudes salen mal
L_inf <- c(0, 10, 20, 30, 40)
L_sup <- c(10, 20, 30, 40, 50)
ni_int <- c(8, 12, 10, 14, 6)


xi_int <- (L_inf + L_sup) / 2
ai_int <- L_sup - L_inf
hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int)
N_int  <- sum(ni_int)

##&CASO 4: Tabla discreta con frecuencias RELATIVAS (xi y fi, sin ni)----
#@tabla-de-frecuencias-relativas @solo-frecuencias-relativas @frecuencias-relativas-dadas @valores-y-frecuencias-relativas @te-dan-las-frecuencias-relativas @tabla-con-fi @tabla-en-porcentajes @tabla-con-porcentajes @tabla-con-proporciones @tabla-xi-fi @sin-frecuencias-absolutas @tabla-en-tanto-por-uno @variable-discreta-con-fi @caso-4 @datos-y-frecuencia-relativa @datos-con-frecuencia-relativa @xi-y-fi @xi-fi @sin-ni @te-dan-fi @te-dan-porcentajes @fi-dadas @fi-dado @recuperar-ni @calcular-ni-a-partir-de-fi @ni-igual-a-fi-por-n @fi-por-n @media-con-fi @media-a-partir-de-fi @varianza-con-fi @sin-n @no-dan-n @no-te-dan-n @no-conozco-n @n-desconocido @n-dado @frecuencia-relativa-dada @tabla-discreta-con-frecuencias-relativas @discreta-con-frecuencias
#ERRORES POSIBLES: fi debe sumar 1 (si vienen en % divide entre 100); si NO te dan N no hay ni exactos: media, varianza poblacional, desviacion tipica, mediana, cuantiles y moda salen IGUAL con cualquier N (usa las formulas con fi de abajo); lo que usa n-1 (cuasivarianza) NECESITA el N real
#(requisitos: nada; rellena xi, fi y N_dado. Despues usa los bloques 'Normal' como en el CASO 2)
xi <- c(1, 2, 3, 4, 5)
fi <- c(0.30, 0.25, 0.20, 0.15, 0.10)                              # <- frecuencias relativas (si vienen en %: c(30, 25, 20, 15, 10) / 100)
N_dado <- 20                                                       # <- N del enunciado; si NO lo dan pon 100 (vale para todo menos lo que use n-1)
sum(fi)                                                            # comprueba: tiene que dar 1
ni <- round(fi * N_dado); sum(ni)                                  # frecuencias absolutas recuperadas (sum(ni) debe ser N_dado; si no, N_dado no cuadra con los fi)
x <- rep(xi, ni)                                                   # a partir de aqui TODO lo del CASO 2 funciona igual (bloques 'Normal')
#   Directo con fi, SIN necesitar N:
media_fi <- sum(xi * fi); media_fi                                 # media
var_fi <- sum(xi^2 * fi) - media_fi^2; var_fi                      # varianza poblacional (dividida entre N)
sqrt(var_fi)                                                       # desviacion tipica poblacional
xi[which(cumsum(fi) >= 0.5 - 1e-9)[1]]                             # mediana (primer xi con Fi >= 0.5)
xi[which.max(fi)]                                                  # moda

##&CASO 5: Tabla de intervalos con frecuencias RELATIVAS (L_inf, L_sup y fi)----
#@tabla-de-intervalos-con-fi @intervalos-con-fi @intervalos-y-fi @intervalos-en-porcentajes @intervalos-con-porcentajes @intervalos-con-proporciones @intervalos-y-frecuencia-relativa @intervalos-con-frecuencia-relativa @intervalos-sin-ni @recuperar-ni-en-intervalos @intervalos-sin-n @media-de-intervalos-con-fi @fi-intervalos-dadas @te-dan-fi-en-intervalos @caso-5 @linf-lsup-y-fi @ni-int-igual-a-fi-por-n @variable-continua-con-fi @datos-agrupados-con-fi @tabla-de-intervalos-con-frecuencias-relativas @intervalos-con-frecuencias
#ERRORES POSIBLES: igual que el CASO 4 (fi suma 1; si no te dan N, lo que use n-1 no se puede); intervalos consecutivos con L_sup > L_inf
#(requisitos: nada; rellena L_inf, L_sup, fi_int y N_dado. Despues usa los bloques 'Intervalo' como en el CASO 3)
L_inf <- c(0, 10, 20, 30, 40)
L_sup <- c(10, 20, 30, 40, 50)
fi_int <- c(0.16, 0.24, 0.20, 0.28, 0.12)                          # <- frecuencias relativas (si vienen en %: dividir entre 100)
N_dado <- 50                                                       # <- N del enunciado; si NO lo dan pon 100
sum(fi_int)                                                        # comprueba: tiene que dar 1
ni_int <- round(fi_int * N_dado); sum(ni_int)                      # frecuencias absolutas recuperadas

xi_int <- (L_inf + L_sup) / 2
ai_int <- L_sup - L_inf
hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int)
N_int  <- sum(ni_int)
#   Directo con fi, SIN necesitar N:
media_int_fi <- sum(xi_int * fi_int); media_int_fi                 # media
sqrt(sum(xi_int^2 * fi_int) - media_int_fi^2)                      # desviacion tipica poblacional

##&TEORIA BASICA: poblacion, individuos, muestra, caracter, tipos y modalidades----
#@teoria-basica @poblacion-muestra-individuos @muestra @poblacion @individuos @caracter @modalidades @que-es-una-muestra @que-es-la-poblacion @poblacion-de-interes @tipo-de-caracter @tipos-de-variables @tamano-de-la-poblacion @cuantas-modalidades @modalidades-distintas @discreta @individuo @caracteres @variable-estadistica @modalidad @tipo-de-variable @cualitativo @cuantitativo @cualitativa @cuantitativa @nominal @ordinal @discreto @continuo @continua @atributo @escala-de-medida @parametro @estadistico @dato @observacion @definiciones @conceptos-basicos @vocabulario @estadistica-descriptiva @que-es-una-variable @valores-distintos @unique @class @is-numeric @es-cualitativa-o-cuantitativa @tipo-de-dato @identificar-el-tipo @que-se-puede-calcular @teoria-basica-poblacion @basica-poblacion-individuos @poblacion-individuos-muestra @individuos-muestra-caracter @muestra-caracter-tipos @basica-poblacion @poblacion-individuos @individuos-muestra @muestra-caracter @caracter-tipos @tipos-y-modalidades @basica @tipos
#POBLACION (de interes) = conjunto de TODOS los individuos que quieres estudiar (N = su tamano).  INDIVIDUO = cada elemento de la poblacion (persona, objeto, pieza, ano...).
#MUESTRA = subconjunto de la poblacion que SI se observa (n = su tamano). Se usa cuando no se puede medir a todos; tiene que ser representativa. Parametro = numero de la poblacion; estadistico = numero de la muestra.
#CARACTER (variable estadistica) = lo que se mide u observa en cada individuo (altura, color de ojos, numero de hijos...). DATO u observacion = valor del caracter en un individuo.
#MODALIDADES = los valores o categorias DISTINTAS que puede tomar el caracter (ej.: caracter "estado civil": modalidades soltero, casado, viudo; caracter "n. de hijos": modalidades 0, 1, 2, 3...).
#TIPO de caracter:  CUALITATIVO (atributo, modalidades no numericas: nominal si no hay orden (color, sexo); ordinal si hay orden (leve < grave < muy grave, suspenso < aprobado < notable)).
#                   CUANTITATIVO (numerico): DISCRETO = valores aislados que se cuentan (n. de hijos, n. de coches) -> tabla xi/ni;  CONTINUO = cualquier valor de un intervalo (altura, peso, tiempo) -> se agrupa en INTERVALOS (L_inf, L_sup).
#QUE SE PUEDE CALCULAR SEGUN EL TIPO:  cualitativo nominal -> frecuencias y MODA (barras/sectores);  cualitativo ordinal -> ademas mediana y cuantiles;  cuantitativo -> todo (media, varianza, momentos, asimetria, curtosis, cv...).
#TABLA: ni = frecuencia absoluta (cuantas veces); fi = ni/N relativa (proporcion); Ni, Fi = acumuladas; xi = marca de clase (centro del intervalo) y ai = amplitud (L_sup - L_inf) si hay intervalos.
#En R (con tus datos en x):
unique(x)                                                          # las MODALIDADES (valores distintos) que aparecen
length(unique(x))                                                  # cuantas modalidades hay
class(x); is.numeric(x)                                            # TRUE = cuantitativo; character/factor = cualitativo
table(x)                                                           # cuantas veces aparece cada modalidad

##&Tam----
#@tam
#ERRORES POSIBLES: n necesita al menos un dato; con intervalos el tamano es sum(ni) y ni no puede estar vacio
#@tamano @n @cuantos-datos
#Para ver su tam
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
n <- length(x) 

##&Frecuencia absoluta----
#@frecuencia-absoluta @absoluta @acumulada-absoluta @frecuencias-absolutas @ni @n-sub-i @conteo @recuento @cuantas-veces-aparece @cuantas-veces-se-repite @repeticiones @table @nij @contar
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Normal | Acumulada

###& Normal----
#@frecuencia-normal @normal-frecuencia @frecuencia-absoluta-normal @normal-frecuencia-absoluta
#ERRORES POSIBLES: necesita valores y frecuencias ni >= 0 con la misma longitud; si los datos estan vacios no hay tabla
#frecuencia absoluta (ni) 
ni <- table(x) 

###& Acumulada----
#@acumulada @frecuencia-acumulada @acumulada-relativa @suma-acumulada @distribucion-acumulada @acumulada-frecuencia @absoluta-acumulada @frecuencia-acumulada-absoluta @frecuencia-acumulada-relativa @frecuencia-absoluta-acumulada @acumulada-frecuencia-absoluta @cumsum @hasta-este-valor @menor-o-igual @menos-de @hasta @funcion-de-distribucion
#ERRORES POSIBLES: necesita valores y frecuencias ni >= 0 con la misma longitud; si los datos estan vacios no hay tabla
#(requisitos: por si ejecutas este bloque suelto)
ni <- table(x)
#frecuencia absoluta acumulada (Ni)
Ni <- cumsum(ni)

##&Frecuencia relativa----
#@frecuencia-relativa @relativa @frecuencia-en-porcentaje @fi @proporcion @porcentaje
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Normal | Acumulada

###& Normal----
#@frecuencia-relativa-normal @normal-frecuencia-relativa
#ERRORES POSIBLES: fi = ni/N: no se puede si N = sum(ni) = 0 (division por 0)
#frecuencia relativa (fi)
fi <- table(x)/length(x)

###& Acumulada----
#@relativa-acumulada @frecuencia-relativa-acumulada @acumulada-frecuencia-relativa
#ERRORES POSIBLES: fi = ni/N: no se puede si N = sum(ni) = 0 (division por 0)
#(requisitos: por si ejecutas este bloque suelto)
fi <- table(x)/length(x)
#frecuencia relativa acumulada (Fi)
Fi <- cumsum(fi)

##&Mostrar tabla----
#@mostrar-la-tabla @mostrar-tabla @mostrar @tabla-de-frecuencias @tabla-frecuencias @tabla-completa @tabla-estadistica @tabla-resumen @tabla-de-datos @tabla-unidimensional @tabla-con-todas-las-columnas @tabla-con-marcas-de-clase @data-frame-de-la-tabla @distribucion-de-frecuencias @ni-fi-ni-fi
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Normal | Intervalo

###&Normal----
#@mostrar-normal @normal-mostrar @mostrar-tabla-normal @normal-mostrar-tabla
#ERRORES POSIBLES: xi, ni (y Lsup, Linf) deben tener la misma longitud; en intervalos Lsup > Linf y las frecuencias >= 0
#(requisitos: por si ejecutas este bloque suelto)
ni <- table(x); Ni <- cumsum(ni); fi <- table(x)/length(x); Fi <- cumsum(fi)
#Para mostrar la tabla con todo a la vez
cbind(ni,Ni,fi,Fi)

###&Intervalo----
#@mostrar-intervalo @intervalo-mostrar @mostrar-tabla-intervalo @intervalo-mostrar-tabla
#ERRORES POSIBLES: xi, ni (y Lsup, Linf) deben tener la misma longitud; en intervalos Lsup > Linf y las frecuencias >= 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
tabla_int <- data.frame(
  Intervalo = paste0("(", L_inf, ", ", L_sup, "]"),
  xi = xi_int,
  ni = ni_int,
  Ni = Ni_int,
  fi = ni_int / N_int,
  Fi = Ni_int / N_int,
  ai = ai_int,
  hi = hi_int
)
print(tabla_int)

##&Media----
#@media @la-media-es @media-aritmetica @media-muestral @media-poblacional @media-de-los-datos @calcular-la-media @media-ponderada @media-cuadratica @promedio
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Normal | Intervalo | Ponderada | Cuadratica

###&Normal----
#@media-normal @normal-media
#ERRORES POSIBLES: necesita al menos un dato numerico; con datos agrupados xi y ni con igual longitud y N = sum(ni) > 0; la media ponderada necesita pesos con suma distinta de 0
#media (xm) (SI NO TIENES X VE A LOS MOMENTOS ORDINARIOS Y LO DESCUBRIRAS)
xm <- mean(x)

###&Intervalo----
#@media-intervalo @intervalo-media
#ERRORES POSIBLES: necesita al menos un dato numerico; con datos agrupados xi y ni con igual longitud y N = sum(ni) > 0; la media ponderada necesita pesos con suma distinta de 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
xm_int <- weighted.mean(xi_int, ni_int)
xm_int

###&Ponderada----
#@ponderada @ponderada-media @valor-medio @esperanza @esperanza-matematica @mean @x-barra @xbarra @mu @centro-de-los-datos @medida-de-centralizacion @medida-de-posicion-central @tendencia-central @suma-entre-n @sumatorio-entre-n @weighted-mean @pesos @ponderacion @media-con-pesos @media-con-frecuencias @media-de-una-tabla @suma-de-x-por-ni-entre-n @xi-ni-entre-n

####&Normal----
#@normal @caso-normal @version-normal @formula-normal @ponderada-normal @normal-ponderada @datos-normales @sin-intervalos @datos-no-agrupados @valores-puntuales @datos-exactos @valores-exactos @no-agrupados @datos-sueltos-o-tabla-discreta
#ERRORES POSIBLES: necesita al menos un dato numerico; con datos agrupados xi y ni con igual longitud y N = sum(ni) > 0; la media ponderada necesita pesos con suma distinta de 0
#media ponderada (xwm) (se debe crear un vector con los pesos otorgados)
w <- seq_along(x)
xmw <- weighted.mean(x, w)

####&Intervalos / Datos agrupados----
#@intervalos-datos-agrupados @datos-agrupados @datos-en-intervalos @intervalos-datos @agrupados @ponderada-intervalos @intervalos-ponderada @ponderada-datos @datos-ponderada @ponderada-agrupados @agrupados-ponderada @marcas-de-clase @linf-lsup @clases @variable-continua @amplitud-de-clase @limite-inferior @limite-superior @marca-de-clase @variable-agrupada @de-a-hasta @l-inferior @l-superior @clase @amplitud @ci @lim-inf @lim-sup
#ERRORES POSIBLES: necesita al menos un dato numerico; con datos agrupados xi y ni con igual longitud y N = sum(ni) > 0; la media ponderada necesita pesos con suma distinta de 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
#media ponderada para intervalos (pesos otorgados a cada marca de clase)
w_int <- seq_along(xi_int) # sustituye seq_along por los pesos reales
xmw_int <- weighted.mean(xi_int, w_int)

###&Cuadratica----
#@cuadratica @cuadratica-media @raiz-de-la-media-de-los-cuadrados @rms @raiz-cuadrada-de-la-media-de-los-cuadrados

####&Normal----
#@cuadratica-normal @normal-cuadratica
#ERRORES POSIBLES: necesita al menos un dato numerico; con datos agrupados xi y ni con igual longitud y N = sum(ni) > 0; la media ponderada necesita pesos con suma distinta de 0
rms <- sqrt(sum(x^2) / length(x))

####&Intervalos / Datos agrupados----
#@cuadratica-intervalos @intervalos-cuadratica @cuadratica-datos @datos-cuadratica @cuadratica-agrupados @agrupados-cuadratica
#ERRORES POSIBLES: necesita al menos un dato numerico; con datos agrupados xi y ni con igual longitud y N = sum(ni) > 0; la media ponderada necesita pesos con suma distinta de 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
rms_int <- sqrt(sum(ni_int * xi_int^2) / sum(ni_int))

##&Mediana----
#@mediana @valor-central
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Normal | Intervalo

###&Normal----
#@mediana-normal @normal-mediana
#ERRORES POSIBLES: necesita datos ordenables (numericos); en intervalos debe existir una clase con Ni >= N/2 y amplitud > 0
#mediana (median)
median <- median(x)

###&Intervalo----
#@mediana-intervalo @intervalo-mediana
#ERRORES POSIBLES: necesita datos ordenables (numericos); en intervalos debe existir una clase con Ni >= N/2 y amplitud > 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
pos_med <- which(Ni_int >= N_int / 2)[1]
Ni_ant_med <- ifelse(pos_med == 1, 0, Ni_int[pos_med - 1])
median_int <- L_inf[pos_med] + ((N_int / 2 - Ni_ant_med) / ni_int[pos_med]) * ai_int[pos_med]
median_int

##&Moda----
#@moda @moda-en-intervalos @moda-unica @intervalo-modal @valor-mas-frecuente @el-mas-repetido @el-que-mas-se-repite @clase-modal @maximo-de-frecuencia @modal @mode @mayor-frecuencia @valor-con-mayor-frecuencia-absoluta @que-valor-aparece-mas-veces @bimodal @amodal @multimodal @frecuencia-maxima
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Normal | Intervalo (Valor numérico exacto) | Intervalo (Intervalo modal en texto)

###&Normal----
#@moda-normal @normal-moda
#ERRORES POSIBLES: en intervalos con amplitudes distintas se compara la densidad hi = ni/ai (no ni); puede haber varias modas o ninguna si todas las frecuencias son iguales (eso no es un error)
#moda 
tab <- table(x)
moda <- as.numeric(names(tab[tab == max(tab)]))
print(paste("Moda normal:", paste(moda, collapse=", ")))

###&Intervalo (Valor numérico exacto)----
#@moda-intervalo @intervalo-moda
#ERRORES POSIBLES: en intervalos con amplitudes distintas se compara la densidad hi = ni/ai (no ni); puede haber varias modas o ninguna si todas las frecuencias son iguales (eso no es un error)
# Bloque independiente para calcular el valor exacto de la moda
# Solo requiere que L_inf, L_sup y ni_int estén definidos en el entorno
ai_int_mod <- L_sup - L_inf
hi_int_mod <- ni_int / ai_int_mod
pos_mod_num <- which.max(hi_int_mod)

hi_ant <- ifelse(pos_mod_num == 1, 0, hi_int_mod[pos_mod_num - 1])
hi_sig <- ifelse(pos_mod_num == length(hi_int_mod), 0, hi_int_mod[pos_mod_num + 1])
delta1 <- hi_int_mod[pos_mod_num] - hi_ant
delta2 <- hi_int_mod[pos_mod_num] - hi_sig

moda_int <- L_inf[pos_mod_num] + (delta1 / (delta1 + delta2)) * ai_int_mod[pos_mod_num]
print(paste("Valor numérico de la moda:", moda_int))

###&Intervalo (Intervalo modal en texto)----
#@moda-intervalo-l195
#ERRORES POSIBLES: en intervalos con amplitudes distintas se compara la densidad hi = ni/ai (no ni); puede haber varias modas o ninguna si todas las frecuencias son iguales (eso no es un error)
# Bloque independiente para obtener solo el intervalo de mayor frecuencia
# Solo requiere que L_inf, L_sup y ni_int estén definidos en el entorno
ai_int_im <- L_sup - L_inf
hi_int_im <- ni_int / ai_int_im
pos_mod_im <- which.max(hi_int_im)

intervalo_modal <- paste0("(", L_inf[pos_mod_im], ", ", L_sup[pos_mod_im], "]")
print(paste("Intervalo modal:", intervalo_modal))

##&Propiedad Afin----
#@propiedad-afin @afin @propiedad @cambio-de-origen-y-escala @transformacion-lineal @y-igual-a-a-mas-b-x @efecto-en-la-media-y-la-varianza @transformar-los-datos @sumar-una-constante @multiplicar-por-una-constante @que-pasa-con-la-media-si-sumo @que-pasa-con-la-varianza-si-multiplico @cambio-de-unidades @escala @nueva-variable @aplicar-una-funcion-lineal-a-los-datos
#ERRORES POSIBLES: y = a + b*x: si b = 0 no se puede deshacer el cambio (x = (y - a)/b divide por 0) y la variable se vuelve constante
#@cambio-de-origen @cambio-de-escala @transformacion-lineal @propiedad-afin
#propiedad afin media/moda/mediana y <- a (para cambiar el origen) + b*x (b es para cambiar la escala) 
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
y <- (x - 10) / 2
mean(y)
#si quieres recuperar la media/moda/mediana de x desde y
2 * mean(y) + 10

##&Cuantiles----
#@cuantiles
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
#@cuantil @cuartil @percentil @decil @tercil @quintil @porcentaje-entre-valores
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Terciles | Cuartiles | Quintiles | Deciles | Percentiles | Cuantiles en Intervalos | Porcentaje en Rango (Intervalos)
#cuantiles (quantile)
quantile1 <- quantile(x, 0.25, type = 2)
quantile2 <- quantile(x, 0.75, type = 2)

###&Terciles----
#@terciles @cuantiles-terciles @terciles-cuantiles @quantile @cuantil @cuartil @decil @percentil @tercil @quintil @q1 @q3 @primer-cuartil @tercer-cuartil @medidas-de-posicion @posicion @porcentaje-de-datos-por-debajo @porcentaje-de-datos-menores @k-esimo @el-valor-que-deja-por-debajo @tanto-por-ciento-de-datos @cuantil-de-orden @p25 @p75 @p10 @p90
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
terciles <- quantile(x, c(1/3, 2/3), type = 2)

###&Cuartiles----
#@cuartiles @cuantiles-cuartiles @cuartiles-cuantiles
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
cuartiles <- quantile(x, c(0.25, 0.50, 0.75), type = 2)

###&Quintiles----
#@quintiles @cuantiles-quintiles @quintiles-cuantiles
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
quintiles <- quantile(x, seq(0.2, 0.8, by = 0.2), type = 2)

###&Deciles----
#@deciles @cuantiles-deciles @deciles-cuantiles
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
deciles <- quantile(x, seq(0.1, 0.9, by = 0.1), type = 2)

###&Percentiles----
#@percentiles @cuantiles-percentiles @percentiles-cuantiles
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
p95 <- quantile(x, 0.95, type = 2)
p99 <- quantile(x, 0.99, type = 2)

###&Cuantiles en Intervalos----
#@cuantiles-en-intervalos @cuantiles-cuantiles-en-intervalos @cuantiles-en-intervalos-cuantiles @cuantiles-intervalos @intervalos-cuantiles @intervalos @por-intervalos @en-intervalos @cuantiles-cuantiles @intervalos-dados @intervalos-de-frecuencia
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
cuantil_int <- function(k) {
  pos <- which(Ni_int >= N_int * k)[1]
  Ni_ant <- ifelse(pos == 1, 0, Ni_int[pos - 1])
  return(L_inf[pos] + ((N_int * k - Ni_ant) / ni_int[pos]) * ai_int[pos])
}

Q1_int  <- cuantil_int(0.25)
Q3_int  <- cuantil_int(0.75)
D4_int  <- cuantil_int(0.40)
P95_int <- cuantil_int(0.95)

###&Porcentaje en Rango (Intervalos)----
#@porcentaje-en-rango @cuantiles-porcentaje-en-rango @porcentaje-en-rango-cuantiles @cuantiles-porcentaje @porcentaje-cuantiles @cuantiles-rango @rango-cuantiles @porcentaje-de-datos-entre @que-porcentaje-esta-por-debajo @porcentaje-de-la-poblacion-entre @que-porcentaje-de-datos-hay-entre @proporcion-de-datos-en-un-intervalo @entre-a-y-b @cuantos-datos-hay-entre @tanto-por-ciento-entre-dos-valores @area-entre-dos-valores @frecuencia-entre-dos-valores @maximo-menos-minimo @range @diferencia-entre-el-maximo-y-el-minimo @extension @dispersion-absoluta @recorrido-de-la-variable @max-menos-min @amplitud-total
#ERRORES POSIBLES: p debe estar entre 0 y 1; en intervalos debe existir una clase con Ni >= p*N y N > 0; con quantile usa type = 2 (metodo de la asignatura)
# Calcula el % de población entre dos valores límite (val_inf y val_sup) asumiendo distribución uniforme
pct_rango_int <- function(val_inf, val_sup) {
  total <- 0
  for (i in seq_along(ni_int)) {
    l_min <- max(L_inf[i], val_inf)
    l_max <- min(L_sup[i], val_sup)
    if (l_min < l_max) {
      proporcion <- (l_max - l_min) / (L_sup[i] - L_inf[i])
      total <- total + proporcion * ni_int[i]
    }
  }
  pct <- (total / sum(ni_int)) * 100
  print(paste0("Porcentaje de población entre ", val_inf, " y ", val_sup, ": ", pct, "%"))
  return(pct)
}

# Ejemplo de uso:
# pct_rango_int(3, 6)

##&Rango----
#@rango @rango-de-los-datos @rango-intercuartilico @recorrido @iqr
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Intercuantilico | Normal | Intervalo

###&Intercuantilico----
#@intercuantilico @rango-intercuantilico @intercuantilico-rango @q3-menos-q1 @amplitud-intercuartilica @diferencia-entre-cuartiles @recorrido-intercuartilico @dispersion-de-la-mitad-central @50-por-ciento-central
#ERRORES POSIBLES: necesita al menos un dato; el rango intercuartilico necesita Q1 y Q3 calculables
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
cuantil_int <- function(k) { pos <- which(Ni_int >= N_int * k)[1]; Ni_ant <- ifelse(pos == 1, 0, Ni_int[pos - 1]); L_inf[pos] + ((N_int * k - Ni_ant) / ni_int[pos]) * ai_int[pos] }
Q1_int <- cuantil_int(0.25); Q3_int <- cuantil_int(0.75)
#rango intercuantilico IQR
IQR(x)
RQ_int <- Q3_int - Q1_int

###&Normal----
#@rango-normal-l297
#ERRORES POSIBLES: necesita al menos un dato; el rango intercuartilico necesita Q1 y Q3 calculables
rango <- diff(range(x))
rango

###&Intervalo----
#@rango-intervalo-l302
#ERRORES POSIBLES: necesita al menos un dato; el rango intercuartilico necesita Q1 y Q3 calculables
rango_int <- max(L_sup) - min(L_inf)

##&Dibujos----
#@dibujos @boxplot @diagrama-de-caja @anomalos @outliers @histograma @diagrama-de-barras @sector-circular @poligono @frecuencias-acumuladas-grafico
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Diagrama Caja | Diagrama de barras | Diagrama de barras con fi | Sector circular | Diagrama de puntos | Histograma | Histograma de densidad | Poligono de frecuencias | Histograma con Polígono de Frecuencias Superpuesto | Diagrama de frecuencias acumuladas | Data frame

###&Diagrama Caja----
#@diagrama-caja @diagrama @caja @dibujos-diagrama-caja @diagrama-caja-dibujos @diagrama-de-cajas @caja-y-bigotes @dibujos-diagrama @diagrama-dibujos @dibujos-caja @caja-dibujos
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
boxplot(x, horizontal = TRUE, col = "lightblue")

####&Detectar Anomalos----
#@detectar-anomalos @detectar @diagrama-caja-detectar-anomalos @detectar-anomalos-diagrama-caja @datos-anomalos @detectar-outliers @diagrama-detectar @detectar-diagrama @diagrama-anomalos @anomalos-diagrama @caja-detectar @detectar-caja @caja-anomalos @anomalos-caja @box-plot @valores-atipicos @atipicos @bigotes @whiskers @cuartiles-grafico @valores-extremos @datos-fuera-de-rango @limites-de-los-bigotes @1-5-por-iqr @valores-raros
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
boxplot.stats(x)$out

####&TEORIA DATOS ANOMALOS: como detectarlos e interpretarlos (leve, fuerte y que hacer)----
#@teoria-datos-anomalos @interpretacion-de-datos-anomalos @interpretar-datos-anomalos @hay-datos-anomalos @interpretar-anomalos @anomalos-fuertes @anomalos-leves @quitar-anomalos @eliminar-anomalos @con-y-sin-anomalos @efecto-de-los-anomalos @limites-de-anomalos @hay-anomalos @como-afecta-un-anomalo @cuales-son-los-anomalos @x-sin-anomalos @extremos @dato-anomalo @dato-anomalo-fuerte @anomalo-fuerte @anomalo-leve @outlier-fuerte @outlier-extremo @dato-extremo @que-hacer-con-un-anomalo @que-hacer-con-un-outlier @efecto-de-un-outlier @robusto @robustas @medidas-robustas @mediana-robusta @media-no-representativa @la-media-no-es-representativa @media-sensible @1-5-iqr @3-iqr @limites-leves @limites-fuertes @q1-menos-1-5-iqr @q3-mas-1-5-iqr @interpretacion-del-diagrama-de-caja @interpretar-el-diagrama-de-caja @es-un-dato-anomalo @error-de-medida @teoria-datos @teoria-diagrama @teoria-caja @datos-anomalos-como @anomalos-como-detectarlos @como-detectarlos-e @detectarlos-e-interpretarlos @anomalos-como @como-detectarlos @detectarlos-e @e-interpretarlos @como @detectarlos @interpretarlos @diagrama-teoria @diagrama-datos @datos-diagrama @caja-teoria @caja-datos @datos-caja
#ERRORES POSIBLES: necesita datos numericos en x (CASO 1, 2 o 4); con tabla de intervalos no se detectan anomalos individuales (necesitas los datos sueltos)
#(requisitos: x, Q1 y Q3 del vector de datos; para ver el efecto de quitarlos, ejecuta los calculos con x y con x_sin)
#DEFINICION: anomalo (atipico, outlier) = dato fuera de [Q1 - 1.5*IQR , Q3 + 1.5*IQR] (los "bigotes" del diagrama de caja);  anomalo FUERTE (extremo) = fuera de [Q1 - 3*IQR , Q3 + 3*IQR].  IQR = Q3 - Q1.
#COMO INTERPRETARLO:  1) mira si es un ERROR (mal medido, mal copiado: se corrige o se quita) o un dato REAL raro (se mantiene y se menciona).
#   2) Un anomalo (sobre todo FUERTE) arrastra la MEDIA, la VARIANZA/desviacion tipica, el cv, la asimetria y la curtosis; la MEDIANA, los cuartiles, el IQR y la moda casi NO se mueven (son ROBUSTOS).
#   3) Si hay un anomalo fuerte, di que la media NO es representativa y usa mediana e IQR en vez de media y desviacion tipica. Si el anomalo esta por la derecha: media > mediana (asimetria positiva); por la izquierda: media < mediana.
#   4) Siempre que quites anomalos, calcula las medidas CON y SIN ellos y compara (las de abajo).
Q <- quantile(x, c(0.25, 0.75)); IQR_x <- Q[2] - Q[1]
c(lim_inf_leve = Q[1] - 1.5 * IQR_x, lim_sup_leve = Q[2] + 1.5 * IQR_x)          # fuera de estos = anomalo
c(lim_inf_fuerte = Q[1] - 3 * IQR_x, lim_sup_fuerte = Q[2] + 3 * IQR_x)          # fuera de estos = anomalo FUERTE
x[x < Q[1] - 1.5 * IQR_x | x > Q[2] + 1.5 * IQR_x]                               # anomalos (leves y fuertes)
x[x < Q[1] - 3 * IQR_x | x > Q[2] + 3 * IQR_x]                                   # solo los FUERTES (si sale numeric(0) no hay)
x_sin <- x[!(x < Q[1] - 1.5 * IQR_x | x > Q[2] + 1.5 * IQR_x)]                   # datos sin anomalos
rbind(con = c(media = mean(x), mediana = median(x), sd = sd(x)), sin = c(media = mean(x_sin), mediana = median(x_sin), sd = sd(x_sin)))   # efecto de los anomalos

###&Diagrama de barras----
#@barras @dibujos-diagrama-de-barras @diagrama-de-barras-dibujos @grafico-de-barras @barras-de-frecuencias @barras-verticales @barras-separadas @dibujos-barras @barras-dibujos @barplot @variable-discreta-grafico @frecuencias-grafico @bar-chart @grafico-de-columnas
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
barplot(table(x), xlab = "Valores de x", ylab = "ni", col = "magenta")

####&Intervalo----
#@intervalo-de-clase @centro-del-intervalo @diagrama-intervalo @intervalo-diagrama @barras-intervalo @intervalo-barras @diagrama-de-barras-intervalo @intervalo-diagrama-de-barras
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
barplot(ni_int, names.arg = paste0("[", L_inf, ",", L_sup, ")"), xlab = "Intervalos", ylab = "ni", col = "magenta")

###&Diagrama de barras con fi ----
#@diagrama-de-barras-con-fi @barras-con-fi @dibujos-diagrama-de-barras-con-fi @diagrama-de-barras-con-fi-dibujos @dibujos-fi @fi-dibujos @proporciones @porcentajes @tanto-por-uno @tanto-por-ciento @prop-table @ni-entre-n @probabilidad-empirica
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
barplot(table(x)/length(x), xlab = "Valores de x", ylab = "fi", col = "darkgreen")

####&Intervalo----
#@fi-intervalo @intervalo-fi
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
N_int_temp <- sum(ni_int)
barplot(ni_int / N_int_temp, names.arg = paste0("[", L_inf, ",", L_sup, ")"), xlab = "Intervalos", ylab = "fi", col = "darkgreen")

###&Sector circular----
#@sector @circular @dibujos-sector-circular @sector-circular-dibujos @grafico-circular @diagrama-circular @dibujos-sector @sector-dibujos @dibujos-circular @circular-dibujos @tarta @pie @pie-chart @diagrama-de-sectores @queso @porcentajes-grafico @grafico-de-tarta @sectores @donut @proporciones-grafico
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
sec <- c("Química", "Matemáticas", "Física", "Biología")
matr <- c(1500, 750, 1000, 500)
porcentajes <- round(matr / sum(matr) * 100)
etiquetas <- paste(sec, porcentajes, "%")
pie(matr, labels = etiquetas, main = "Distribución por Sección", col = rainbow(length(sec)))

###&Diagrama de puntos----
#@diagrama-de-puntos @puntos @dibujos-diagrama-de-puntos @diagrama-de-puntos-dibujos @grafico-de-puntos @dibujos-puntos @puntos-dibujos @valores-como-puntos @diagrama-de-dispersion-unidimensional @dotchart @stripchart @dot-plot
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
plot(table(x), type = "p", pch = 19, cex = 1.5, xlab = "Valores de x", ylab = "ni", col = "yellow")

####&Intervalo----
#@puntos-intervalo @intervalo-puntos @diagrama-de-puntos-intervalo @intervalo-diagrama-de-puntos
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
xi_int_temp <- (L_inf + L_sup) / 2
plot(xi_int_temp, ni_int, type = "p", pch = 19, cex = 1.5, xlab = "Marcas de clase", ylab = "ni", col = "yellow")

###&Histograma----
#@histograma-de-intervalos @dibujos-histograma @histograma-dibujos @histograma-con-intervalos-desiguales @hist @datos-agrupados-grafico @intervalos-grafico @barras-juntas @histogram @distribucion-grafica @forma-de-la-distribucion @rectangulos @area-igual-a-frecuencia
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
hist(x, xlab = "Valores de x", ylab = "ni", col = "pink", border = "black")

####&Intervalo----
#@histograma-intervalo @intervalo-histograma
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
limites <- c(L_inf, max(L_sup))
xi_int_temp <- (L_inf + L_sup) / 2
x_rep <- rep(xi_int_temp, ni_int)
hist(x_rep, breaks = limites, xlab = "Valores de x", ylab = "ni", col = "yellow", border = "black")

###&Histograma de densidad----
#@histograma-de-densidad @densidad @dibujos-histograma-de-densidad @histograma-de-densidad-dibujos @altura-densidad @dibujos-densidad @densidad-dibujos
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
hist(x, freq = FALSE, xlab = "Valores de x", ylab = "Densidad", col = "purple", border = "black")

####&Intervalo----
#@densidad-intervalo @intervalo-densidad @histograma-de-densidad-intervalo @intervalo-histograma-de-densidad
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
limites <- c(L_inf, max(L_sup))
xi_int_temp <- (L_inf + L_sup) / 2
x_rep <- rep(xi_int_temp, ni_int)
hist(x_rep, breaks = limites, freq = FALSE, xlab = "Valores de x", ylab = "Densidad", col = "purple", border = "black")

###&Poligono de frecuencias----
#@poligono-de-frecuencias @frecuencias @dibujos-poligono-de-frecuencias @poligono-de-frecuencias-dibujos @frecuencias-con-lineas @linea-de-frecuencias @dibujos-poligono @poligono-dibujos @dibujos-frecuencias @frecuencias-dibujos @grafico-de-lineas-de-frecuencias @lineas-uniendo-puntos-medios @marcas-de-clase-grafico @frecuency-polygon
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
h <- hist(x, plot = FALSE)
plot(h$mids, h$counts, type = "b", pch = 19, col = "red", lwd = 2, main = "Polígono de Frecuencias", xlab = "Marcas de Clase (x_i)", ylab = "Frecuencia Absoluta (n_i)")

####&Intervalo----
#@poligono-intervalo @intervalo-poligono @frecuencias-intervalo @intervalo-frecuencias @poligono-de-frecuencias-intervalo @intervalo-poligono-de-frecuencias
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
xi_int_temp <- (L_inf + L_sup) / 2
plot(xi_int_temp, ni_int, type = "b", pch = 19, col = "red", lwd = 2, main = "Polígono de Frecuencias (Intervalos)", xlab = "Marcas de Clase (x_i)", ylab = "Frecuencia Absoluta (n_i)")

###&Histograma con Polígono de Frecuencias Superpuesto----
#@histograma-de-frecuencias @frecuencias-superpuesto @histograma-con-poligono @superpuesto

####&Normal----
#@histograma-normal @normal-histograma @poligono-normal @normal-poligono @frecuencias-normal @normal-frecuencias
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
h <- hist(x, col = "yellow", border = "black", xlab = "Valores de x", ylab = "Frecuencia Absoluta (n_i)", main = "Histograma y Polígono de Frecuencias")
lines(c(h$mids[1] - diff(h$mids)[1], h$mids, h$mids[length(h$mids)] + diff(h$mids)[1]),
      c(0, h$counts, 0), type = "b", pch = 19, col = "blue", lwd = 2)

####&Intervalo----
#@dibujos-histograma-con-poligono-de-frecuencias-superpuesto-intervalo
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
limites <- c(L_inf, max(L_sup))
xi_int_temp <- (L_inf + L_sup) / 2
x_rep <- rep(xi_int_temp, ni_int)
ancho <- (L_sup - L_inf)[1]

h_int <- hist(x_rep, breaks = limites, col = "yellow", border = "black", xlab = "Valores de x", ylab = "Frecuencia Absoluta (n_i)", main = "Histograma y Polígono de Frecuencias (Intervalos)")
lines(c(xi_int_temp[1] - ancho, xi_int_temp, xi_int_temp[length(xi_int_temp)] + ancho),
      c(0, ni_int, 0), type = "b", pch = 19, col = "blue", lwd = 2)

###&Diagrama de frecuencias acumuladas----
#@diagrama-de-frecuencias-acumuladas @frecuencias-acumuladas @diagrama-de-frecuencias @acumuladas @poligono-de-frecuencias-acumuladas @diagrama-escalonado @grafico-de-las-acumuladas @dibujos-acumuladas @acumuladas-dibujos @ojiva @funcion-de-distribucion-empirica @ecdf @escalera @grafico-acumulado @curva-acumulada @funcion-escalonada
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
tab_abs <- table(x)
tab_acum <- cumsum(tab_abs)
plot(names(tab_acum), tab_acum, type = "o", pch = 19, col = "darkgreen", lwd = 2, main = "Diagrama de Frecuencias Acumuladas", xlab = "Valores de X", ylab = "Frecuencia Acumulada (N_i)")

####&Intervalo----
#@acumuladas-intervalo @intervalo-acumuladas
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
Ni_int_temp <- cumsum(ni_int)
plot(L_sup, Ni_int_temp, type = "o", pch = 19, col = "darkgreen", lwd = 2, main = "Diagrama de Frecuencias Acumuladas (Intervalos)", xlab = "Límites Superiores", ylab = "Frecuencia Acumulada (N_i)")

###&Data frame----
#@data-frame @data @frame @as-data-frame @dibujos-data-frame @data-frame-dibujos @dibujos-data @data-dibujos @dibujos-frame @frame-dibujos @dataframe @df @marco-de-datos @tabla-en-r
#ERRORES POSIBLES: necesita datos numericos; el histograma de intervalos necesita limites crecientes y amplitud > 0; el sector circular necesita frecuencias >= 0 con suma > 0
tabla_df <- as.data.frame(table(x))
names(tabla_df) <- c("x_i", "n_i")
tabla_df <- transform(tabla_df, f_i = n_i / sum(n_i), N_i = cumsum(n_i), F_i = cumsum(n_i / sum(n_i)))
print(tabla_df)

##&Cuasivarianza muestral----
#@cuasivarianza-muestral @cuasivarianza @muestral @varianza-muestral @var @sigma-cuadrado @s-cuadrado @medida-de-dispersion @variabilidad @variance @medida-de-variabilidad @cuanto-se-dispersan-los-datos @dispersion-de-los-datos @s2 @dividir-entre-n-menos-1 @insesgada @var-de-r @sample-variance @cuasi-varianza @estimador-insesgado @varianza-con-n-1 @varianza-de-r
#ERRORES POSIBLES: divide por n - 1: con un solo dato (n = 1) da NA porque n - 1 = 0
#@cuasivarianza @varianza-muestral
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
cuasivar <- var(x)

##&Varianza poblacional---- (varianza normal)
#@varianza-poblacional @varianza @varianza-corregida @varianza-de-clase @varianza-normal @varianza-con-n @varianza-de-la-poblacion @varianza-descriptiva @varianza-sesgada @varianza-de-los-datos @varianza-clasica @sigma-cuadrado-poblacional @dividir-entre-n @sigma2 @momento-central-de-orden-2 @m2-menos-media-al-cuadrado
#ERRORES POSIBLES: necesita n >= 1; vale 0 si todos los datos son iguales (no es un error); con intervalos usa marcas de clase y ni
#@varianza @varianza-poblacional
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Intervalo
varp <- function(x) var(x) * (length(x) - 1) / length(x)
varianza <- varp(x)

###&Intervalo----
#@varianza-intervalo @intervalo-varianza @poblacional-intervalo @intervalo-poblacional @varianza-poblacional-intervalo @intervalo-varianza-poblacional
#ERRORES POSIBLES: necesita n >= 1; vale 0 si todos los datos son iguales (no es un error); con intervalos usa marcas de clase y ni
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
varp_int <- sum(xi_int^2 * ni_int)/N_int - (sum(xi_int * ni_int)/N_int)^2
varp_int

##&Cuasidesviacion tipica muestral----
#@cuasidesviacion-tipica-muestral @cuasidesviacion-tipica @tipica-muestral @cuasidesviacion @desviacion-tipica-muestral @dispersion-tipica @desviacion-estandar-muestral @sd @sigma @raiz-de-la-varianza @standard-deviation @raiz-cuadrada-de-la-varianza @error-estandar @sd-de-r
#ERRORES POSIBLES: es la raiz de la cuasivarianza: necesita n >= 2 y varianza >= 0 (si sale negativa hay un error en los datos o en las marcas de clase)
#@cuasidesviacion @desviacion-muestral
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
cuasidesv <- sd(x)

##&Desviacion tipica poblacional----
#@desviacion-tipica-poblacional @desviacion-tipica @tipica-poblacional @desviacion-estandar @desviacion-respecto-a-la-media-al-cuadrado
#ERRORES POSIBLES: es la raiz de la varianza: la varianza no puede ser negativa (si lo es, hay un error en los datos o en las marcas de clase)
#@desviacion-tipica @desviacion-estandar @sigma
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Intervalo
#(requisitos: por si ejecutas este bloque suelto)
varp <- function(x) var(x) * (length(x) - 1) / length(x)
sdp <- function(x) sqrt(varp(x))
desvT <- sdp(x)

###&Intervalo----
#@desviacion-intervalo @intervalo-desviacion @tipica-intervalo @intervalo-tipica
#ERRORES POSIBLES: es la raiz de la varianza: la varianza no puede ser negativa (si lo es, hay un error en los datos o en las marcas de clase)
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
varp_int <- sum(xi_int^2 * ni_int)/N_int - (sum(xi_int * ni_int)/N_int)^2; sdp_int <- sqrt(varp_int)
sdp_int <- sqrt(varp_int)

##&Desviacion media----
#@desviacion-media @desviacion-absoluta-media @desviacion-respecto-de-la-media @desviacion-media-absoluta @desviacion-media-respecto-a-la-mediana @media-de-los-valores-absolutos @desviacion-respecto-de-la-mediana @dm @mean-absolute-deviation @mad @suma-de-valores-absolutos-entre-n @valor-absoluto
#ERRORES POSIBLES: necesita n >= 1 (o N = sum(ni) > 0 en tablas)
#@desviacion-media
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Intervalo
desvM <- mean(abs(x - mean(x)))

###&Intervalo----
#@desviacion-media-intervalo @intervalo-desviacion-media
#ERRORES POSIBLES: necesita n >= 1 (o N = sum(ni) > 0 en tablas)
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
xm_int <- weighted.mean(xi_int, ni_int)
desvM_int <- sum(abs(xi_int - xm_int) * ni_int) / N_int

##&Error cuadratico medio (ECM)----
#@error-cuadratico-medio @error-medio-cuadratico @error-cuadratico @cuadratico-medio @error-cuadratico-medio-univariante @error-cuadratico-medio-de-la-media @error @cuadratico @medio @error-cuadratico-respecto-a-c @ecm @ecm-respecto-a-un-valor @minimo-en-la-media @ecm-minimo @ecm-igual-a-varianza-mas-sesgo-al-cuadrado
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Respecto de la media (Normal) | Respecto de la media (Intervalos) | Respecto de la mediana (Normal) | Respecto de la mediana (Intervalos)

###&Respecto de la media (Normal)----
#@respecto-de-la-media @respecto @ecm-respecto-a-la-media @error-respecto @respecto-error @error-media @media-error @cuadratico-respecto @respecto-cuadratico @cuadratico-media @media-cuadratico @medio-respecto @respecto-medio @medio-media @media-medio
#ERRORES POSIBLES: se calcula respecto de un valor de referencia (media o mediana): necesita datos numericos y N > 0
ecm_media <- mean((x - mean(x))^2)

###&Respecto de la media (Intervalos)----
#@error-cuadratico-medio-respecto-de-la-media
#ERRORES POSIBLES: se calcula respecto de un valor de referencia (media o mediana): necesita datos numericos y N > 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
xm_int <- weighted.mean(xi_int, ni_int)
ecm_media_int <- sum(ni_int * (xi_int - xm_int)^2) / N_int

###&Respecto de la mediana (Normal)----
#@respecto-de-la-mediana @error-mediana @mediana-error @cuadratico-mediana @mediana-cuadratico @medio-mediana @mediana-medio @percentil-50 @p50 @segundo-cuartil @q2 @median @punto-medio-de-los-datos @el-50-por-ciento @valor-que-deja-la-mitad @dato-central @posicion-central @mitad-de-los-datos @50-por-ciento
#ERRORES POSIBLES: se calcula respecto de un valor de referencia (media o mediana): necesita datos numericos y N > 0
ecm_mediana <- mean((x - median(x))^2)

###&Respecto de la mediana (Intervalos)----
#@error-cuadratico-medio-respecto-de-la-mediana
#ERRORES POSIBLES: se calcula respecto de un valor de referencia (media o mediana): necesita datos numericos y N > 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
pos_med <- which(Ni_int >= N_int / 2)[1]; Ni_ant_med <- ifelse(pos_med == 1, 0, Ni_int[pos_med - 1])
median_int <- L_inf[pos_med] + ((N_int / 2 - Ni_ant_med) / ni_int[pos_med]) * ai_int[pos_med]
ecm_mediana_int <- sum(ni_int * (xi_int - median_int)^2) / N_int

##&Pearson Dispersion----
#@pearson-dispersion @comparar-dispersion @dispersion-adimensional @cv-de-pearson @coeficiente-de-variacion-de-pearson @coeficiente-de-variacion @cv @sd-entre-media @desviacion-entre-media @homogeneidad @mas-homogenea @mas-homogeneo @sin-unidades @comparar-variabilidad @menor-cv @mayor-cv @en-porcentaje @desviacion-tipica-entre-la-media @sigma-entre-mu @que-variable-es-mas-dispersa @que-grupo-es-mas-homogeneo @representatividad-de-la-media @representatividad
#ERRORES POSIBLES: CV = sd/|media|: no se puede si la media es 0 (division por 0) y no tiene sentido si la variable puede tomar valores negativos
#@coeficiente-de-variacion @cv @homogeneidad @variacion-de-pearson
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Intervalo | Comparar dos variables (la de menor CV es más homogénea)
#(requisitos: por si ejecutas este bloque suelto)
varp <- function(x) var(x) * (length(x) - 1) / length(x); sdp <- function(x) sqrt(varp(x))
#cercano a cero es mejor
cv <- function(x) sdp(x) / abs(mean(x))
cv(x)           # en tanto por uno
cv(x) * 100     # en %

###&Intervalo----
#@dispersion-intervalo @intervalo-dispersion @pearson-dispersion-intervalo @intervalo-pearson-dispersion
#ERRORES POSIBLES: CV = sd/|media|: no se puede si la media es 0 (division por 0) y no tiene sentido si la variable puede tomar valores negativos
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
xm_int <- weighted.mean(xi_int, ni_int)
varp_int <- sum(xi_int^2 * ni_int)/N_int - (sum(xi_int * ni_int)/N_int)^2; sdp_int <- sqrt(varp_int)
cv_int <- sdp_int / abs(xm_int)
cv_int * 100

###&Comparar dos variables (la de menor CV es más homogénea)----
#@comparar-dos-variables @comparar-dos @dos-variables @comparar-dos-grupos @pearson-comparar @comparar-pearson @pearson-dos @dos-pearson @pearson-variables @variables-pearson @dispersion-comparar @dispersion-dos @dos-dispersion @dispersion-variables @variables-dispersion
# x1 y x2 son las dos variables
# cv(x1); cv(x2) # Comentado para evitar errores si x1/x2 no existen

##&Variable tipificada (z)----
#@variable-tipificada @variable @tipificada @normalizar-variable @tipificar-una-variable @tipificacion @puntuacion-z @valor-z @estandarizar @estandarizacion @z-score @x-menos-media-entre-sd @valor-tipico @scale @valor-estandarizado @puntuacion-tipica @tipificar @en-cuantas-desviaciones-esta @desviaciones-tipicas-por-encima-de-la-media @comparar-posiciones-relativas @dato-mas-alto-relativamente @media-0-y-varianza-1 @media-cero-y-desviacion-uno
#ERRORES POSIBLES: z = (x - media)/sd: no se puede si sd = 0 (todos los datos iguales, division por 0)
#@tipificar @tipificada @z @puntuacion-tipica
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Un valor concreto | Intervalo | Comparar un valor en dos grupos distintos
#(requisitos: por si ejecutas este bloque suelto)
varp <- function(x) var(x) * (length(x) - 1) / length(x); sdp <- function(x) sqrt(varp(x))
tipifica <- function(x) (x - mean(x)) / sdp(x)   # tipifica todo el vector

###&Un valor concreto----
#@valor-concreto @valor @concreto @variable-valor @valor-variable @variable-concreto @concreto-variable @tipificada-valor @valor-tipificada @tipificada-concreto @concreto-tipificada
#ERRORES POSIBLES: z = (x - media)/sd: no se puede si sd = 0 (todos los datos iguales, division por 0)
# v = valor que quieres tipificar
z <- function(v, x) (v - mean(x)) / sdp(x)
# z(v, x) # Comentado para que no falle si v no existe

###&Intervalo----
#@variable-intervalo @intervalo-variable @tipificada-intervalo @intervalo-tipificada @variable-tipificada-intervalo @intervalo-variable-tipificada
# z_int <- (v - xm_int) / sdp_int

###&Comparar un valor en dos grupos distintos----
#@comparar-un-valor-en-dos-grupos-distintos @comparar-un-valor-en-dos-grupos @dos-grupos-distintos @dos-grupos @grupos-distintos @comparar-un-valor @valor-en-dos @grupos @distintos @variable-comparar @comparar-variable @variable-dos @dos-variable @tipificada-comparar @comparar-tipificada @tipificada-dos @dos-tipificada
# z(v1, x1)   # valor v1 dentro de su grupo x1
# z(v2, x2)   # valor v2 dentro de su grupo x2
# el que tenga mayor z está mejor posicionado respecto a su grupo

##&Dispersion relativa----
#@dispersion-relativa @medida-de-dispersion-relativa
#ERRORES POSIBLES: divide por la media o por sd: no se puede si valen 0
#@dispersion-relativa
#(requisitos: por si ejecutas este bloque suelto)
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
varp <- function(x) var(x) * (length(x) - 1) / length(x); sdp <- function(x) sqrt(varp(x))
tipifica <- function(x) (x - mean(x)) / sdp(x)
# tipifica(x) # Comentado para evitar print excesivo en output global

##&Momentos----
#@momentos @momentos-centrales @momentos-de-orden @momentos-de-la-distribucion @formulas-de-momentos @momentos-ordinarios @momentos-respecto-al-origen @momentos-respecto-a-la-media @momentos-de-orden-tres @momentos-de-orden-cuatro @momentos-de-orden-r-s @m1-m2-m3-m4
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Momento general | Momento ordinario | Momento central

###&TEORIA MOMENTOS----
#@teoria-momentos @teoria-momentos-momentos @momentos-teoria-momentos @momentos-teoria @resumen-teorico @apuntes @recordatorio @como-funciona @definicion @que-es @explicacion @base-teorica @repaso @conceptos
#las m son para los momentos ordinarios y las u para los centrales
#MOMENTOS ORDINARIOS
#m0 = 1
#m1 = media
#m2 = varianza + media
#m3 = u3 + 3m1m2 - 3m1^2 (IMPORTANTE QUE u3 EN DISTRIBUCIONES SIMETRICAS ES 0)
#m4 = u4 + 4m1m3 - 6(m1^2)m2 + 3m1^4
#MOMENTOS CENTRALES
#u0 = 1
#u1 = 0
#u2 = m2 - m1^2 = varianza
#u3 = m3 - 3m1m2 + 2mi^3
#u4 = m4 - 4m1m3 + 6(m1^2) - 3m1^4
#COMO SE COMPORTAN ESTOS VALORES DEPENDIENDO DE LA DISTRIBUCION
#SIMETRICAS
#media = mediana = moda = m1
#u3 = 0
#u5 = 0
#g1(asimetria de fisher) = 0
#FORMA DE CAMPANA
#HEREDA TODAS LAS PROPIEDADES DE SER SIMETRICA!!!
#u4 = 3*varianza^2 = 3*(u2)^2

###&Momento general----
#@momento-general @momento @general @momentos-momento-general @momento-general-momentos @momentos-momento @momento-momentos @momentos-general @general-momentos @momento-de-orden-r @momento-de-orden-uno @momento-de-orden-dos @mu2 @m1 @m2 @a-r @alfa-r @r-esimo @m3 @m4 @mu3 @mu4 @a-0 @b-0
#ERRORES POSIBLES: el orden r debe ser un entero >= 0; con intervalos usa las marcas de clase; necesita N > 0
gmomento <- function(x, c, r) mean((x - c)^r)

###&Momento ordinario----
#@momento-ordinario @ordinario @momentos-momento-ordinario @momento-ordinario-momentos @momentos-ordinario @ordinario-momentos
#ERRORES POSIBLES: el orden r debe ser un entero >= 0; con intervalos usa las marcas de clase; necesita N > 0
#(requisitos: por si ejecutas este bloque suelto)
gmomento <- function(x, c, r) mean((x - c)^r)
omomento <- function(x, r) gmomento(x, 0, r)
omomento(x, 2)

####&Intervalo----
#@momento-intervalo @intervalo-momento @ordinario-intervalo @intervalo-ordinario @momento-ordinario-intervalo @intervalo-momento-ordinario
#ERRORES POSIBLES: el orden r debe ser un entero >= 0; con intervalos usa las marcas de clase; necesita N > 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
tomomento_int <- function(xi, ni, r) sum((xi^r * ni)) / sum(ni)
m1_int <- tomomento_int(xi_int, ni_int, 1)
m2_int <- tomomento_int(xi_int, ni_int, 2)

###&Momento central----
#@momento-central @central @momentos-momento-central @momento-central-momentos @momentos-central @central-momentos
#ERRORES POSIBLES: el orden r debe ser un entero >= 0; con intervalos usa las marcas de clase; necesita N > 0
#(requisitos: por si ejecutas este bloque suelto)
gmomento <- function(x, c, r) mean((x - c)^r)
cmomento <- function(x, r) gmomento(x, mean(x), r)
cmomento(x, 2)

####&Intervalo----
#@central-intervalo @intervalo-central @momento-central-intervalo @intervalo-momento-central
#ERRORES POSIBLES: el orden r debe ser un entero >= 0; con intervalos usa las marcas de clase; necesita N > 0
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
fcmomento_int <- function(xi, ni, r) {
  xm <- sum(xi * ni) / sum(ni)
  return(sum(((xi - xm)^r * ni)) / sum(ni))
}
u2_int <- fcmomento_int(xi_int, ni_int, 2)
u3_int <- fcmomento_int(xi_int, ni_int, 3)
u4_int <- fcmomento_int(xi_int, ni_int, 4)

##&Asimetria----
#@asimetria @coeficiente-de-asimetria @asimetria-positiva @asimetria-negativa @indice-de-asimetria @simetria @sesgo @fisher-g1
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Fisher | Pearson

###&Fisher----
#@fisher @asimetria-fisher @fisher-asimetria @coeficiente-de-asimetria-de-fisher @g1 @skewness @cola-a-la-derecha @cola-a-la-izquierda @simetrica @grado-de-simetria @sesgada @asimetrico @asimetrica-por-la-derecha @asimetrica-por-la-izquierda @mu3-entre-sigma-al-cubo @media-menos-moda-entre-sigma @3-por-media-menos-mediana-entre-sigma @sesgado-a-la-derecha @sesgado-a-la-izquierda
#ERRORES POSIBLES: g1 y el coeficiente de Pearson dividen por sd^3 o sd: no se pueden calcular si sd = 0 (todos los datos iguales); Pearson ademas necesita la moda
#(requisitos: por si ejecutas este bloque suelto)
gmomento <- function(x, c, r) mean((x - c)^r); cmomento <- function(x, r) gmomento(x, mean(x), r)
varp <- function(x) var(x) * (length(x) - 1) / length(x); sdp <- function(x) sqrt(varp(x))
g1 <- function(x) cmomento(x, 3) / sdp(x)^3
g1(x)

####&Intervalo----
#@fisher-intervalo @intervalo-fisher
#ERRORES POSIBLES: g1 y el coeficiente de Pearson dividen por sd^3 o sd: no se pueden calcular si sd = 0 (todos los datos iguales); Pearson ademas necesita la moda
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
varp_int <- sum(xi_int^2 * ni_int)/N_int - (sum(xi_int * ni_int)/N_int)^2; sdp_int <- sqrt(varp_int)
fcmomento_int <- function(xi, ni, r) { xm <- sum(xi * ni) / sum(ni); sum(((xi - xm)^r * ni)) / sum(ni) }
u3_int <- fcmomento_int(xi_int, ni_int, 3)
g1_int <- u3_int / (sdp_int^3)

###&Pearson----
#@asimetria-pearson @pearson-asimetria @coeficiente-de-asimetria-de-pearson
#ERRORES POSIBLES: g1 y el coeficiente de Pearson dividen por sd^3 o sd: no se pueden calcular si sd = 0 (todos los datos iguales); Pearson ademas necesita la moda
#(requisitos: por si ejecutas este bloque suelto)
varp <- function(x) var(x) * (length(x) - 1) / length(x); sdp <- function(x) sqrt(varp(x))
tab <- table(x); moda <- as.numeric(names(tab[tab == max(tab)]))
# Coeficiente de Asimetria de Pearson (Ap = (media - Moda) / sdp)
# Si Ap = 0  -> Simetrica
# Si Ap > 0  -> Asimetrica a la derecha
# Si Ap < 0  -> Asimetrica a la izquierda
mo_val <- moda[1]   # si hay varias modas, se usa la primera
Ap <- (mean(x) - mo_val) / sdp(x)

####&Intervalo----
#@pearson-intervalo @intervalo-pearson
#ERRORES POSIBLES: g1 y el coeficiente de Pearson dividen por sd^3 o sd: no se pueden calcular si sd = 0 (todos los datos iguales); Pearson ademas necesita la moda
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
xm_int <- weighted.mean(xi_int, ni_int)
varp_int <- sum(xi_int^2 * ni_int)/N_int - (sum(xi_int * ni_int)/N_int)^2; sdp_int <- sqrt(varp_int)
hi_int_mod <- ni_int / (L_sup - L_inf); pos_mod_num <- which.max(hi_int_mod)
hi_ant <- ifelse(pos_mod_num == 1, 0, hi_int_mod[pos_mod_num - 1]); hi_sig <- ifelse(pos_mod_num == length(hi_int_mod), 0, hi_int_mod[pos_mod_num + 1])
delta1 <- hi_int_mod[pos_mod_num] - hi_ant; delta2 <- hi_int_mod[pos_mod_num] - hi_sig
moda_int <- L_inf[pos_mod_num] + (delta1 / (delta1 + delta2)) * (L_sup - L_inf)[pos_mod_num]
Ap_int <- (xm_int - moda_int) / sdp_int

##&Curtosis de fisher----
#@curtosis-de-fisher @fisher-curtosis @curtosis @coeficiente-de-curtosis @exceso-de-curtosis @kurtosis @g2 @apuntamiento @aplastamiento @leptocurtica @mesocurtica @platicurtica @forma @colas-pesadas @achatamiento @mu4-entre-sigma-a-la-cuarta-menos-3 @grado-de-apuntamiento @mas-apuntada-que-la-normal @mas-aplastada-que-la-normal @distribucion-normal-comparacion @apuntada @aplastada
#ERRORES POSIBLES: g2 divide por sd^4: no se puede si sd = 0 (todos los datos iguales)
#@curtosis @g2 @apuntamiento @leptocurtica @platicurtica
#(requisitos: por si ejecutas este bloque suelto)
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
gmomento <- function(x, c, r) mean((x - c)^r); cmomento <- function(x, r) gmomento(x, mean(x), r)
varp <- function(x) var(x) * (length(x) - 1) / length(x); sdp <- function(x) sqrt(varp(x))
g2 <- function(x) cmomento(x, 4) / sdp(x)^4 - 3
g2(x)

####&Intervalo----
#@curtosis-intervalo @intervalo-curtosis @curtosis-de-fisher-intervalo @intervalo-curtosis-de-fisher
#ERRORES POSIBLES: g2 divide por sd^4: no se puede si sd = 0 (todos los datos iguales)
#(requisitos: por si ejecutas este bloque suelto)
xi_int <- (L_inf + L_sup) / 2; ai_int <- L_sup - L_inf; hi_int <- ni_int / ai_int
Ni_int <- cumsum(ni_int); N_int <- sum(ni_int)
varp_int <- sum(xi_int^2 * ni_int)/N_int - (sum(xi_int * ni_int)/N_int)^2; sdp_int <- sqrt(varp_int)
fcmomento_int <- function(xi, ni, r) { xm <- sum(xi * ni) / sum(ni); sum(((xi - xm)^r * ni)) / sum(ni) }
u4_int <- fcmomento_int(xi_int, ni_int, 4)
g2_int <- (u4_int / (sdp_int^4)) - 3

##&Summary----
#@summary @summary-de-r @five-number-summary @resumen @resumen-estadistico @resumen-de-cinco-numeros @minimo-maximo-cuartiles @estadisticos-basicos @descriptivos @estadisticos-descriptivos @resumen-rapido @fivenum @estadisticos-principales
#ERRORES POSIBLES: necesita datos numericos
#@summary @resumen-estadistico
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
summary(x)


#&Tema 2 Comandos ----
#>> =====================================================================================================
#>> COMO BUSCAR EN EL EXAMEN:  Cmd+F  con el NOMBRE DEL CALCULO (ej. "centro de gravedad", "covarianza", "mediana") y baja dentro de ese apartado
#>>   hasta la forma que te toque: Normal / Intervalo / con lm / CASO 5 (te dan las rectas)...
#>>   Cada calculo tiene TODAS sus formas juntas, debajo del titulo (linea FORMAS DE CALCULARLO). Nada esta centralizado por caso.
#>>   Tambien vale  @palabra  (ej. @centro-de-gravedad @correlacion): aparece una sola vez y te lleva al apartado.
#>>   ERRORES: encima de cada calculo hay una linea  #ERRORES POSIBLES:  que explica por que puede fallar (teoria). Cmd+F "ERRORES POSIBLES" las recorre todas.
#>>   INDICE: todos los titulos (apartados) llevan un & pegado justo despues de los almohadillas. Cmd+F con esas dos teclas seguidas (# y &, sin espacio) recorre SOLO los titulos con Enter.
#>> QUE CASO USAR (rellena SOLO el que te den):
#>>   CASO 1 = pares (x,y) | CASO 2 = doble entrada nij | CASO 3 = doble entrada con INTERVALOS | CASO 4 = frecuencias relativas fij
#>>   CASO 5 = te dan DOS RECTAS (sin datos; rellena p1,q1,s1,p2,q2,s2 y varX_dada) | CASO 6 = MIXTO (una variable en intervalos, la otra en valores)
#>>   TODO DE UNA VEZ: debajo de CADA caso hay un bloque '###&TODO de una vez (CASO n)' que calcula todo lo posible (medias, varianzas, r, rectas, MSE, R2, momentos). Cmd+F  TODO de una vez
#>>   En cada apartado: 'Normal' = casos 1,2,4,6 | 'Intervalo' = caso 3 | 'Mixto' = caso 6 | 'CASO 5' = te dan las rectas
#>> =====================================================================================================
#(Ejecuta SOLO el CASO que te den: todos guardan los datos en x e y)
#(Recuerda: var() y cov() de R son las CUASI (entre n-1). La de clase es *(n-1)/n)

##&CASO 1: Datos por pares (x_i, y_i)----
#@datos-por-pares @pares-de-datos @pares @datos-bivariantes @lista-de-pares @serie-de-pares @datos-x-e-y @datos-de-x-e-y-por-separado
#ERRORES POSIBLES: x e y deben ser vectores numericos de la MISMA longitud (son pares); si no, cov(), lm() y cor() dan error
x <- c(2, 4, 5, 7, 8, 10)
y <- c(3, 5, 6, 9, 9, 12)

###&TODO de una vez (CASO 1)----
#@todo-de-una-vez @todo @calcula-todo-de-una-vez @datos-por-pares-todo-de-una-vez @todo-de-una-vez-datos-por-pares @todo-calculado @calcular-todo @hacer-todo @todo-junto @datos-todo @todo-datos @datos-vez @vez-datos @pares-todo @todo-pares @pares-vez @vez-pares @todo-lo-posible @resolver-el-ejercicio-completo @todos-los-estadisticos @todas-las-medidas @bloque-completo @ejercicio-completo @solucion-completa @todos-los-datos @resumen-completo @todas-las-formulas
#ERRORES POSIBLES: x e y deben ser numericos y de la MISMA longitud; varX o varY = 0 (una variable constante) -> la recta, r y b dan NaN/Inf; n < 2 -> no hay varianza ni covarianza
#Calcula TODO lo posible de una vez (n, medias, varianzas, sd, covarianza, r, rectas Y/X y X/Y, MSE, R2 y TODOS los momentos de orden 1 a 4: ordinarios m_rs y centrales mu_rs).
#Para un momento concreto mira la tabla "mom" (r = exponente de x, s = exponente de y), p.ej. m22 y mu22 son la fila r=2, s=2.
#(requisitos: ejecuta antes el CASO de arriba: deja x e y listos)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n; sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n; r_xy <- cova / (sdX * sdY)
b_YX <- cova / varX; a_YX <- mediaY - b_YX * mediaX          # recta Y/X: y = a_YX + b_YX x
b_XY <- cova / varY; a_XY <- mediaX - b_XY * mediaY          # recta X/Y: x = a_XY + b_XY y
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
mom <- expand.grid(r = 0:4, s = 0:4); mom <- mom[mom$r + mom$s >= 1 & mom$r + mom$s <= 4, ]
mom$m  <- mapply(function(r, s) Mrs(r, s), mom$r, mom$s)                  # ordinarios m_rs
mom$mu <- mapply(function(r, s) Mrs(r, s, mediaX, mediaY), mom$r, mom$s)  # centrales mu_rs
res <- c(n = n, mediaX = mediaX, mediaY = mediaY, varX = varX, varY = varY, sdX = sdX, sdY = sdY, cov = cova, r = r_xy, R2 = r_xy^2,
         a_YX = a_YX, b_YX = b_YX, a_XY = a_XY, b_XY = b_XY, MSE_YX = varY * (1 - r_xy^2), MSE_XY = varX * (1 - r_xy^2),
         m10 = Mrs(1, 0), m01 = Mrs(0, 1), m20 = Mrs(2, 0), m02 = Mrs(0, 2), m11 = Mrs(1, 1),
         mu20 = Mrs(2, 0, mediaX, mediaY), mu02 = Mrs(0, 2, mediaX, mediaY), mu11 = Mrs(1, 1, mediaX, mediaY),
         mu22 = Mrs(2, 2, mediaX, mediaY), m22 = Mrs(2, 2))
res                                                           # valores completos
trunc4(res)                                                   # truncados a 4 decimales (lo que pide Moodle)
data.frame(r = mom$r, s = mom$s, m = trunc4(mom$m), mu = trunc4(mom$mu))   # momentos de orden 1 a 4 (truncados)

##&CASO 2: Tabla de doble entrada (xi en filas, yj en columnas, nij)----
#@tabla-de-doble-entrada @doble-entrada @tabla-de-doble @doble @entrada @tabla-de-contingencia @tabla-bidimensional @tabla-cruzada @tabla-xy @tabla-de-correlacion @tabla-bivariante @tabla-x-por-y @tabla-de-frecuencias-conjuntas @tabla-bidimensional-de-frecuencias @tabla-de-dos-variables @distribucion-conjunta @xi-en-filas @yj-en-columnas @matriz-de-frecuencias @x-en-filas-y-en-columnas @distribucion-bidimensional @matriz-de-nij @table-de-dos-variables
#ERRORES POSIBLES: la matriz nij debe tener length(xi) filas y length(yj) columnas (byrow = TRUE) y frecuencias >= 0; si no, matrix() avisa o rep() da error
xi <- c(1, 2, 3)
yj <- c(10, 20, 30, 40)
nij <- matrix(c(3, 2, 1, 0,
                1, 4, 2, 1,
                0, 1, 3, 5), nrow = length(xi), byrow = TRUE)   # se escribe FILA a FILA
dimnames(nij) <- list(x = xi, y = yj)        # nombres de filas y columnas (para que se vea X e Y en las marginales)
#pasar la tabla a datos por pares (cada par repetido nij veces)
x <- rep(rep(xi, each = length(yj)), as.vector(t(nij)))
y <- rep(rep(yj, times = length(xi)), as.vector(t(nij)))

###&TODO de una vez (CASO 2)----
#@tabla-todo @todo-tabla @tabla-vez @vez-tabla @doble-todo @todo-doble @doble-vez @vez-doble @entrada-todo @todo-entrada @entrada-vez @vez-entrada
#ERRORES POSIBLES: x e y deben ser numericos y de la MISMA longitud; varX o varY = 0 (una variable constante) -> la recta, r y b dan NaN/Inf; n < 2 -> no hay varianza ni covarianza
#Calcula TODO lo posible de una vez (n, medias, varianzas, sd, covarianza, r, rectas Y/X y X/Y, MSE, R2 y TODOS los momentos de orden 1 a 4: ordinarios m_rs y centrales mu_rs).
#Para un momento concreto mira la tabla "mom" (r = exponente de x, s = exponente de y), p.ej. m22 y mu22 son la fila r=2, s=2.
#(requisitos: ejecuta antes el CASO de arriba: deja x e y listos)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n; sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n; r_xy <- cova / (sdX * sdY)
b_YX <- cova / varX; a_YX <- mediaY - b_YX * mediaX          # recta Y/X: y = a_YX + b_YX x
b_XY <- cova / varY; a_XY <- mediaX - b_XY * mediaY          # recta X/Y: x = a_XY + b_XY y
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
mom <- expand.grid(r = 0:4, s = 0:4); mom <- mom[mom$r + mom$s >= 1 & mom$r + mom$s <= 4, ]
mom$m  <- mapply(function(r, s) Mrs(r, s), mom$r, mom$s)                  # ordinarios m_rs
mom$mu <- mapply(function(r, s) Mrs(r, s, mediaX, mediaY), mom$r, mom$s)  # centrales mu_rs
res <- c(n = n, mediaX = mediaX, mediaY = mediaY, varX = varX, varY = varY, sdX = sdX, sdY = sdY, cov = cova, r = r_xy, R2 = r_xy^2,
         a_YX = a_YX, b_YX = b_YX, a_XY = a_XY, b_XY = b_XY, MSE_YX = varY * (1 - r_xy^2), MSE_XY = varX * (1 - r_xy^2),
         m10 = Mrs(1, 0), m01 = Mrs(0, 1), m20 = Mrs(2, 0), m02 = Mrs(0, 2), m11 = Mrs(1, 1),
         mu20 = Mrs(2, 0, mediaX, mediaY), mu02 = Mrs(0, 2, mediaX, mediaY), mu11 = Mrs(1, 1, mediaX, mediaY),
         mu22 = Mrs(2, 2, mediaX, mediaY), m22 = Mrs(2, 2))
res                                                           # valores completos
trunc4(res)                                                   # truncados a 4 decimales (lo que pide Moodle)
data.frame(r = mom$r, s = mom$s, m = trunc4(mom$m), mu = trunc4(mom$mu))   # momentos de orden 1 a 4 (truncados)

##&CASO 3: Tabla de doble entrada con intervalos----
#@tabla-de-doble-entrada-con-intervalos @entrada-con-intervalos
#ERRORES POSIBLES: Lx_inf/Lx_sup y Ly_inf/Ly_sup deben tener longitud acorde con las filas y columnas de nij, con L_sup > L_inf; si no, las marcas de clase salen mal
Lx_inf <- c(0, 10, 20)
Lx_sup <- c(10, 20, 30)
Ly_inf <- c(0, 5, 10, 15)
Ly_sup <- c(5, 10, 15, 20)
nij <- matrix(c(4, 2, 1, 0,
                1, 5, 3, 1,
                0, 1, 4, 6), nrow = length(Lx_inf), byrow = TRUE)
#marcas de clase
xi <- (Lx_inf + Lx_sup) / 2
yj <- (Ly_inf + Ly_sup) / 2
#pasar a datos por pares
x <- rep(rep(xi, each = length(yj)), as.vector(t(nij)))
y <- rep(rep(yj, times = length(xi)), as.vector(t(nij)))
#(si un intervalo es abierto, "mas de 20", se suele tomar la misma amplitud que el anterior)

###&TODO de una vez (CASO 3)----
#@tabla-de-doble-entrada-con-intervalos-todo-de-una-vez
#ERRORES POSIBLES: x e y deben ser numericos y de la MISMA longitud; varX o varY = 0 (una variable constante) -> la recta, r y b dan NaN/Inf; n < 2 -> no hay varianza ni covarianza
#Calcula TODO lo posible de una vez (n, medias, varianzas, sd, covarianza, r, rectas Y/X y X/Y, MSE, R2 y TODOS los momentos de orden 1 a 4: ordinarios m_rs y centrales mu_rs).
#Para un momento concreto mira la tabla "mom" (r = exponente de x, s = exponente de y), p.ej. m22 y mu22 son la fila r=2, s=2.
#(requisitos: ejecuta antes el CASO de arriba: deja x e y listos)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n; sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n; r_xy <- cova / (sdX * sdY)
b_YX <- cova / varX; a_YX <- mediaY - b_YX * mediaX          # recta Y/X: y = a_YX + b_YX x
b_XY <- cova / varY; a_XY <- mediaX - b_XY * mediaY          # recta X/Y: x = a_XY + b_XY y
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
mom <- expand.grid(r = 0:4, s = 0:4); mom <- mom[mom$r + mom$s >= 1 & mom$r + mom$s <= 4, ]
mom$m  <- mapply(function(r, s) Mrs(r, s), mom$r, mom$s)                  # ordinarios m_rs
mom$mu <- mapply(function(r, s) Mrs(r, s, mediaX, mediaY), mom$r, mom$s)  # centrales mu_rs
res <- c(n = n, mediaX = mediaX, mediaY = mediaY, varX = varX, varY = varY, sdX = sdX, sdY = sdY, cov = cova, r = r_xy, R2 = r_xy^2,
         a_YX = a_YX, b_YX = b_YX, a_XY = a_XY, b_XY = b_XY, MSE_YX = varY * (1 - r_xy^2), MSE_XY = varX * (1 - r_xy^2),
         m10 = Mrs(1, 0), m01 = Mrs(0, 1), m20 = Mrs(2, 0), m02 = Mrs(0, 2), m11 = Mrs(1, 1),
         mu20 = Mrs(2, 0, mediaX, mediaY), mu02 = Mrs(0, 2, mediaX, mediaY), mu11 = Mrs(1, 1, mediaX, mediaY),
         mu22 = Mrs(2, 2, mediaX, mediaY), m22 = Mrs(2, 2))
res                                                           # valores completos
trunc4(res)                                                   # truncados a 4 decimales (lo que pide Moodle)
data.frame(r = mom$r, s = mom$s, m = trunc4(mom$m), mu = trunc4(mom$mu))   # momentos de orden 1 a 4 (truncados)

##&CASO 4: Tabla de frecuencias RELATIVAS (fij)----
#@frecuencias-relativas @tabla-de-relativas @frecuencias-relativas-conjuntas @tabla-de-fij @tabla-de-probabilidades @suma-de-la-tabla-igual-a-1
#ERRORES POSIBLES: la tabla fij debe sumar 1 (sum(fij)); si te dan decimales redondeados, ajusta N_f; round(fij*N_f) debe dar enteros >= 0
xi <- c(0, 1)
yj <- c(1, 2, 3)
fij <- matrix(c(0.10, 0.20, 0.10,
                0.15, 0.30, 0.15), nrow = length(xi), byrow = TRUE)
dimnames(fij) <- list(x = xi, y = yj)        # nombres de filas y columnas (para que se vea X e Y en las marginales)
#para poder usar rep, se pasa a "absolutas" multiplicando por N
#N_f = N si te lo dan; si no, 100 con 2 decimales (1000 con 3 decimales...)
N_f <- 100
sum(fij)                     # tiene que dar 1
nij <- round(fij * N_f)
x <- rep(rep(xi, each = length(yj)), as.vector(t(nij)))
y <- rep(rep(yj, times = length(xi)), as.vector(t(nij)))

###&TODO de una vez (CASO 4)----
#@frecuencias-todo @todo-frecuencias @frecuencias-vez @vez-frecuencias @relativas-todo @todo-relativas @relativas-vez @vez-relativas
#ERRORES POSIBLES: x e y deben ser numericos y de la MISMA longitud; varX o varY = 0 (una variable constante) -> la recta, r y b dan NaN/Inf; n < 2 -> no hay varianza ni covarianza
#Calcula TODO lo posible de una vez (n, medias, varianzas, sd, covarianza, r, rectas Y/X y X/Y, MSE, R2 y TODOS los momentos de orden 1 a 4: ordinarios m_rs y centrales mu_rs).
#Para un momento concreto mira la tabla "mom" (r = exponente de x, s = exponente de y), p.ej. m22 y mu22 son la fila r=2, s=2.
#(requisitos: ejecuta antes el CASO de arriba: deja x e y listos)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n; sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n; r_xy <- cova / (sdX * sdY)
b_YX <- cova / varX; a_YX <- mediaY - b_YX * mediaX          # recta Y/X: y = a_YX + b_YX x
b_XY <- cova / varY; a_XY <- mediaX - b_XY * mediaY          # recta X/Y: x = a_XY + b_XY y
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
mom <- expand.grid(r = 0:4, s = 0:4); mom <- mom[mom$r + mom$s >= 1 & mom$r + mom$s <= 4, ]
mom$m  <- mapply(function(r, s) Mrs(r, s), mom$r, mom$s)                  # ordinarios m_rs
mom$mu <- mapply(function(r, s) Mrs(r, s, mediaX, mediaY), mom$r, mom$s)  # centrales mu_rs
res <- c(n = n, mediaX = mediaX, mediaY = mediaY, varX = varX, varY = varY, sdX = sdX, sdY = sdY, cov = cova, r = r_xy, R2 = r_xy^2,
         a_YX = a_YX, b_YX = b_YX, a_XY = a_XY, b_XY = b_XY, MSE_YX = varY * (1 - r_xy^2), MSE_XY = varX * (1 - r_xy^2),
         m10 = Mrs(1, 0), m01 = Mrs(0, 1), m20 = Mrs(2, 0), m02 = Mrs(0, 2), m11 = Mrs(1, 1),
         mu20 = Mrs(2, 0, mediaX, mediaY), mu02 = Mrs(0, 2, mediaX, mediaY), mu11 = Mrs(1, 1, mediaX, mediaY),
         mu22 = Mrs(2, 2, mediaX, mediaY), m22 = Mrs(2, 2))
res                                                           # valores completos
trunc4(res)                                                   # truncados a 4 decimales (lo que pide Moodle)
data.frame(r = mom$r, s = mom$s, m = trunc4(mom$m), mu = trunc4(mom$mu))   # momentos de orden 1 a 4 (truncados)

##&CASO 5: Te dan las dos rectas de regresion (p*x + q*y = s)----
#@te-dan-las-dos-rectas-de-regresion @dos-rectas-de-regresion @te-dan-las-rectas @dan-las-dos @rectas-de-regresion @rectas-de-regresion-dadas @ecuaciones-de-regresion
#ERRORES POSIBLES: cada recta como p*x + q*y = s (con su SIGNO); las dos no pueden ser paralelas ni iguales (p1*q2 - q1*p2 distinto de 0); pon varX_dada o varY_dada (la otra en NA); p y q distintos de 0
#Aqui NO hay datos x e y: solo las dos rectas. Aqui solo se RELLENAN los numeros; cada calculo (centro de gravedad, r, covarianza, MSE...)
#esta en su apartado: busca el calculo con Cmd+F y baja hasta el bloque que pone "CASO 5".
#COMO RELLENARLO: cada recta se deja en la forma  p*x + q*y = s
#   p = numero que acompana a x ;  q = numero que acompana a y (CON SU SIGNO) ;  s = el numero que va solo, a la derecha
#   ejemplo:  x - 2y = 4       ->  p = 1,  q = -2,  s = 4
#   ejemplo:  2x - 9y = 8      ->  p = 2,  q = -9,  s = 8
#   si te la dan como  y = 5 + 8x   -> todo a la izquierda:  -8x + 1y = 5   ->  p = -8, q = 1, s = 5
#   si te la dan como  x = 3 - 2y   ->  1x + 2y = 3                         ->  p = 1,  q = 2, s = 3
#NO importa cual pongas como recta 1 y cual como recta 2: el codigo detecta solo cual es Y/X y cual es X/Y.
#recta 1:  p1*x + q1*y = s1      recta 2:  p2*x + q2*y = s2
p1 <- 3;  q1 <- -10; s1 <- -4
p2 <- 5;  q2 <- -6;  s2 <- 4
#TE DAN UNA SOLA VARIANZA: la de X (varX_dada) o la de Y (varY_dada). Pon la que te den y deja la otra en NA.
#(si te dan la desviacion tipica, elevala al cuadrado: sd^2)
varX_dada <- 4      # varianza de X   (NA si te dan la de Y)
varY_dada <- NA     # varianza de Y   (NA si te dan la de X)
#SOLO si las dos rectas COINCIDEN (r = +-1): te dan x barra o y barra (la otra se saca de la recta). Si no, dejalas en NA.
mediaX_dada <- NA   # media de X (x barra)
mediaY_dada <- NA   # media de Y (y barra)

###&TODO de una vez (CASO 5)----
#@te-todo @todo-te @te-vez @vez-te @dan-todo @todo-dan @dan-vez @vez-dan @dos-todo @todo-dos @dos-vez @vez-dos
#ERRORES POSIBLES: p y q distintos de 0 (se divide por ellos); b*b2 entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA); si las rectas COINCIDEN (p1*q2 - q1*p2 = 0) hay que dar mediaX_dada o mediaY_dada; si son PARALELAS el enunciado es incoherente (solve falla)
#Calcula TODO lo posible de una vez a partir de las dos rectas + una varianza: pendientes, r, medias, varianzas, covarianza, rectas, MSE, R2 y momentos de orden 1 y 2, mas mu22 y m22.
#OJO: mu22 y m22 NO salen solo de las rectas: usan la formula de la NORMAL BIVARIANTE (mu22 = varX*varY + 2*cov^2 y mu21 = mu12 = 0). Valen SOLO si el enunciado dice que (X,Y) es normal bivariante.
#Los momentos de orden 3 o mas (m30, mu30, m21...) en general NO se pueden sacar sin datos.
#Sirve tanto si las rectas se CORTAN (centro con solve) como si COINCIDEN (centro con x barra o y barra).
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada (o varY_dada) arriba; si las rectas coinciden, tambien mediaX_dada (o mediaY_dada))
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
opA <- (-p1 / q1) * (-q2 / p2)                      # prueba: recta 1 = Y/X y recta 2 = X/Y ?
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
if (opA >= 0 & opA <= 1) { pY <- p1; qY <- q1; sY <- s1 } else { pY <- p2; qY <- q2; sY <- s2 }      # (p,q,s) de la recta Y/X
if (abs(p1 * q2 - q1 * p2) > 1e-9) {                 # rectas que se cortan: centro = punto de corte
  centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
} else {                                              # rectas que coinciden: x barra o y barra dada
  mediaX_r <- if (!is.na(mediaX_dada)) mediaX_dada else (sY - qY * mediaY_dada) / pY
  mediaY_r <- (sY - pY * mediaX_r) / qY                # y barra desde la recta Y/X
}
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
a_r <- mediaY_r - b_r * mediaX_r; a2_r <- mediaX_r - b2_r * mediaY_r      # y = a_r + b_r x      x = a2_r + b2_r y
mu22_r <- varX_r * varY_r + 2 * cova_r^2             # (solo normal bivariante)
m22_r <- mediaX_r^2 * mediaY_r^2 + mediaX_r^2 * varY_r + mediaY_r^2 * varX_r + 4 * mediaX_r * mediaY_r * cova_r + mu22_r   # (solo normal bivariante)
res <- c(b_YX = b_r, b_XY = b2_r, a_YX = a_r, a_XY = a2_r, r = r_r, R2 = r_r^2, mediaX = mediaX_r, mediaY = mediaY_r,
         varX = varX_r, varY = varY_r, sdX = sqrt(varX_r), sdY = sqrt(varY_r), cov = cova_r,
         MSE_YX = varY_r * (1 - r_r^2), MSE_XY = varX_r * (1 - r_r^2),
         m10 = mediaX_r, m01 = mediaY_r, m20 = varX_r + mediaX_r^2, m02 = varY_r + mediaY_r^2, m11 = cova_r + mediaX_r * mediaY_r,
         mu20 = varX_r, mu02 = varY_r, mu11 = cova_r, mu22 = mu22_r, m22 = m22_r)
res                                                           # valores completos
trunc4(res)                                                   # truncados a 4 decimales (lo que pide Moodle)

##&CASO 6: Caso mixto (una variable en intervalos y la otra con valores normales)----
#@caso-mixto-l924
#ERRORES POSIBLES: una variable en intervalos (con marcas de clase) y la otra en valores; la matriz nij debe encajar con la longitud de xi / yj; si no, rep() da error
#Ejecuta SOLO una de las dos variantes (6A o 6B): las dos dejan x e y listos.
#Las marcas de clase solo se calculan para la variable que viene en intervalos.
#OJO: la matriz nij se escribe con X en FILAS. Si el enunciado trae Y en filas (Y\X),
#     escribela tal cual en nijY y usa  nij <- t(nijY)  (asi X queda en filas).
#OJO: los bloques "Intervalo" de mas abajo solo valen cuando X e Y AMBAS son intervalos (CASO 3).
#     En el caso mixto usa los bloques "Normal" (los datos x e y ya estan creados).

###&6A: X en intervalos, Y con valores----
#@caso-mixto-6a-x-en-intervalos-y-con-valores
Lx_inf <- c(0, 4, 6, 8)
Lx_sup <- c(4, 6, 8, 12)
xi <- (Lx_inf + Lx_sup) / 2                  # marcas de clase de X
yj <- c(0, 1, 2, 3, 4, 5)                    # valores de Y tal cual
nij <- matrix(c(3, 3, 1, 0, 0, 0,
                3, 4, 2, 0, 0, 0,
                1, 3, 2, 1, 0, 0,
                0, 1, 1, 2, 3, 2), nrow = length(xi), byrow = TRUE)
x <- rep(rep(xi, each = length(yj)), as.vector(t(nij)))
y <- rep(rep(yj, times = length(xi)), as.vector(t(nij)))
#mostrar la tabla (intervalos en X, valores en Y). Si el enunciado trae otros cierres, escribe etiqX a mano:
#  etiqX <- c("[0,4]", "(4,6]", "(6,8]", "(8,12]")
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")")
tablaM <- as.table(nij)
dimnames(tablaM) <- list(x = etiqX, y = yj)
addmargins(tablaM)                           # con totales
addmargins(prop.table(tablaM))               # relativa

###&TODO de una vez (CASO 6A)----
#@caso-mixto-todo-de-una-vez @todo-de-una-vez-caso-mixto @caso-todo @todo-caso @caso-vez @mixto-todo @todo-mixto @mixto-vez @vez-mixto
#ERRORES POSIBLES: x e y deben ser numericos y de la MISMA longitud; varX o varY = 0 (una variable constante) -> la recta, r y b dan NaN/Inf; n < 2 -> no hay varianza ni covarianza
#Calcula TODO lo posible de una vez (n, medias, varianzas, sd, covarianza, r, rectas Y/X y X/Y, MSE, R2 y TODOS los momentos de orden 1 a 4: ordinarios m_rs y centrales mu_rs).
#Para un momento concreto mira la tabla "mom" (r = exponente de x, s = exponente de y), p.ej. m22 y mu22 son la fila r=2, s=2.
#(requisitos: ejecuta antes el CASO de arriba: deja x e y listos)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n; sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n; r_xy <- cova / (sdX * sdY)
b_YX <- cova / varX; a_YX <- mediaY - b_YX * mediaX          # recta Y/X: y = a_YX + b_YX x
b_XY <- cova / varY; a_XY <- mediaX - b_XY * mediaY          # recta X/Y: x = a_XY + b_XY y
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
mom <- expand.grid(r = 0:4, s = 0:4); mom <- mom[mom$r + mom$s >= 1 & mom$r + mom$s <= 4, ]
mom$m  <- mapply(function(r, s) Mrs(r, s), mom$r, mom$s)                  # ordinarios m_rs
mom$mu <- mapply(function(r, s) Mrs(r, s, mediaX, mediaY), mom$r, mom$s)  # centrales mu_rs
res <- c(n = n, mediaX = mediaX, mediaY = mediaY, varX = varX, varY = varY, sdX = sdX, sdY = sdY, cov = cova, r = r_xy, R2 = r_xy^2,
         a_YX = a_YX, b_YX = b_YX, a_XY = a_XY, b_XY = b_XY, MSE_YX = varY * (1 - r_xy^2), MSE_XY = varX * (1 - r_xy^2),
         m10 = Mrs(1, 0), m01 = Mrs(0, 1), m20 = Mrs(2, 0), m02 = Mrs(0, 2), m11 = Mrs(1, 1),
         mu20 = Mrs(2, 0, mediaX, mediaY), mu02 = Mrs(0, 2, mediaX, mediaY), mu11 = Mrs(1, 1, mediaX, mediaY),
         mu22 = Mrs(2, 2, mediaX, mediaY), m22 = Mrs(2, 2))
res                                                           # valores completos
trunc4(res)                                                   # truncados a 4 decimales (lo que pide Moodle)
data.frame(r = mom$r, s = mom$s, m = trunc4(mom$m), mu = trunc4(mom$mu))   # momentos de orden 1 a 4 (truncados)

###&6B: X con valores, Y en intervalos----
#@caso-mixto-6b-x-con-valores-y-en-intervalos
xi <- c(0, 1, 2, 3, 4, 5)                    # valores de X tal cual
Ly_inf <- c(0, 4, 6, 8)
Ly_sup <- c(4, 6, 8, 12)
yj <- (Ly_inf + Ly_sup) / 2                  # marcas de clase de Y
#tabla escrita como en el enunciado (Y en filas, X en columnas)...
nijY <- matrix(c(3, 3, 1, 0, 0, 0,
                 3, 4, 2, 0, 0, 0,
                 1, 3, 2, 1, 0, 0,
                 0, 1, 1, 2, 3, 2), nrow = length(yj), byrow = TRUE)
nij <- t(nijY)                               # ...y traspuesta para que X quede en filas
x <- rep(rep(xi, each = length(yj)), as.vector(t(nij)))
y <- rep(rep(yj, times = length(xi)), as.vector(t(nij)))
#mostrar la tabla (valores en X, intervalos en Y). Si el enunciado trae otros cierres, escribe etiqY a mano:
#  etiqY <- c("[0,4]", "(4,6]", "(6,8]", "(8,12]")
etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")
tablaM <- as.table(nij)
dimnames(tablaM) <- list(x = xi, y = etiqY)
addmargins(tablaM)                           # con totales (X en filas)
addmargins(t(tablaM))                        # igual que en el enunciado (Y en filas)
addmargins(prop.table(tablaM))               # relativa

###&TODO de una vez (CASO 6B)----
#@caso-mixto-todo-de-una-vez-l999
#ERRORES POSIBLES: x e y deben ser numericos y de la MISMA longitud; varX o varY = 0 (una variable constante) -> la recta, r y b dan NaN/Inf; n < 2 -> no hay varianza ni covarianza
#Calcula TODO lo posible de una vez (n, medias, varianzas, sd, covarianza, r, rectas Y/X y X/Y, MSE, R2 y TODOS los momentos de orden 1 a 4: ordinarios m_rs y centrales mu_rs).
#Para un momento concreto mira la tabla "mom" (r = exponente de x, s = exponente de y), p.ej. m22 y mu22 son la fila r=2, s=2.
#(requisitos: ejecuta antes el CASO de arriba: deja x e y listos)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n; sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n; r_xy <- cova / (sdX * sdY)
b_YX <- cova / varX; a_YX <- mediaY - b_YX * mediaX          # recta Y/X: y = a_YX + b_YX x
b_XY <- cova / varY; a_XY <- mediaX - b_XY * mediaY          # recta X/Y: x = a_XY + b_XY y
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
mom <- expand.grid(r = 0:4, s = 0:4); mom <- mom[mom$r + mom$s >= 1 & mom$r + mom$s <= 4, ]
mom$m  <- mapply(function(r, s) Mrs(r, s), mom$r, mom$s)                  # ordinarios m_rs
mom$mu <- mapply(function(r, s) Mrs(r, s, mediaX, mediaY), mom$r, mom$s)  # centrales mu_rs
res <- c(n = n, mediaX = mediaX, mediaY = mediaY, varX = varX, varY = varY, sdX = sdX, sdY = sdY, cov = cova, r = r_xy, R2 = r_xy^2,
         a_YX = a_YX, b_YX = b_YX, a_XY = a_XY, b_XY = b_XY, MSE_YX = varY * (1 - r_xy^2), MSE_XY = varX * (1 - r_xy^2),
         m10 = Mrs(1, 0), m01 = Mrs(0, 1), m20 = Mrs(2, 0), m02 = Mrs(0, 2), m11 = Mrs(1, 1),
         mu20 = Mrs(2, 0, mediaX, mediaY), mu02 = Mrs(0, 2, mediaX, mediaY), mu11 = Mrs(1, 1, mediaX, mediaY),
         mu22 = Mrs(2, 2, mediaX, mediaY), m22 = Mrs(2, 2))
res                                                           # valores completos
trunc4(res)                                                   # truncados a 4 decimales (lo que pide Moodle)
data.frame(r = mom$r, s = mom$s, m = trunc4(mom$m), mu = trunc4(mom$mu))   # momentos de orden 1 a 4 (truncados)

##&Tam----
#@tam-l1024
#ERRORES POSIBLES: n necesita al menos un par (x, y); x e y tienen que tener la misma longitud
#@xy-tamano @xy-n
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
n <- length(x)

##&Mostrar tabla----
#@tabla-conjunta @xy-tabla @tabla-con-totales @frecuencia-conjunta
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Absoluta conjunta (nij) | Relativa conjunta (fij) | Con totales (marginales en los bordes) | Tabla de pares con su frecuencia | Representar la distribucion de frecuencias (te dan pares: tabla + totales + nube de puntos)

###&Absoluta conjunta (nij)----
#@absoluta-conjunta @conjunta @mostrar-tabla-absoluta-conjunta @absoluta-conjunta-mostrar-tabla @mostrar-absoluta @absoluta-mostrar @mostrar-conjunta @conjunta-mostrar @tabla-absoluta @absoluta-tabla @conjunta-tabla

####&Normal----
#@absoluta-normal @normal-absoluta @conjunta-normal @normal-conjunta @absoluta-conjunta-normal @normal-absoluta-conjunta
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
tabla <- table(x, y)
tabla

####&Intervalo----
#@absoluta-intervalo @intervalo-absoluta @conjunta-intervalo @intervalo-conjunta @absoluta-conjunta-intervalo @intervalo-absoluta-conjunta
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
#Solo CASO 3. Hay que ejecutarlo ANTES que el resto de bloques "Intervalo"
#(crea tablaI, etiqX y etiqY, que se reutilizan despues).
#"izq" -> [a, b)   |   "der" -> (a, b]   (el que diga el enunciado)
cierre <- "izq"
if (cierre == "izq") {
  etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")")
  etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")
} else {
  etiqX <- paste0("(", Lx_inf, ", ", Lx_sup, "]")
  etiqY <- paste0("(", Ly_inf, ", ", Ly_sup, "]")
}
#intervalo abierto del final (ej. "mas de 20"): cambia la ultima etiqueta a mano
# etiqX[length(etiqX)] <- "20 o mas"
# etiqY[length(etiqY)] <- "15 o mas"
tablaI <- as.table(nij)
dimnames(tablaI) <- list(x = etiqX, y = etiqY)
N_I <- sum(tablaI)
tablaI

###&Relativa conjunta (fij)----
#@relativa-conjunta @mostrar-tabla-relativa-conjunta @relativa-conjunta-mostrar-tabla @mostrar-relativa @relativa-mostrar @tabla-relativa @relativa-tabla

####&Normal----
#@relativa-normal @normal-relativa @relativa-conjunta-normal @normal-relativa-conjunta
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
prop.table(tabla)

####&Intervalo----
#@relativa-intervalo @intervalo-relativa @relativa-conjunta-intervalo @intervalo-relativa-conjunta
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
prop.table(tablaI)
round(100 * prop.table(tablaI), 2)       # en %

###&Con totales (marginales en los bordes)----
#@con-totales @totales @mostrar-totales @totales-mostrar @tabla-totales @totales-tabla @mostrar-tabla-con-totales @con-totales-mostrar-tabla

####&Normal----
#@con-totales-normal @normal-con-totales @totales-normal @normal-totales
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
addmargins(tabla)
addmargins(prop.table(tabla))

####&Intervalo----
#@con-totales-intervalo @intervalo-con-totales @totales-intervalo @intervalo-totales
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
addmargins(tablaI)
addmargins(prop.table(tablaI))

###&Tabla de pares con su frecuencia----
#@tabla-de-pares-con-su-frecuencia @su-frecuencia @tabla-de-pares @pares-con-su @tabla-pares @pares-tabla @tabla-su @su-tabla @tabla-tabla @tabla-mostrar @mostrar-pares @pares-mostrar @mostrar-su @su-mostrar @tabla-de-dos-columnas @x-e-y @bivariante @xi-yi @observaciones-pareadas @vectores-x-y @coordenadas @puntos-dados @lista-de-puntos

####&Normal----
#@tabla-normal @normal-tabla @pares-normal @normal-pares @su-normal @normal-su
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
as.data.frame(tabla)

####&Intervalo----
#@tabla-intervalo @intervalo-tabla @pares-intervalo @intervalo-pares @su-intervalo @intervalo-su
#ERRORES POSIBLES: la matriz nij debe ser length(xi) x length(yj) con frecuencias >= 0 y N = sum(nij) > 0; en intervalos Lsup > Linf
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
parI <- as.data.frame(tablaI)
parI$xi <- rep(xi, times = length(yj))   # marca de clase de X
parI$yj <- rep(yj, each = length(xi))    # marca de clase de Y
parI$fij <- parI$Freq / N_I
parI

###&Representar la distribucion de frecuencias de pares (x, y): tabla + totales + nube de puntos----
#@representar-la-distribucion-de-frecuencias @distribucion-de-frecuencias-de-pares @tabla-y-nube-de-puntos @tabla-totales-y-nube @representar-pares @tabla-mas-nube-de-puntos @represente-la-distribucion-de-frecuencias @distribucion-de-frecuencias-conjunta @distribucion-de-frecuencias-bivariante @representar-datos-por-pares @distribucion-de-frecuencias-bidimensional @representar-la-distribucion-conjunta @tabla-y-grafico-de-pares @distribucion-de-frecuencias-de-dos-variables @tabla-de-doble-entrada-y-nube @represente-los-pares @pares-p-c @represente-los-datos @piezas-presion-compresion @presion-y-compresion @p-y-c @se-ensayan-piezas @pares-tabla-totales @tabla-totales-nube @totales-nube @representar-la-distribucion @frecuencias-de-pares @tabla-representar @representar-tabla @tabla-distribucion @distribucion-tabla @frecuencias-tabla @distribucion @mostrar-representar @representar-mostrar @mostrar-distribucion @distribucion-mostrar @mostrar-frecuencias @frecuencias-mostrar
#ERRORES POSIBLES: x e y deben ser vectores de la misma longitud (CASO 1: un par por posicion); si te dan una tabla nij (CASO 2) la tabla ya la tienes y solo haces los totales y el dibujo con x, y reconstruidos
#(requisitos: ejecuta antes el CASO 1 (x, y); si te dan "Represente la distribucion de frecuencias" de pares (P, C), este es el bloque)
tabla <- table(x, y)                                               # distribucion conjunta: tabla de doble entrada (nij)
n <- length(x)
tabla
addmargins(tabla)                                                  # con totales (marginales de x e y); el total tiene que dar n
plot(x, y, pch = 19, xlab = "X", ylab = "Y", main = "Nube de puntos")   # representacion grafica de los pares (cambia X e Y por los nombres del enunciado)

##&Marginales----
#@marginales @frecuencias-marginales @marginal @marginal-de-x @marginal-de-y
#   FORMAS DE CALCULARLO (justo debajo, en este orden): De X (sumar filas) | De Y (sumar columnas) | Caso mixto (CASO 6)

###&De X (sumar filas)----
#@de-x @de-x-marginales @marginales-x @x-marginales

####&Normal----
#@de-x-normal @normal-de-x @x-normal @normal-x
#ERRORES POSIBLES: necesita N = sum(nij) > 0 y frecuencias >= 0; si falta dimnames las filas/columnas salen sin nombre
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
margX <- rowSums(tabla)
margX
margX / n            # relativa
margin.table(tabla, 1)                   # lo mismo, pero con el nombre de la variable (x) en la cabecera

####&Intervalo----
#@de-x-intervalo @intervalo-de-x @x-intervalo @intervalo-x
#ERRORES POSIBLES: necesita N = sum(nij) > 0 y frecuencias >= 0; si falta dimnames las filas/columnas salen sin nombre
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
margXI <- rowSums(tablaI)
margXI
margXI / N_I         # relativa
margin.table(tablaI, 1)                  # lo mismo, pero con el nombre de la variable (x) en la cabecera
cbind(ni = margXI, fi = margXI / N_I, Ni = cumsum(margXI), Fi = cumsum(margXI) / N_I)

###&De Y (sumar columnas)----
#@marginales-de-y @de-y-marginales

####&Normal----
#@de-y-normal @normal-de-y @de-y
#ERRORES POSIBLES: necesita N = sum(nij) > 0 y frecuencias >= 0; si falta dimnames las filas/columnas salen sin nombre
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
margY <- colSums(tabla)
margY
margY / n            # relativa
margin.table(tabla, 2)                   # lo mismo, pero con el nombre de la variable (y) en la cabecera

####&Intervalo----
#@de-y-intervalo @intervalo-de-y
#ERRORES POSIBLES: necesita N = sum(nij) > 0 y frecuencias >= 0; si falta dimnames las filas/columnas salen sin nombre
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
margYI <- colSums(tablaI)
margYI
margYI / N_I         # relativa
margin.table(tablaI, 2)                  # lo mismo, pero con el nombre de la variable (y) en la cabecera
cbind(nj = margYI, fj = margYI / N_I, Nj = cumsum(margYI), Fj = cumsum(margYI) / N_I)

###&Caso mixto (CASO 6)----
#@caso-mixto @caso @mixto @marginales-caso-mixto @caso-mixto-marginales @caso-6 @marginales-caso @caso-marginales @marginales-mixto @mixto-marginales
#(los dos marginales de golpe, con tablaM; en cada variante se prepara tablaM)

####&6A: X en intervalos, Y con valores----
#@6a-x-en-intervalos-y-con-valores @x-intervalos-y-valores @y-intervalos-x-valores @intervalos-y-valores @6a-x @x-en-intervalos @6a @y-en-intervalos-y-x-discreta @x-en-intervalos-e-y-discreta @una-variable-en-intervalos @una-de-las-variables-en-intervalos @caso-6a @6a-caso @caso-intervalos @intervalos-caso @mixto-6a @6a-mixto @mixto-x @x-mixto @mixto-intervalos @intervalos-mixto @tabla-con-intervalos-en-una-sola-variable @tabla-mixta @una-variable-agrupada
#ERRORES POSIBLES: necesita N = sum(nij) > 0 y frecuencias >= 0; si falta dimnames las filas/columnas salen sin nombre
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")")
tablaM <- as.table(nij); dimnames(tablaM) <- list(x = etiqX, y = yj); N_M <- sum(tablaM)
margXM <- rowSums(tablaM)
margYM <- colSums(tablaM)
cbind(ni = margXM, fi = margXM / N_M, Ni = cumsum(margXM), Fi = cumsum(margXM) / N_M)   # marginal de X
cbind(nj = margYM, fj = margYM / N_M, Nj = cumsum(margYM), Fj = cumsum(margYM) / N_M)   # marginal de Y
margin.table(tablaM, 1); margin.table(tablaM, 2)                                         # con el nombre de la variable

####&6B: X con valores, Y en intervalos----
#@6b-x-con-valores-y-en-intervalos @6b-x @x-con-valores @6b @caso-6b @6b-caso @caso-valores @valores-caso @mixto-6b @6b-mixto @mixto-valores @valores-mixto
#ERRORES POSIBLES: necesita N = sum(nij) > 0 y frecuencias >= 0; si falta dimnames las filas/columnas salen sin nombre
#(requisitos: por si ejecutas este bloque suelto)
yj <- (Ly_inf + Ly_sup) / 2; etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")
tablaM <- as.table(nij); dimnames(tablaM) <- list(x = xi, y = etiqY); N_M <- sum(tablaM)
margXM <- rowSums(tablaM)
margYM <- colSums(tablaM)
cbind(ni = margXM, fi = margXM / N_M, Ni = cumsum(margXM), Fi = cumsum(margXM) / N_M)   # marginal de X
cbind(nj = margYM, fj = margYM / N_M, Nj = cumsum(margYM), Fj = cumsum(margYM) / N_M)   # marginal de Y
margin.table(tablaM, 1); margin.table(tablaM, 2)                                         # con el nombre de la variable

##&Condicionadas----
#@condicionadas @condicionada @condicional @y-dado-x @x-dado-y @rango-condicionado @media-condicionada @varianza-condicionada
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Y condicionada a X = valor (una FILA) | X condicionada a Y = valor (una COLUMNA) | Condicionada a un rango (ej. Y | a <= X <= b) | Condicionada a un rango (ej. X | c <= Y <= d) | Condicionada a un rango en el caso MIXTO (CASO 6) | Media de la condicionada | Varianza de la condicionada | Asimetria y curtosis de la condicionada | Mediana y moda de la condicionada | Todo de golpe (media, mediana, moda, varianza, g1, g2) de una condicionada o marginal

###&Y condicionada a X = valor (una FILA)----
#@y-condicionada-a-x-valor @y-condicionada-a-x @x-condicionada-a-y @condicionada-a-un-valor @x-valor @condicionada-a-x @y-x @y-barra-x @x-dado @condicionadas-x @x-condicionadas @condicionadas-valor @valor-condicionadas @y-dado-x-igual @distribucion-de-y-cuando-x-vale @distribucion-de-x-cuando-y-vale @fila @columna @subpoblacion @solo-la-fila @solo-la-columna @restringida-a @entre-los-que @de-los-que-tienen @y-dado @condicion @bajo-la-condicion

####&Normal----
#@condicionada-normal @normal-condicionada @valor-normal @normal-valor @y-condicionada-a-x-valor-normal @normal-y-condicionada-a-x-valor
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
valor <- 2
Y_X <- tabla[as.character(valor), ]
Y_X                        # absolutas
Y_X / sum(Y_X)             # relativas (se divide entre el total de ESA fila, no entre n)
prop.table(tabla, 1)       # TODAS las Y | X de golpe (cada fila suma 1)
y_cond <- y[x == valor]   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

####&Intervalo----
#@condicionada-intervalo @intervalo-condicionada @valor-intervalo @intervalo-valor @y-condicionada-a-x-valor-intervalo @intervalo-y-condicionada-a-x-valor
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
#i_f = posicion del intervalo de X (1 = primero, 2 = segundo...)
i_f <- 2
etiqX[i_f]                               # que intervalo es
Y_XI <- tablaI[i_f, ]
Y_XI                                     # absolutas
Y_XI / sum(Y_XI)                         # relativas (total de ESA fila)
prop.table(tablaI, 1)                    # TODAS las Y | X de golpe (cada fila suma 1)
y_cond <- rep(yj, Y_XI)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

###&X condicionada a Y = valor (una COLUMNA)----
#@x-condicionada-a-y-valor @x-condicionada

####&Normal----
#@x-condicionada-a-y-valor-normal @normal-x-condicionada-a-y-valor
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
valor <- 20
X_Y <- tabla[, as.character(valor)]
X_Y
X_Y / sum(X_Y)
prop.table(tabla, 2)       # TODAS las X | Y de golpe (cada columna suma 1)
y_cond <- x[y == valor]   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

####&Intervalo----
#@x-condicionada-a-y-valor-intervalo @intervalo-x-condicionada-a-y-valor
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
#j_c = posicion del intervalo de Y (1 = primero, 2 = segundo...)
j_c <- 3
etiqY[j_c]                               # que intervalo es
X_YI <- tablaI[, j_c]
X_YI
X_YI / sum(X_YI)
prop.table(tablaI, 2)                    # TODAS las X | Y de golpe (cada columna suma 1)
y_cond <- rep(xi, X_YI)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

###&Condicionada a un rango (ej. Y | a <= X <= b)----
#@condicionada-a-un-rango @distribucion-condicionada @probabilidad-condicionada @condicionadas-condicionada @condicionada-condicionadas @condicionadas-rango @rango-condicionadas

####&Normal----
#@rango-normal @normal-rango @condicionada-a-un-rango-normal @normal-condicionada-a-un-rango
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
a_r <- 1; b_r <- 2
y_rango <- y[x >= a_r & x <= b_r]
table(y_rango)
table(y_rango) / length(y_rango)
y_cond <- y_rango   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

####&Intervalo----
#@rango-intervalo @intervalo-rango @condicionada-a-un-rango-intervalo @intervalo-condicionada-a-un-rango
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
#se eligen los intervalos de X que quedan DENTRO de [a_r, b_r] (por sus limites)
a_r <- 0; b_r <- 20
sel <- Lx_inf >= a_r & Lx_sup <= b_r
etiqX[sel]                               # intervalos de X elegidos
Y_rangoI <- colSums(tablaI[sel, , drop = FALSE])
Y_rangoI
Y_rangoI / sum(Y_rangoI)
y_cond <- rep(yj, Y_rangoI)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo
#alternativa por posicion (filas fa a fb):
# fa <- 1; fb <- 2
# colSums(tablaI[fa:fb, , drop = FALSE])

###&Condicionada a un rango (ej. X | c <= Y <= d)----
#@condicionadas-condicionada-a-un-rango
#(es la inversa de la anterior: se fija un rango de Y y se mira la distribucion de X)

####&Normal----
#@condicionadas-condicionada-a-un-rango-normal
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
c_r <- 1; d_r <- 2
x_rango <- x[y >= c_r & y <= d_r]
table(x_rango)
table(x_rango) / length(x_rango)
y_cond <- x_rango   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

####&Intervalo----
#@condicionadas-condicionada-a-un-rango-intervalo
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; yj <- (Ly_inf + Ly_sup) / 2
etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")"); etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")   # (otros cierres: cambialos a mano)
tablaI <- as.table(nij); dimnames(tablaI) <- list(x = etiqX, y = etiqY); N_I <- sum(tablaI)
#solo si X e Y son AMBAS intervalos (CASO 3). Se eligen los intervalos de Y DENTRO de [c_r, d_r]
c_r <- 0; d_r <- 10
sel <- Ly_inf >= c_r & Ly_sup <= d_r
etiqY[sel]                               # intervalos de Y elegidos
X_rangoI <- rowSums(tablaI[, sel, drop = FALSE])
X_rangoI
X_rangoI / sum(X_rangoI)
y_cond <- rep(xi, X_rangoI)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

###&Condicionada a un rango en el caso MIXTO (CASO 6)----
#@condicionada-a-un-rango-en-el-caso-mixto @condicionadas-caso @caso-condicionadas
#Necesitas haber ejecutado el CASO 6 (variante 6A o 6B) con su tablaM.
#Aqui se elige por LIMITES en la variable con intervalos y por VALOR en la que tiene valores,
#asi las filas/columnas salen con su etiqueta (con x[y>=..] saldrian las marcas de clase).

####&6A: X en intervalos, Y con valores----
#@condicionada-6a @6a-condicionada @condicionada-x @condicionada-intervalos @intervalos-condicionada @rango-6a @6a-rango @rango-x @x-rango @rango-intervalos @intervalos-rango
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
xi <- (Lx_inf + Lx_sup) / 2; etiqX <- paste0("[", Lx_inf, ", ", Lx_sup, ")")
tablaM <- as.table(nij); dimnames(tablaM) <- list(x = etiqX, y = yj)
#Y | a <= X <= b   (se eligen los intervalos de X dentro de [a_r, b_r])
a_r <- 0; b_r <- 6
sel <- Lx_inf >= a_r & Lx_sup <= b_r
etiqX[sel]
Y_rangoM <- colSums(tablaM[sel, , drop = FALSE])
Y_rangoM
Y_rangoM / sum(Y_rangoM)
y_cond <- rep(yj, Y_rangoM)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo
#X | c <= Y <= d   (se eligen los valores de Y entre c_r y d_r)
c_r <- 1; d_r <- 2
sel <- yj >= c_r & yj <= d_r
X_rangoM <- rowSums(tablaM[, sel, drop = FALSE])
X_rangoM
X_rangoM / sum(X_rangoM)
y_cond <- rep(xi, X_rangoM)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

####&6B: X con valores, Y en intervalos----
#@condicionada-6b @6b-condicionada @condicionada-valores @valores-condicionada @rango-6b @6b-rango @rango-valores @valores-rango
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
yj <- (Ly_inf + Ly_sup) / 2; etiqY <- paste0("[", Ly_inf, ", ", Ly_sup, ")")
tablaM <- as.table(nij); dimnames(tablaM) <- list(x = xi, y = etiqY)
#Y | a <= X <= b   (se eligen los valores de X entre a_r y b_r)
a_r <- 1; b_r <- 3
sel <- xi >= a_r & xi <= b_r
Y_rangoM <- colSums(tablaM[sel, , drop = FALSE])
Y_rangoM
Y_rangoM / sum(Y_rangoM)
y_cond <- rep(yj, Y_rangoM)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo
#X | c <= Y <= d   (se eligen los intervalos de Y dentro de [c_r, d_r])
c_r <- 0; d_r <- 6
sel <- Ly_inf >= c_r & Ly_sup <= d_r
etiqY[sel]
X_rangoM <- rowSums(tablaM[, sel, drop = FALSE])
X_rangoM
X_rangoM / sum(X_rangoM)
y_cond <- rep(xi, X_rangoM)   # datos de la condicionada -> ya puedes pasar a media, g1, g2... de abajo

###&Media de la condicionada----
#@media-de-la-condicionada @condicionadas-media @media-condicionadas
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
if (!exists("y_cond")) y_cond <- y[x == 2]   # por defecto Y | X = 2 si antes no calculaste ninguna condicionada
#y_cond = DATOS de la condicionada que acabas de calcular arriba (por valor o por rango, de Y|X o de X|Y,
#  Normal / Intervalo / Mixto). Cada bloque de arriba la define solo: aqui no hay que cambiar nada.
#  (Si quieres una a mano:  y_cond <- y[x == 2]   # Y | X = 2     y_cond <- x[y == 20]   # X | Y = 20)
mean(y_cond)

###&Varianza de la condicionada----
#@varianza-de-la-condicionada @condicionadas-varianza @varianza-condicionadas
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
if (!exists("y_cond")) y_cond <- y[x == 2]   # por defecto Y | X = 2 si antes no calculaste ninguna condicionada
var(y_cond) * (length(y_cond) - 1) / length(y_cond)

###&Asimetria y curtosis de la condicionada----
#@asimetria-y-curtosis-de-la-condicionada @asimetria-y-curtosis @condicionadas-asimetria @asimetria-condicionadas @condicionadas-curtosis @curtosis-condicionadas
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
if (!exists("y_cond")) y_cond <- y[x == 2]   # por defecto Y | X = 2 si antes no calculaste ninguna condicionada
m_c <- mean(y_cond)
s_c <- sqrt(mean((y_cond - m_c)^2))
mean((y_cond - m_c)^3) / s_c^3          # g1 (Fisher)
mean((y_cond - m_c)^4) / s_c^4 - 3      # g2 (Fisher)

###&Mediana y moda de la condicionada----
#@mediana-y-moda-de-la-condicionada @mediana-y-moda @condicionadas-mediana @mediana-condicionadas @condicionadas-moda @moda-condicionadas
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#(requisitos: por si ejecutas este bloque suelto)
if (!exists("y_cond")) y_cond <- y[x == 2]   # por defecto Y | X = 2 si antes no calculaste ninguna condicionada
median(y_cond)

tab_cond <- table(y_cond)
moda_cond <- as.numeric(names(tab_cond[tab_cond == max(tab_cond)]))
moda_cond

###&Todo de golpe (media, mediana, moda, varianza, g1, g2) de una condicionada o marginal----
#@todo-de-golpe-de-una-condicionada-o-marginal @todo-de-golpe @condicionada-o-marginal @y-marginal @golpe @distribucion-marginal @x-marginal @condicionadas-todo @todo-condicionadas @condicionadas-golpe @golpe-condicionadas @ni-punto @n-punto-j @sumar-filas @sumar-columnas @margen @rowsums @colsums @suma-por-filas @suma-por-columnas @totales-de-fila @totales-de-columna @distribucion-de-y @n-j @margin-table @addmargins @margenes
#ERRORES POSIBLES: el valor al que condicionas (X = a o Y = b) debe existir en la tabla y su frecuencia marginal debe ser > 0 (se divide por ella); un rango sin observaciones deja la condicionada vacia
#sirve para Y | X = valor, X | Y = valor, o la propia X / Y. Varianza = la poblacional (la de clase)
estad <- function(v) {
  tv <- table(v)
  m <- mean(v)
  s <- sqrt(mean((v - m)^2))
  list(media = m, mediana = median(v), moda = as.numeric(names(tv[tv == max(tv)])),
       varianza = s^2, desv_tipica = s, g1 = mean((v - m)^3) / s^3, g2 = mean((v - m)^4) / s^4 - 3)
}
#(requisitos: por si ejecutas este bloque suelto)
if (!exists("y_cond")) y_cond <- y[x == 2]   # por defecto Y | X = 2 si antes no calculaste ninguna condicionada
estad(y_cond)         # la condicionada que acabas de calcular (todo de golpe)
estad(y[x == 2])      # Y | X = 2
estad(x[y == 20])     # X | Y = 20
estad(x)              # X marginal
estad(y)              # Y marginal

##&Medidas marginales de X e Y (Media, Mediana y Moda)----
#@medidas-marginales-de-x-e-y @marginales-de-x-e-y @medidas-marginales @marginales-de-x @medidas @estadisticos-de-x-e-y @medias-de-x-e-y @distribucion-de-x @media-de-x-y-de-y @media-de-x @mediana-de-x @moda-de-x @medias-marginales @media-x-media-y @xy-media @centro-de-gravedad-medias @xy-mediana @xy-moda
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Media (Centro de gravedad) | Mediana | Moda | CASO 5 (te dan las dos rectas): medias (centro de gravedad)

###& Media (Centro de gravedad) ----
#@media-de-y @medidas-media @media-medidas @marginales-media @media-marginales @x-media @media-x @medidas-marginales-de-x-e-y-media @media-medidas-marginales-de-x-e-y
#ERRORES POSIBLES: necesita al menos un dato; la mediana y la moda con intervalos necesitan una clase valida
mediaX <- mean(x)
mediaY <- mean(y)
c(Media_X = mediaX, Media_Y = mediaY)      # centro de gravedad

###& Mediana ----
#@mediana-de-y @medidas-mediana @mediana-medidas @marginales-mediana @mediana-marginales @x-mediana @mediana-x
#ERRORES POSIBLES: necesita al menos un dato; la mediana y la moda con intervalos necesitan una clase valida
medianaX <- median(x)
medianaY <- median(y)
c(Mediana_X = medianaX, Mediana_Y = medianaY)

###& Moda ----
#@moda-de-y @medidas-moda @moda-medidas @marginales-moda @moda-marginales @x-moda @moda-x @medidas-marginales-de-x-e-y-moda @moda-medidas-marginales-de-x-e-y
#ERRORES POSIBLES: necesita al menos un dato; la mediana y la moda con intervalos necesitan una clase valida
# Buscamos el valor (o valores) con mayor frecuencia absoluta
tabX <- table(x)
tabY <- table(y)
modaX <- as.numeric(names(tabX[tabX == max(tabX)]))
modaY <- as.numeric(names(tabY[tabY == max(tabY)]))

# Se usa list() por si hay más de una moda (bimodal/multimodal)
list(Moda_X = modaX, Moda_Y = modaY)

###&CASO 5 (te dan las dos rectas): medias (centro de gravedad)----
#@calcular-las-medias @medidas-medias @medias-medidas @marginales-medias @x-medias @medias-x @medidas-marginales-de-x-e-y-medias @medias-medidas-marginales-de-x-e-y
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(mediaX = mediaX_r, mediaY = mediaY_r)

##&Varianzas----
#@varianzas @varianzas-de-x-e-y @xy-varianza @varianza-de-x @varianza-de-y @xy-desviacion-tipica
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Poblacional (la de clase) | Cuasivarianza | Desviacion tipica | CASO 5 (te dan las dos rectas): varianzas y desviaciones

###&Poblacional (la de clase)----
#@poblacional @varianzas-poblacional @poblacional-varianzas @sx2 @sx @sy2 @sy @varianza-marginal @cuasivarianzas @dispersion-de-x-y-de-y @sigma-x @sigma-y
#ERRORES POSIBLES: necesita n >= 1; la cuasivarianza necesita n >= 2; vale 0 si la variable es constante (no es error, pero luego no habra recta ni r)
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x)
varX <- var(x) * (n - 1) / n
varY <- var(y) * (n - 1) / n

###&Cuasivarianza----
#@varianzas-cuasivarianza @cuasivarianza-varianzas
#ERRORES POSIBLES: necesita n >= 1; la cuasivarianza necesita n >= 2; vale 0 si la variable es constante (no es error, pero luego no habra recta ni r)
var(x); var(y)

###&Desviacion tipica----
#@tipica @desviacion @varianzas-desviacion-tipica @desviacion-tipica-varianzas @varianzas-desviacion @desviacion-varianzas @varianzas-tipica @tipica-varianzas
#ERRORES POSIBLES: necesita n >= 1; la cuasivarianza necesita n >= 2; vale 0 si la variable es constante (no es error, pero luego no habra recta ni r)
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX)
sdY <- sqrt(varY)

###&CASO 5 (te dan las dos rectas): varianzas y desviaciones----
#@varianzas-y-desviaciones @varianzas-varianzas-y-desviaciones @varianzas-y-desviaciones-varianzas @varianzas-desviaciones @desviaciones-varianzas @desviaciones @varianzas-varianzas @desviaciones-tipicas @desviaciones-tipicas-de-x-e-y
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(varX = varX_r, varY = varY_r, sdX = sqrt(varX_r), sdY = sqrt(varY_r))

##&Covarianza----
#@covarianza @cov
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Poblacional (la de clase) | Formula practica (m11 - mediaX*mediaY) | Cuasicovarianza | Propiedades | CASO 5 (te dan las dos rectas): covarianza

###&Poblacional (la de clase)----
#@poblacional-covarianza
#ERRORES POSIBLES: x e y deben tener la misma longitud (son pares) y n >= 1
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x)
cova <- cov(x, y) * (n - 1) / n
cova
#Cov > 0 -> relacion lineal directa | Cov < 0 -> inversa | Cov = 0 -> incorreladas

###&Formula practica (m11 - mediaX*mediaY)----
#@formula-practica @formula @practica @covarianza-formula-practica @formula-practica-covarianza @covarianza-formula @formula-covarianza @covarianza-practica @practica-covarianza
#ERRORES POSIBLES: x e y deben tener la misma longitud (son pares) y n >= 1
mean(x * y) - mean(x) * mean(y)

###&Cuasicovarianza----
#@cuasicovarianza @cuasicovarianza-muestral @covarianza-cuasicovarianza @cuasicovarianza-covarianza @sxy @sigma-xy @m11-menos-media-x-media-y @signo-de-la-relacion @covariance @momento-central-mixto @mu-1-1 @sxy-entre-n
#ERRORES POSIBLES: x e y deben tener la misma longitud (son pares) y n >= 1
cov(x, y)

###&Propiedades----
#@covarianza-propiedades @propiedades-covarianza
#Cov(aX+b, cY+d) = a*c*Cov(X,Y)
#Cov(X,X) = varianza de X
#s2(X+Y) = s2(X) + s2(Y) + 2Cov     s2(X-Y) = s2(X) + s2(Y) - 2Cov

###&CASO 5 (te dan las dos rectas): covarianza----
#@covarianza-covarianza @covarianza-muestral @covarianza-poblacional @covarianza-cero @covarianza-positiva @covarianza-negativa @covarianza-de-x-e-y @formula-practica-de-la-covarianza @covarianza-con-n-menos-1
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
cova_r

##&Momentos----
#@todos-los-momentos @xy-momentos @mu11 @m11 @m20 @m02 @momento-mixto @m10 @m01 @mu20 @mu02
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Momento general M_rs(a,b) | Momento ordinario m_rs | Momento central mu_rs | Desde medias, varianzas y covarianza | CASO 5 (te dan las dos rectas): m20, m02, m11 | CASO 5 (las rectas COINCIDEN: te dan x barra o y barra) | CASO 5: TODOS los momentos calculables (orden 1 y 2)

###&TEORIA MOMENTOS----
#@momentos-teoria-momentos-l1515
#M_rs(a,b) = media de (x-a)^r * (y-b)^s
#ordinarios m_rs (a = b = 0)    centrales mu_rs (a = mediaX, b = mediaY)
#m10 = mediaX    m01 = mediaY
#mu20 = varX = m20 - m10^2     mu02 = varY = m02 - m01^2
#mu11 = covarianza = m11 - m10*m01

###&Momento general M_rs(a,b)----
#@momento-general-m-rs @momento-general-m @general-m-rs @momentos-momento-general-m-rs @momento-general-m-rs-momentos @m-rs @general-m @momentos-m @m-momentos
#ERRORES POSIBLES: el orden (r, s) debe ser entero >= 0 y x, y con la misma longitud
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
Mrs(1, 2, 3, 2)              # ej. M12(3,2)

###&Momento ordinario m_rs----
#@momento-ordinario-m-rs @momento-ordinario-m @ordinario-m-rs @momentos-momento-ordinario-m-rs @momento-ordinario-m-rs-momentos @ordinario-m
#ERRORES POSIBLES: el orden (r, s) debe ser entero >= 0 y x, y con la misma longitud
#(requisitos: por si ejecutas este bloque suelto)
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
Mrs(1, 1)                    # m11
Mrs(2, 0)                    # m20

###&Momento central mu_rs----
#@momento-central-mu-rs @momento-central-mu @central-mu-rs @momentos-momento-central-mu-rs @momento-central-mu-rs-momentos @mu-rs @central-mu @mu-r @momentos-mu @mu-momentos
#ERRORES POSIBLES: el orden (r, s) debe ser entero >= 0 y x, y con la misma longitud
#(requisitos: por si ejecutas este bloque suelto)
Mrs <- function(r, s, a = 0, b = 0) mean((x - a)^r * (y - b)^s)
Mrs(1, 1, mean(x), mean(y))  # mu11 = covarianza
Mrs(2, 0, mean(x), mean(y))  # mu20 = varianza de X

###&Desde medias, varianzas y covarianza----
#@desde-medias-varianzas-y-covarianza @desde-medias-varianzas @desde-medias @medias-varianzas @varianzas-y-covarianza @momentos-desde @desde-momentos @momentos-medias @medias-momentos @momentos-varianzas @varianzas-momentos
#ERRORES POSIBLES: el orden (r, s) debe ser entero >= 0 y x, y con la misma longitud
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
m20 <- varX + mediaX^2
m02 <- varY + mediaY^2
m11 <- cova + mediaX * mediaY

###&CASO 5 (te dan las dos rectas): m20, m02, m11----
#@m20-m02-m11 @m20-m02 @m02-m11 @momentos-m20-m02-m11 @m20-m02-m11-momentos @momentos-m20 @m20-momentos @momentos-m02 @m02-momentos @momentos-m11 @m11-momentos
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(m20 = varX_r + mediaX_r^2, m02 = varY_r + mediaY_r^2, m11 = cova_r + mediaX_r * mediaY_r)

###&CASO 5 (las rectas COINCIDEN: te dan x barra o y barra)----
#@momentos-caso-5 @caso-5-momentos @momentos-caso @caso-momentos @momentos-5 @5-momentos @2x-3y-5 @p-x-mas-q-y-igual-s @sistema-de-ecuaciones @b-por-b2 @recta-y-sobre-x-y-recta-x-sobre-y @resolver-el-sistema @r-al-cuadrado-igual-a-b-por-b-prima
#ERRORES POSIBLES: solo sirve si las rectas COINCIDEN; q de la recta Y/X distinto de 0 (se divide por el); pasa mediaX_dada o mediaY_dada (la otra en NA); si las rectas NO coinciden el centro esta fijado: usa el bloque CASO 5 normal
#Se usa cuando las dos rectas COINCIDEN (p1*q2 - q1*p2 = 0 y una es multiplo de la otra): entonces r = +-1 y el centro NO esta fijado (es cualquier punto de la recta).
#El enunciado te da x barra o y barra: rellena mediaX_dada o mediaY_dada en ##CASO 5 (la otra se saca de la recta Y/X).
#(requisitos: rellena p1,q1,s1,p2,q2,s2, varX_dada (o varY_dada) y mediaX_dada (o mediaY_dada) en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)                      # prueba: recta 1 = Y/X y recta 2 = X/Y ?
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
if (opA >= 0 & opA <= 1) { pY <- p1; qY <- q1; sY <- s1 } else { pY <- p2; qY <- q2; sY <- s2 }      # (p,q,s) de la recta Y/X
mediaX_r <- if (!is.na(mediaX_dada)) mediaX_dada else (sY - qY * mediaY_dada) / pY
mediaY_r <- (sY - pY * mediaX_r) / qY                # y barra desde la recta Y/X
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(m20 = varX_r + mediaX_r^2, m02 = varY_r + mediaY_r^2, m11 = cova_r + mediaX_r * mediaY_r)

###&CASO 5: TODOS los momentos calculables (orden 1 y 2)----
#@todos-los-momentos-calculables @momentos-calculables @momentos-todos @todos-momentos @calculables-momentos @momentos-momentos @calculables
#ERRORES POSIBLES: p y q distintos de 0 (se divide por ellos); b*b2 entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA); si las rectas COINCIDEN (p1*q2 - q1*p2 = 0) hay que dar mediaX_dada o mediaY_dada; si las rectas son PARALELAS el enunciado es incoherente (solve falla)
#QUE SE PUEDE Y QUE NO: con las dos rectas + una varianza solo salen los momentos de orden 1 y 2 (m10, m01, m20, m02, m11 y los centrales mu20, mu02, mu11, y los de cualquier punto (a,b)).
#Los de orden 3 o mas (m30, m21, m12, m03, mu30, ...) NO se pueden: necesitan los datos.
#Sirve tanto si las rectas se CORTAN (centro con solve) como si COINCIDEN (centro con x barra o y barra).
#(requisitos: rellena p1,q1,s1,p2,q2,s2, varX_dada (o varY_dada) en ##CASO 5 y, si las rectas coinciden, mediaX_dada (o mediaY_dada))
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
if (abs(p1 * q2 - q1 * p2) > 1e-9) {                 # rectas que se cortan: centro = punto de corte
  centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
} else {                                              # rectas que coinciden: x barra o y barra dada
  if (opA >= 0 & opA <= 1) { pY <- p1; qY <- q1; sY <- s1 } else { pY <- p2; qY <- q2; sY <- s2 }
  mediaX_r <- if (!is.na(mediaX_dada)) mediaX_dada else (sY - qY * mediaY_dada) / pY
  mediaY_r <- (sY - pY * mediaX_r) / qY
}
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(m10 = mediaX_r, m01 = mediaY_r)                                                          # orden 1: medias
c(m20 = varX_r + mediaX_r^2, m02 = varY_r + mediaY_r^2, m11 = cova_r + mediaX_r * mediaY_r) # orden 2 ordinarios
c(mu20 = varX_r, mu02 = varY_r, mu11 = cova_r)                                             # orden 2 centrales
Mrs2 <- function(a, b) c(M20 = varX_r + (mediaX_r - a)^2, M02 = varY_r + (mediaY_r - b)^2, M11 = cova_r + (mediaX_r - a) * (mediaY_r - b))
Mrs2(3, 2)                                           # momentos de orden 2 respecto al punto (a,b) = (3,2) (cambia a y b)
N_r <- NA                                            # pon N si te lo dan (si no, deja NA)
if (!is.na(N_r)) c(sumX = N_r * mediaX_r, sumY = N_r * mediaY_r, sumX2 = N_r * (varX_r + mediaX_r^2), sumY2 = N_r * (varY_r + mediaY_r^2), sumXY = N_r * (cova_r + mediaX_r * mediaY_r))

##&Independencia----
#@independencia @comprobar-independencia @independencia-estadistica @hay-independencia @teorema-de-independencia @covarianza-cero-no-implica-independencia @independientes @frecuencias-esperadas @incorreladas
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Frecuencias esperadas | Comprobar | Con relativas (CASO 4) | Teorema | Comprobación manual de independencia (con matriz)

###&Frecuencias esperadas----
#@esperadas @independencia-frecuencias @frecuencias-independencia @independencia-esperadas @esperadas-independencia @variables-independientes @independiente @nij-igual-ni-nj-entre-n @producto-de-marginales @fij-igual-fi-fj @incorrelacion @dependientes @asociacion @son-independientes @x-e-y-son-independientes @nij-esperado @comprobar-si-son-independientes @independientes-o-dependientes @tabla-esperada
#ERRORES POSIBLES: las frecuencias esperadas son ni.*n.j/N: necesitan N > 0; si una marginal es 0 la esperada es 0 y no se puede comparar
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
#Independientes <=> nij = (total fila i * total columna j) / N  en TODAS las casillas
esperadas <- outer(rowSums(tabla), colSums(tabla)) / sum(tabla)
esperadas

###&Comprobar----
#@comprobar @independencia-comprobar
#ERRORES POSIBLES: las frecuencias esperadas son ni.*n.j/N: necesitan N > 0; si una marginal es 0 la esperada es 0 y no se puede comparar
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
esperadas <- outer(rowSums(tabla), colSums(tabla)) / sum(tabla)
tabla - esperadas                                    # todo 0 -> independientes
isTRUE(all.equal(as.vector(tabla), as.vector(esperadas)))   # TRUE -> independientes
#(basta UNA casilla distinta para que NO lo sean)

###&Con relativas (CASO 4)----
#@relativas @con-relativas @independencia-con-relativas @con-relativas-independencia @independencia-relativas @relativas-independencia @fij @proporciones-conjuntas @probabilidades-conjuntas @fij-en-lugar-de-nij @sin-tamano-de-muestra
#ERRORES POSIBLES: las frecuencias esperadas son ni.*n.j/N: necesitan N > 0; si una marginal es 0 la esperada es 0 y no se puede comparar
#(requisitos: por si ejecutas este bloque suelto)
fij <- prop.table(table(x, y))   # en el CASO 4 es la tabla fij que te dan
outer(rowSums(fij), colSums(fij)) - fij             # todo 0 -> independientes
isTRUE(all.equal(outer(rowSums(fij), colSums(fij)), fij, check.attributes = FALSE))   # TRUE -> independientes

###&Teorema----
#@teorema @independencia-teorema @teorema-independencia
#Independientes -> incorreladas (Cov = 0) y s2(X+Y) = s2(X-Y) = s2(X) + s2(Y)
#Cov = 0 NO implica independientes (solo que no hay relacion LINEAL)

###&Comprobación manual de independencia (con matriz)----
#@comprobacion-manual-de-independencia @comprobacion-manual @manual-de-independencia @independencia-comprobacion @comprobacion-independencia @independencia-manual @manual-independencia @comprobacion @manual @independencia-independencia
#ERRORES POSIBLES: las frecuencias esperadas son ni.*n.j/N: necesitan N > 0; si una marginal es 0 la esperada es 0 y no se puede comparar
# Solo para cuando el enunciado da una tabla con etiquetas genéricas (x1, y1...) 
# en lugar de marcas de clase numéricas. Reemplaza nij_indep con tu matriz.
nij_indep <- matrix(c(1, 3, 2, 4,
                      3, 9, 6, 12,
                      2, 6, 4, 8), nrow = 3, byrow = TRUE)

esperadas_indep <- outer(rowSums(nij_indep), colSums(nij_indep)) / sum(nij_indep)
isTRUE(all.equal(as.vector(nij_indep), as.vector(esperadas_indep))) # TRUE = independientes

##&Dependencia funcional----
#@dependencia-funcional @dependencia @funcional @relacion-funcional @dependencia-exacta @dependencia-total @depende-de
#   FORMAS DE CALCULARLO (justo debajo, en este orden): X depende funcionalmente de Y (1 casilla no nula por COLUMNA) | Y depende funcionalmente de X (1 casilla no nula por FILA)

###&X depende funcionalmente de Y (1 casilla no nula por COLUMNA)----
#@x-depende-funcionalmente-de-y @x-depende-funcionalmente @x-depende-de-y @y-depende-de-x @x-depende @depende-funcionalmente @depende @funcionalmente @y-es-funcion-de-x @x-es-funcion-de-y @dependencia-x @x-dependencia @dependencia-depende @depende-dependencia @dependencia-funcionalmente @funcionalmente-dependencia @funcional-x @x-funcional @funcional-depende @depende-funcional @funcional-funcionalmente @funcionalmente-funcional @una-casilla-por-fila @una-casilla-por-columna @determinista @relacion-exacta @una-sola-casilla-no-nula @relacion-perfecta
#ERRORES POSIBLES: necesita la tabla de frecuencias conjunta nij con totales; X depende de Y si cada columna tiene una sola casilla no nula (y al reves por filas)
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
colSums(tabla != 0)          # todo 1 -> si
all(colSums(tabla != 0) == 1)

###&Y depende funcionalmente de X (1 casilla no nula por FILA)----
#@y-depende-funcionalmente-de-x @funcionalmente-de-x
#ERRORES POSIBLES: necesita la tabla de frecuencias conjunta nij con totales; X depende de Y si cada columna tiene una sola casilla no nula (y al reves por filas)
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
rowSums(tabla != 0)
all(rowSums(tabla != 0) == 1)

##&Dibujos----
#@xy-dibujos @dispersion @nube-de-puntos
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Nube de puntos (diagrama de dispersion) | Nube de puntos con tamano segun la frecuencia | Nube con las dos rectas y el centro de gravedad

###&Nube de puntos (diagrama de dispersion)----
#@nube @dibujos-nube-de-puntos @nube-de-puntos-dibujos @dibujos-nube @nube-dibujos @n-menos-1 @nuevo-dato @outlier-regresion @recalcular @observacion-extra @influencia @actualizar-la-recta @cambiar-un-dato @dato-atipico @que-pasa-si-quito @que-pasa-si-anado @medias-nuevas @nueva-media @nueva-recta @efecto-de-un-nuevo-dato @incorporar-un-dato @eliminar-una-observacion @actualizar-la-media @actualizar-la-varianza @actualizar-la-covarianza @n-mas-1
#ERRORES POSIBLES: necesita x e y numericos de la misma longitud; el dibujo con frecuencias necesita la tabla de pares
plot(x, y, pch = 19, xlab = "X", ylab = "Y", main = "Nube de puntos")

###&Nube de puntos con tamano segun la frecuencia----
#@nube-de-puntos-con-tamano-segun-la-frecuencia @tamano-segun @puntos-con-tamano @segun-la-frecuencia @tamano @segun @tamano-de-la-muestra @tamano-muestral @dibujos-tamano @tamano-dibujos @numero-de-datos @cuantos-datos-hay @numero-de-observaciones @numero-de-individuos @longitud @length @total-de-datos @poblacion-total @contar-los-datos @cuantos-elementos @suma-de-las-frecuencias-absolutas @n-mayuscula
#ERRORES POSIBLES: necesita x e y numericos de la misma longitud; el dibujo con frecuencias necesita la tabla de pares
#(requisitos: por si ejecutas este bloque suelto)
tabla <- table(x, y)
n <- length(x)
pares <- as.data.frame(tabla)
pares <- pares[pares$Freq > 0, ]
plot(as.numeric(as.character(pares$x)), as.numeric(as.character(pares$y)),
     cex = pares$Freq, pch = 19, xlab = "X", ylab = "Y", main = "Nube de puntos con frecuencias")

###&Nube con las dos rectas y el centro de gravedad----
#@nube-con-las-dos-rectas-y-el-centro-de-gravedad @cruce-de-las-rectas @las-rectas-se-cortan-en @dibujos-dos @dos-dibujos @dibujos-rectas @rectas-dibujos @punto-de-corte-de-las-rectas @punto-por-el-que-pasan-las-rectas @donde-se-cortan-las-rectas @punto-medio @centroide @baricentro @punto-media-x @media-y @punto-de-interseccion @punto-de-equilibrio @punto-central
#ERRORES POSIBLES: necesita x e y numericos de la misma longitud; el dibujo con frecuencias necesita la tabla de pares
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(coef(lm(y ~ x))[1], coef(lm(y ~ x))[2]); recta(coef(lm(x ~ y))[1], coef(lm(x ~ y))[2], TRUE)
plot(x, y, pch = 19, main = "Rectas de regresion")
abline(lm(y ~ x), col = "red", lwd = 2)                                   # Y/X
abline(-coef(lm(x ~ y))[1] / coef(lm(x ~ y))[2], 1 / coef(lm(x ~ y))[2],
       col = "blue", lwd = 2)                                             # X/Y
points(mean(x), mean(y), pch = 4, cex = 2, lwd = 3)                       # centro

##&Recta de regresion Y/X (y = a + b*x)----
#@recta-de-regresion-y-x @recta-de-regresion @regresion-y-x @recta-de-regresion-de-y-sobre-x @regresion @regresion-y-sobre-x @recta-yx @coeficiente-de-regresion @linea-de-regresion @minimos-cuadrados @ajuste-lineal
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Con lm | Con formulas | Ecuaciones normales (coeficientes) | CASO 5 (te dan las dos rectas): recta Y/X

###&TEORIA----
#@teoria @teoria-regresion @teoria-x @teoria-recta-de-regresion-y-x @resumen-de-teoria @regresion-teoria @x-teoria @recta-de-regresion-y-x-teoria
#Minimos cuadrados: minimizar sum (y_i - a - b*x_i)^2
#ECUACIONES NORMALES:
#   sum(y)   = n*a      + b*sum(x)
#   sum(x*y) = a*sum(x) + b*sum(x^2)
#Solucion: b = Cov / varX     a = mediaY - b*mediaX
#Pasa por el centro de gravedad. b tiene el signo de la covarianza.

###&Con lm----
#@lm @con-lm @recta-lm @lm-recta @regresion-lm @lm-regresion @x-lm @lm-x @recta-de-regresion-y-x-con-lm @con-lm-recta-de-regresion-y-x @y-a-bx @y-igual-a-a-mas-bx @pendiente @ordenada-en-el-origen @b-igual-sxy-entre-sx2 @y-barra @a-y-b @calcular-a-y-b @formula-de-b
#ERRORES POSIBLES: b = cov/varX: necesita varX > 0 (X no puede ser constante, si todos los x son iguales no hay recta Y/X) y al menos 2 puntos
modelo <- lm(y ~ x)
a <- coef(modelo)[1]     # termino independiente
b <- coef(modelo)[2]     # pendiente
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b)

###&Con formulas----
#@formulas @con-formulas @recta-formulas @formulas-recta @regresion-formulas @formulas-regresion @x-formulas @formulas-x
#ERRORES POSIBLES: b = cov/varX: necesita varX > 0 (X no puede ser constante, si todos los x son iguales no hay recta Y/X) y al menos 2 puntos
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
b <- cova / varX
a <- mediaY - b * mediaX
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b)

###&Ecuaciones normales (coeficientes)----
#@recta-ecuaciones @ecuaciones-recta @recta-normales @normales-recta @regresion-ecuaciones @ecuaciones-regresion @regresion-normales @normales-regresion
#ERRORES POSIBLES: b = cov/varX: necesita varX > 0 (X no puede ser constante, si todos los x son iguales no hay recta Y/X) y al menos 2 puntos
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x)
c(n, sum(x), sum(y))
c(sum(x), sum(x^2), sum(x * y))
sol <- solve(matrix(c(n, sum(x), sum(x), sum(x^2)), nrow = 2), c(sum(y), sum(x * y)))   # (a, b)
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(sol[1], sol[2])

###&CASO 5 (te dan las dos rectas): recta Y/X----
#@recta-y-x @recta-x @x-recta @recta-recta @x-x @recta-de-regresion-y-x-recta-y-x @recta-y-x-recta-de-regresion-y-x @y-sobre-x @y-en-funcion-de-x @ecuacion-de-la-recta @ajuste-de-una-recta @coeficientes-de-la-recta @ajustar-una-recta @recta-ajustada @recta-de-ajuste @regresion-recta @recta-regresion @x-regresion @recta-de-minimos-cuadrados @recta-que-mejor-se-ajusta
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
a_r <- mediaY_r - b_r * mediaX_r
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a_r, b_r)

##&Recta de regresion X/Y (x = a2 + b2*y)----
#@recta-de-regresion-x-y @regresion-de-x @regresion-x @recta-de-regresion-de-x-sobre-y @regresion-x-sobre-y @regresion-inversa @invertir-la-regresion @recta-xy
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Con lm | Con formulas | Ecuaciones normales de X/Y (coeficientes) | CASO 5 (te dan las dos rectas): recta X/Y
#b2 = Cov / varY     a2 = mediaX - b2*mediaY
#OJO: NO es despejar x en la recta Y/X (solo coinciden si r = +-1)

###&Con lm----
#@recta-de-regresion-x-y-con-lm @con-lm-recta-de-regresion-x-y
#ERRORES POSIBLES: b2 = cov/varY: necesita varY > 0 (Y no puede ser constante, si todos los y son iguales no hay recta X/Y) y al menos 2 puntos
modelo2 <- lm(x ~ y)
a2 <- coef(modelo2)[1]
b2 <- coef(modelo2)[2]
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a2, b2, TRUE)

###&Con formulas----
#@recta-de-regresion-x-y-con-formulas
#ERRORES POSIBLES: b2 = cov/varY: necesita varY > 0 (Y no puede ser constante, si todos los y son iguales no hay recta X/Y) y al menos 2 puntos
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
b2 <- cova / varY
a2 <- mediaX - b2 * mediaY
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a2, b2, TRUE)

###&Ecuaciones normales de X/Y (coeficientes)----
#@ecuaciones-normales-de-x-y @x-ecuaciones @ecuaciones-x @x-normales @normales-x @normales-de-x @coeficiente-b2 @pendiente-b2 @sxy-entre-sy2
#ERRORES POSIBLES: b2 = cov/varY: necesita varY > 0 (Y no puede ser constante, si todos los y son iguales no hay recta X/Y) y al menos 2 puntos
#sum(x)   = n*a2       + b2*sum(y)
#sum(x*y) = a2*sum(y)  + b2*sum(y^2)
n <- length(x)
c(n, sum(y), sum(x))
c(sum(y), sum(y^2), sum(x * y))
sol2 <- solve(matrix(c(n, sum(y), sum(y), sum(y^2)), nrow = 2), c(sum(x), sum(x * y)))   # (a2, b2)
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(sol2[1], sol2[2], TRUE)

###&CASO 5 (te dan las dos rectas): recta X/Y----
#@recta-x-y @recta-de-x-en-y @x-y @recta-de-regresion-x-y-recta-x-y @recta-x-y-recta-de-regresion-x-y @x-sobre-y @x-en-funcion-de-y @predecir-x @x-a-b-y @recta-inversa @x-igual-a-a2-mas-b2-y
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
a2_r <- mediaX_r - b2_r * mediaY_r
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a2_r, b2_r, TRUE)

##&Prediccion----
#@prediccion @fiabilidad-de-la-prediccion @estimar @valor-esperado
#   FORMAS DE CALCULARLO (justo debajo, en este orden): y para un x (recta Y/X) | x para un y (recta X/Y) | CASO 5 (te dan las dos rectas): predecir

###&y para un x (recta Y/X)----
#@prediccion-y-para-un-x @y-para-un-x-prediccion @prediccion-x @x-prediccion
#ERRORES POSIBLES: necesita que exista la recta (varX > 0 para Y/X, varY > 0 para X/Y); predecir fuera del rango de los datos es extrapolar y es poco fiable, sobre todo si r esta cerca de 0
#(requisitos: por si ejecutas este bloque suelto)
modelo <- lm(y ~ x); a <- unname(coef(modelo)[1]); b <- unname(coef(modelo)[2])
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b)                       # la recta usada
x0 <- 6
a + b * x0
predict(modelo, data.frame(x = x0))

###&x para un y (recta X/Y)----
#@prediccion-x-para-un-y @x-para-un-y-prediccion
#ERRORES POSIBLES: necesita que exista la recta (varX > 0 para Y/X, varY > 0 para X/Y); predecir fuera del rango de los datos es extrapolar y es poco fiable, sobre todo si r esta cerca de 0
#(requisitos: por si ejecutas este bloque suelto)
modelo2 <- lm(x ~ y); a2 <- unname(coef(modelo2)[1]); b2 <- unname(coef(modelo2)[2])
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a2, b2, TRUE)                # la recta usada
y0 <- 7
a2 + b2 * y0

###&CASO 5 (te dan las dos rectas): predecir----
#@prediccion-predecir @predecir-prediccion
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
x0 <- 6; y0 <- 7
(mediaY_r - b_r * mediaX_r) + b_r * x0       # y para x0 (recta Y/X)
(mediaX_r - b2_r * mediaY_r) + b2_r * y0      # x para y0 (recta X/Y)

##&Centro de gravedad (= punto de corte de las dos rectas = medias de X e Y)----
#@centro-de-gravedad @centro @gravedad @punto-de-corte @interseccion-de-rectas
#   Se busca como: centro de gravedad | punto de corte | interseccion de las rectas | las rectas se cortan en | medias de X e Y a partir de las rectas
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Con datos (CASO 1,2,3,4,6) | CASO 5 (te dan las dos rectas p*x + q*y = s) | CASO 5 (las rectas COINCIDEN: te dan x barra o y barra)

###&Con datos (CASO 1,2,3,4,6)----
#@datos @con-datos @centro-datos @datos-centro @gravedad-datos @datos-gravedad @centro-de-gravedad-con-datos @con-datos-centro-de-gravedad
#ERRORES POSIBLES: necesita n >= 1; x e y de la misma longitud (pares); la comprobacion con las rectas necesita varX > 0 y varY > 0
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
c(mediaX, mediaY)
#comprobacion: las dos rectas se cortan ahi
#(requisitos: por si ejecutas este bloque suelto)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
b <- cova / varX; a <- mediaY - b * mediaX; b2 <- cova / varY; a2 <- mediaX - b2 * mediaY
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b); recta(a2, b2, TRUE)
#Y/X: y = a + b*x  -> -b*x + y = a      X/Y: x = a2 + b2*y -> x - b2*y = a2
solve(matrix(c(-b, 1, 1, -b2), nrow = 2, byrow = TRUE), c(a, a2))   # (x, y)
c(mediaX, mediaY)                                                      # tienen que coincidir

###&CASO 5 (te dan las dos rectas p*x + q*y = s)----
#@centro-de-gravedad-caso-5 @caso-5-centro-de-gravedad @centro-caso @caso-centro @centro-5 @5-centro @gravedad-caso @caso-gravedad @gravedad-5 @5-gravedad
#ERRORES POSIBLES: las dos rectas p1*x+q1*y=s1 y p2*x+q2*y=s2 deben cortarse en un unico punto: si p1*q2 - q1*p2 = 0 son paralelas o iguales. Rellena bien p, q, s (cada recta como p*x + q*y = s, con su signo)
#Las dos rectas de regresion siempre se cortan en (media de X, media de Y). solve() resuelve el sistema de las dos rectas.
#(requisitos: rellena p1,q1,s1,p2,q2,s2 en ##CASO 5)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
c(mediaX = mediaX_r, mediaY = mediaY_r)

###&CASO 5 (las rectas COINCIDEN: te dan x barra o y barra)----
#@centro-de-gravedad-caso-5-l1855
#ERRORES POSIBLES: solo sirve si las rectas COINCIDEN; q de la recta Y/X distinto de 0 (se divide por el); pasa mediaX_dada o mediaY_dada (la otra en NA); si las rectas NO coinciden el centro esta fijado: usa el bloque CASO 5 normal
#Se usa cuando las dos rectas COINCIDEN (p1*q2 - q1*p2 = 0 y una es multiplo de la otra): entonces r = +-1 y el centro NO esta fijado (es cualquier punto de la recta).
#El enunciado te da x barra o y barra: rellena mediaX_dada o mediaY_dada en ##CASO 5 (la otra se saca de la recta Y/X).
#(requisitos: rellena p1,q1,s1,p2,q2,s2, varX_dada (o varY_dada) y mediaX_dada (o mediaY_dada) en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)                      # prueba: recta 1 = Y/X y recta 2 = X/Y ?
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
if (opA >= 0 & opA <= 1) { pY <- p1; qY <- q1; sY <- s1 } else { pY <- p2; qY <- q2; sY <- s2 }      # (p,q,s) de la recta Y/X
mediaX_r <- if (!is.na(mediaX_dada)) mediaX_dada else (sY - qY * mediaY_dada) / pY
mediaY_r <- (sY - pY * mediaX_r) / qY                # y barra desde la recta Y/X
c(mediaX = mediaX_r, mediaY = mediaY_r)

##&Residuos, SSE y MSE----
#@residuos-sse-y-mse @residuos-sse @sse-y-mse @residuos @varianza-de-los-residuos @suma-de-cuadrados-de-los-residuos
#ERRORES POSIBLES: necesita la recta (varX > 0); SSE y MSE son sumas/medias de cuadrados, nunca negativos; la formula MSE = var*(1 - r^2) necesita r definido
#@mse @sse @residuos @error-cuadratico-medio @varianza-residual
#   FORMAS DE CALCULARLO (justo debajo, en este orden): CASO 5 (te dan las dos rectas): MSE
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
b <- cova / varX; a <- mediaY - b * mediaX; b2 <- cova / varY; a2 <- mediaX - b2 * mediaY
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b); recta(a2, b2, TRUE)
#residuo = real - estimado. MSE = error cuadratico medio (error medio al cuadrado al predecir)
#--- Y sobre X (recta Y/X): el error se mide en Y ---
yest <- a + b * x
err <- y - yest
sum(err)                  # siempre 0 en la recta
SSE <- sum(err^2)
MSE <- mean(err^2)
MSE_formula <- varY * (1 - cor(x, y)^2)     # lo mismo en el modelo lineal

#--- X sobre Y (recta X/Y): el error se mide en X ---
xest <- a2 + b2 * y
errX <- x - xest
sum(errX)                 # siempre 0 en la recta
SSE_X <- sum(errX^2)
MSE_X <- mean(errX^2)
MSE_X_formula <- varX * (1 - cor(x, y)^2)   # lo mismo en el modelo lineal

###&CASO 5 (te dan las dos rectas): MSE----
#@mse @mse-mse @residuos-mse @mse-residuos @mse-sse @residuos-sse-y-mse-mse @mse-residuos-sse-y-mse @residuo @errores @error-de-prediccion @varianza-residual @diferencia-entre-real-y-estimado @y-menos-y-gorro @residuals @desviacion-de-la-recta @varianza-no-explicada @suma-de-errores-al-cuadrado @error-de-la-recta @error-del-ajuste @varianza-del-error @errores-de-la-regresion @residuo-de-un-punto
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(MSE_Y_sobre_X = varY_r * (1 - r_r^2), MSE_X_sobre_Y = varX_r * (1 - r_r^2))

##&Coeficiente de determinacion R2----
#@coeficiente-de-determinacion-r2 @coeficiente-de-determinacion @determinacion-r2 @determinacion @coeficiente @coeficiente-de-determinacion-lineal
#ERRORES POSIBLES: R2 = 1 - MSE/varY: necesita varY > 0; el modelo debe tener termino independiente para que R2 este entre 0 y 1
#@r2 @coeficiente-de-determinacion @bondad-del-ajuste @varianza-explicada @varianza-no-explicada
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Varianza explicada | CASO 5 (te dan las dos rectas): R2 y varianza explicada
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
b <- cova / varX; a <- mediaY - b * mediaX; b2 <- cova / varY; a2 <- mediaX - b2 * mediaY
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b); recta(a2, b2, TRUE)
modelo <- lm(y ~ x); modelo2 <- lm(x ~ y); MSE <- mean((y - (a + b * x))^2); MSE_X <- mean((x - (a2 + b2 * y))^2)
#R2 = 1 - MSE / varY   (fraccion de la variabilidad de Y que explica el modelo)
#R2 >= 0.8 aprox. -> buen ajuste. Puede ser negativo (peor que usar la media)
R2 <- 1 - MSE / varY
summary(modelo)$r.squared     # en el modelo lineal R2 = r^2
#X sobre Y:  R2_X = 1 - MSE_X / varX   (en el modelo lineal sale igual: R2 = r^2)
R2_X <- 1 - MSE_X / varX
summary(modelo2)$r.squared

###&Varianza explicada----
#@varianza-explicada @explicada @coeficiente-varianza @varianza-coeficiente @coeficiente-explicada @explicada-coeficiente @determinacion-varianza @varianza-determinacion @determinacion-explicada @explicada-determinacion @porcentaje-de-variacion-explicada @porcentaje-de-la-varianza-de-y-explicado-por-x @r-cuadrado @calidad-del-ajuste @porcentaje-explicado @que-tan-bueno-es-el-modelo @fiabilidad @grado-de-ajuste @summary-r-squared @r-al-cuadrado @que-porcentaje-de-la-variabilidad-explica @cuanto-explica-el-modelo @bondad-de-ajuste @calidad-de-la-prediccion @precision-del-modelo @es-bueno-el-ajuste
#ERRORES POSIBLES: R2 = 1 - MSE/varY: necesita varY > 0; el modelo debe tener termino independiente para que R2 este entre 0 y 1
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
b <- cova / varX; a <- mediaY - b * mediaX; b2 <- cova / varY; a2 <- mediaX - b2 * mediaY
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b); recta(a2, b2, TRUE)
modelo <- lm(y ~ x); modelo2 <- lm(x ~ y); MSE <- mean((y - (a + b * x))^2); MSE_X <- mean((x - (a2 + b2 * y))^2)
R2 <- 1 - MSE / varY
Vex <- R2 * varY              # Y sobre X: se cumple varY = MSE + Vex
Vex_X <- (1 - MSE_X / varX) * varX     # X sobre Y: se cumple varX = MSE_X + Vex_X

###&CASO 5 (te dan las dos rectas): R2 y varianza explicada----
#@r2-y-varianza-explicada @r2-varianza @varianza-r2 @r2-explicada @explicada-r2 @r2-y-varianza @r2 @r2-r2 @r2-ajustado @coeficiente-r2 @r2-coeficiente @r2-determinacion
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(R2 = r_r^2, Vex_Y = r_r^2 * varY_r, Vex_X = r_r^2 * varX_r)

##&Correlacion lineal r (Pearson)----
#@correlacion-lineal-r @correlacion-lineal @r-lineal @lineal-r @correlacion @coeficiente-de-correlacion-lineal @correlacion-lineal-de-pearson @coeficiente-de-correlacion @relacion-lineal @correlacion-positiva @correlacion-negativa @correlacion-perfecta @dependencia-lineal @hay-correlacion @asociacion-lineal @grado-de-relacion-lineal @coeficiente-de-correlacion-de-pearson @pearson
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Normal | Desde lm | Desde las pendientes | Interpretacion | CASO 5 (te dan las dos rectas): r

###&Normal----
#@correlacion-normal @normal-correlacion @lineal-normal @normal-lineal @r-normal @normal-r @correlacion-lineal-r-normal @normal-correlacion-lineal-r
#ERRORES POSIBLES: r = cov/(sdX*sdY): necesita varX > 0 y varY > 0; desde las pendientes r^2 = b*b2 debe estar entre 0 y 1 (si es negativo no hay raiz real y las rectas no pueden ser de regresion)
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
r <- cova / (sdX * sdY)
cor(x, y)                     # lo mismo (cor no tiene el problema de n-1)

###&Desde lm----
#@desde-lm @desde @correlacion-lineal-r-desde-lm @desde-lm-correlacion-lineal-r @correlacion-desde @desde-correlacion @correlacion-lm @lm-correlacion @lineal-desde @desde-lineal @r-desde @desde-r @r-lm @lm-r
#ERRORES POSIBLES: r = cov/(sdX*sdY): necesita varX > 0 y varY > 0; desde las pendientes r^2 = b*b2 debe estar entre 0 y 1 (si es negativo no hay raiz real y las rectas no pueden ser de regresion)
#(requisitos: por si ejecutas este bloque suelto)
modelo <- lm(y ~ x)
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(coef(modelo)[1], coef(modelo)[2]); recta(coef(lm(x ~ y))[1], coef(lm(x ~ y))[2], TRUE)
sign(coef(modelo)[2]) * sqrt(summary(modelo)$r.squared)
sign(coef(lm(x ~ y))[2]) * sqrt(summary(lm(x ~ y))$r.squared)     # con la recta X/Y (sale igual)

###&Desde las pendientes----
#@desde-las-pendientes @pendientes @correlacion-pendientes @pendientes-correlacion @lineal-pendientes @pendientes-lineal @r-pendientes @pendientes-r
#ERRORES POSIBLES: r = cov/(sdX*sdY): necesita varX > 0 y varY > 0; desde las pendientes r^2 = b*b2 debe estar entre 0 y 1 (si es negativo no hay raiz real y las rectas no pueden ser de regresion)
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
b <- cova / varX; a <- mediaY - b * mediaX; b2 <- cova / varY; a2 <- mediaX - b2 * mediaY
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a, b); recta(a2, b2, TRUE)
#r^2 = b * b2   (r con el signo de las pendientes)
sign(b) * sqrt(b * b2)

###&Interpretacion----
#@correlacion-interpretacion @interpretacion-correlacion @lineal-interpretacion @interpretacion-lineal @r-interpretacion @interpretacion-r
#r cerca de +1 -> lineal DIRECTA fuerte (X sube, Y sube)
#r cerca de -1 -> lineal INVERSA fuerte (X sube, Y baja)
#r = +-1 -> perfecta (todos los puntos en la recta, las dos rectas coinciden)
#r cerca de 0 -> sin relacion LINEAL (puede haber relacion no lineal)
#Relaciones: b = r*sdY/sdX    b2 = r*sdX/sdY

###&CASO 5 (te dan las dos rectas): r----
#@r-r @r-de-pearson @signo-de-r @interpretar-r @correlacion-r @r-correlacion @r-cercano-a-1 @r-cercano-a-0 @correlacion-lineal-r-r @r-correlacion-lineal-r @cor @rxy @fuerza-de-la-relacion @sxy-entre-sx-sy @intensidad @relacion-entre-x-e-y
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
r_r

##&Comparar las dos rectas----
#@comparar-las-dos-rectas @dos-rectas @comparar-rectas @comparar-las-dos @rectas @diferencia-entre-las-dos-rectas @rectas-dadas @ecuaciones-de-las-rectas @interseccion-de-las-rectas @rectas-coincidentes @rectas-perpendiculares @ambas-rectas @las-dos-regresiones @coeficiente-de-correlacion-con-las-rectas @medias-a-partir-de-las-rectas @rectas-y-sobre-x-y-x-sobre-y @angulo-entre-rectas @cuando-coinciden-las-rectas
#ERRORES POSIBLES: necesita r definido (varX > 0 y varY > 0) para comparar MSE_Y/X con MSE_X/Y
#@comparar-rectas @que-recta-es-mejor @que-modelo-es-mejor
#   FORMAS DE CALCULARLO (justo debajo, en este orden): CASO 5 (te dan las dos rectas): comparar
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); mediaX <- mean(x); mediaY <- mean(y)
varX <- var(x) * (n - 1) / n; varY <- var(y) * (n - 1) / n
sdX <- sqrt(varX); sdY <- sqrt(varY)
cova <- cov(x, y) * (n - 1) / n
r <- cova / (sdX * sdY)
#Y/X es mejor si MSE_Y/X <= MSE_X/Y  <=>  varY <= varX
MSE_YX <- varY * (1 - r^2)
MSE_XY <- varX * (1 - r^2)
c(MSE_YX, MSE_XY)

###&CASO 5 (te dan las dos rectas): comparar----
#@comparar @comparar-comparar @dos-comparar @rectas-comparar @comparar-las-dos-rectas-comparar @comparar-comparar-las-dos-rectas @coinciden @r-igual-a-1 @y-x-frente-a-x-y
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#(requisitos: rellena p1,q1,s1,p2,q2,s2 y varX_dada en ##CASO 5)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
r_r <- sign(b_r) * sqrt(b_r * b2_r); cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
c(MSE_Y_sobre_X = varY_r * (1 - r_r^2), MSE_X_sobre_Y = varX_r * (1 - r_r^2))

##&Cual es la recta Y/X y cual la X/Y (te dan las dos rectas)----
#@cual-es-la-recta-y-x-y-cual-la-x-y @x-y-cual @cual-la-x @cual-es-cual @cual @saber-cual-es-la-recta-de-y-sobre-x @saber-cual-es-la-recta-de-x-sobre-y @cual-es-y-sobre-x @cual-es-x-sobre-y @cual-es-yx @que-recta-es-cada-una @identificar-las-rectas @identificar-rectas @distinguir-las-rectas @asignar-las-rectas @producto-de-pendientes @b-por-b2-menor-que-1 @orden-de-las-rectas
#   Se busca como: cual es la recta de Y sobre X | cual es la de X sobre Y | identificar las rectas de regresion | pendientes de las rectas
#   FORMAS DE CALCULARLO (justo debajo, en este orden): CASO 5 (te dan las dos rectas p*x + q*y = s)

###&CASO 5 (te dan las dos rectas p*x + q*y = s)----
#@caso-x @x-caso @cual-caso @caso-cual @cual-5 @5-cual @recta-caso @caso-recta @recta-5 @5-recta @x-5 @5-x
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#recta p*x + q*y = s:  como Y/X (y = ...) pendiente -p/q ;  como X/Y (x = ...) pendiente -q/p
#Se sabe que r^2 = b*b2 (pendiente Y/X por pendiente X/Y) y r^2 tiene que estar ENTRE 0 Y 1.
#opA prueba "recta 1 = Y/X y recta 2 = X/Y"; opB prueba lo contrario. La buena es la que da entre 0 y 1.
opA <- (-p1 / q1) * (-q2 / p2)     # recta 1 = Y/X, recta 2 = X/Y
opB <- (-p2 / q2) * (-q1 / p1)     # recta 2 = Y/X, recta 1 = X/Y
c(opA, opB)                        # la valida es la que esta entre 0 y 1
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2)    # pendiente Y/X
b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)    # pendiente X/Y
#que recta es cual y sus ecuaciones (necesita el centro de gravedad: se recalcula aqui)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
if (opA >= 0 & opA <= 1) "recta 1 = Y/X  y  recta 2 = X/Y" else if (opB >= 0 & opB <= 1) "recta 2 = Y/X  y  recta 1 = X/Y" else "ninguna combinacion vale -> NO son rectas de regresion"
a_r  <- mediaY_r - b_r * mediaX_r        # Y/X:  y = a_r + b_r*x
a2_r <- mediaX_r - b2_r * mediaY_r       # X/Y:  x = a2_r + b2_r*y
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(a_r, b_r); recta(a2_r, b2_r, TRUE)

##&Son validas las rectas dadas (b*b2 entre 0 y 1)----
#@son-validas-las-rectas-dadas @son-validas-las-rectas @rectas-validas @son-validas @validas-las-rectas @validas @dadas @comprobar-rectas @rectas-posibles @rectas-imposibles @rectas-correctas @es-posible-que-sean-rectas-de-regresion @pueden-ser-rectas-de-regresion @aceptarias-esta-respuesta @b-por-b2-entre-0-y-1 @posible @coherencia @consistentes @r-al-cuadrado-entre-0-y-1 @condicion-de-validez
#   Se busca como: son validas estas rectas | pueden ser rectas de regresion | aceptarias esta respuesta | es posible
#   FORMAS DE CALCULARLO (justo debajo, en este orden): CASO 5 (te dan las dos rectas p*x + q*y = s)

###&CASO 5 (te dan las dos rectas p*x + q*y = s)----
#@son-caso @caso-son @son-5 @5-son @validas-caso @caso-validas @validas-5 @5-validas @rectas-caso @caso-rectas @rectas-5 @5-rectas
#ERRORES POSIBLES: CASO 5: p y q distintos de 0 (se divide por ellos); las dos rectas no pueden ser paralelas ni la misma (p1*q2 - q1*p2 distinto de 0); b*b2 debe estar entre 0 y 1 (si no, NO son rectas de regresion y sqrt da NaN); hay que dar varX_dada o varY_dada (la otra en NA)
#validas si alguna de las dos asignaciones da r^2 entre 0 y 1
opA <- (-p1 / q1) * (-q2 / p2); opB <- (-p2 / q2) * (-q1 / p1)
c(opA, opB)
(opA >= 0 & opA <= 1) | (opB >= 0 & opB <= 1)            # TRUE -> validas ; FALSE -> NO validas

##&Quitar o anadir un punto----
#@quitar-o-anadir-un-punto @quitar-un-punto @anadir-un-punto @quitar-punto @anadir-punto @quitar-o-anadir @quitar @anadir @punto @quitar-un-dato @anadir-un-dato @agregar-punto @sumar-un-punto @restar-un-punto @eliminar-dato @dato-erroneo
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Con los datos | Desde el CASO 5 (te dan las dos rectas, N, la varianza y el punto) | Sin los datos (solo N, medias, varianzas y covarianza)

###&Con los datos----
#@con-los-datos @quitar-datos @datos-quitar @anadir-datos @datos-anadir @punto-datos @datos-punto
#ERRORES POSIBLES: N - 1 debe ser >= 1; la varianza nueva debe ser > 0 y |r| <= 1; si sale varianza negativa los datos del enunciado son incoherentes (ese punto no puede pertenecer al conjunto: revisa N, medias, varianzas y el punto)
k_q <- 1                       # posicion del punto a quitar
x_n <- x[-k_q]; y_n <- y[-k_q]
#para anadir:  x_n <- c(x, nuevo_x); y_n <- c(y, nuevo_y)
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(coef(lm(y_n ~ x_n))[1], coef(lm(y_n ~ x_n))[2])             # nueva Y/X
recta(coef(lm(x_n ~ y_n))[1], coef(lm(x_n ~ y_n))[2], TRUE)   # nueva X/Y

###&Desde el CASO 5 (te dan las dos rectas, N, la varianza y el punto)----
#@desde-el-caso-5 @desde-el-caso @quitar-desde @desde-quitar @quitar-caso @caso-quitar @quitar-5 @5-quitar @anadir-desde @desde-anadir @anadir-caso @caso-anadir @anadir-5 @5-anadir @punto-desde @desde-punto @punto-caso @caso-punto @punto-5 @5-punto
#ERRORES POSIBLES: N - 1 debe ser >= 1; la varianza nueva debe ser > 0 y |r| <= 1; si sale varianza negativa los datos del enunciado son incoherentes (ese punto no puede pertenecer al conjunto: revisa N, medias, varianzas y el punto)
#Calcula SOLO: medias, varianzas y covarianza a partir de las rectas (CASO 5) y despues actualiza con el punto.
#Rellena N0 (el N que te dan), el punto (px, py) y si lo QUITAS o lo ANADES.
#(requisitos: por si ejecutas este bloque suelto)
opA <- (-p1 / q1) * (-q2 / p2)
b_r  <- ifelse(opA >= 0 & opA <= 1, -p1 / q1, -p2 / q2); b2_r <- ifelse(opA >= 0 & opA <= 1, -q2 / p2, -q1 / p1)
centro <- solve(matrix(c(p1, q1, p2, q2), nrow = 2, byrow = TRUE), c(s1, s2)); mediaX_r <- centro[1]; mediaY_r <- centro[2]
cova_r <- if (!is.na(varX_dada)) b_r * varX_dada else b2_r * varY_dada; varX_r <- cova_r / b_r; varY_r <- cova_r / b2_r
N0 <- 10                       # N que te dan
px <- 2; py <- -1              # el punto
sgn <- -1                      # -1 = QUITAR el punto ;  +1 = ANADIR el punto
N1 <- N0 + sgn
mx1 <- (N0 * mediaX_r + sgn * px) / N1
my1 <- (N0 * mediaY_r + sgn * py) / N1
vx1 <- (N0 * (varX_r + mediaX_r^2) + sgn * px^2) / N1 - mx1^2
vy1 <- (N0 * (varY_r + mediaY_r^2) + sgn * py^2) / N1 - my1^2
cv1 <- (N0 * (cova_r + mediaX_r * mediaY_r) + sgn * px * py) / N1 - mx1 * my1
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(my1 - cv1 / vx1 * mx1, cv1 / vx1)                  # nueva Y/X
recta(mx1 - cv1 / vy1 * my1, cv1 / vy1, TRUE)           # nueva X/Y
c(mx1 = mx1, my1 = my1, vx1 = vx1, vy1 = vy1, cv1 = cv1)

###&Sin los datos (solo N, medias, varianzas y covarianza)----
#@sin-los-datos @quitar-sin @sin-quitar @anadir-sin @sin-anadir @punto-sin @sin-punto
#ERRORES POSIBLES: N - 1 debe ser >= 1; la varianza nueva debe ser > 0 y |r| <= 1; si sale varianza negativa los datos del enunciado son incoherentes (ese punto no puede pertenecer al conjunto: revisa N, medias, varianzas y el punto)
#pon aqui lo que te den (N, medias, varianzas y covarianza) y el punto
N0 <- 10; mx0 <- 5; my0 <- 3; vx0 <- 4; vy0 <- 2; cv0 <- 1.5
px <- 6; py <- 4               # punto a quitar (o anadir)
Sx <- N0 * mx0; Sy <- N0 * my0
Sx2 <- N0 * (vx0 + mx0^2); Sy2 <- N0 * (vy0 + my0^2)
Sxy <- N0 * (cv0 + mx0 * my0)
N1 <- N0 - 1                   # para anadir: N0 + 1 y SUMAR el punto en vez de restar
mx1 <- (Sx - px) / N1
my1 <- (Sy - py) / N1
vx1 <- (Sx2 - px^2) / N1 - mx1^2
vy1 <- (Sy2 - py^2) / N1 - my1^2
cv1 <- (Sxy - px * py) / N1 - mx1 * my1
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(my1 - cv1 / vx1 * mx1, cv1 / vx1)                  # nueva Y/X
recta(mx1 - cv1 / vy1 * my1, cv1 / vy1, TRUE)           # nueva X/Y

##&Regresion lineal multiple (plano z = a + b*x + c*y)----
#@regresion-lineal-multiple @regresion-lineal @regresion-multiple @lineal-multiple @multiple @modelo-lineal-multiple @modelo-lineal @regresion-con-dos-variables
#ERRORES POSIBLES: la matriz M^t M debe ser invertible: no puede haber colinealidad exacta (x e y proporcionales o una combinacion lineal de las columnas) y hacen falta al menos 3 puntos distintos
#@regresion-multiple @plano @z-a-bx-cy
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Con lm | Ecuaciones normales (M^t M) A = M^t Z | SSE, MSE (varianza residual) y R2
#(la tercera variable se llama z3 para no machacar la funcion z del tema 1)
#OJO: estos datos de ejemplo MACHACAN x e y. Cambialos por los del enunciado
x <- c(1, 2, 3, 4, 5, 6)
y <- c(2, 1, 4, 3, 6, 5)
z3 <- c(5, 6, 10, 11, 15, 16)
n <- length(z3)

###&Con lm----
#@lineal-lm @lm-lineal @multiple-lm @lm-multiple @regresion-lineal-multiple-con-lm @con-lm-regresion-lineal-multiple
#ERRORES POSIBLES: la matriz M^t M debe ser invertible: no puede haber colinealidad exacta (x e y proporcionales o una combinacion lineal de las columnas) y hacen falta al menos 3 puntos distintos
modeloP <- lm(z3 ~ x + y)
coef(modeloP)                      # a, b, c
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("z = a + b*x + c*y", c(a = coef(modeloP)[1], b = coef(modeloP)[2], c = coef(modeloP)[3]))
summary(modeloP)$r.squared

###&Ecuaciones normales (M^t M) A = M^t Z----
#@ecuaciones-normales-a-m-t-z @m-t-z @m-t @t-z @normales-a-m @regresion-m @m-regresion @lineal-ecuaciones @ecuaciones-lineal @lineal-normales @normales-lineal @lineal-m @m-lineal @multiple-ecuaciones @ecuaciones-multiple @multiple-normales @normales-multiple @multiple-m @m-multiple
#ERRORES POSIBLES: la matriz M^t M debe ser invertible: no puede haber colinealidad exacta (x e y proporcionales o una combinacion lineal de las columnas) y hacen falta al menos 3 puntos distintos
M <- cbind(1, x, y)                # columna de unos (a), x (b), y (c)
MtM <- t(M) %*% M
MtZ <- t(M) %*% z3
MtM; MtZ                           # coeficientes de las ecuaciones normales
A <- solve(MtM, MtZ)               # (a, b, c)
A
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("z = a + b*x + c*y", c(a = A[1], b = A[2], c = A[3]))

###&SSE, MSE (varianza residual) y R2----
#@sse-mse-y-r2 @sse-mse @mse-y-r2 @sse @regresion-sse @sse-regresion @regresion-mse @mse-regresion @regresion-r2 @r2-regresion @lineal-sse @sse-lineal @lineal-mse @mse-lineal @lineal-r2 @r2-lineal @multiple-sse @sse-multiple @multiple-mse @mse-multiple @multiple-r2 @r2-multiple @sse-entre-n @1-menos-sse-entre-sst
#ERRORES POSIBLES: la matriz M^t M debe ser invertible: no puede haber colinealidad exacta (x e y proporcionales o una combinacion lineal de las columnas) y hacen falta al menos 3 puntos distintos
#(requisitos: por si ejecutas este bloque suelto)
n <- length(z3); M <- cbind(1, x, y); A <- solve(t(M) %*% M, t(M) %*% z3)
z3est <- M %*% A
SSE <- sum((z3 - z3est)^2)
MSE <- mean((z3 - z3est)^2)
R2 <- 1 - MSE / (var(z3) * (n - 1) / n)
c(SSE, MSE, R2)

###&Predecir z, x o y con el plano----
#@predecir-z-x-o-y-con-el-plano @predecir-z-x @predecir-z @predecir-plano @z-x @predecir-y @plano @z-a-b-x-c-y @z-en-funcion-de-x-e-y @tres-variables-x-y-z @regresion-de-z-sobre-x-e-y @plano-de-regresion @lm-z @ajuste-de-un-plano @regresion-predecir @predecir-regresion @regresion-z @z-regresion @lineal-z @z-lineal @multiple-predecir @predecir-multiple @multiple-z @z-multiple @multiple-x @x-multiple @plano-de-minimos-cuadrados @ecuaciones-normales-del-plano @z-igual-a-a-mas-bx-mas-cy @dos-variables-explicativas @hiperplano @tres-variables @multiples-variables @dos-variables-independientes @tres-incognitas @a-b-c @matriz-m @solve
#ERRORES POSIBLES: la matriz M^t M debe ser invertible; para despejar x (o y) el coeficiente b (o c) debe ser distinto de 0; extrapolar es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x, y, z3 son los datos del enunciado)
M <- cbind(1, x, y); A <- solve(t(M) %*% M, t(M) %*% z3)      # A = (a, b, c) del plano z = a + b*x + c*y
x1 <- 1; y1 <- 2                             # <- CAMBIA: x e y que te dan
z_pred <- sum(A * c(1, x1, y1))              # z dados x e y
z_pred
z2 <- 5; y2 <- 2                             # <- CAMBIA: z e y que te dan
x_pred <- (z2 - A[1] - A[3] * y2) / A[2]     # x dados z e y   (b distinto de 0)
x_pred
z3b <- 5; x3 <- 1                            # <- CAMBIA: z y x que te dan
y_pred <- (z3b - A[1] - A[2] * x3) / A[3]    # y dados z y x   (c distinto de 0)
y_pred

##&Modelos lineales en los parametros----
#@modelos-lineales-en-los-parametros @modelos-lineales @lineales @parametros
#ERRORES POSIBLES: M^t M debe ser invertible: hacen falta al menos tantos puntos distintos como parametros (parabola: 3 valores distintos de x; seno/coseno: sin(x) y cos(x) no proporcionales)
#@parabola @parabola-ax2 @seno-coseno @modelo-lineal-en-parametros @ecuaciones-normales
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Parabola y = a + b*x + c*x^2 | Parabola y = a*x^2 + b*x + c (letras del enunciado) | y = a*sin(x) + b*cos(x) (sin termino independiente) | Cualquier otro modelo lineal en los parametros   [cada modelo trae sus bloques "Predecir y (dado x)", "Predecir x (dado y)" y "Dibujar"]
#>>>>>> CAMBIA ESTOS DATOS (x, y) POR LOS DEL ENUNCIADO: si no, todo sale "bien" pero con OTROS numeros <<<<<<
#(si los datos vienen de un CASO / tabla de doble entrada, borra estas 3 lineas y usa x e y de ese CASO)
#Este apartado ajusta Y en funcion de X. Para X en funcion de Y: intercambia los datos (aux <- x; x <- y; y <- aux)
#ec_normales imprime las ecuaciones normales una a una y devuelve la solucion
ec_normales <- function(M, y, nombres) {
  MtM <- t(M) %*% M
  MtY <- t(M) %*% y
  for (i in 1:nrow(MtM)) cat(paste(MtM[i, ], "*", nombres, collapse = " + "), "=", MtY[i], "\n")
  solve(MtM, MtY)
}
x <- c(-2, -1, 0, 1, 2, 3)     # <- CAMBIA POR LOS DEL ENUNCIADO
y <- c(5, 2, 1, 2, 4, 9)         # <- CAMBIA POR LOS DEL ENUNCIADO
n <- length(x)
varY <- var(y) * (n - 1) / n

###&Parabola y = a + b*x + c*x^2----
#@parabola-y-a-b-x-c-x-2 @b-x-c @c-x-2 @modelos-parabola @parabola-modelos @modelos-x @x-modelos @lineales-parabola @parabola-lineales @lineales-x @x-lineales @parametros-parabola @parabola-parametros @parametros-x @x-parametros
#ERRORES POSIBLES: M^t M debe ser invertible: hacen falta al menos tantos puntos distintos como parametros (parabola: 3 valores distintos de x; seno/coseno: sin(x) y cos(x) no proporcionales)
#(requisitos: por si ejecutas este bloque suelto)

#ecuaciones normales
M <- cbind(1, x, x^2)
t(M) %*% M; t(M) %*% y
solve(t(M) %*% M, t(M) %*% y)
cf3 <- ec_normales(M, y, c("a", "b", "c"))       # lo mismo, escrito como ecuaciones
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = a + b*x + c*x^2", c(a = cf3[1], b = cf3[2], c = cf3[3]))
#bondad del ajuste (con las ecuaciones normales): SSE, MSE (= SSE/n) y R2 = 1 - MSE/varY
yest_pa <- M %*% cf3; SSE_pa <- sum((y - yest_pa)^2); MSE_pa <- SSE_pa / length(y)
bondad_pa <- c(SSE = SSE_pa, MSE = MSE_pa, R2 = 1 - MSE_pa / (var(y) * (length(y) - 1) / length(y)))
bondad_pa
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4; trunc4(bondad_pa)             # truncado a 4 decimales (Moodle)
#(OJO: en tu ejercicio y = a*x^2 + b*x + c: el 'a' del enunciado es el 'c' de aqui y el 'c' del enunciado es el 'a' de aqui)

####&Predecir y (dado x): Parabola y = a + b*x + c*x^2----
#@predecir-y-parabola-y-a-b-x-c-x-2 @x-c @c-x @x-2 @x-c-x @predecir-y-parabola @parabola-predecir @predecir-parabola @parabola-b @b-parabola @x-parabola @parabola-x @parabola @parabola-parabola @i-x-2 @grado-2 @ajustar-una-parabola @parabola-de-minimos-cuadrados @polinomio @y-igual-a-a-mas-bx-mas-cx2 @seno-coseno @trigonometrico @periodico @ajuste-polinomico @curva @ajuste-parabolico @lm-con-i @funcion-cuadratica @ecuacion-de-segundo-grado @polinomio-de-segundo-grado @ajuste-con-seno-y-coseno @funciones-base @plantilla-general @matriz-de-diseno @minimos-cuadrados-con-funciones @estimacion @valor-estimado @valor-previsto @y-estimada @y-gorro @y-sombrero @interpolacion @extrapolacion @predict @estimar-y @valor-predicho @que-valor-se-espera @para-y-igual-a @sustituir-en-la-recta @evaluar-la-recta @valor-de-y @calcular-y @predict-y
#ERRORES POSIBLES: necesita al menos 3 valores distintos de x; extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPa <- lm(y ~ x + I(x^2)); a_p <- unname(coef(mPa)[1]); b_p <- unname(coef(mPa)[2]); c_p <- unname(coef(mPa)[3])
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- a_p + b_p * x0 + c_p * x0^2
y0

####&Predecir x (dado y): Parabola y = a + b*x + c*x^2----
#@predecir-x-parabola-y-a-b-x-c-x-2 @predecir-x-parabola @dado-y @f-inversa @despejando @via-a-despejando
#ERRORES POSIBLES: A) la ecuacion de 2 grado puede tener 2 soluciones reales (elige la que este en el rango de los datos), 1 o NINGUNA (discriminante < 0), y el coeficiente de x^2 debe ser distinto de 0; B) necesita al menos 3 valores distintos de y; extrapolar es arriesgado
#Hay DOS formas y NO dan lo mismo:
#  A) DESPEJANDO la x del modelo ajustado de y (resolver la ecuacion de 2 grado = y0; puede haber 2 soluciones)
#  B) AJUSTANDO x en funcion de y (otra parabola x = a + b*y + c*y^2, intercambiando x e y): es la via "X/Y"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPa <- lm(y ~ x + I(x^2)); a_p <- unname(coef(mPa)[1]); b_p <- unname(coef(mPa)[2]); c_p <- unname(coef(mPa)[3])
y0 <- 2                                      # <- CAMBIA: valor de y que te dan
raices <- polyroot(c(a_p - y0, b_p, c_p))                  # soluciones de la ecuacion
x0_A <- Re(raices[abs(Im(raices)) < 1e-9])   # solo las reales (2, 1 o ninguna: si sale numeric(0) NO hay solucion real)
mPa2 <- lm(x ~ y + I(y^2)); a2_p <- unname(coef(mPa2)[1]); b2_p <- unname(coef(mPa2)[2]); c2_p <- unname(coef(mPa2)[3])
x0_B <- a2_p + b2_p * y0 + c2_p * y0^2
list(despejando_A = x0_A, ajustando_XY_B = x0_B)

####&Dibujar: Parabola y = a + b*x + c*x^2----
#@dibujar-parabola-y-a-b-x-c-x-2 @dibujar-parabola @parabola-dibujar @graficos @plot @representacion-grafica @representar @hacer-un-grafico @grafica @dibuja @representa @pintar @visualizar @visualizacion @figura @imagen @plot-de-r @graficar @curve @lines @points @abline @grafico-del-ajuste @nube-y-curva @nube-con-la-curva @curva-sobre-la-nube @pintar-la-curva
#ERRORES POSIBLES: necesita al menos 3 valores distintos de x
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPa <- lm(y ~ x + I(x^2)); a_p <- unname(coef(mPa)[1]); b_p <- unname(coef(mPa)[2]); c_p <- unname(coef(mPa)[3])
plot(x, y, pch = 19, main = "Parabola y = a + b*x + c*x^2")
curve(a_p + b_p * x + c_p * x^2, add = TRUE, col = "red", lwd = 2)

###&Parabola y = a*x^2 + b*x + c (letras del enunciado)----
#@parabola-y-a-x-2-b-x-c @x-2-b @2-b-x @modelos-2 @2-modelos @lineales-2 @2-lineales @parametros-2 @2-parametros
#ERRORES POSIBLES: M^t M debe ser invertible: hacen falta al menos 3 valores distintos de x
#Es la misma parabola de arriba pero con las letras en el ORDEN DEL ENUNCIADO: a acompana a x^2, b a x y c es el termino independiente.
#(requisitos: por si ejecutas este bloque suelto)
ec_normales <- function(M, y, nombres) { MtM <- t(M) %*% M; MtY <- t(M) %*% y; for (i in 1:nrow(MtM)) cat(paste(MtM[i, ], "*", nombres, collapse = " + "), "=", MtY[i], "\n"); solve(MtM, MtY) }
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
modeloQ <- lm(y ~ I(x^2) + x)
coef(modeloQ)                      # OJO al orden: (Intercept) = c, I(x^2) = a, x = b
mostrar_modelo("y = a*x^2 + b*x + c", c(a = coef(modeloQ)[2], b = coef(modeloQ)[3], c = coef(modeloQ)[1]))
summary(modeloQ)$r.squared         # (aqui SI vale: la parabola lleva termino independiente)
#ecuaciones normales
M <- cbind(x^2, x, 1)              # columnas en el orden a, b, c
cfQ <- ec_normales(M, y, c("a", "b", "c"))
cfQ
mostrar_modelo("y = a*x^2 + b*x + c", c(a = cfQ[1], b = cfQ[2], c = cfQ[3]))
#bondad del ajuste: SSE, MSE (= SSE/n) y R2 = 1 - MSE/varY
yest_q <- M %*% cfQ; SSE_q <- sum((y - yest_q)^2); MSE_q <- SSE_q / length(y)
bondad_q <- c(SSE = SSE_q, MSE = MSE_q, R2 = 1 - MSE_q / (var(y) * (length(y) - 1) / length(y)))
bondad_q
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4; trunc4(c(a = cfQ[1], b = cfQ[2], c = cfQ[3], bondad_q))   # truncado a 4 decimales (Moodle)

####&Predecir y (dado x): Parabola y = a*x^2 + b*x + c (letras del enunciado)----
#@predecir-y-parabola-y-a-x-2-b-x-c @2-b @2-predecir @predecir-2 @2-parabola @parabola-2 @2-x @predecir-y-parabola-ax2
#ERRORES POSIBLES: necesita al menos 3 valores distintos de x; extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPb <- lm(y ~ I(x^2) + x); c_p <- unname(coef(mPb)[1]); a_p <- unname(coef(mPb)[2]); b_p <- unname(coef(mPb)[3])
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- a_p * x0^2 + b_p * x0 + c_p
y0

####&Predecir x (dado y): Parabola y = a*x^2 + b*x + c (letras del enunciado)----
#@predecir-x-parabola-y-a-x-2-b-x-c @predecir-x-parabola-ax2
#ERRORES POSIBLES: A) la ecuacion de 2 grado puede tener 2 soluciones reales (elige la que este en el rango de los datos), 1 o NINGUNA (discriminante < 0), y el coeficiente de x^2 debe ser distinto de 0; B) necesita al menos 3 valores distintos de y; extrapolar es arriesgado
#Hay DOS formas y NO dan lo mismo:
#  A) DESPEJANDO la x del modelo ajustado de y (resolver la ecuacion de 2 grado = y0; puede haber 2 soluciones)
#  B) AJUSTANDO x en funcion de y (otra parabola x = a + b*y + c*y^2, intercambiando x e y): es la via "X/Y"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPb <- lm(y ~ I(x^2) + x); c_p <- unname(coef(mPb)[1]); a_p <- unname(coef(mPb)[2]); b_p <- unname(coef(mPb)[3])
y0 <- 2                                      # <- CAMBIA: valor de y que te dan
raices <- polyroot(c(c_p - y0, b_p, a_p))                  # soluciones de la ecuacion
x0_A <- Re(raices[abs(Im(raices)) < 1e-9])   # solo las reales (2, 1 o ninguna: si sale numeric(0) NO hay solucion real)
mPb2 <- lm(x ~ I(y^2) + y); c2_p <- unname(coef(mPb2)[1]); a2_p <- unname(coef(mPb2)[2]); b2_p <- unname(coef(mPb2)[3])
x0_B <- a2_p * y0^2 + b2_p * y0 + c2_p
list(despejando_A = x0_A, ajustando_XY_B = x0_B)

####&Dibujar: Parabola y = a*x^2 + b*x + c (letras del enunciado)----
#@dibujar-parabola-y-a-x-2-b-x-c @2-dibujar @dibujar-2 @dibujar-parabola-ax2
#ERRORES POSIBLES: necesita al menos 3 valores distintos de x
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPb <- lm(y ~ I(x^2) + x); c_p <- unname(coef(mPb)[1]); a_p <- unname(coef(mPb)[2]); b_p <- unname(coef(mPb)[3])
plot(x, y, pch = 19, main = "Parabola y = a*x^2 + b*x + c (letras del enunciado)")
curve(a_p * x^2 + b_p * x + c_p, add = TRUE, col = "red", lwd = 2)

###&y = a*sin(x) + b*cos(x) (sin termino independiente)----
#@y-a-sin-b-cos @sin-b-cos @sin-b @b-cos @modelos-b @b-modelos @lineales-b @b-lineales @parametros-b @b-parametros @modelos-sin @sin-modelos @modelos-cos @cos-modelos @lineales-sin @sin-lineales @lineales-cos @cos-lineales @parametros-sin @sin-parametros @parametros-cos @cos-parametros
#ERRORES POSIBLES: M^t M debe ser invertible: hacen falta al menos tantos puntos distintos como parametros (parabola: 3 valores distintos de x; seno/coseno: sin(x) y cos(x) no proporcionales)
#(requisitos: por si ejecutas este bloque suelto)
n <- length(x); varY <- var(y) * (n - 1) / n
ec_normales <- function(M, y, nombres) { MtM <- t(M) %*% M; MtY <- t(M) %*% y; for (i in 1:nrow(MtM)) cat(paste(MtM[i, ], "*", nombres, collapse = " + "), "=", MtY[i], "\n"); solve(MtM, MtY) }
modeloSC <- lm(y ~ 0 + sin(x) + cos(x))      # el 0 quita el termino independiente
a <- coef(modeloSC)[1]; b <- coef(modeloSC)[2]
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = a*sin(x) + b*cos(x)", c(a = a, b = b))
yest <- a * sin(x) + b * cos(x)
MSE <- mean((y - yest)^2)
R2 <- 1 - MSE / varY      # OJO: sin termino independiente NO uses summary()$r.squared
c(SSE = MSE * n, MSE = MSE, R2 = R2)                # se muestran (R2 = 1 - MSE/varY, NO summary()$r.squared)
#ecuaciones normales
M <- cbind(sin(x), cos(x))
t(M) %*% M; t(M) %*% y
solve(t(M) %*% M, t(M) %*% y)
cf2 <- ec_normales(M, y, c("a", "b"))            # lo mismo, escrito como ecuaciones
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = a*sin(x) + b*cos(x)", c(a = cf2[1], b = cf2[2]))
#bondad del ajuste (con las ecuaciones normales): SSE, MSE (= SSE/n) y R2 = 1 - MSE/varY
yest_sc <- M %*% cf2; SSE_sc <- sum((y - yest_sc)^2); MSE_sc <- SSE_sc / length(y)
bondad_sc <- c(SSE = SSE_sc, MSE = MSE_sc, R2 = 1 - MSE_sc / (var(y) * (length(y) - 1) / length(y)))
bondad_sc
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4; trunc4(bondad_sc)             # truncado a 4 decimales (Moodle)

####&Predecir y (dado x): y = a*sin(x) + b*cos(x)----
#@predecir-y-y-a-sin-b-cos @sin-predecir @predecir-sin @b-sin @cos-predecir @predecir-cos @cos-sin @sin-cos @cos-b @sin-sin @predecir-y-seno-coseno
#ERRORES POSIBLES: sin(x) y cos(x) no pueden ser proporcionales en los datos; x en RADIANES; extrapolar es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mSC <- lm(y ~ 0 + sin(x) + cos(x)); a_s <- unname(coef(mSC)[1]); b_s <- unname(coef(mSC)[2])
x0 <- 1.5                                    # <- CAMBIA: valor de x (en radianes)
y0 <- a_s * sin(x0) + b_s * cos(x0)
y0

####&Predecir x (dado y): y = a*sin(x) + b*cos(x)----
#@predecir-x-y-a-sin-b-cos @a-sin-x-mas-b-cos-x @sin-x @x-sin @cos-x @x-cos @predecir-x-seno-coseno @x-al-cuadrado
#ERRORES POSIBLES: A) la funcion es PERIODICA: hay infinitas x; aqui se dan las del rango de los datos; si |y0| > sqrt(a^2 + b^2) NO hay solucion; B) necesita sin(y), cos(y) no proporcionales
#Hay DOS formas y NO dan lo mismo:
#  A) DESPEJANDO: a*sin(x) + b*cos(x) = R*sin(x + fi) = y0, con R = sqrt(a^2 + b^2), fi = atan2(b, a)
#  B) AJUSTANDO x = a2*sin(y) + b2*cos(y) (intercambiando x e y): es la via "X/Y"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mSC <- lm(y ~ 0 + sin(x) + cos(x)); a_s <- unname(coef(mSC)[1]); b_s <- unname(coef(mSC)[2])
y0 <- 1                                      # <- CAMBIA: valor de y que te dan
R_s <- sqrt(a_s^2 + b_s^2); fi_s <- atan2(b_s, a_s); k_s <- -5:5
sol_s <- if (abs(y0) <= R_s) sort(c(asin(y0 / R_s) - fi_s + 2 * pi * k_s, pi - asin(y0 / R_s) - fi_s + 2 * pi * k_s)) else numeric(0)
x0_A <- sol_s[sol_s >= min(x) & sol_s <= max(x)]     # soluciones dentro del rango de los datos
mSC2 <- lm(x ~ 0 + sin(y) + cos(y))
x0_B <- unname(coef(mSC2)[1] * sin(y0) + coef(mSC2)[2] * cos(y0))
list(despejando_A = x0_A, ajustando_XY_B = x0_B)

####&Dibujar: y = a*sin(x) + b*cos(x)----
#@dibujar-y-a-sin-b-cos @sin-dibujar @dibujar-sin @cos-dibujar @dibujar-cos @dibujar-seno-coseno
#ERRORES POSIBLES: sin(x) y cos(x) no pueden ser proporcionales en los datos
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mSC <- lm(y ~ 0 + sin(x) + cos(x)); a_s <- unname(coef(mSC)[1]); b_s <- unname(coef(mSC)[2])
plot(x, y, pch = 19, main = "y = a*sin(x) + b*cos(x)")
curve(a_s * sin(x) + b_s * cos(x), add = TRUE, col = "red", lwd = 2)

###&Cualquier otro modelo lineal en los parametros----
#@cualquier-otro-modelo-lineal-en-los-parametros @cualquier-modelo-lineal-en-los-parametros @parametros-cualquier @cualquier-parametros @parametros-otro @otro-parametros @parametros-modelo @modelo-parametros @modelo-no-lineal-en-x @modelo-sinusoidal @modelo-curvo @modelos-cualquier @cualquier-modelos @modelos-otro @otro-modelos @modelos-modelo @modelo-modelos @lineales-cualquier @cualquier-lineales @lineales-otro @otro-lineales @lineales-modelo @modelo-lineales
#y = a*f(x) + b*g(x) + ...  ->  lm(y ~ 0 + f(x) + g(x))   (pon "1 +" o nada si lleva termino independiente)
#ecuaciones normales: M <- cbind(f(x), g(x)); solve(t(M) %*% M, t(M) %*% y)
#ERRORES POSIBLES: M^t M debe ser invertible (columnas de M no proporcionales y al menos tantos puntos distintos como parametros); si f(x) usa log(x) necesita x > 0
#PLANTILLA con ecuaciones normales y bondad: cambia SOLO las columnas de M (una por parametro, en el orden a, b, ...) y los nombres.
#   Si el modelo tiene termino independiente, pon una columna 1 (p.ej. cbind(x^2, x, 1)). Ejemplo: y = a*ln(x) + b*x^2
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
ec_normales <- function(M, y, nombres) { MtM <- t(M) %*% M; MtY <- t(M) %*% y; for (i in 1:nrow(MtM)) cat(paste(MtM[i, ], "*", nombres, collapse = " + "), "=", MtY[i], "\n"); solve(MtM, MtY) }
fM <- function(x) cbind(log(x), x^2)               # <- f(x), g(x): lo unico que cambias (una columna por parametro)
M <- fM(x)
cfO <- ec_normales(M, y, c("a", "b"))             # ecuaciones normales escritas y solucion (a, b)
cfO
yest_o <- M %*% cfO; SSE_o <- sum((y - yest_o)^2); MSE_o <- SSE_o / length(y)
bondad_o <- c(SSE = SSE_o, MSE = MSE_o, R2 = 1 - MSE_o / (var(y) * (length(y) - 1) / length(y)))
bondad_o                                          # bondad del ajuste: SSE, MSE y R2 = 1 - MSE/varY
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4; trunc4(c(a = cfO[1], b = cfO[2], bondad_o))   # truncado a 4 decimales (Moodle)


####&Predecir y (dado x): Cualquier otro modelo lineal----
#@predecir-y-cualquier-otro-modelo-lineal @cualquier-otro-modelo @otro-modelo-lineal @cualquier-otro @otro-modelo @predecir-y-cualquier @cualquier-predecir @predecir-cualquier @otro-cualquier @otro-predecir @predecir-otro @modelo-predecir @modelo-cualquier @cualquier-modelo @modelo-otro @cualquier @otro @cualquier-cualquier @otro-otro @predecir-y-generico
#ERRORES POSIBLES: usa fM y cfO de la plantilla de arriba (ejecutala antes); x0 debe estar en el dominio de f(x) y g(x) (p.ej. x0 > 0 si hay log(x)); extrapolar es arriesgado
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- drop(fM(x0) %*% cfO)
y0

####&Predecir x (dado y): Cualquier otro modelo lineal----
#@predecir-x-cualquier-otro-modelo-lineal @predecir-x-cualquier @x-cualquier-otro @x-cualquier @cualquier-x @otro-x @x-otro @modelo-x @x-modelo @predecir-x-generico @inversa-del-modelo
#ERRORES POSIBLES: usa fM y cfO de la plantilla de arriba (ejecutala antes); uniroot necesita que y0 este entre los valores del modelo en los extremos del rango de x (si no, "f() values at end points not of opposite sign"); puede haber varias soluciones
#Aqui solo la via A (DESPEJAR numericamente). La via B (AJUSTAR x en funcion de y) = intercambiar x e y y repetir la plantilla.
y0 <- 2                                      # <- CAMBIA: valor de y que te dan
x0_A <- uniroot(function(t) drop(fM(t) %*% cfO) - y0, interval = range(x))$root
x0_A

####&Dibujar: Cualquier otro modelo lineal----
#@dibujar-cualquier-otro-modelo-lineal @dibujar-cualquier-otro @dibujar-el-modelo @dibujar-cualquier @cualquier-dibujar @otro-dibujar @dibujar-otro @modelo-dibujar @dibujar-generico @representacion-grafica-del-modelo
#ERRORES POSIBLES: usa fM y cfO de la plantilla de arriba (ejecutala antes); x debe estar en el dominio de f(x) y g(x)
plot(x, y, pch = 19, main = "Modelo lineal en los parametros")
xs <- seq(min(x), max(x), length.out = 200)
lines(xs, drop(fM(xs) %*% cfO), col = "red", lwd = 2)

##&Transformaciones de variables (linealizar)----
#@transformaciones-de-variables @variables @transformaciones @predecir-modelo @dibujar-modelo @exponencial @potencial @hiperbolico @logaritmico @linealizar @comparar-modelos @no-lineal @predecir-x-modelo
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Bondad del ajuste (escala original) | Lineal y = a + b*x | Exponencial y = a*e^(b*x) | y = a*b^x | Potencial y = a*x^b | Hiperbolico y = 1/(a + b*x) | Logaritmico y = a + b*ln(x) | Comparar modelos (gana el de MAYOR R2) | Dibujar todos los modelos juntos (para comparar)   [la prediccion de y (dado x), la de x (dado y) y el dibujo de CADA modelo estan dentro de su propio bloque: "Predecir y (dado x): ...", "Predecir x (dado y): ..." y "Dibujar: ..."]

###&TEORIA----
#@teoria-transformaciones @teoria-variables @transformaciones-teoria @variables-teoria
#ERRORES POSIBLES: exponencial y a*b^x necesitan y > 0 (logaritmo); potencial necesita x > 0 e y > 0; logaritmico necesita x > 0; hiperbolico necesita y distinto de 0
#y = a*e^(b*x)  -> ln y = ln a + b*x        lm(log(y) ~ x)        a = exp(A)
#y = a*b^x      -> ln y = ln a + x*ln b     lm(log(y) ~ x)        a = exp(A), b = exp(B)
#y = a*x^b      -> ln y = ln a + b*ln x     lm(log(y) ~ log(x))   a = exp(A)
#y = 1/(a+b*x)  -> 1/y = a + b*x            lm(I(1/y) ~ x)
#y = a + b*ln x -> recta en ln x            lm(y ~ log(x))
#(A = termino independiente, B = pendiente de la recta; log() en R es el neperiano)
#OJO: el R2 se calcula en la escala ORIGINAL: yest con la formula original y R2 = 1 - MSE/varY
#summary(lm(log(y) ~ x))$r.squared NO es el R2 del modelo (salvo en el logaritmico)

#OJO: estos datos de ejemplo MACHACAN x e y (si vienen de un CASO, borra estas lineas y usa x e y de ese CASO)
#Este apartado ajusta Y en funcion de X. Para X en funcion de Y: intercambia los datos (aux <- x; x <- y; y <- aux)
x <- c(1, 2, 3, 4, 5, 6)
y <- c(1.5, 2.3, 3.6, 5.4, 8.2, 12.5)
n <- length(x)
varY <- var(y) * (n - 1) / n

###&Bondad del ajuste (escala original)----
#@bondad-del-ajuste @ajuste @transformaciones-bondad @bondad-transformaciones @transformaciones-ajuste @ajuste-transformaciones @variables-bondad @bondad-variables @variables-ajuste @ajuste-variables
#ERRORES POSIBLES: exponencial y a*b^x necesitan y > 0 (logaritmo); potencial necesita x > 0 e y > 0; logaritmico necesita x > 0; hiperbolico necesita y distinto de 0
bondad <- function(y, yest) {
  MSE <- mean((y - yest)^2)
  c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y)))
}

###&Lineal y = a + b*x----
#@lineal-y-a-b-x @transformaciones-lineal @lineal-transformaciones @variables-lineal @lineal-variables
#ERRORES POSIBLES: exponencial y a*b^x necesitan y > 0 (logaritmo); potencial necesita x > 0 e y > 0; logaritmico necesita x > 0; hiperbolico necesita y distinto de 0
#(requisitos: por si ejecutas este bloque suelto)
bondad <- function(y, yest) { MSE <- mean((y - yest)^2); c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y))) }
mLin <- lm(y ~ x)
yLin <- coef(mLin)[1] + coef(mLin)[2] * x
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(coef(mLin)[1], coef(mLin)[2])
bondad(y, yLin)

####&Predecir y (dado x): Lineal y = a + b*x----
#@predecir-y-lineal-y-a-b-x @lineal-predecir @predecir-lineal @lineal-x @x-lineal @predecir-y-lineal @lineal-b @b-lineal @lineal @lineal-lineal
#ERRORES POSIBLES: no necesita condiciones especiales (x con al menos 2 valores distintos); extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mLin <- lm(y ~ x)
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- unname(coef(mLin)[1] + coef(mLin)[2] * x0)
y0                                           # prediccion de y para x0

####&Predecir x (dado y): Lineal y = a + b*x----
#@predecir-x-lineal-y-a-b-x @predecir-x-lineal
#ERRORES POSIBLES: A) b distinto de 0 (se divide por b); B) y no constante (varY > 0); extrapolar (y0 lejos de los datos) es arriesgado
#Hay DOS formas y NO dan lo mismo (salvo que el ajuste sea perfecto, r = +-1):
#  A) DESPEJANDO la x del modelo ajustado de y   (el modelo Y/X, "darle la vuelta")
#  B) AJUSTANDO x en funcion de y (modelo X/Y, intercambiando x e y): es lo que se hace con la recta X/Y y lo que suele pedir "predecir x"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
y0 <- 20                                      # <- CAMBIA: valor de y que te dan
mLin <- lm(y ~ x)
x0_A <- unname((y0 - coef(mLin)[1]) / coef(mLin)[2])
mLin2 <- lm(x ~ y)
x0_B <- unname(coef(mLin2)[1] + coef(mLin2)[2] * y0)
c(despejando_A = x0_A, ajustando_XY_B = x0_B)  # x predicho por cada via

####&Dibujar: Lineal y = a + b*x----
#@dibujar-lineal-y-a-b-x @dibujar-lineal @lineal-dibujar
#ERRORES POSIBLES: no necesita condiciones especiales (x con al menos 2 valores distintos)
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mLin <- lm(y ~ x)
plot(x, y, pch = 19, main = "Lineal y = a + b*x")
curve(coef(mLin)[1] + coef(mLin)[2] * x, add = TRUE, col = "gray30", lwd = 2)

###&Exponencial y = a*e^(b*x)----
#@exponencial-y-a-e @modelo-exponencial @crecimiento-exponencial @transformaciones-exponencial @exponencial-transformaciones @transformaciones-e @e-transformaciones @variables-exponencial @exponencial-variables @variables-e @e-variables @y-igual-a-a-por-e-elevado-a-bx
#ERRORES POSIBLES: y = a*e^(b*x) se linealiza con ln(y): necesita todos los y > 0
#(requisitos: por si ejecutas este bloque suelto)
bondad <- function(y, yest) { MSE <- mean((y - yest)^2); c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y))) }
mExp <- lm(log(y) ~ x)
aExp <- exp(coef(mExp)[1])
bExp <- coef(mExp)[2]
yExp <- aExp * exp(bExp * x)
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = a*e^(b*x)", c(a = aExp, b = bExp))
bondad(y, yExp)

####&Predecir y (dado x): Exponencial y = a*e^(b*x)----
#@predecir-y-exponencial-y-a-e @predecir-y-exponencial @exponencial-predecir @predecir-exponencial @exponencial-e @e-exponencial @e-predecir @predecir-e @exponencial-exponencial @e-e @cambio-de-variable @logaritmica @hiperbolica @inversa @curva-de-ajuste @linealizacion @tomar-logaritmos @log @funcion-potencia @curvas @ajuste-no-lineal @ajuste-curvo @curva-de-regresion @transformar-datos @modelos-que-se-pueden-linealizar @crecimiento-geometrico @transformar-y @ajustar-una-curva @regresion-no-lineal @mejor-modelo @mayor-r2 @gana-el-de-mayor-r2 @bondad-en-escala-original
#ERRORES POSIBLES: necesita todos los y > 0 (ajuste con ln(y)); extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mExp <- lm(log(y) ~ x); aExp <- exp(coef(mExp)[1]); bExp <- coef(mExp)[2]
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- unname(aExp * exp(bExp * x0))
y0                                           # prediccion de y para x0

####&Predecir x (dado y): Exponencial y = a*e^(b*x)----
#@predecir-x-exponencial-y-a-e @predecir-x-exponencial @x-e @x-exponencial @exponencial-x @e-x @a-elevado-a-x @transformar-x
#ERRORES POSIBLES: A) y0 > 0 (ln de y0) y b distinto de 0; B) necesita todos los x > 0 (ln de x); extrapolar (y0 lejos de los datos) es arriesgado
#Hay DOS formas y NO dan lo mismo (salvo que el ajuste sea perfecto, r = +-1):
#  A) DESPEJANDO la x del modelo ajustado de y   (el modelo Y/X, "darle la vuelta")
#  B) AJUSTANDO x en funcion de y (modelo X/Y, intercambiando x e y): es lo que se hace con la recta X/Y y lo que suele pedir "predecir x"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
y0 <- 20                                      # <- CAMBIA: valor de y que te dan
mExp <- lm(log(y) ~ x)
x0_A <- unname((log(y0) - coef(mExp)[1]) / coef(mExp)[2])
mExp2 <- lm(log(x) ~ y)
x0_B <- unname(exp(coef(mExp2)[1] + coef(mExp2)[2] * y0))
c(despejando_A = x0_A, ajustando_XY_B = x0_B)  # x predicho por cada via

####&Dibujar: Exponencial y = a*e^(b*x)----
#@dibujar-exponencial-y-a-e @dibujar-exponencial @exponencial-dibujar @e-dibujar @dibujar-e @dibujar @dibujar-la-curva
#ERRORES POSIBLES: necesita todos los y > 0 (ajuste con ln(y))
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mExp <- lm(log(y) ~ x); aExp <- exp(coef(mExp)[1]); bExp <- coef(mExp)[2]
plot(x, y, pch = 19, main = "Exponencial y = a*e^(b*x)")
curve(aExp * exp(bExp * x), add = TRUE, col = "red", lwd = 2)

###&y = a*b^x----
#@b-x @transformaciones-b @b-transformaciones @transformaciones-x @x-transformaciones @variables-b @b-variables @variables-x @x-variables
#ERRORES POSIBLES: y = a*b^x se linealiza con ln(y): necesita todos los y > 0
#(requisitos: por si ejecutas este bloque suelto)
bondad <- function(y, yest) { MSE <- mean((y - yest)^2); c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y))) }
mAB <- lm(log(y) ~ x)
aAB <- exp(coef(mAB)[1])
bAB <- exp(coef(mAB)[2])
yAB <- aAB * bAB^x
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = a*b^x", c(a = aAB, b = bAB))
bondad(y, yAB)

####&Predecir y (dado x): y = a*b^x----
#@predecir-y-y-a-b-x @y-a-b-x-predecir-y-y-a-b-x @predecir-y-y-a-b-x-y-a-b-x @b-predecir @predecir-b @x-predecir @x-b @y-para-un-x @b-b @predecir-y-dado-x @predecir-y-ab-x @estimar-x @para-x-igual-a @dado-x @y-estimada-para-x @y-a-partir-de-x @imagen-de-x @f-de-x @y-f-x @cuanto-vale-y-para-x @calcular-y-dado-x @calcular-x-dado-y @si-x-vale @sustituir-x-en-el-modelo @y-cuando-x-vale @evaluar-el-modelo-en-x
#ERRORES POSIBLES: necesita todos los y > 0 (ajuste con ln(y)); extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mAB <- lm(log(y) ~ x); aAB <- exp(coef(mAB)[1]); bAB <- exp(coef(mAB)[2])
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- unname(aAB * bAB^x0)
y0                                           # prediccion de y para x0

####&Predecir x (dado y): y = a*b^x----
#@predecir-x-y-a-b-x @y-a-b-x-predecir-x-y-a-b-x @predecir-x-y-a-b-x-y-a-b-x @x-para-un-y @predecir-x-dado-y @predecir-x-ab-x @via-b-ajustando-x-sobre-y @valor-de-x @despejar-x @calcular-x @x-a-partir-de-y @resolver-para-x @x-cuando-y-vale @que-x-da-este-y @x-f-inversa-de-y
#ERRORES POSIBLES: A) y0 > 0 (ln de y0) y b distinto de 1 (ln b distinto de 0); B) necesita todos los x > 0 (ln de x); extrapolar (y0 lejos de los datos) es arriesgado
#Hay DOS formas y NO dan lo mismo (salvo que el ajuste sea perfecto, r = +-1):
#  A) DESPEJANDO la x del modelo ajustado de y   (el modelo Y/X, "darle la vuelta")
#  B) AJUSTANDO x en funcion de y (modelo X/Y, intercambiando x e y): es lo que se hace con la recta X/Y y lo que suele pedir "predecir x"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
y0 <- 20                                      # <- CAMBIA: valor de y que te dan
mAB <- lm(log(y) ~ x)
x0_A <- unname((log(y0) - coef(mAB)[1]) / coef(mAB)[2])
mAB2 <- lm(log(x) ~ y)
x0_B <- unname(exp(coef(mAB2)[1] + coef(mAB2)[2] * y0))
c(despejando_A = x0_A, ajustando_XY_B = x0_B)  # x predicho por cada via

####&Dibujar: y = a*b^x----
#@dibujar-y-a-b-x @y-a-b-x-dibujar-y-a-b-x @dibujar-y-a-b-x-y-a-b-x @b-dibujar @dibujar-b @x-dibujar @dibujar-x @dibujar-ab-x
#ERRORES POSIBLES: necesita todos los y > 0 (ajuste con ln(y))
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mAB <- lm(log(y) ~ x); aAB <- exp(coef(mAB)[1]); bAB <- exp(coef(mAB)[2])
plot(x, y, pch = 19, main = "y = a*b^x")
curve(aAB * bAB^x, add = TRUE, col = "purple", lwd = 2)

###&Potencial y = a*x^b----
#@potencial-y-a-x-b @y-a-b-x @y-igual-a-a-x-elevado-a-b @y-igual-a-a-mas-b-log-x @y-igual-a-a-mas-b-entre-x @transformaciones-potencial @potencial-transformaciones @variables-potencial @potencial-variables
#ERRORES POSIBLES: y = a*x^b se linealiza con ln(x) y ln(y): necesita x > 0 e y > 0
#(requisitos: por si ejecutas este bloque suelto)
bondad <- function(y, yest) { MSE <- mean((y - yest)^2); c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y))) }
mPot <- lm(log(y) ~ log(x))
aPot <- exp(coef(mPot)[1])
bPot <- coef(mPot)[2]
yPot <- aPot * x^bPot
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = a*x^b", c(a = aPot, b = bPot))
bondad(y, yPot)

####&Predecir y (dado x): Potencial y = a*x^b----
#@predecir-y-potencial-y-a-x-b @predecir-y-potencial @potencial-predecir @predecir-potencial @potencial-x @x-potencial @b-potencial @potencial-b @potencial-potencial @modelo-potencial
#ERRORES POSIBLES: necesita x > 0 e y > 0 (ajuste con ln(x) y ln(y)); x0 > 0; extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPot <- lm(log(y) ~ log(x)); aPot <- exp(coef(mPot)[1]); bPot <- coef(mPot)[2]
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- unname(aPot * x0^bPot)
y0                                           # prediccion de y para x0

####&Predecir x (dado y): Potencial y = a*x^b----
#@predecir-x-potencial-y-a-x-b @predecir-x-potencial
#ERRORES POSIBLES: A) y0 > 0 y b distinto de 0; B) necesita x > 0 e y > 0 (ln de ambos) y y0 > 0; extrapolar (y0 lejos de los datos) es arriesgado
#Hay DOS formas y NO dan lo mismo (salvo que el ajuste sea perfecto, r = +-1):
#  A) DESPEJANDO la x del modelo ajustado de y   (el modelo Y/X, "darle la vuelta")
#  B) AJUSTANDO x en funcion de y (modelo X/Y, intercambiando x e y): es lo que se hace con la recta X/Y y lo que suele pedir "predecir x"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
y0 <- 20                                      # <- CAMBIA: valor de y que te dan
mPot <- lm(log(y) ~ log(x))
x0_A <- unname(exp((log(y0) - coef(mPot)[1]) / coef(mPot)[2]))
mPot2 <- lm(log(x) ~ log(y))
x0_B <- unname(exp(coef(mPot2)[1] + coef(mPot2)[2] * log(y0)))
c(despejando_A = x0_A, ajustando_XY_B = x0_B)  # x predicho por cada via

####&Dibujar: Potencial y = a*x^b----
#@dibujar-potencial-y-a-x-b @dibujar-potencial @potencial-dibujar
#ERRORES POSIBLES: necesita x > 0 e y > 0 (ajuste con ln(x) y ln(y)); x0 > 0
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mPot <- lm(log(y) ~ log(x)); aPot <- exp(coef(mPot)[1]); bPot <- coef(mPot)[2]
plot(x, y, pch = 19, main = "Potencial y = a*x^b")
curve(aPot * x^bPot, add = TRUE, col = "blue", lwd = 2)

###&Hiperbolico y = 1/(a + b*x)----
#@hiperbolico-y-1 @modelo-hiperbolico @transformaciones-hiperbolico @hiperbolico-transformaciones @transformaciones-1 @1-transformaciones @variables-hiperbolico @hiperbolico-variables @variables-1 @1-variables
#ERRORES POSIBLES: y = 1/(a + b*x) se linealiza con 1/y: necesita todos los y distintos de 0
#(requisitos: por si ejecutas este bloque suelto)
bondad <- function(y, yest) { MSE <- mean((y - yest)^2); c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y))) }
mHip <- lm(I(1/y) ~ x)
aHip <- coef(mHip)[1]
bHip <- coef(mHip)[2]
yHip <- 1 / (aHip + bHip * x)
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = 1/(a + b*x)", c(a = aHip, b = bHip))
bondad(y, yHip)

####&Predecir y (dado x): Hiperbolico y = 1/(a + b*x)----
#@predecir-y-hiperbolico-y-1 @predecir-y-hiperbolico @hiperbolico-predecir @predecir-hiperbolico @hiperbolico-1 @1-hiperbolico @1-predecir @predecir-1 @hiperbolico-hiperbolico @1-1
#ERRORES POSIBLES: necesita y distinto de 0; si a + b*x0 = 0 la prediccion no existe (division por 0); extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mHip <- lm(I(1/y) ~ x); aHip <- coef(mHip)[1]; bHip <- coef(mHip)[2]
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- unname(1 / (aHip + bHip * x0))
y0                                           # prediccion de y para x0

####&Predecir x (dado y): Hiperbolico y = 1/(a + b*x)----
#@predecir-x-hiperbolico-y-1 @predecir-x-hiperbolico @x-hiperbolico @hiperbolico-x @1-x @x-1
#ERRORES POSIBLES: A) y0 distinto de 0 y b distinto de 0; B) necesita todos los x distintos de 0 y a2 + b2*y0 distinto de 0; extrapolar (y0 lejos de los datos) es arriesgado
#Hay DOS formas y NO dan lo mismo (salvo que el ajuste sea perfecto, r = +-1):
#  A) DESPEJANDO la x del modelo ajustado de y   (el modelo Y/X, "darle la vuelta")
#  B) AJUSTANDO x en funcion de y (modelo X/Y, intercambiando x e y): es lo que se hace con la recta X/Y y lo que suele pedir "predecir x"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
y0 <- 20                                      # <- CAMBIA: valor de y que te dan
mHip <- lm(I(1/y) ~ x)
x0_A <- unname((1 / y0 - coef(mHip)[1]) / coef(mHip)[2])
mHip2 <- lm(I(1/x) ~ y)
x0_B <- unname(1 / (coef(mHip2)[1] + coef(mHip2)[2] * y0))
c(despejando_A = x0_A, ajustando_XY_B = x0_B)  # x predicho por cada via

####&Dibujar: Hiperbolico y = 1/(a + b*x)----
#@dibujar-hiperbolico-y-1 @dibujar-hiperbolico @hiperbolico-dibujar @1-dibujar @dibujar-1
#ERRORES POSIBLES: necesita y distinto de 0; si a + b*x0 = 0 la prediccion no existe (division por 0)
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mHip <- lm(I(1/y) ~ x); aHip <- coef(mHip)[1]; bHip <- coef(mHip)[2]
plot(x, y, pch = 19, main = "Hiperbolico y = 1/(a + b*x)")
curve(1 / (aHip + bHip * x), add = TRUE, col = "darkgreen", lwd = 2)

###&Logaritmico y = a + b*ln(x)----
#@logaritmico-y-a-b-ln @b-ln @transformaciones-logaritmico @logaritmico-transformaciones @transformaciones-ln @ln-transformaciones @variables-logaritmico @logaritmico-variables @variables-ln @ln-variables
#ERRORES POSIBLES: y = a + b*ln(x) necesita todos los x > 0
#(requisitos: por si ejecutas este bloque suelto)
bondad <- function(y, yest) { MSE <- mean((y - yest)^2); c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y))) }
mLog <- lm(y ~ log(x))
aLog <- coef(mLog)[1]
bLog <- coef(mLog)[2]
yLog <- aLog + bLog * log(x)
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
mostrar_modelo("y = a + b*ln(x)", c(a = aLog, b = bLog))
bondad(y, yLog)

####&Predecir y (dado x): Logaritmico y = a + b*ln(x)----
#@predecir-y-logaritmico-y-a-b-ln @predecir-y-logaritmico @logaritmico-predecir @predecir-logaritmico @logaritmico-b @b-logaritmico @ln-predecir @predecir-ln @ln-logaritmico @logaritmico-ln @ln-b @ln @logaritmico-logaritmico @modelo-logaritmico
#ERRORES POSIBLES: necesita todos los x > 0 y x0 > 0; extrapolar (x0 lejos de los datos) es arriesgado
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mLog <- lm(y ~ log(x)); aLog <- coef(mLog)[1]; bLog <- coef(mLog)[2]
x0 <- 8                                      # <- CAMBIA: valor de x que te piden
y0 <- unname(aLog + bLog * log(x0))
y0                                           # prediccion de y para x0

####&Predecir x (dado y): Logaritmico y = a + b*ln(x)----
#@predecir-x-logaritmico-y-a-b-ln @predecir-x-logaritmico @x-logaritmico @logaritmico-x @ln-x @x-ln
#ERRORES POSIBLES: A) b distinto de 0; B) necesita todos los y > 0 (ln de y) y y0 > 0; extrapolar (y0 lejos de los datos) es arriesgado
#Hay DOS formas y NO dan lo mismo (salvo que el ajuste sea perfecto, r = +-1):
#  A) DESPEJANDO la x del modelo ajustado de y   (el modelo Y/X, "darle la vuelta")
#  B) AJUSTANDO x en funcion de y (modelo X/Y, intercambiando x e y): es lo que se hace con la recta X/Y y lo que suele pedir "predecir x"
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
y0 <- 20                                      # <- CAMBIA: valor de y que te dan
mLog <- lm(y ~ log(x))
x0_A <- unname(exp((y0 - coef(mLog)[1]) / coef(mLog)[2]))
mLog2 <- lm(x ~ log(y))
x0_B <- unname(coef(mLog2)[1] + coef(mLog2)[2] * log(y0))
c(despejando_A = x0_A, ajustando_XY_B = x0_B)  # x predicho por cada via

####&Dibujar: Logaritmico y = a + b*ln(x)----
#@dibujar-logaritmico-y-a-b-ln @dibujar-logaritmico @logaritmico-dibujar @ln-dibujar @dibujar-ln
#ERRORES POSIBLES: necesita todos los x > 0 y x0 > 0
#(requisitos: por si ejecutas este bloque suelto; x e y son los datos del enunciado)
mLog <- lm(y ~ log(x)); aLog <- coef(mLog)[1]; bLog <- coef(mLog)[2]
plot(x, y, pch = 19, main = "Logaritmico y = a + b*ln(x)")
curve(aLog + bLog * log(x), add = TRUE, col = "orange", lwd = 2)

###&Comparar modelos (gana el de MAYOR R2)----
#@modelos @ranking-de-modelos @transformaciones-comparar @comparar-transformaciones @transformaciones-modelos @modelos-transformaciones @variables-comparar @comparar-variables @variables-modelos @modelos-variables @todos-los-modelos-juntos @dibujar-todos-los-modelos @el-de-mayor-r2 @que-modelo-se-ajusta-mejor @cual-es-el-mejor-ajuste @elegir-modelo @seleccion-de-modelo @comparacion-de-ajustes @tabla-de-r2 @modelo-optimo @mejor-ajuste
#ERRORES POSIBLES: si algun modelo no se puede calcular (ver su bloque) hay que dejarlo fuera de la comparacion; el mejor es el de MAYOR R2
#(requisitos: por si ejecutas este bloque suelto)
bondad <- function(y, yest) { MSE <- mean((y - yest)^2); c(SSE = sum((y - yest)^2), MSE = MSE, R2 = 1 - MSE / (var(y) * (length(y) - 1) / length(y))) }
mLin <- lm(y ~ x); yLin <- coef(mLin)[1] + coef(mLin)[2] * x
mExp <- lm(log(y) ~ x); aExp <- exp(coef(mExp)[1]); bExp <- coef(mExp)[2]; yExp <- aExp * exp(bExp * x)
mAB <- lm(log(y) ~ x); aAB <- exp(coef(mAB)[1]); bAB <- exp(coef(mAB)[2]); yAB <- aAB * bAB^x
mPot <- lm(log(y) ~ log(x)); aPot <- exp(coef(mPot)[1]); bPot <- coef(mPot)[2]; yPot <- aPot * x^bPot
mHip <- lm(I(1/y) ~ x); aHip <- coef(mHip)[1]; bHip <- coef(mHip)[2]; yHip <- 1 / (aHip + bHip * x)
mLog <- lm(y ~ log(x)); aLog <- coef(mLog)[1]; bLog <- coef(mLog)[2]; yLog <- aLog + bLog * log(x)
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
recta(coef(mLin)[1], coef(mLin)[2])
mostrar_modelo("y = a*e^(b*x)", c(a = aExp, b = bExp)); mostrar_modelo("y = a*b^x", c(a = aAB, b = bAB)); mostrar_modelo("y = a*x^b", c(a = aPot, b = bPot))
mostrar_modelo("y = 1/(a + b*x)", c(a = aHip, b = bHip)); mostrar_modelo("y = a + b*ln(x)", c(a = aLog, b = bLog))
rbind(lineal = bondad(y, yLin), exponencial = bondad(y, yExp), potencial = bondad(y, yPot),
      hiperbolico = bondad(y, yHip), logaritmico = bondad(y, yLog))

###&Dibujar todos los modelos juntos (para comparar)----
#@dibujar-todos-los-modelos-juntos @dibujar-todos @modelos-juntos @todos-los-modelos @juntos @transformaciones-dibujar @dibujar-transformaciones @transformaciones-todos @todos-transformaciones @variables-dibujar @dibujar-variables @variables-todos @todos-variables
#ERRORES POSIBLES: exponencial y a*b^x necesitan y > 0 (logaritmo); potencial necesita x > 0 e y > 0; logaritmico necesita x > 0; hiperbolico necesita y distinto de 0
#(requisitos: por si ejecutas este bloque suelto)
mLin <- lm(y ~ x); yLin <- coef(mLin)[1] + coef(mLin)[2] * x
mExp <- lm(log(y) ~ x); aExp <- exp(coef(mExp)[1]); bExp <- coef(mExp)[2]; yExp <- aExp * exp(bExp * x)
mAB <- lm(log(y) ~ x); aAB <- exp(coef(mAB)[1]); bAB <- exp(coef(mAB)[2]); yAB <- aAB * bAB^x
mPot <- lm(log(y) ~ log(x)); aPot <- exp(coef(mPot)[1]); bPot <- coef(mPot)[2]; yPot <- aPot * x^bPot
mHip <- lm(I(1/y) ~ x); aHip <- coef(mHip)[1]; bHip <- coef(mHip)[2]; yHip <- 1 / (aHip + bHip * x)
mLog <- lm(y ~ log(x)); aLog <- coef(mLog)[1]; bLog <- coef(mLog)[2]; yLog <- aLog + bLog * log(x)
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
mostrar_modelo <- function(txt, v) { names(v) <- sub("\\..*$", "", names(v)); v <- sapply(names(v), function(n) unname(v[[n]])); t4 <- function(z) sprintf("%.4f", trunc(z * 1e4 + sign(z) * 1e-9) / 1e4); cf <- sapply(v, t4); for (n in names(v)) txt <- gsub(paste0("\\b", n, "\\b"), cf[[n]], txt); txt <- gsub("\\+ -", "- ", txt); cat("coeficientes (truncados a 4 decimales):", paste(names(v), "=", cf), "\n", txt, "\n") }   # imprime coeficientes y el modelo (TRUNCADOS, no redondeados)
recta(coef(mLin)[1], coef(mLin)[2])
mostrar_modelo("y = a*e^(b*x)", c(a = aExp, b = bExp)); mostrar_modelo("y = a*b^x", c(a = aAB, b = bAB)); mostrar_modelo("y = a*x^b", c(a = aPot, b = bPot))
mostrar_modelo("y = 1/(a + b*x)", c(a = aHip, b = bHip)); mostrar_modelo("y = a + b*ln(x)", c(a = aLog, b = bLog))
plot(x, y, pch = 19, main = "Comparacion de modelos")
curve(coef(mLin)[1] + coef(mLin)[2] * x, add = TRUE, col = "gray", lwd = 2)
curve(aExp * exp(bExp * x), add = TRUE, col = "red", lwd = 2)
curve(aPot * x^bPot, add = TRUE, col = "blue", lwd = 2)
curve(1 / (aHip + bHip * x), add = TRUE, col = "darkgreen", lwd = 2)
curve(aLog + bLog * log(x), add = TRUE, col = "orange", lwd = 2)

##&Summary del modelo----
#@summary-del-modelo @modelo @resumen-del-modelo @estadisticos-del-modelo @summary-lm @coeficientes @p-valor @f-estadistico @residual-standard-error @salida-de-lm @tabla-de-coeficientes @significatividad @estimate @std-error @t-value @pr-t @r-cuadrado-ajustado @resumen-de-la-regresion
#ERRORES POSIBLES: lm necesita al menos 2 puntos y varX > 0
#@summary-lm @r2-ajustado
#   FORMAS DE CALCULARLO (justo debajo, en este orden): 
recta <- function(a, b, xy = FALSE) { a <- unname(a); b <- unname(b); t4 <- function(v) sprintf("%.4f", trunc(v * 1e4 + sign(v) * 1e-9) / 1e4); cat("coeficientes (truncados a 4 decimales, como pide Moodle):", if (xy) "a2 =" else "a =", t4(a), "; ", if (xy) "b2 =" else "b =", t4(b), "\n", if (xy) "RECTA X/Y:  x =" else "RECTA Y/X:  y =", t4(a), if (b < 0) "-" else "+", t4(abs(b)), if (xy) "y" else "x", "\n") }   # imprime coeficientes y la recta (TRUNCADOS, no redondeados)
recta(coef(lm(y ~ x))[1], coef(lm(y ~ x))[2])
summary(lm(y ~ x))


#&Tema 3 Comandos ----
#>> =====================================================================================================
#>> TEMA 3: SERIES TEMPORALES  (frecuencia, medias moviles, tendencia, estacionalidad, prediccion, autocorrelacion, numeros indice, IPC)
#>> COMO BUSCAR: igual que en el Tema 2: Cmd+F con el NOMBRE DEL CALCULO ("indices estacionales", "desestacionalizada", "media movil", "autocorrelacion", "deflacion"...)
#>>   o  @palabra.  Con #& (sin espacio) recorres SOLO los titulos.  "ERRORES POSIBLES" recorre la teoria de por que puede fallar.
#>>   "TODO de una vez (Tema 3)" calcula TODO lo posible de la serie de un golpe.
#>> QUE CASO USAR (rellena SOLO el que te den; los casos T1-T6 dejan listo  uk  = la serie temporal):
#>>   CASO T1 = la serie viene en una lista de numeros (xx) | CASO T2 = tabla con los AÑOS en filas y las estaciones en columnas (la mas habitual)
#>>   TEXTO EN LAS COLUMNAS/FILAS (Primavera, Verano... / Ene, Feb...): usa T1, T2, T3 (CON nombres).  SOLO NUMEROS, sin nombres de estaciones: usa T1b, T2b, T3b (SIN nombres: ponen nombres_est <- NULL y las estaciones salen E1, E2...)
#>>   CASO T3 = tabla con las estaciones en FILAS y los años en columnas | CASO T4 = serie ANUAL (sin estacionalidad)
#>>   CASO T5 = te dan YA la tabla E*A (= X/TC) o la X/E (desestacionalizada) | CASO T6 = te dan los indices estacionales y/o la recta (sin datos)
#>>   CASO T7 = numeros indice / IPC (esos datos estan dentro de ##Numeros indice y ##Deflacion)
#>> ORDEN TIPICO DE UN EJERCICIO: 1) frecuencia 2) dibujar 3) tendencia (medias moviles) 4) E*A = X/TC 5) indices estacionales (sin corregir y corregidos)
#>>   6) componente aleatorio 7) serie desestacionalizada 8) recta de regresion (tendencia real) 9) prediccion 10) autocorrelacion (ciclo) 11) indices simples / IPC / deflacion
#>> HIPOTESIS: multiplicativa X = T*E*C*A (por defecto: se DIVIDE) | aditiva X = T+E+C+A (se RESTA) | mixta X = T*E*C + A.  Cada apartado trae su bloque "Multiplicativa" y "Aditiva".
#>> REGLA DE ORO: si el enunciado no dice la hipotesis, usa la MULTIPLICATIVA.
#>> =====================================================================================================
#(Recuerda: los blocks "(requisitos...)" son las lineas que tienes que copiar tambien a tu ejC.R si copias un bloque suelto)
trunc4 <- function(v) trunc(v * 1e4 + sign(v) * 1e-9) / 1e4      # Moodle: truncar (no redondear) a 4 decimales
# tabla_est(): muestra una serie temporal como tabla AÑO x ESTACION, con los nombres de las estaciones (nombres_est) si los hay y E1, E2... si no (nombres_est <- NULL).
# EJECUTA ESTA LINEA (y la de trunc4) NADA MAS EMPEZAR: la usan todos los resultados (E*A, aleatorio, desestacionalizada, tendencia real, ciclo, prediccion...).
tabla_est <- function(s) { f <- frequency(s); ini <- start(s); nom <- if (exists("nombres_est") && length(nombres_est) == f) nombres_est else paste0("E", 1:f)
  v <- c(rep(NA, ini[2] - 1), as.numeric(s)); v <- c(v, rep(NA, (-length(v)) %% f))
  matrix(v, ncol = f, byrow = TRUE, dimnames = list(anio = ini[1] + 0:(length(v) / f - 1), estacion = nom)) }

##&CASO T1: La serie viene en una lista de numeros (xx) - CON nombres de estaciones----
#@serie-viene @numeros-con-nombres @viene
#ERRORES POSIBLES: frecuencia debe ser el numero de datos por año (trimestral 4, mensual 12, semestral 2, cuatrimestral 3, anual 1); inicio = c(año, periodo) del PRIMER dato; si el numero de datos no es multiplo de la frecuencia la serie acaba a mitad de año (no pasa nada pero la tabla sale con NA)
#Ejemplo: produccion trimestral de la empresa Muja (1980-1984, empieza en primavera = periodo 1)
xx <- c(178.2, 153.2, 185.9, 163.6,
        196.3, 156.9, 197.9, 166.4,
        197.3, 159.7, 202.6, 175.6,
        209.5, 169.5, 202.4, 179.8,
        200.0, 168.6, 216.1, 178.5)
inicio <- c(1980, 1)         # c(año, periodo) del primer dato (si empieza en el 2o trimestre de 1969: c(1969, 2))
frecuencia <- 4              # datos por año: trimestral 4 | mensual 12 | semestral 2 | cuatrimestral 3 | anual 1
nombres_est <- c("Primavera", "Verano", "Otoño", "Invierno")    # nombre de cada estacion (tantos como la frecuencia). Trimestres: paste0("T", 1:4)  Meses: c("Ene","Feb","Mar","Abr","May","Jun","Jul","Ago","Sep","Oct","Nov","Dic")
hipotesis <- "multiplicativa"      # "multiplicativa" (por defecto) o "aditiva": solo la usa el bloque TODO de una vez
uk <- ts(xx, start = inicio, frequency = frecuencia)     # la serie temporal (se llama uk como en clase)
uk

##&CASO T1b: Lista de numeros (xx) - SIN nombres de estaciones----
#@lista-de-numeros-sin-nombres-de-estaciones @numeros-sin-nombres @lista-de-numeros @nombres-de-estaciones @sin-nombres @numeros-sin @lista @nombres @estaciones @con-nombres @datos-en-lista
#ERRORES POSIBLES: nombres_est <- NULL es IMPORTANTE: si no, se queda el vector de nombres de un caso anterior y las tablas salen con nombres equivocados; frecuencia = datos por año; inicio = c(año, periodo) del PRIMER dato
#Las estaciones saldran como E1, E2, E3... en las tablas.
xx <- c(178.2, 153.2, 185.9, 163.6,
        196.3, 156.9, 197.9, 166.4,
        197.3, 159.7, 202.6, 175.6,
        209.5, 169.5, 202.4, 179.8,
        200.0, 168.6, 216.1, 178.5)
inicio <- c(1980, 1)         # c(año, periodo) del primer dato
frecuencia <- 4              # datos por año: trimestral 4 | mensual 12 | semestral 2 | cuatrimestral 3 | anual 1
nombres_est <- NULL          # SIN nombres de estaciones
hipotesis <- "multiplicativa"
uk <- ts(xx, start = inicio, frequency = frecuencia)
uk

##&CASO T2: Tabla con los AÑOS en filas y las estaciones en columnas - CON nombres de estaciones (texto en las columnas)----
#@estaciones-en-filas @anos-en-filas @estaciones-en-columnas @columnas-con-nombres @columnas @filas
#ERRORES POSIBLES: la matriz se escribe FILA a FILA (byrow = TRUE) y tiene que tener length(anios) filas; si la ultima fila esta incompleta pon NA al final; las columnas son las estaciones EN ORDEN
anios <- 1980:1984
nombres_est <- c("Primavera", "Verano", "Otoño", "Invierno")
tabla_ts <- matrix(c(178.2, 153.2, 185.9, 163.6,
                     196.3, 156.9, 197.9, 166.4,
                     197.3, 159.7, 202.6, 175.6,
                     209.5, 169.5, 202.4, 179.8,
                     200.0, 168.6, 216.1, 178.5), nrow = length(anios), byrow = TRUE)
dimnames(tabla_ts) <- list(anio = anios, estacion = nombres_est)
frecuencia <- ncol(tabla_ts)                       # nº de estaciones = datos por año
inicio <- c(anios[1], 1)                           # primer dato: 1a estacion del primer año
xx <- as.vector(t(tabla_ts)); xx <- xx[seq_len(max(which(!is.na(xx))))]     # tabla -> lista (fila a fila), quitando NA del final
hipotesis <- "multiplicativa"
uk <- ts(xx, start = inicio, frequency = frecuencia)
uk

##&CASO T2b: Tabla con los AÑOS en filas y las estaciones en columnas - SIN nombres de estaciones (solo numeros)----
#@columnas-sin-nombres @columnas-sin
#ERRORES POSIBLES: la matriz se escribe FILA a FILA (byrow = TRUE) y tiene que tener length(anios) filas; nombres_est <- NULL evita que se use el de un caso anterior; la 1a fila empieza en la 1a estacion
#Las columnas se llamaran E1, E2, E3...
anios <- 1980:1984
nombres_est <- NULL
tabla_ts <- matrix(c(178.2, 153.2, 185.9, 163.6,
                     196.3, 156.9, 197.9, 166.4,
                     197.3, 159.7, 202.6, 175.6,
                     209.5, 169.5, 202.4, 179.8,
                     200.0, 168.6, 216.1, 178.5), nrow = length(anios), byrow = TRUE)
frecuencia <- ncol(tabla_ts)                       # nº de columnas = datos por año
dimnames(tabla_ts) <- list(anio = anios, estacion = paste0("E", 1:frecuencia))
inicio <- c(anios[1], 1)                           # primer dato: 1a columna del primer año
xx <- as.vector(t(tabla_ts)); xx <- xx[seq_len(max(which(!is.na(xx))))]     # tabla -> lista (fila a fila), quitando NA del final
hipotesis <- "multiplicativa"
uk <- ts(xx, start = inicio, frequency = frecuencia)
uk

##&CASO T3: Tabla con las estaciones en FILAS y los años en columnas - CON nombres de estaciones (texto en las filas)----
#@anos-en-columnas
#ERRORES POSIBLES: aqui cada COLUMNA es un año: la matriz se escribe fila a fila pero se lee por COLUMNAS (as.vector sin t()); nrow = nº de estaciones
anios <- 1980:1984
nombres_est <- c("Primavera", "Verano", "Otoño", "Invierno")
tabla_ts3 <- matrix(c(178.2, 196.3, 197.3, 209.5, 200.0,
                      153.2, 156.9, 159.7, 169.5, 168.6,
                      185.9, 197.9, 202.6, 202.4, 216.1,
                      163.6, 166.4, 175.6, 179.8, 178.5), nrow = length(nombres_est), byrow = TRUE)
dimnames(tabla_ts3) <- list(estacion = nombres_est, anio = anios)
frecuencia <- nrow(tabla_ts3)
inicio <- c(anios[1], 1)
xx <- as.vector(tabla_ts3); xx <- xx[seq_len(max(which(!is.na(xx))))]       # por columnas = año a año
hipotesis <- "multiplicativa"
uk <- ts(xx, start = inicio, frequency = frecuencia)
uk

##&CASO T3b: Tabla con las estaciones en FILAS y los años en columnas - SIN nombres de estaciones (solo numeros)----
#@tabla-con-las-estaciones-en-filas-y-los-anos-en-columnas-sin-nombres-de-estaciones
#ERRORES POSIBLES: aqui cada COLUMNA es un año: se lee por COLUMNAS (as.vector sin t()); nrow = nº de estaciones; nombres_est <- NULL evita que se use el de un caso anterior
#Las estaciones se llamaran E1, E2, E3...
anios <- 1980:1984
nombres_est <- NULL
tabla_ts3 <- matrix(c(178.2, 196.3, 197.3, 209.5, 200.0,
                      153.2, 156.9, 159.7, 169.5, 168.6,
                      185.9, 197.9, 202.6, 202.4, 216.1,
                      163.6, 166.4, 175.6, 179.8, 178.5), nrow = 4, byrow = TRUE)       # <- nrow = nº de estaciones
frecuencia <- nrow(tabla_ts3)
dimnames(tabla_ts3) <- list(estacion = paste0("E", 1:frecuencia), anio = anios)
inicio <- c(anios[1], 1)
xx <- as.vector(tabla_ts3); xx <- xx[seq_len(max(which(!is.na(xx))))]       # por columnas = año a año
hipotesis <- "multiplicativa"
uk <- ts(xx, start = inicio, frequency = frecuencia)
uk

##&CASO T4: Serie ANUAL (sin estacionalidad)----
#@serie-anual @anual @serie-temporal-creada
#ERRORES POSIBLES: una serie anual NO tiene componente estacional (frecuencia 1): solo sirven medias moviles, tendencia por minimos cuadrados, autocorrelacion y numeros indice; los indices estacionales no existen
anios <- 1959:1965
xx <- c(6, 6.2, 5.1, 4.9, 5.2, 5.8, 7)
inicio <- c(anios[1], 1)
frecuencia <- 1
nombres_est <- "año"
hipotesis <- "multiplicativa"
uk <- ts(xx, start = anios[1], frequency = 1)
uk

##&CASO T5: Te dan YA la tabla E*A (= X/TC) o la tabla X/E----
#@te-dan-ya-la-tabla-e-a-o-la-tabla-x-e @te-dan-ya @tabla-x-e @dan-ya @ya-la-tabla @x-igual-a-t-e-c-a @x-menos-tc @x-dividido-entre-tc @x-menos-e @x-dividido-entre-e
#ERRORES POSIBLES: la tabla se escribe fila a fila (años en filas); las casillas que no se pueden calcular van como NA; hay que dar inicio y frecuencia; si la tabla NO trae nombres de estaciones pon nombres_est <- NULL
#Si te dan la tabla E*A (cociente X/(T*C), con huecos al principio y al final): rellena tabla_EA y usa est_aleM en los apartados de indices estacionales (salta la linea "est_aleM <- uk / tend").
#Si te dan la tabla X/E (serie desestacionalizada): rellena tabla_desest y usa desestM en el apartado de la recta de regresion.
anios <- 1980:1984
nombres_est <- c("Primavera", "Verano", "Otoño", "Invierno")
frecuencia <- 4; inicio <- c(1980, 1)
tabla_EA <- matrix(c(NA,     NA,     1.0778, 0.9337,
                     1.1079, 0.8764, 1.1025, 0.9246,
                     1.0906, 0.8743, 1.0932, 0.9337,
                     1.1069, 0.8932, 1.0703, 0.9573,
                     1.0559, 0.8829, NA,     NA), nrow = length(anios), byrow = TRUE)
dimnames(tabla_EA) <- list(anio = anios, estacion = nombres_est)
est_aleM <- ts(as.vector(t(tabla_EA)), start = inicio, frequency = frecuencia)       # E*A como serie temporal
tabla_desest <- matrix(c(163.2458, 173.5494, 170.9871, 174.3334,
                         179.8268, 177.7409, 182.0244, 177.3171,
                         180.7429, 180.9128, 186.3474, 187.1207,
                         191.9191, 192.0145, 186.1634, 191.5963,
                         183.2163, 190.9950, 198.7644, 190.2110), nrow = length(anios), byrow = TRUE)
desestM <- ts(as.vector(t(tabla_desest)), start = inicio, frequency = frecuencia)    # X/E como serie temporal
est_aleM; desestM

##&CASO T6: Te dan los indices estacionales y/o la recta de tendencia (SIN datos)----
#@recta-de-tendencia @dan-los-indices @estacionales @indices-estacionales-normalizados @ecuacion-de-la-recta-de-la-tendencia @calcule-los-indices-estacionales-y-normalicelos @indices-estacionales-sin-corregir @coeficientes-estacionales @factores-estacionales @ajuste-de-la-tendencia @tendencia-creciente @tendencia-decreciente @tendencia-por-minimos-cuadrados @tabla-de-la-tendencia-real @tendencia-en-el-periodo-t @la-tendencia-aumenta-por-periodo
#ERRORES POSIBLES: si no te dan nombres de estaciones pon nombres_est <- NULL; los indices estacionales corregidos deben sumar frecuencia (multiplicativa: media 1) o 0 (aditiva); hay que decir a que t corresponde cada periodo (t = 1 es el primer dato de la serie) y de donde sale la recta (de la serie desestacionalizada)
#Rellena lo que te den; el resto dejalo en NA. Se usa en ##Prediccion y en ##Serie desestacionalizada (valor concreto).
estM_dado <- c(1.091606, 0.882746, 1.087217, 0.938432)       # indices estacionales CORREGIDOS (multiplicativos: media 1). Si son porcentajes dividelos entre 100
nombres_est <- c("Primavera", "Verano", "Otoño", "Invierno")
a_dado <- 169.2985                  # recta de tendencia  T = a + b * t
b_dado <- 1.30027
inicio <- c(1980, 1); frecuencia <- 4      # para saber a que estacion corresponde cada t (t = 1 es el primer periodo)
n_dado <- 20                        # nº de datos de la serie original (los futuros son t = n+1, n+2...)

##&Frecuencia y datos de la serie----
#@frecuencia-y-datos-de-la-serie @frecuencia-de-la-serie @frecuencia-y-datos @n-datos @datos-por-ano @cada-cuantos-datos-se-repite @inicio @fin @tabla-anio-estacion
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Frecuencia y orden de la media movil | Tabla año x estacion | Valores que se pierden con la media movil

###&Frecuencia y orden de la media movil----
#@frecuencia-y-orden-de-la-media-movil @orden-de-la-media-movil @orden-media-movil @frecuencia-y-orden @frecuencia-orden @orden-frecuencia @frecuencia-media @media-frecuencia @frecuencia @movil @media-movil-de-orden-k @media-movil-de-orden-3 @media-movil-de-orden-4 @media-movil-de-orden-12 @frecuencia-frecuencia @media-movil-centrada @calcular-la-media-movil @un-termino-de-la-media-movil @indique-la-frecuencia @cual-es-la-frecuencia @orden-12 @promedio-movil @media-deslizante @datos-frecuencia @frecuencia-datos @datos-orden @orden-datos @datos-media @media-datos @serie-frecuencia @frecuencia-serie @serie-orden @orden-serie @serie-media @media-serie @frecuencia-de-la-componente-de-tendencia @media-de-k-datos-consecutivos @periodo @time-series @ts @evolucion @produccion @ventas @valores-a-lo-largo-del-tiempo @frequency @trimestral @mensual @semestral @cuatrimestral @periodo-estacional @longitud-del-ciclo-estacional @estaciones-por-ano @ciclo-de-las-estaciones @numero-de-estaciones @cuatro-trimestres @doce-meses @12 @moving-average @stats-filter @centradas @no-centrada @ponderada-extremos @0-5-1-1-1-0-5 @suavizar @alisado @alisamiento @filtro @perdidos @na-extremos @ventana @rolling-mean @ventana-deslizante
#ERRORES POSIBLES: uk debe ser un objeto ts (ejecuta antes un CASO T1-T4); la frecuencia es el numero de datos por año (trimestral 4, mensual 12); el orden de la media movil de la tendencia es IGUAL a la frecuencia
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: dejan  uk  listo)
frequency(uk)                  # FRECUENCIA (datos por año) = ORDEN de la media movil de la tendencia
start(uk); end(uk)             # primer y ultimo periodo: c(año, periodo)
n <- length(uk); n             # nº de datos
n / frequency(uk)              # nº de años
cycle(uk)                      # numero de estacion (1..frecuencia) de cada dato
time(uk)                       # instante de cada dato (año + fraccion)

###&Tabla año x estacion----
#@tabla-ano-x-estacion @tabla-ano-x @ano-x-estacion @tabla-ano @ano-x @x-estacion @estacion @frecuencia-tabla @tabla-frecuencia @frecuencia-ano @ano-frecuencia @frecuencia-x @x-frecuencia @datos-tabla @tabla-datos @datos-ano @ano-datos @datos-x @x-datos @serie-x @x-serie
#ERRORES POSIBLES: uk debe ser un objeto ts; si la serie no empieza en la 1a estacion o acaba a mitad de año, las casillas que faltan salen NA
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
nom <- if (exists("nombres_est") && length(nombres_est) == frequency(uk)) nombres_est else paste0("E", 1:frequency(uk))
f <- frequency(uk); ini <- start(uk)
v <- c(rep(NA, ini[2] - 1), as.numeric(uk)); v <- c(v, rep(NA, (-length(v)) %% f))
tabla_uk <- matrix(v, ncol = f, byrow = TRUE, dimnames = list(anio = ini[1] + 0:(length(v) / f - 1), estacion = nom))
tabla_uk

###&Valores que se pierden con la media movil----
#@valores-que-se-pierden-con-la-media-movil @valores @pierden @terminos-que-se-pierden @frecuencia-valores @valores-frecuencia @frecuencia-pierden @pierden-frecuencia @datos-valores @valores-datos @datos-pierden @pierden-datos @serie-valores @valores-serie @serie-pierden @pierden-serie
#ERRORES POSIBLES: con orden k par se pierden k/2 valores por cada extremo; con k impar (k-1)/2 por cada extremo (la serie tiene que tener mas de k datos)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)                                       # orden de la media movil (o pon el que te pidan)
perdidos_lado <- if (k %% 2 == 1) (k - 1) / 2 else k / 2
c(orden = k, perdidos_por_lado = perdidos_lado, perdidos_total = 2 * perdidos_lado, quedan = length(uk) - 2 * perdidos_lado)

##&Dibujar la serie----
#@dibujar-serie @dibujar-la-serie @grafico-de-la-serie @plot-de-la-serie @representar-la-serie @serie-y-tendencia @dibujo-de-la-serie @grafica-de-la-serie-temporal @representar-la-serie-temporal @represente-la-serie-con-la-tendencia-en-rojo @serie-en-negro-y-tendencia-en-rojo @monthplot
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Serie | Serie con la tendencia (media movil) en rojo | Estacionalidad (una linea por estacion) | Serie desestacionalizada con la recta (ver ##Recta de regresion)

###&Serie----
#@serie @serie-serie @serie-de-tiempo @serie-cronologica @serie-historica @serie-estadistica @plot-serie @dibujar-la-serie-serie @serie-dibujar-la-serie @serie-dibujar @grafico
#ERRORES POSIBLES: uk debe ser un objeto ts (ejecuta antes un CASO T1-T4)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
plot(uk, main = "Serie temporal", ylab = "X", xlab = "Tiempo")
points(uk, pch = 19, cex = 0.6)

###&Serie con la tendencia (media movil) en rojo----
#@serie-con-la-tendencia-en-rojo @tendencia-de-la-serie @serie-tendencia @tendencia-serie @serie-rojo @rojo-serie @dibuje-la-serie-con-la-tendencia-en-rojo @dibujar-tendencia @tendencia-dibujar @dibujar-rojo @rojo-dibujar @evolucion-a-largo-plazo @trend @c-t
#ERRORES POSIBLES: la serie debe tener mas de k datos (k = frecuencia); con frecuencia 1 (serie anual) no hay orden natural: usa ##Medias moviles con el orden que te pidan
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)     # tendencia por medias moviles de orden k
plot(uk, main = "Serie con la tendencia en rojo")
lines(tend, col = 2, lwd = 2)

###&Estacionalidad (una linea por estacion)----
#@estacionalidad @eliminar-la-estacionalidad @corregir-la-estacionalidad @ordenes-de-estacionalidad @estacionalidad-grafico @estacionalidad-por-meses @dibujar-estacionalidad @estacionalidad-dibujar @serie-estacionalidad @estacionalidad-serie @serie-corregida-de-estacionalidad @valor-sin-estacionalidad @dibujar-la-serie-estacionalidad @estacionalidad-dibujar-la-serie @seasonally-adjusted @deseasonalized @datos-desestacionalizados @desestacionalice-los-datos @quitar-el-efecto-estacional @eliminar-el-efecto-estacional @valores-desestacionalizados @datos-sin-efecto-estacional @un-valor-desestacionalizado @desestacionalizar-un-valor @valor-estacional @ive @que-estacion-es-mas-alta @sobre-la-media @porcentaje-sobre-la-media @seasonal-index @figure @normalizacion @media-de-e-por-a-por-estacion @media-por-estacion @factor-de-correccion @que-suman-cuatro @que-suman-doce @suma-k @suman-4 @suman-12 @estacion-alta @estacion-baja @un-9-por-ciento-mas-alto-que-la-media @tanto-por-ciento-por-encima-de-la-media @por-debajo-de-la-media @indice-de-una-estacion @indice-del-trimestre @indice-del-mes @est1m @estm @lines-rojo @grafico-estacional @boxplot-por-estacion @una-linea-por-estacion @lineas-de-cada-estacion @grafico-de-las-estaciones @col-igual-a-2 @color-rojo
#ERRORES POSIBLES: necesita frecuencia mayor que 1 (si no, no hay estaciones)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
monthplot(uk, main = "Valores de cada estacion a lo largo de los años")
boxplot(as.numeric(uk) ~ as.numeric(cycle(uk)), xlab = "Estacion", ylab = "X")

##&Medias moviles----
#@medias-moviles @filter @orden-4 @centrada @suavizado
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Orden impar - CASO A: datos sueltos | Orden impar - CASO B: con la serie del CASO T1-T4 | Orden par - CASO A: datos sueltos | Orden par - CASO B: con la serie del CASO T1-T4 | Funcion general - CASO A: datos sueltos | Funcion general - CASO B: con la serie del CASO T1-T4 | Sin centrar - CASO A: datos sueltos | Sin centrar - CASO B: con la serie del CASO T1-T4 | Un termino a mano - CASO A: datos sueltos | Un termino a mano - CASO B: con la serie del CASO T1-T4 | Varios ordenes a la vez - CASO A: datos sueltos | Varios ordenes a la vez - CASO B: con la serie del CASO T1-T4 | Los primeros n terminos de la sucesion de medias moviles - CASO A: datos sueltos | Los primeros n terminos de la sucesion de medias moviles - CASO B: con la serie del CASO T1-T4
#Cada calculo tiene 2 casos: A) te dan los datos sueltos (los escribes en x_mm y t_mm) | B) ya hiciste el CASO T1-T4 y se usan uk (x_mm y t_mm salen de la serie). No hace falta recalcular xx.

###&TEORIA MEDIAS MOVILES----
#@teoria-medias-moviles @teoria-medias @teoria-moviles @medias-teoria @moviles-medias @moviles-teoria @medias-medias @moviles-moviles
#Media movil de orden k: Y1 = (X1+...+Xk)/k , Y2 = (X2+...+X(k+1))/k , ...   Suaviza la serie y quita estacionalidad y azar.
#ORDEN IMPAR: la media se asigna al dato CENTRAL del grupo (orden 3: la 1a va a t = 2; orden 5: a t = 3). Pesos 1/k.   stats::filter(x, rep(1, k)/k)
#ORDEN PAR: no hay dato central: se hace la media de dos medias consecutivas = los dos EXTREMOS pesan 0.5:   Z = (0.5*X1 + X2 + ... + X(k) + 0.5*X(k+1)) / k   stats::filter(x, c(.5, rep(1, k-1), .5)/k)
#Se pierden datos en los extremos: orden impar (k-1)/2 por lado; orden par k/2 por lado.
#Si conoces el periodo estacional, usalo de orden (trimestral 4, mensual 12). Mas orden = mas suavizado y mas datos perdidos.
#Sin centrar (orientada al futuro, sirve para PREDECIR): Yt = (Xt + ... + X(t+k-1))/k asignada a t.  Centrada: sirve para estudiar la tendencia sin desfase.
#Usa SIEMPRE stats::filter (no filter a secas, que choca con dplyr).

###&Orden impar - CASO A: datos sueltos----
#@orden-impar-caso-a-datos-sueltos @orden-impar-caso @orden-impar @impar-caso @impar @orden-3 @k-impar @medias-impar @impar-medias @medias-caso @caso-medias @moviles-impar @impar-moviles @caso-moviles @media-movil
#ERRORES POSIBLES: el orden k debe ser impar y menor que el nº de datos; los primeros y ultimos (k-1)/2 valores salen NA (no se pueden calcular)
#(requisitos: ninguno: escribe los datos en x_mm y t_mm)
x_mm <- c(2.6767, 3.2050, 4.8714, 4.6275, 5.9008, 5.5200, 5.1186, 4.9507, 4.6612, 6.2572)   # <- CAMBIA: los datos que te dan
t_mm <- seq_along(x_mm)                      # <- CAMBIA (opcional): periodo de cada dato (p.ej. 1959:1965); si no te lo dan deja 1, 2, 3...
k <- 3                                                      # <- orden (impar)
mm_impar <- stats::filter(x_mm, rep(1, k) / k)             # media movil centrada
data.frame(t = t_mm, X = x_mm, MM = as.numeric(mm_impar))   # la 1a media (t = 2 si k = 3) usa X1, X2, X3
trunc4(as.numeric(mm_impar))                                # truncado a 4 decimales (Moodle)

###&Orden impar - CASO B: con la serie del CASO T1-T4----
#@orden-impar-caso-b-con-la-serie-del-caso-t1-t4 @impar-caso-b @introducir-los-datos @matriz @meses @trimestres @xx @uk @inicio-y-frecuencia @primer-dato @empieza-en @matriz-de-datos @producciones-por-trimestre
#ERRORES POSIBLES: el orden k debe ser impar y menor que el nº de datos; los primeros y ultimos (k-1)/2 valores salen NA (no se pueden calcular)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_mm <- as.numeric(uk); t_mm <- as.numeric(time(uk))     # usa la serie ya creada en el CASO T1-T4 (xx -> uk): no hay que escribir nada
k <- 3                                                      # <- orden (impar)
mm_impar <- stats::filter(x_mm, rep(1, k) / k)             # media movil centrada
data.frame(t = t_mm, X = x_mm, MM = as.numeric(mm_impar))   # la 1a media (t = 2 si k = 3) usa X1, X2, X3
trunc4(as.numeric(mm_impar))                                # truncado a 4 decimales (Moodle)

###&Orden par - CASO A: datos sueltos----
#@orden-par-caso-a-datos-sueltos @orden-par-caso @orden-par @par-caso @k-par @medias-par @par-medias @moviles-par @par-moviles
#ERRORES POSIBLES: el orden k debe ser par y menor que el nº de datos; se pierden k/2 valores por cada extremo (salen NA); si usas pesos 1/k sin los 0.5 NO esta centrada
#(requisitos: ninguno: escribe los datos en x_mm y t_mm)
x_mm <- c(2.6767, 3.2050, 4.8714, 4.6275, 5.9008, 5.5200, 5.1186, 4.9507, 4.6612, 6.2572)   # <- CAMBIA: los datos que te dan
t_mm <- seq_along(x_mm)                      # <- CAMBIA (opcional): periodo de cada dato (p.ej. 1959:1965); si no te lo dan deja 1, 2, 3...
k <- 4                                                      # <- orden (par)
mm_par <- stats::filter(x_mm, c(.5, rep(1, k - 1), .5) / k)   # (0.5*x1 + x2 + x3 + x4 + 0.5*x5)/4 ... asignada al dato central x3
data.frame(t = t_mm, X = x_mm, MM = as.numeric(mm_par))
trunc4(as.numeric(mm_par))

###&Orden par - CASO B: con la serie del CASO T1-T4----
#@orden-par-caso-b-con-la-serie-del-caso-t1-t4 @par-caso-b
#ERRORES POSIBLES: el orden k debe ser par y menor que el nº de datos; se pierden k/2 valores por cada extremo (salen NA); si usas pesos 1/k sin los 0.5 NO esta centrada
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_mm <- as.numeric(uk); t_mm <- as.numeric(time(uk))     # usa la serie ya creada en el CASO T1-T4 (xx -> uk): no hay que escribir nada
k <- 4                                                      # <- orden (par)
mm_par <- stats::filter(x_mm, c(.5, rep(1, k - 1), .5) / k)   # (0.5*x1 + x2 + x3 + x4 + 0.5*x5)/4 ... asignada al dato central x3
data.frame(t = t_mm, X = x_mm, MM = as.numeric(mm_par))
trunc4(as.numeric(mm_par))

###&Funcion general - CASO A: datos sueltos----
#@funcion-general-caso-a-datos-sueltos @funcion-general-caso @funcion-general @general-caso @funcion @medias-funcion @funcion-medias @medias-general @general-medias @moviles-funcion @funcion-moviles @moviles-general @general-moviles
#ERRORES POSIBLES: k menor que el nº de datos (si no, todo NA); x_mm numerico sin NA en el medio
#(requisitos: ninguno: escribe los datos en x_mm y t_mm)
x_mm <- c(2.6767, 3.2050, 4.8714, 4.6275, 5.9008, 5.5200, 5.1186, 4.9507, 4.6612, 6.2572)   # <- CAMBIA: los datos que te dan
t_mm <- seq_along(x_mm)                      # <- CAMBIA (opcional): periodo de cada dato (p.ej. 1959:1965); si no te lo dan deja 1, 2, 3...
mm_k <- function(x, k) stats::filter(x, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
mm_k(x_mm, 3)                                               # orden 3
mm_k(x_mm, 4)                                               # orden 4
mm_k(x_mm, 5)                                               # orden 5

###&Funcion general - CASO B: con la serie del CASO T1-T4----
#@general-caso-b
#ERRORES POSIBLES: k menor que el nº de datos (si no, todo NA); x_mm numerico sin NA en el medio
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_mm <- as.numeric(uk); t_mm <- as.numeric(time(uk))     # usa la serie ya creada en el CASO T1-T4 (xx -> uk): no hay que escribir nada
mm_k <- function(x, k) stats::filter(x, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
mm_k(x_mm, 3)                                               # orden 3
mm_k(x_mm, 4)                                               # orden 4
mm_k(x_mm, 5)                                               # orden 5

###&Sin centrar - CASO A: datos sueltos----
#@sin-centrar-caso-a-datos-sueltos @sin-centrar-caso @sin-centrar @centrar-caso @centrar @medias-sin @sin-medias @medias-centrar @centrar-medias @moviles-sin @sin-moviles @moviles-centrar @centrar-moviles
#ERRORES POSIBLES: k menor o igual que el nº de datos; esta media NO esta centrada: Y1 = (X1+...+Xk)/k se asigna al PRIMER dato (orientada al futuro) o al ULTIMO (pasada); no se resta ni se multiplica por 0.5
#(requisitos: ninguno: escribe los datos en x_mm y t_mm)
x_mm <- c(2.6767, 3.2050, 4.8714, 4.6275, 5.9008, 5.5200, 5.1186, 4.9507, 4.6612, 6.2572)   # <- CAMBIA: los datos que te dan
t_mm <- seq_along(x_mm)                      # <- CAMBIA (opcional): periodo de cada dato (p.ej. 1959:1965); si no te lo dan deja 1, 2, 3...
k <- 3; n <- length(x_mm)                                   # <- orden k
Y <- stats::filter(x_mm, rep(1, k) / k, sides = 1)[k:n]    # Y1 = (x1+...+xk)/k , Y2 = (x2+...+x(k+1))/k , ...
Y
mm_futura <- c(Y, rep(NA, k - 1))                           # asignada al PRIMER dato del grupo (usa los k datos siguientes: sirve para predecir)
mm_pasada <- as.numeric(stats::filter(x_mm, rep(1, k) / k, sides = 1))   # asignada al ULTIMO dato del grupo
data.frame(t = t_mm, X = x_mm, futura = mm_futura, pasada = mm_pasada)

###&Sin centrar - CASO B: con la serie del CASO T1-T4----
#@sin-centrar-caso-b-con-la-serie-del-caso-t1-t4 @centrar-caso-b
#ERRORES POSIBLES: k menor o igual que el nº de datos; esta media NO esta centrada: Y1 = (X1+...+Xk)/k se asigna al PRIMER dato (orientada al futuro) o al ULTIMO (pasada); no se resta ni se multiplica por 0.5
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_mm <- as.numeric(uk); t_mm <- as.numeric(time(uk))     # usa la serie ya creada en el CASO T1-T4 (xx -> uk): no hay que escribir nada
k <- 3; n <- length(x_mm)                                   # <- orden k
Y <- stats::filter(x_mm, rep(1, k) / k, sides = 1)[k:n]    # Y1 = (x1+...+xk)/k , Y2 = (x2+...+x(k+1))/k , ...
Y
mm_futura <- c(Y, rep(NA, k - 1))                           # asignada al PRIMER dato del grupo (usa los k datos siguientes: sirve para predecir)
mm_pasada <- as.numeric(stats::filter(x_mm, rep(1, k) / k, sides = 1))   # asignada al ULTIMO dato del grupo
data.frame(t = t_mm, X = x_mm, futura = mm_futura, pasada = mm_pasada)

###&Un termino a mano - CASO A: datos sueltos----
#@un-termino-a-mano-caso-a-datos-sueltos @un-termino-a-mano @termino-a-mano @termino @medias-termino @termino-medias @moviles-termino @termino-moviles
#ERRORES POSIBLES: t0 debe tener datos suficientes a cada lado ((k-1)/2 si k impar; k/2 si k par)
#(requisitos: ninguno: escribe los datos en x_mm y t_mm)
x_mm <- c(2.6767, 3.2050, 4.8714, 4.6275, 5.9008, 5.5200, 5.1186, 4.9507, 4.6612, 6.2572)   # <- CAMBIA: los datos que te dan
t_mm <- seq_along(x_mm)                      # <- CAMBIA (opcional): periodo de cada dato (p.ej. 1959:1965); si no te lo dan deja 1, 2, 3...
t0 <- 3                                                     # <- posicion (1, 2, 3...) del dato donde quieres la media movil
k <- 3                                                      # <- orden IMPAR
mean(x_mm[(t0 - (k - 1) / 2):(t0 + (k - 1) / 2)])
k <- 4                                                      # <- orden PAR
(0.5 * x_mm[t0 - k / 2] + sum(x_mm[(t0 - k / 2 + 1):(t0 + k / 2 - 1)]) + 0.5 * x_mm[t0 + k / 2]) / k

###&Un termino a mano - CASO B: con la serie del CASO T1-T4----
#@medias-moviles-un-termino-a-mano-caso-b-con-la-serie-del-caso-t1-t4
#ERRORES POSIBLES: t0 debe tener datos suficientes a cada lado ((k-1)/2 si k impar; k/2 si k par)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_mm <- as.numeric(uk); t_mm <- as.numeric(time(uk))     # usa la serie ya creada en el CASO T1-T4 (xx -> uk): no hay que escribir nada
t0 <- 3                                                     # <- posicion (1, 2, 3...) del dato donde quieres la media movil
k <- 3                                                      # <- orden IMPAR
mean(x_mm[(t0 - (k - 1) / 2):(t0 + (k - 1) / 2)])
k <- 4                                                      # <- orden PAR
(0.5 * x_mm[t0 - k / 2] + sum(x_mm[(t0 - k / 2 + 1):(t0 + k / 2 - 1)]) + 0.5 * x_mm[t0 + k / 2]) / k

###&Varios ordenes a la vez - CASO A: datos sueltos----
#@varios-ordenes-a-la-vez-caso-a-datos-sueltos @varios-ordenes-a-la-vez @vez-caso @varios-ordenes @ordenes @medias-varios @varios-medias @medias-ordenes @ordenes-medias @medias-vez @vez-medias @moviles-varios @varios-moviles @moviles-ordenes @ordenes-moviles @moviles-vez @vez-moviles
#ERRORES POSIBLES: igual que cada orden por separado
#(requisitos: ninguno: escribe los datos en x_mm y t_mm)
x_mm <- c(2.6767, 3.2050, 4.8714, 4.6275, 5.9008, 5.5200, 5.1186, 4.9507, 4.6612, 6.2572)   # <- CAMBIA: los datos que te dan
t_mm <- seq_along(x_mm)                      # <- CAMBIA (opcional): periodo de cada dato (p.ej. 1959:1965); si no te lo dan deja 1, 2, 3...
mm_k <- function(x, k) stats::filter(x, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
data.frame(t = t_mm, X = x_mm, MM3 = as.numeric(mm_k(x_mm, 3)), MM4 = as.numeric(mm_k(x_mm, 4)), MM5 = as.numeric(mm_k(x_mm, 5)))

###&Varios ordenes a la vez - CASO B: con la serie del CASO T1-T4----
#@vez-caso-b
#ERRORES POSIBLES: igual que cada orden por separado
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_mm <- as.numeric(uk); t_mm <- as.numeric(time(uk))     # usa la serie ya creada en el CASO T1-T4 (xx -> uk): no hay que escribir nada
mm_k <- function(x, k) stats::filter(x, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
data.frame(t = t_mm, X = x_mm, MM3 = as.numeric(mm_k(x_mm, 3)), MM4 = as.numeric(mm_k(x_mm, 4)), MM5 = as.numeric(mm_k(x_mm, 5)))

###&Los primeros n terminos de la sucesion de medias moviles - CASO A: datos sueltos----
#@sucesion-de-medias-moviles @primeros-n-terminos @medias-moviles-caso @primeros-terminos @moviles-caso @primeros-n @n-terminos @sucesion-de-medias @medias-primeros @primeros-medias @medias-n @n-medias @medias-terminos @terminos-medias @moviles-primeros @primeros-moviles @moviles-n @n-moviles @moviles-terminos @terminos-moviles @primeros @terminos @sucesion @los-4-primeros-terminos
#ERRORES POSIBLES: "sucesion de medias moviles" suele ser la NO centrada Y1 = (X1+...+Xk)/k (opcion A); la centrada (opcion B) coincide en orden impar pero NO en orden par; si dudas calcula las dos y di cual usas; hay que quitar los NA antes de coger los n primeros
#(requisitos: ninguno: escribe los datos en x_mm y t_mm)
x_mm <- c(2.6767, 3.2050, 4.8714, 4.6275, 5.9008, 5.5200, 5.1186, 4.9507, 4.6612, 6.2572)   # <- CAMBIA: los datos que te dan
t_mm <- seq_along(x_mm)                      # <- CAMBIA (opcional): periodo de cada dato (p.ej. 1959:1965); si no te lo dan deja 1, 2, 3...
n_term <- 4                                                 # <- cuantos terminos piden
k <- 3                                                      # <- orden
# A) NO centrada (definicion de la sucesion: Y1 = (X1+...+Xk)/k, Y2 = (X2+...+X(k+1))/k ...)
Y_A <- stats::filter(x_mm, rep(1, k) / k, sides = 1); Y_A <- Y_A[!is.na(Y_A)]
Y_A[1:n_term]; trunc4(Y_A[1:n_term])
# B) centrada (la de la tendencia: orden par con extremos 0.5)
Y_B <- stats::filter(x_mm, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k); Y_B <- Y_B[!is.na(Y_B)]
Y_B[1:n_term]; trunc4(Y_B[1:n_term])

###&Los primeros n terminos de la sucesion de medias moviles - CASO B: con la serie del CASO T1-T4----
#@moviles-caso-b
#ERRORES POSIBLES: "sucesion de medias moviles" suele ser la NO centrada Y1 = (X1+...+Xk)/k (opcion A); la centrada (opcion B) coincide en orden impar pero NO en orden par; si dudas calcula las dos y di cual usas; hay que quitar los NA antes de coger los n primeros
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_mm <- as.numeric(uk); t_mm <- as.numeric(time(uk))     # usa la serie ya creada en el CASO T1-T4 (xx -> uk): no hay que escribir nada
n_term <- 4                                                 # <- cuantos terminos piden
k <- 3                                                      # <- orden
# A) NO centrada (definicion de la sucesion: Y1 = (X1+...+Xk)/k, Y2 = (X2+...+X(k+1))/k ...)
Y_A <- stats::filter(x_mm, rep(1, k) / k, sides = 1); Y_A <- Y_A[!is.na(Y_A)]
Y_A[1:n_term]; trunc4(Y_A[1:n_term])
# B) centrada (la de la tendencia: orden par con extremos 0.5)
Y_B <- stats::filter(x_mm, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k); Y_B <- Y_B[!is.na(Y_B)]
Y_B[1:n_term]; trunc4(Y_B[1:n_term])

##&Tendencia con medias moviles (ciclo-tendencia TC)----
#@tendencia-con-medias-moviles @tendencia-por-medias-moviles @tendencia-con-medias @obtenga-la-tendencia-utilizando-medias-moviles @tendencia-secular @tendencia-media-movil @media-movil-orden-4
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Tendencia TC (orden = frecuencia) | Tabla de la tendencia (año x estacion) | Un valor de TC a mano | Tendencia con un orden que elijas | Tendencia en rojo (dibujo)

###&Tendencia TC (orden = frecuencia)----
#@tendencia-tc @tc-tendencia @tendencia @tc @tendencia-tendencia @ciclo-tendencia @componente-de-tendencia @obtener-la-tendencia @tendencia-y-ciclo @medias-tendencia @tendencia-medias @medias-tc @tc-medias @moviles-tendencia @tendencia-moviles @moviles-tc @tc-moviles @factor-de-ciclo-tendencia @componente-tendencia-ciclo @calcule-el-factor-de-ciclo-tendencia
#ERRORES POSIBLES: la serie tiene que tener mas datos que la frecuencia; frecuencia 1 (anual) = media movil de orden 1 = la propia serie (usa ##Medias moviles con el orden que te pidan); se pierden k/2 datos (k par) o (k-1)/2 (k impar) en cada extremo
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)                                          # orden = frecuencia (trimestral 4, mensual 12)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
tabla_est(tend)                                             # ciclo-tendencia TC
trunc4(tabla_est(tend))                                     # truncada a 4 decimales (Moodle)

###&Tabla de la tendencia (año x estacion)----
#@tabla-de-la-tendencia @tendencia-tabla @tabla-tendencia @medias-tabla @tabla-medias @moviles-tabla @tabla-moviles
#ERRORES POSIBLES: igual que la tendencia TC; las casillas sin media movil salen NA
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk); ini <- start(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
nom <- if (exists("nombres_est") && length(nombres_est) == k) nombres_est else paste0("E", 1:k)
v <- c(rep(NA, ini[2] - 1), as.numeric(tend)); v <- c(v, rep(NA, (-length(v)) %% k))
tabla_TC <- matrix(v, ncol = k, byrow = TRUE, dimnames = list(anio = ini[1] + 0:(length(v) / k - 1), estacion = nom))
tabla_TC

###&Un valor de TC a mano----
#@un-valor-de-tc-a-mano @valor-de-tc @tc-a-mano @mano @medias-mano @mano-medias @moviles-mano @mano-moviles @tendencia-valor @valor-tendencia @tendencia-mano @mano-tendencia @medias-valor @valor-medias @moviles-valor @valor-moviles
#ERRORES POSIBLES: orden par: los extremos pesan 0.5; t0 debe tener datos suficientes a cada lado
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
t0 <- 3                                                     # <- posicion del dato (1 = primer dato de la serie)
k <- frequency(uk)
if (k %% 2 == 0) (0.5 * uk[t0 - k / 2] + sum(uk[(t0 - k / 2 + 1):(t0 + k / 2 - 1)]) + 0.5 * uk[t0 + k / 2]) / k else mean(uk[(t0 - (k - 1) / 2):(t0 + (k - 1) / 2)])

###&Tendencia con un orden que elijas----
#@tendencia-con-un-orden-que-elijas @orden-que-elijas @tendencia-orden @orden-tendencia @tendencia-elijas @elijas-tendencia @orden @elijas @medias-orden @orden-medias @moviles-orden @orden-moviles @medias-elijas @elijas-medias @moviles-elijas @elijas-moviles
#ERRORES POSIBLES: el orden debe ser menor que el nº de datos; si el orden NO coincide con la frecuencia, la estacionalidad no se elimina del todo
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- 4                                                      # <- orden que te piden
tend_k <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
tend_k

###&Tendencia en rojo (dibujo)----
#@tendencia-en-rojo @tendencia-rojo @rojo-tendencia @rojo @medias-rojo @rojo-medias @moviles-rojo @rojo-moviles
#ERRORES POSIBLES: igual que la tendencia TC
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
plot(uk, main = "Serie (negro) y tendencia por medias moviles (rojo)")
lines(tend, col = 2, lwd = 2)

##&Descomposicion: quitar la tendencia (E*A = X/TC)----
#@descomposicion-quitar-la-tendencia @quitar-la-tendencia @quitar-tendencia @descomposicion-quitar @descomposicion @eliminar-la-tendencia @descomposicion-clasica @eliminar-tendencia @eliminar-ciclo-tendencia @x-entre-tc @hipotesis-multiplicativa
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Multiplicativa (X / TC) | Aditiva (X - TC) | Con decompose() (comprobacion de todo)

###&TEORIA DESCOMPOSICION----
#@teoria-descomposicion @teoria-quitar @teoria-tendencia @descomposicion-teoria @descomposicion-descomposicion @quitar-teoria @quitar-descomposicion @tendencia-teoria @tendencia-descomposicion @descomposicion-tendencia
#Multiplicativa: X = T*E*C*A  ->  X / (T*C) = E*A  (solo quedan el estacional y el aleatorio).  Aditiva: X = T+E+C+A  ->  X - (T+C) = E + A.
#Si el enunciado no dice la hipotesis: multiplicativa.

###&Multiplicativa (X / TC)----
#@multiplicativa @descomposicion-multiplicativa @multiplicativa-descomposicion @quitar-multiplicativa @multiplicativa-quitar @tendencia-multiplicativa @multiplicativa-tendencia @e-a @estacional-aleatorio
#ERRORES POSIBLES: necesita la tendencia TC (se pierden k/2 datos en cada extremo y salen NA); TC distinto de 0; serie con mas datos que la frecuencia
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est_aleM <- uk / tend                                      # E*A  (si te dan la tabla E*A: CASO T5, salta esta linea)
tabla_est(est_aleM)                                         # tabla año x estacion (con los nombres de las estaciones si los hay)
trunc4(tabla_est(est_aleM))                                 # truncada a 4 decimales (Moodle)

###&Aditiva (X - TC)----
#@aditiva @descomposicion-aditiva @aditiva-descomposicion @quitar-aditiva @aditiva-quitar @tendencia-aditiva @aditiva-tendencia
#ERRORES POSIBLES: necesita la tendencia TC (se pierden k/2 datos en cada extremo y salen NA)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est_aleA <- uk - tend                                      # E + A
tabla_est(est_aleA)                                         # tabla año x estacion (con los nombres de las estaciones si los hay)
trunc4(tabla_est(est_aleA))                                 # truncada a 4 decimales (Moodle)

###&Con decompose() (comprobacion de todo)----
#@decompose @con-decompose @descomposicion-decompose @decompose-descomposicion @quitar-decompose @decompose-quitar @tendencia-decompose @decompose-tendencia
#ERRORES POSIBLES: necesita frecuencia mayor que 1 y al menos 2 años completos de datos; hay que decirle si es "multiplicative" o "additive"
#decompose() usa el MISMO metodo de clase (medias moviles + indices medios normalizados): sirve para COMPROBAR tus resultados
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
dec <- decompose(uk, type = "multiplicative")      # o type = "additive"
dec$trend                                          # tendencia TC
dec$figure                                         # indices estacionales corregidos (una por estacion)
dec$seasonal                                       # componente estacional de cada dato
dec$random                                         # componente aleatorio
plot(dec)

##&Indices de variacion estacional----
#@indices-de-variacion-estacional @variacion-estacional @indices-de-variacion @variacion @indice-de-variacion-estacional @normalizar-indices @componente-estacional @indices-corregidos @suma-de-los-indices @ajustar-los-indices @indices-normalizados @correccion-de-los-indices @interpretacion-indices @indices-sin-corregir @indices-estacionales-corregidos @normalizar
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Multiplicativa: sin corregir y corregidos (normalizados) | Interpretacion de los indices | Aditiva | Si te dan la tabla E*A (CASO T5) | Componente estacional de cada dato | Indice de un periodo concreto

###&TEORIA INDICES ESTACIONALES----
#@teoria-indices-estacionales @teoria-indices @teoria-variacion @teoria-estacional @indices-teoria @estacionales-indices @variacion-teoria @variacion-estacionales @estacionales-variacion @estacional-teoria @estacional-estacionales @estacionales-estacional
#Indice SIN corregir de cada estacion = MEDIA de los valores E*A de esa estacion (se quita el aleatorio al promediar). En % = x100.
#Deben sumar k (multiplicativa: media 1, o 100% de media) ; si no suman, se CORRIGEN (normalizan):  I' = I * k / sum(I) = I / mean(I)
#Aditiva: indice = media de (X - TC) por estacion;  corregido = indice - media(indices)  (suman 0).
#Interpretacion (multiplicativa): 109.16% -> esa estacion es un 9.16% MAS ALTA que la media anual ; 88.27% -> un 11.73% MAS BAJA.
#Interpretacion (aditiva): +12.3 -> esa estacion esta 12.3 unidades POR ENCIMA de la tendencia.

###&Multiplicativa: sin corregir y corregidos (normalizados)----
#@multiplicativa-sin-corregir-y-corregidos @multiplicativa-sin-corregir @multiplicativa-sin @sin-corregir @corregir-y-corregidos @corregir @corregidos @indices-multiplicativa @multiplicativa-indices @indices-sin @sin-indices @indices-corregir @corregir-indices @variacion-multiplicativa @multiplicativa-variacion @variacion-sin @sin-variacion @variacion-corregir @corregir-variacion @estacional-multiplicativa @multiplicativa-estacional @estacional-sin @sin-estacional @estacional-corregir @corregir-estacional
#ERRORES POSIBLES: necesita frecuencia mayor que 1 (si no, no hay estaciones); necesita E*A (se pierden datos en los extremos: se promedia con na.rm = TRUE); si falta una estacion entera en E*A sale NaN
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est_aleM <- uk / tend                                      # (si te dan la tabla E*A, CASO T5, salta esta linea)
nom <- if (exists("nombres_est") && length(nombres_est) == k) nombres_est else paste0("E", 1:k)
est1M <- tapply(as.numeric(est_aleM), as.numeric(cycle(est_aleM)), mean, na.rm = TRUE); names(est1M) <- nom   # indices SIN corregir
est1M                                                      # en tanto por uno
100 * est1M                                                # en %
sum(est1M)                                                 # debe sumar k (= la frecuencia); si no, hay que corregir
k / sum(est1M)                                             # factor de correccion
estM <- est1M / mean(est1M)                                # indices CORREGIDOS (normalizados)
estM                                                       # en tanto por uno
100 * estM                                                 # en %
sum(estM)                                                  # suma k
trunc4(estM); trunc4(100 * estM)                           # truncados a 4 decimales (Moodle)

###&Interpretacion de los indices----
#@interpretacion-de-los-indices @indices-interpretacion @interpretacion @indices @indices-indices @indices-estacionales @variacion-indices @indices-variacion @estacional-indices @indices-estacional @variacion-interpretacion @interpretacion-variacion @estacional-interpretacion @interpretacion-estacional
#ERRORES POSIBLES: igual que los indices estacionales
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
nom <- if (exists("nombres_est") && length(nombres_est) == k) nombres_est else paste0("E", 1:k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M); names(estM) <- nom
for (i in seq_along(estM)) cat(nom[i], ": indice ", sprintf("%.4f", trunc4(100 * estM[i])), "% -> el valor es un ", sprintf("%.4f", abs(trunc4(100 * (estM[i] - 1)))), "% ", if (estM[i] >= 1) "MAS ALTO" else "MAS BAJO", " que la media anual\n", sep = "")
nom[which.max(estM)]; nom[which.min(estM)]                 # estacion mas alta y mas baja

###&Aditiva----
#@indices-aditiva @aditiva-indices @variacion-aditiva @aditiva-variacion @estacional-aditiva @aditiva-estacional
#ERRORES POSIBLES: necesita frecuencia mayor que 1 y la tendencia TC (se pierden datos en los extremos)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est_aleA <- uk - tend                                      # E + A
nom <- if (exists("nombres_est") && length(nombres_est) == k) nombres_est else paste0("E", 1:k)
est1A <- tapply(as.numeric(est_aleA), as.numeric(cycle(est_aleA)), mean, na.rm = TRUE); names(est1A) <- nom    # indices SIN corregir
est1A
sum(est1A)                                                 # debe sumar 0; si no, se corrige
estA <- est1A - mean(est1A)                                # indices CORREGIDOS (suman 0)
estA
sum(estA)
trunc4(estA)

###&Si te dan la tabla E*A (CASO T5)----
#@si-te-dan-la-tabla-e-a @si-te-dan @te-dan @tabla-e @si-te-dan-la-tabla-ea @si-te @dan-la-tabla @tabla @e-por-a @como-te-dan-los-datos @tabla-de-produccion @tabla-de-ventas @e-mas-a @indices-si @si-indices @indices-te @te-indices @indices-dan @dan-indices @variacion-si @si-variacion @variacion-te @te-variacion @variacion-dan @dan-variacion @estacional-si @si-estacional @estacional-te @te-estacional @estacional-dan @dan-estacional @componentes-de-la-serie @estacional-por-aleatorio @componente-estacional-y-aleatorio @ea @componentes-de-una-serie-temporal @modelo-multiplicativo @modelo-aditivo @caso-t5
#ERRORES POSIBLES: est_aleM debe ser una serie temporal (ts) con el mismo inicio y frecuencia que la serie (CASO T5); NA al principio y al final
#(requisitos: ejecuta antes el CASO T5)
k <- frequency(est_aleM)
nom <- if (exists("nombres_est") && length(nombres_est) == k) nombres_est else paste0("E", 1:k)
est1M <- tapply(as.numeric(est_aleM), as.numeric(cycle(est_aleM)), mean, na.rm = TRUE); names(est1M) <- nom
est1M; 100 * est1M; sum(est1M)
estM <- est1M / mean(est1M)
estM; 100 * estM; sum(estM)

###&Componente estacional de cada dato (serie de n valores)----
#@componente-estacional-de-cada-dato @cada-dato @estacional-de-cada @estacional-componente @estacional-cada @cada-estacional @estacional @componente @cada @estacional-estacional @indices-componente @componente-indices @indices-cada @cada-indices @variacion-componente @componente-variacion @estacional-variacion @variacion-cada @cada-variacion
#ERRORES POSIBLES: en clase el "componente estacional" son los indices corregidos (estM, 1 por estacion); esto solo los reparte en cada dato de la serie (usa cycle(uk), no recicles el vector si la serie no empieza en la estacion 1)
#(requisitos: ejecuta antes los indices corregidos de arriba (estM))
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
Eserie <- ts(as.numeric(estM[as.numeric(cycle(uk))]), start = start(uk), frequency = k)    # E de cada dato
tabla_est(Eserie)
trunc4(tabla_est(Eserie))

###&Indice de un periodo concreto----
#@indice-de-un-periodo-concreto @indice-de-un-periodo @periodo-concreto @indice-estacional @indices-indice @indice-indices @indices-periodo @periodo-indices @indices-concreto @concreto-indices @variacion-indice @indice-variacion @variacion-periodo @periodo-variacion @variacion-concreto @concreto-variacion @estacional-indice @estacional-periodo @estacional-concreto @concreto-estacional
#ERRORES POSIBLES: el numero de estacion debe estar entre 1 y la frecuencia
#(requisitos: ejecuta antes los indices corregidos de arriba (estM))
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
est_pedida <- 3                                            # <- numero de la estacion que te piden (1 = primera: 1er trimestre, enero...)
unname(estM[est_pedida])                                   # indice corregido de esa estacion
# del dato numero t0 (posicion en la serie):   estM[cycle(uk)[t0]]

##&Componente aleatorio----
#@componente-aleatorio @aleatorio @calcule-el-componente-aleatorio @componente-irregular @componente-residual @aleatorio-multiplicativo @aleatorio-aditivo @aleatorio-mixto @interpretacion-del-aleatorio @que-significa-un-aleatorio-de-0-98 @aleatoriedad @ruido @accidental @factores-accidentales @irregular @variaciones-aleatorias @azar @variaciones-accidentales @factores-aleatorios @valores-accidentales @oscila-alrededor-de-1 @oscila-alrededor-de-0 @disminuyo-un-por-ciento @aumento-un-por-ciento @e-por-a-entre-e @x-entre-tc-por-e
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Multiplicativa (A = X / (TC*E)) | Aditiva (A = X - TC - E) | Hipotesis mixta (A = X - TC*E) | Interpretacion de un valor

###&Multiplicativa (A = X / (TC*E))----
#@componente-multiplicativa @multiplicativa-componente @aleatorio-multiplicativa @multiplicativa-aleatorio @residual
#ERRORES POSIBLES: necesita TC y los indices estacionales corregidos; los extremos salen NA (no hay TC); si el aleatorio es de verdad aleatorio debe oscilar alrededor de 1
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est_aleM <- uk / tend                                      # (si te dan la tabla E*A, CASO T5, salta esta linea)
est1M <- tapply(as.numeric(est_aleM), as.numeric(cycle(est_aleM)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
aleM <- est_aleM / as.numeric(estM[as.numeric(cycle(uk))])       # E*A / E
tabla_est(aleM)                                             # tabla año x estacion (con los nombres de las estaciones si los hay)
trunc4(tabla_est(aleM))                                     # truncada a 4 decimales (Moodle)

###&Aditiva (A = X - TC - E)----
#@componente-aditiva @aditiva-componente @aleatorio-aditiva @aditiva-aleatorio @componente-aleatorio-aditiva @aditiva-componente-aleatorio
#ERRORES POSIBLES: necesita TC y los indices aditivos corregidos; los extremos salen NA; si es aleatorio debe oscilar alrededor de 0
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est_aleA <- uk - tend
est1A <- tapply(as.numeric(est_aleA), as.numeric(cycle(est_aleA)), mean, na.rm = TRUE); estA <- est1A - mean(est1A)
aleA <- est_aleA - as.numeric(estA[as.numeric(cycle(uk))])      # (E + A) - E
tabla_est(aleA)                                             # tabla año x estacion (con los nombres de las estaciones si los hay)
trunc4(tabla_est(aleA))                                     # truncada a 4 decimales (Moodle)

###&Hipotesis mixta (A = X - TC*E)----
#@hipotesis-mixta @mixta @hipotesis @componente-hipotesis @hipotesis-componente @componente-mixta @mixta-componente @aleatorio-hipotesis @hipotesis-aleatorio @aleatorio-mixta @mixta-aleatorio @correlacion-serial @periodo-del-ciclo @hay-ciclo @detectar-ciclos @desplazamiento @xt-y-xt-mas-k @correlograma @existe-ciclo @r-igual-a-0-99 @correlacion-entre-xt-y-xt-k @tabla-xt-xt-k @tabla-de-desplazamiento @que-periodo-tiene-el-ciclo @longitud-del-ciclo @cuantos-periodos-dura-el-ciclo @valor-absoluto-de-r @criterio-del-ciclo @r-proximo-a-1 @periodo-cuatro @periodo-doce @estimador-acf @acf-es-distinto
#ERRORES POSIBLES: solo para X = T*E*C + A (el aleatorio se SUMA); necesita TC y E multiplicativos
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
aleMix <- uk - tend * as.numeric(estM[as.numeric(cycle(uk))])     # X - (T*C)*E
tabla_est(aleMix)                                           # tabla año x estacion (con los nombres de las estaciones si los hay)

###&Interpretacion de un valor----
#@interpretacion-de-un-valor @componente-interpretacion @interpretacion-componente @componente-valor @valor-componente @aleatorio-interpretacion @interpretacion-aleatorio @aleatorio-valor @valor-aleatorio
#ERRORES POSIBLES: el periodo pedido (año, estacion) debe estar dentro de la serie y no ser de los extremos sin TC
#(requisitos: ejecuta antes el aleatorio multiplicativo de arriba (aleM))
#Ej.: 0.9844 -> en ese periodo los factores accidentales hicieron que X DISMINUYERA un 1.56 % (100 - 98.44)
a_pedido <- 1983; e_pedida <- 3                                 # <- año y numero de estacion que te piden
valor_A <- window(aleM, start = c(a_pedido, e_pedida), end = c(a_pedido, e_pedida))
valor_A
(as.numeric(valor_A) - 1) * 100                                  # variacion en %: negativo = disminuyo, positivo = aumento

##&Serie desestacionalizada----
#@serie-desestacionalizada @desestacionalizada @calcule-la-serie-desestacionalizada @representar-la-serie-desestacionalizada @serie-corregida @dibujo-de-la-desestacionalizada @grafico-de-la-desestacionalizada @serie-sin-estacionalidad @serie-ajustada-estacionalmente @quitar-estacionalidad @x-entre-e
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Multiplicativa (X / E) - TODO EN UNO | Aditiva (X - E) - TODO EN UNO | Un valor concreto | Dibujo (serie y desestacionalizada)

###&TEORIA DESESTACIONALIZADA----
#@teoria-desestacionalizada @teoria-serie @desestacionalizada-teoria @desestacionalizada-desestacionalizada @serie-teoria
#Multiplicativa: desestacionalizada = X / E  (= T*C*A) ; Aditiva: X - E.  E = indice estacional CORREGIDO de la estacion del dato.
#Sirve para calcular la TENDENCIA REAL (recta de regresion) y para comparar periodos de distintas estaciones.
#"Desestacionalice usando los indices obtenidos mediante MEDIAS MOVILES" = 4 pasos (el bloque de abajo los hace todos):
#  1) tendencia TC con media movil de orden = frecuencia (trimestral 4, mensual 12: c(.5, rep(1, k-1), .5)/k)   <- AQUI se usan las medias moviles
#  2) E*A = X / TC
#  3) indices estacionales = media de E*A de cada estacion, normalizados (estM)
#  4) desestacionalizada = X / E (cada dato entre el indice de SU estacion)   <- aqui ya no hay medias moviles, solo una division
#La desestacionalizada NO tiene NA en los extremos (los NA son solo de la tendencia): se obtiene para todos los datos de la serie.

###&Multiplicativa (X / E) - TODO EN UNO: medias moviles + indices + desestacionalizada----
#@desestacionalizada-con-medias-moviles @desestacionalizada-medias-moviles @indices-por-medias-moviles @uno-medias-moviles @medias-moviles-indices @moviles-indices-desestacionalizada @todo-en-uno @multiplicativa-todo @uno-medias @moviles-indices @indices-desestacionalizada @desestacionalizada-multiplicativa @multiplicativa-desestacionalizada @desestacionalizada-todo @todo-desestacionalizada @desestacionalizada-uno @uno-desestacionalizada @indices-obtenidos-mediante-medias-moviles @serie-multiplicativa @multiplicativa-serie @serie-todo @serie-uno @uno-serie @usando-los-indices-de-variacion-estacional @desestacionalizar @desestacionalice @desestacionalizacion @encuesta-de-poblacion-activa @tod3 @tasa-de-paro @activos-ocupados-parados @instituto-nacional-de-estadistica @descomposicion-completa @un-solo-bloque
#ERRORES POSIBLES: necesita los indices corregidos de TODAS las estaciones; ojo: cada dato se divide por el indice de SU estacion (no recicles el vector si la serie no empieza en la estacion 1: aqui se usa cycle(uk))
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4. NADA MAS: este bloque hace TODO (medias moviles, indices y desestacionalizada), no hay que ejecutar otros antes)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)   # 1) MEDIAS MOVILES (orden = frecuencia): tendencia TC
est_aleM <- uk / tend                                                                          # 2) E*A = X / TC
est1M <- tapply(as.numeric(est_aleM), as.numeric(cycle(est_aleM)), mean, na.rm = TRUE)          # 3) indices sin corregir (media por estacion)...
estM <- est1M / mean(est1M)                                                                    #    ...y corregidos (normalizados)
desestM <- uk / as.numeric(estM[as.numeric(cycle(uk))])          # 4) X / E : desestacionalizada (indices obtenidos con medias moviles)
tabla_est(desestM)                                          # tabla año x estacion (con los nombres de las estaciones si los hay)
trunc4(tabla_est(desestM))                                  # truncada a 4 decimales (Moodle)

###&Aditiva (X - E) - TODO EN UNO: medias moviles + indices + desestacionalizada----
#@aditiva-todo @desestacionalizada-aditiva @aditiva-desestacionalizada
#ERRORES POSIBLES: necesita los indices aditivos corregidos de TODAS las estaciones
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4. NADA MAS: este bloque hace TODO, no hay que ejecutar otros antes)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)   # 1) MEDIAS MOVILES: tendencia TC
est1A <- tapply(as.numeric(uk - tend), as.numeric(cycle(uk)), mean, na.rm = TRUE)               # 2-3) indices sin corregir (media de X - TC por estacion)...
estA <- est1A - mean(est1A)                                                                    #      ...y corregidos (suman 0)
desestA <- uk - as.numeric(estA[as.numeric(cycle(uk))])          # 4) X - E : desestacionalizada
tabla_est(desestA)                                          # tabla año x estacion (con los nombres de las estaciones si los hay)
trunc4(tabla_est(desestA))                                  # truncada a 4 decimales (Moodle)

###&Un valor concreto----
#@un-valor-concreto @serie-valor @valor-serie @serie-concreto @concreto-serie @desestacionalizada-valor @valor-desestacionalizada @desestacionalizada-concreto @concreto-desestacionalizada
#ERRORES POSIBLES: el indice debe ser el de la estacion del dato y el CORREGIDO; si el indice viene en % dividelo entre 100
#(requisitos: nada: se rellenan los numeros; sirve tambien con el CASO T6)
X_obs <- 178.2                                                   # <- valor observado
E_pedido <- 109.1606 / 100                                       # <- indice estacional corregido de esa estacion (en tanto por uno)
X_obs / E_pedido                                                 # desestacionalizado multiplicativo
E_adit <- 12                                                     # <- indice aditivo (si la hipotesis es aditiva)
X_obs - E_adit                                                   # desestacionalizado aditivo
E_pedido * 163.2458                                              # al reves: valor ESTACIONAL (con estacionalidad) a partir del desestacionalizado

###&Dibujo (serie y desestacionalizada)----
#@dibujo @serie-dibujo @dibujo-serie @desestacionalizada-dibujo @dibujo-desestacionalizada @serie-desestacionalizada-dibujo @dibujo-serie-desestacionalizada
#ERRORES POSIBLES: igual que la desestacionalizada
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
desestM <- uk / as.numeric(estM[as.numeric(cycle(uk))])
plot(uk, main = "Serie (negro) y serie desestacionalizada (azul)")
lines(desestM, col = 4, lwd = 2)

##&Recta de regresion desestacionalizada (tendencia real)----
#@regresion-desestacionalizada @recta-de-regresion-de-la-serie @recta-de-regresion-serie @recta-de-regresion-lineal-de-la-serie @recta-de-regresion-para-t-igual-1-a-n @recta-tendencia @regresion-lineal-del-tiempo @minimos-cuadrados-serie @t-a-bt
#   FORMAS DE CALCULARLO (justo debajo, en este orden): A) Tendencia real desde cero, multiplicativa (TODO EN UNO) | B) Tendencia real si YA tienes desestM (o X/E, CASO T5) | C) Tendencia real desde cero, aditiva | D) Con datos sueltos (Y o pares t, Y) | E) Con las ecuaciones normales | Tabla de la tendencia (T) por periodo | Valor de la tendencia en un periodo concreto | Que periodo alcanza un valor | Recta sobre la serie ORIGINAL | Bondad de la recta (SSE, MSE, R2) | Otros ajustes de tendencia (parabola, exponencial)
#   COMO ELEGIR (LEE ESTO PRIMERO): "tendencia real" = recta de minimos cuadrados  Y = a + b*t  ajustada a la serie DESESTACIONALIZADA (no a la original), con t = 1, 2, ..., n.
#   - "Calcule la tendencia real por minimos cuadrados" / "recta de regresion desestacionalizada" y SOLO tienes la serie (CASO T1-T4)  ->  A) (multiplicativa, la normal) o C) (aditiva): hace TODO en un bloque, no hay que ejecutar nada antes.
#   - Ya calculaste la desestacionalizada (desestM) en el apartado anterior (ej.: ej. 3 b) y ahora c)), o te dan X/E (CASO T5)  ->  B) (mas corto: reutiliza desestM).
#   - Te dan directamente los valores Y desestacionalizados, o pares (t, Y) a mano  ->  D).      - Te piden las ecuaciones normales / hacerlo a mano  ->  E).
#   - "Represente la serie desestacionalizada junto con la recta": el dibujo ya sale en A), B), C) y D) (ultima linea del bloque). R2 en A), B) y mas abajo.
#   - Despues de la recta: tabla de T por periodo, valor de T en un periodo, que periodo alcanza un valor, bondad (SSE, MSE, R2): son los bloques de mas abajo y necesitan haber ejecutado antes A), B), C) o D) (para tener a_r y b_r).

###&TEORIA RECTA DESESTACIONALIZADA----
#@teoria-recta-desestacionalizada @teoria-recta @recta-teoria @desestacionalizada-regresion
#Se ajusta  Y = a + b*t  por minimos cuadrados a la serie DESESTACIONALIZADA, con t = 1, 2, ..., n (t = 1 es el primer dato).
#a = termino independiente, b = cambio por periodo. La recta evaluada en cada t es la TENDENCIA REAL (T). Predice: X = T * E (multiplicativa) o X = T + E (aditiva).
#Si el enunciado numera t con los años (1980, 1981...) los coeficientes cambian (pero la recta es la misma): usa t = 1..n salvo que digan otra cosa.

###&A) TENDENCIA REAL desde CERO (multiplicativa): TODO EN UNO desde uk = medias moviles + indices + desestacionalizada + recta + dibujo----
#@tendencia-real-desde-cero @tendencia-real-todo-en-uno @recta-de-tendencia-real @tendencia-real @recta-desestacionalizada @desestacionalizada-con-la-recta @tendencia-real-desde-la-serie @calcule-la-tendencia-real @recta-de-regresion-desestacionalizada @calcula-la-tendencia-real @tendencia-real-multiplicativa @tendencia-real-por-minimos-cuadrados @tendencia-real-minimos-cuadrados @calcule-la-recta-de-regresion-desestacionalizada @serie-desestacionalizada-junto-con-la-recta @dibujar-la-recta-sobre-la-desestacionalizada @tendencia-lineal @pendiente-de-la-tendencia @recta-de-regresion-multiplicativa @t-igual-a-mas-b-t @crece-o-decrece @a-mas-b-por-t @metodo-de-minimos-cuadrados-serie @minimos-cuadrados-serie-temporal @ej-3-c @ej-3-d @a-multiplicativa @recta-multiplicativa @multiplicativa-recta @desestacionalizada-lm @lm-desestacionalizada @trend-line @t-igual-1-n @cuando-llegara-a @aumento-por-trimestre @aumento-por-mes @multiplicativa-con-lm @regresion-multiplicativa @multiplicativa-regresion @tendencia-real-desde @real-desde-cero @desde-cero-todo @uno-desde-uk @desde-uk-medias @uk-medias-moviles @indices-desestacionalizada-recta @desestacionalizada-recta-dibujo @real-desde @desde-cero @cero-todo @uno-desde @desde-uk @uk-medias @recta-dibujo @recta-real @real-recta @recta-desde @desde-recta @desestacionalizada-real @real-desestacionalizada @desestacionalizada-desde @desde-desestacionalizada @cero @regresion-desde @desde-regresion
#ERRORES POSIBLES: necesita la serie desestacionalizada (hay que calcular antes los indices); la serie con NA en medio da NA en lm; t = 1..n
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4; si ya tienes desestM de un apartado anterior, usa B) que es mas corto)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
desestM <- uk / as.numeric(estM[as.numeric(cycle(uk))])
tt <- seq_along(uk)                                              # t = 1, 2, ..., n
mod_t <- lm(desestM ~ tt)
coef(mod_t)                                                      # a (Intercept) y b (tt)
a_r <- unname(coef(mod_t)[1]); b_r <- unname(coef(mod_t)[2])
cat("coeficientes (truncados a 4 decimales): a =", sprintf("%.4f", trunc4(a_r)), "; b =", sprintf("%.4f", trunc4(b_r)), "\n T =", sprintf("%.4f", trunc4(a_r)), if (b_r < 0) "-" else "+", sprintf("%.4f", abs(trunc4(b_r))), "* t\n")
regL <- ts(predict(mod_t), start = start(uk), frequency = frequency(uk))      # puntos de la recta = TENDENCIA REAL de cada periodo
tabla_est(regL)                                             # tabla año x estacion (con los nombres de las estaciones si los hay)
plot(desestM, main = "Serie desestacionalizada y recta de regresion"); lines(regL, col = 2, lwd = 2)
summary(mod_t)$r.squared                                        # R2 de la recta

###&B) TENDENCIA REAL cuando YA tienes la desestacionalizada (desestM) de un apartado anterior, o te dan X/E (CASO T5): recta + dibujo----
#@tendencia-real-del-apartado-anterior @te-dan-x-e @dan-x-e @tendencia-real-b @tendencia-real-si-te-dan-x-e @tendencia-real-te-dan-x-entre-e @tendencia-real-ya-tengo-la-desestacionalizada @si-te-dan-x-e @recta-si-te-dan-la-desestacionalizada @recta-de-la-serie-ya-desestacionalizada @b-ya-tienes-desestm @tendencia-real-si-ya-tienes-desestm @tendencia-real-con-desestm @ya-tengo-la-desestacionalizada @tendencia-real-corta @recta-si-ya-esta-desestacionalizada @recta-con-desestm @recta-sobre-desestm @reutilizar-desestm @b-tendencia-real @tendencia-real-cuando @real-cuando-ya @cuando-ya-tienes @te-dan-x @x-e-recta @e-recta-dibujo @b-tendencia @real-cuando @cuando-ya @ya-tienes @apartado-anterior @dan-x @e-recta @tienes-la-desestacionalizada @anterior-o-te @recta-b @b-recta @desestacionalizada-b @b-desestacionalizada @cuando @tienes @apartado @anterior @regresion-b @b-regresion
#ERRORES POSIBLES: desestM debe ser una serie temporal (ts) sin NA; si no existe todavia, usa A) (hace todo desde uk) o ejecuta antes el bloque de la desestacionalizada
#(requisitos: desestM ya calculada (apartado anterior tipo "desestacionalice los datos") o CASO T5)
tt <- seq_along(desestM)                                         # t = 1, 2, ..., n
mod_t <- lm(desestM ~ tt)
coef(mod_t)                                                      # a (Intercept) y b (tt)
a_r <- unname(coef(mod_t)[1]); b_r <- unname(coef(mod_t)[2])
cat("coeficientes (truncados a 4 decimales): a =", sprintf("%.4f", trunc4(a_r)), "; b =", sprintf("%.4f", trunc4(b_r)), "\n T =", sprintf("%.4f", trunc4(a_r)), if (b_r < 0) "-" else "+", sprintf("%.4f", abs(trunc4(b_r))), "* t\n")
regL <- ts(predict(mod_t), start = start(desestM), frequency = frequency(desestM))     # puntos de la recta = TENDENCIA REAL de cada periodo
tabla_est(regL)                                             # tabla año x estacion (con los nombres de las estaciones si los hay)
plot(desestM, main = "Serie desestacionalizada y recta de regresion"); lines(regL, col = 2, lwd = 2)   # "represente la desestacionalizada junto con la recta"
summary(mod_t)$r.squared                                        # R2 de la recta

###&C) TENDENCIA REAL desde CERO (aditiva): TODO EN UNO desde uk = medias moviles + indices + desestacionalizada + recta + dibujo----
#@tendencia-real-desde-cero-aditiva @recta-aditiva-desde-cero @tendencia-real-aditiva @tendencia-real-hipotesis-aditiva @recta-aditiva @aditiva-recta @c-aditiva @tendencia-real-con-x-menos-e @recta-de-regresion-aditiva @aditiva-con-lm @regresion-aditiva @aditiva-regresion @c-tendencia-real @c-tendencia @recta-c @c-recta @desestacionalizada-c @c-desestacionalizada @regresion-c @c-regresion
#ERRORES POSIBLES: necesita la serie desestacionalizada aditiva (hay que calcular antes los indices aditivos); t = 1..n
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1A <- tapply(as.numeric(uk - tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estA <- est1A - mean(est1A)
desestA <- uk - as.numeric(estA[as.numeric(cycle(uk))])
tt <- seq_along(uk)
mod_tA <- lm(desestA ~ tt)
a_rA <- unname(coef(mod_tA)[1]); b_rA <- unname(coef(mod_tA)[2])
cat("coeficientes (truncados a 4 decimales): a =", sprintf("%.4f", trunc4(a_rA)), "; b =", sprintf("%.4f", trunc4(b_rA)), "\n T =", sprintf("%.4f", trunc4(a_rA)), if (b_rA < 0) "-" else "+", sprintf("%.4f", abs(trunc4(b_rA))), "* t\n")
regLA <- ts(predict(mod_tA), start = start(uk), frequency = frequency(uk))
tabla_est(regLA)                                            # tabla año x estacion (con los nombres de las estaciones si los hay)
plot(desestA, main = "Serie desestacionalizada (aditiva) y recta"); lines(regLA, col = 2, lwd = 2)

###&D) TENDENCIA REAL con datos sueltos (te dan los valores Y desestacionalizados o pares t, Y)----
#@tendencia-real-con-datos-sueltos @d-datos-sueltos @tendencia-real-con-y @recta-con-datos-sueltos @recta-de-regresion-con-datos-sueltos @recta-con-pares-t-y @recta-con-los-valores-desestacionalizados @te-dan-la-serie-desestacionalizada @te-dan-los-valores-desestacionalizados @te-dan-y-desestacionalizados @recta-con-y-dado @pares-t-y @regresion-de-y-sobre-t @sueltos @recta-con-datos @recta-datos @datos-recta @recta-sueltos @sueltos-recta @regresion-datos @datos-regresion @regresion-sueltos @sueltos-regresion @desestacionalizada-datos @datos-desestacionalizada @desestacionalizada-sueltos @sueltos-desestacionalizada @d-tendencia-real-con-datos-sueltos @d-tendencia-real @d-tendencia @real-con-datos @regresion-real @real-regresion @recta-d @d-recta @regresion-d @d-regresion @desestacionalizada-d @d-desestacionalizada
#ERRORES POSIBLES: tt es el numero de periodo (1, 2, ...) salvo que el enunciado de otros t (años 1980, 1981...: la recta es la misma pero cambian a y b); Y_d y tt con la misma longitud
#(requisitos: ninguno: escribe Y_d (y tt si te lo dan))
Y_d <- c(163.2458, 173.5494, 170.9871, 174.3334, 179.8268, 177.7409)   # <- CAMBIA: la serie desestacionalizada (o la variable Y) que te dan
tt <- seq_along(Y_d)                                             # <- CAMBIA si te dan los t (p.ej. tt <- c(1980, 1981, ...))
mod_t <- lm(Y_d ~ tt)
a_r <- unname(coef(mod_t)[1]); b_r <- unname(coef(mod_t)[2])
cat("coeficientes (truncados a 4 decimales): a =", sprintf("%.4f", trunc4(a_r)), "; b =", sprintf("%.4f", trunc4(b_r)), "\n T =", sprintf("%.4f", trunc4(a_r)), if (b_r < 0) "-" else "+", sprintf("%.4f", abs(trunc4(b_r))), "* t\n")
predict(mod_t)                                                   # puntos de la recta (tendencia real)
a_r + b_r * (max(tt) + 1)                                        # valor de la tendencia en el periodo siguiente

plot(tt, Y_d, pch = 19, main = "Serie y recta de regresion"); abline(mod_t, col = 2, lwd = 2)   # dibujo de los datos con la recta

###&E) TENDENCIA REAL con las ecuaciones normales (a mano)----
#@ecuaciones-normales-de-la-tendencia @e-ecuaciones-normales @ecuaciones-normales @ecuaciones-normales-de-la-recta @tendencia-real-a-mano @sistema-de-ecuaciones-normales @recta-a-mano @recta-de-regresion-a-mano @sum-y-igual-n-a-mas-b-sum-t @minimos-cuadrados-a-mano @b-igual-cov-t-y-entre-var-t @con-las-ecuaciones-normales @ecuaciones @normales @desestacionalizada-ecuaciones @ecuaciones-desestacionalizada @desestacionalizada-normales @normales-desestacionalizada @e-tendencia-real-con-las-ecuaciones-normales @e-tendencia-real @e-tendencia @recta-e @regresion-e @e-regresion @desestacionalizada-e @e-desestacionalizada
#ERRORES POSIBLES: necesita la serie desestacionalizada sin NA; t = 1..n
#(requisitos: ejecuta antes la desestacionalizada (desestM) de arriba)
#ecuaciones normales:  sum(Y) = n*a + b*sum(t)   ;   sum(t*Y) = a*sum(t) + b*sum(t^2)
Y_d <- as.numeric(desestM); tt <- seq_along(Y_d); n <- length(Y_d)
M <- cbind(1, tt); MtM <- t(M) %*% M; MtY <- t(M) %*% Y_d
MtM; MtY                                                         # coeficientes de las ecuaciones normales
cat(MtM[1, 1], "* a +", MtM[1, 2], "* b =", MtY[1], "\n", MtM[2, 1], "* a +", MtM[2, 2], "* b =", MtY[2], "\n")
solve(MtM, MtY)                                                  # (a, b)
# a mano:  b = cov(t, Y) / var(t)  (con n) ;  a = mean(Y) - b * mean(t)
b_mano <- (mean(tt * Y_d) - mean(tt) * mean(Y_d)) / (mean(tt^2) - mean(tt)^2); a_mano <- mean(Y_d) - b_mano * mean(tt)
c(a = a_mano, b = b_mano)

###&Tabla de la tendencia (T) por periodo----
#@tabla-de-la-tendencia-por-periodo @tendencia-por-periodo @tendencia-recta @regresion-tendencia @tendencia-regresion @desestacionalizada-tendencia @tendencia-desestacionalizada @tendencia-verdadera @recta-tabla @tabla-recta @recta-periodo @periodo-recta @regresion-tabla @tabla-regresion @regresion-periodo @periodo-regresion @desestacionalizada-tabla @tabla-desestacionalizada @desestacionalizada-periodo @periodo-desestacionalizada
#ERRORES POSIBLES: igual que la recta; la tabla sale con NA en las casillas que no tienen dato (si la serie no empieza en la estacion 1)
#(requisitos: ejecuta antes la recta de arriba: a_r y b_r (o escribe a mano a_r y b_r))
n <- length(uk); f <- frequency(uk); ini <- start(uk)
nom <- if (exists("nombres_est") && length(nombres_est) == f) nombres_est else paste0("E", 1:f)
Tt <- a_r + b_r * (1:n)                                          # tendencia real T = a + b*t
v <- c(rep(NA, ini[2] - 1), Tt); v <- c(v, rep(NA, (-length(v)) %% f))
tabla_T <- matrix(v, ncol = f, byrow = TRUE, dimnames = list(anio = ini[1] + 0:(length(v) / f - 1), estacion = nom))
tabla_T
trunc4(tabla_T)

###&Valor de la tendencia en un periodo concreto----
#@valor-de-la-tendencia-en-un-periodo-concreto @valor-de-la-tendencia-en-un-periodo @valor-de-la-tendencia
#ERRORES POSIBLES: t debe contarse desde el primer dato (t = 1); un periodo futuro es t > n
#(requisitos: ejecuta antes la recta de arriba: a_r y b_r (o escribe a mano a_r y b_r))
t_pedido <- 7                                                    # <- numero de periodo t (1 = primer dato)
a_r + b_r * t_pedido                                             # tendencia T en ese periodo
# si te dan año y estacion:  t = (año - ini[1]) * f + (estacion - ini[2]) + 1
ini <- start(uk); f <- frequency(uk); anio_p <- 1982; est_p <- 3       # <- año y estacion que te piden
t_p <- (anio_p - ini[1]) * f + (est_p - ini[2]) + 1; t_p
a_r + b_r * t_p

###&Que periodo alcanza un valor----
#@que-periodo-alcanza-un-valor @que-periodo-alcanza @periodo-alcanza @alcanza-un-valor @alcanza @recta-valor @valor-recta @regresion-valor @valor-regresion @recta-alcanza @alcanza-recta @regresion-alcanza @alcanza-regresion @desestacionalizada-alcanza @alcanza-desestacionalizada
#ERRORES POSIBLES: b distinto de 0; el periodo puede salir fuera de la serie (futuro) o negativo (pasado)
#(requisitos: ejecuta antes la recta de arriba: a_r y b_r (o escribe a mano a_r y b_r))
valor_objetivo <- 200                                            # <- valor de la tendencia que quieres alcanzar
t_alc <- (valor_objetivo - a_r) / b_r; t_alc                     # periodo t (no entero)
ini <- start(uk); f <- frequency(uk)
p0 <- ceiling(t_alc) - 1 + (ini[2] - 1)                          # primer periodo en que se supera (t entero)
c(anio = ini[1] + p0 %/% f, estacion = p0 %% f + 1)

###&Recta sobre la serie ORIGINAL----
#@recta-sobre-la-serie-original @recta-sobre @serie-original @sobre-la-serie @sobre-recta @recta-serie @serie-recta @sobre @original @desestacionalizada-serie @regresion-sobre @sobre-regresion @regresion-serie @serie-regresion @desestacionalizada-sobre @sobre-desestacionalizada @regresion-sobre-el-tiempo
#ERRORES POSIBLES: es la tendencia por minimos cuadrados SIN quitar la estacionalidad (no es la "tendencia real" del enunciado, que usa la serie desestacionalizada)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
tt <- seq_along(uk)
mod_o <- lm(uk ~ tt)
a_o <- unname(coef(mod_o)[1]); b_o <- unname(coef(mod_o)[2])
cat("coeficientes (truncados a 4 decimales): a =", sprintf("%.4f", trunc4(a_o)), "; b =", sprintf("%.4f", trunc4(b_o)), "\n T =", sprintf("%.4f", trunc4(a_o)), if (b_o < 0) "-" else "+", sprintf("%.4f", abs(trunc4(b_o))), "* t\n")
plot(uk, main = "Serie y recta de tendencia (minimos cuadrados)"); lines(ts(predict(mod_o), start = start(uk), frequency = frequency(uk)), col = 2, lwd = 2)

###&Bondad de la recta (SSE, MSE, R2)----
#@bondad-de-la-recta @recta-bondad @bondad-recta @recta @bondad @desestacionalizada-recta @regresion-bondad @bondad-regresion @desestacionalizada-bondad @bondad-desestacionalizada
#ERRORES POSIBLES: varianza de la serie distinta de 0; el R2 depende de si ajustas la desestacionalizada o la original
#(requisitos: ejecuta antes la recta multiplicativa de arriba (mod_t))
res <- residuals(mod_t); Y_d <- as.numeric(fitted(mod_t) + res)
SSE <- sum(res^2); MSE <- SSE / length(res)                      # MSE = SSE/n (varianza residual de clase)
R2 <- 1 - MSE / (var(Y_d) * (length(Y_d) - 1) / length(Y_d))
c(SSE = SSE, MSE = MSE, R2 = R2)
trunc4(c(SSE = SSE, MSE = MSE, R2 = R2))

###&Otros ajustes de tendencia (parabola, exponencial)----
#@otros-ajustes-de-tendencia @otros-ajustes @ajustes-de-tendencia @otros @ajustes @recta-otros @otros-recta @recta-ajustes @ajustes-recta @regresion-otros @otros-regresion @regresion-ajustes @ajustes-regresion @desestacionalizada-otros @otros-desestacionalizada @desestacionalizada-ajustes @ajustes-desestacionalizada
#ERRORES POSIBLES: el exponencial necesita la serie desestacionalizada > 0; con t = 1..n
#(requisitos: ejecuta antes la desestacionalizada (desestM) de arriba)
tt <- seq_along(desestM); Y_d <- as.numeric(desestM)
mod_cuad <- lm(Y_d ~ tt + I(tt^2)); coef(mod_cuad)               # T = a + b*t + c*t^2
mod_exp <- lm(log(Y_d) ~ tt); c(a = exp(coef(mod_exp)[1]), b = coef(mod_exp)[2])   # T = a * e^(b*t)
# bondad de cada una (R2 = 1 - MSE/varY, escala original):
R2f <- function(yest) 1 - mean((Y_d - yest)^2) / (var(Y_d) * (length(Y_d) - 1) / length(Y_d))
c(lineal = R2f(fitted(lm(Y_d ~ tt))), cuadratica = R2f(fitted(mod_cuad)), exponencial = R2f(exp(coef(mod_exp)[1]) * exp(coef(mod_exp)[2] * tt)))

##&Componente ciclico----
#@componente-ciclico @ciclico @calcule-el-componente-ciclico @componente-ciclica @componente-de-ciclo @fluctuaciones-ciclicas @tc-entre-t @oscilaciones @ciclo-economico @fluctuaciones-a-medio-plazo @ciclo-de-la-serie @c-igual-a-tc-entre-t @tc-menos-t @oscilaciones-ciclicas @calculo-del-ciclo @ciclo-tendencia-entre-tendencia
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Multiplicativa (C = TC / T) | Aditiva (C = TC - T)

###&Multiplicativa (C = TC / T)----
#@ciclico-multiplicativa @multiplicativa-ciclico @componente-ciclico-multiplicativa @multiplicativa-componente-ciclico @ciclo
#ERRORES POSIBLES: aproximacion habitual: TC (medias moviles) entre T (recta de la desestacionalizada); los extremos salen NA; si C oscila alrededor de 1 con periodos largos hay ciclo
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
desestM <- uk / as.numeric(estM[as.numeric(cycle(uk))]); tt <- seq_along(uk)
regL <- ts(predict(lm(desestM ~ tt)), start = start(uk), frequency = frequency(uk))
ciclo <- tend / regL                                             # C = TC / T
tabla_est(ciclo)                                            # tabla año x estacion (con los nombres de las estaciones si los hay)
trunc4(tabla_est(ciclo))                                    # truncada a 4 decimales (Moodle)

###&Aditiva (C = TC - T)----
#@ciclico-aditiva @aditiva-ciclico @componente-ciclico-aditiva @aditiva-componente-ciclico
#ERRORES POSIBLES: igual que la multiplicativa; oscila alrededor de 0
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1A <- tapply(as.numeric(uk - tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estA <- est1A - mean(est1A)
desestA <- uk - as.numeric(estA[as.numeric(cycle(uk))]); tt <- seq_along(uk)
regLA <- ts(predict(lm(desestA ~ tt)), start = start(uk), frequency = frequency(uk))
cicloA <- tend - regLA                                           # C = TC - T
tabla_est(cicloA)                                           # tabla año x estacion (con los nombres de las estaciones si los hay)

##&Prediccion con la serie temporal----
#@prediccion-con-la-serie-temporal @serie-temporal @temporal @evolucion-temporal @prever @forecast @valor-futuro @t-por-e @predecir-trimestre @predecir-mes
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Datos de la serie (recta calculada) | Datos dados (CASO T6: indices y recta) | Hipotesis aditiva | Los h periodos siguientes | Tabla de predicciones de un año | Con medias moviles (alternativa) | Intervalo de confianza (aproximado)

###&TEORIA PREDICCION----
#@teoria-prediccion @teoria-temporal @prediccion-teoria @prediccion-prediccion @temporal-teoria @temporal-prediccion @prediccion-temporal
#Multiplicativa: X_pred(t) = T(t) * E(estacion) ; Aditiva: X_pred(t) = T(t) + E(estacion) ; T(t) = a + b*t (recta de la serie DESESTACIONALIZADA, t = 1..n).
#Paso a paso: 1) calcula t del periodo pedido  2) T(t) con la recta  3) indice estacional CORREGIDO de esa estacion  4) multiplica (o suma).
#t = (año - año_inicio) * frecuencia + (estacion - estacion_inicio) + 1

###&Datos de la serie (recta calculada)----
#@serie-de-datos @datos-de-la-serie @serie-datos @datos-serie @datos-en-el-tiempo @datos-temporales @datos-trimestrales @datos-mensuales @datos-anuales @serie-prediccion @prediccion-serie @prediccion-datos @datos-prediccion @temporal-datos @datos-temporal @temporal-serie @predecir @pronostico
#ERRORES POSIBLES: usar los indices CORREGIDOS (no los sin corregir); estacion fuera de 1..frecuencia; si el indice viene en % dividirlo entre 100
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk); ini <- start(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
desestM <- uk / as.numeric(estM[as.numeric(cycle(uk))]); tt <- seq_along(uk)
mod_t <- lm(desestM ~ tt); a_r <- unname(coef(mod_t)[1]); b_r <- unname(coef(mod_t)[2])
anio_p <- 1985; est_p <- 2                                      # <- año y estacion que te piden predecir
t_p <- (anio_p - ini[1]) * k + (est_p - ini[2]) + 1; t_p         # periodo t
T_p <- a_r + b_r * t_p; T_p                                      # tendencia en ese periodo
E_p <- unname(estM[est_p]); E_p                                  # indice estacional de esa estacion
pred <- T_p * E_p; pred                                          # PREDICCION  X = T * E
trunc4(pred)

###&Datos dados (CASO T6: indices y recta)----
#@datos-dados @dados @prediccion-dados @dados-prediccion @serie-dados @dados-serie @temporal-dados @dados-temporal @caso-t6
#ERRORES POSIBLES: los indices en estM_dado deben ser los CORREGIDOS y estar en el orden de las estaciones (1ª, 2ª...); a_dado y b_dado son de la recta con t = 1 en el primer dato de la serie
#(requisitos: ejecuta antes el CASO T6)
anio_p <- 1985; est_p <- 2                                      # <- año y estacion que te piden
t_p <- (anio_p - inicio[1]) * frecuencia + (est_p - inicio[2]) + 1; t_p
T_p <- a_dado + b_dado * t_p; T_p
pred <- T_p * estM_dado[est_p]; pred
trunc4(pred)
# si te dan t directamente (por ejemplo t = 22):
t_directo <- 22; (a_dado + b_dado * t_directo) * estM_dado[((t_directo - 1 + inicio[2] - 1) %% frecuencia) + 1]
# estacion de un t cualquiera:  ((t - 1 + inicio[2] - 1) %% frecuencia) + 1  ;  año:  inicio[1] + (t - 1 + inicio[2] - 1) %/% frecuencia

###&Hipotesis aditiva----
#@hipotesis-aditiva @serie-aditiva @aditiva-serie @prediccion-hipotesis @hipotesis-prediccion @aditiva-prediccion @serie-hipotesis @hipotesis-serie @temporal-hipotesis @hipotesis-temporal @temporal-aditiva @aditiva-temporal
#ERRORES POSIBLES: los indices aditivos corregidos suman 0; la prediccion es T + E (se SUMA)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk); ini <- start(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1A <- tapply(as.numeric(uk - tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estA <- est1A - mean(est1A)
desestA <- uk - as.numeric(estA[as.numeric(cycle(uk))]); tt <- seq_along(uk)
mod_tA <- lm(desestA ~ tt); a_rA <- unname(coef(mod_tA)[1]); b_rA <- unname(coef(mod_tA)[2])
anio_p <- 1985; est_p <- 2
t_p <- (anio_p - ini[1]) * k + (est_p - ini[2]) + 1
(a_rA + b_rA * t_p) + unname(estA[est_p])                        # T + E
trunc4((a_rA + b_rA * t_p) + unname(estA[est_p]))

###&Los h periodos siguientes----
#@h-periodos-siguientes @los-h-periodos-siguientes @h-periodos @periodos-siguientes @periodos @siguientes @prediccion-h @h-prediccion @prediccion-periodos @periodos-prediccion @prediccion-siguientes @siguientes-prediccion @serie-h @h-serie @serie-periodos @periodos-serie @serie-siguientes @siguientes-serie @temporal-h @h-temporal @temporal-periodos @periodos-temporal @temporal-siguientes @siguientes-temporal
#ERRORES POSIBLES: los periodos futuros son t = n+1, n+2, ...; la estacion se obtiene con el resto (%%), no con recycling a mano
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk); ini <- start(uk); n <- length(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
desestM <- uk / as.numeric(estM[as.numeric(cycle(uk))]); tt <- seq_along(uk)
mod_t <- lm(desestM ~ tt); a_r <- unname(coef(mod_t)[1]); b_r <- unname(coef(mod_t)[2])
h <- 8                                                           # <- cuantos periodos futuros
t_f <- n + 1:h
est_f <- ((t_f - 1 + ini[2] - 1) %% k) + 1                       # estacion de cada periodo futuro
anio_f <- ini[1] + (t_f - 1 + ini[2] - 1) %/% k
pred_f <- (a_r + b_r * t_f) * estM[est_f]
data.frame(anio = anio_f, estacion = est_f, t = t_f, T = a_r + b_r * t_f, E = as.numeric(estM[est_f]), X_pred = as.numeric(pred_f))
pred_ts <- ts(as.numeric(pred_f), start = c(anio_f[1], est_f[1]), frequency = k); tabla_est(pred_ts)
plot(uk, xlim = c(ini[1], max(anio_f) + 1), ylim = range(c(uk, pred_ts)), main = "Serie y predicciones (rojo)"); lines(pred_ts, col = 2, lwd = 2)

###&Tabla de predicciones de un año----
#@tabla-de-predicciones-de-un-ano @tabla-de-predicciones @predicciones @serie-tabla @tabla-serie @serie-ano @ano-serie @proximo-ano @prediccion-tabla @tabla-prediccion @prediccion-predicciones @predicciones-prediccion @prediccion-ano @ano-prediccion @serie-predicciones @predicciones-serie @temporal-tabla @tabla-temporal @temporal-predicciones @predicciones-temporal @temporal-ano @ano-temporal @prediccion-para-el-ano-que-viene @t-igual-a-ano-menos-ano-inicial-por-frecuencia @proxima-observacion @estimacion-futura @extrapolar @que-valdra @siguiente-trimestre @siguiente-mes @predecir-el-trimestre @estimar-las-ventas @estimar-la-produccion @cual-sera @pronostico-estacional
#ERRORES POSIBLES: igual que los h periodos siguientes
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
k <- frequency(uk); ini <- start(uk); n <- length(uk)
tend <- stats::filter(uk, if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k)
est1M <- tapply(as.numeric(uk / tend), as.numeric(cycle(uk)), mean, na.rm = TRUE); estM <- est1M / mean(est1M)
desestM <- uk / as.numeric(estM[as.numeric(cycle(uk))]); tt <- seq_along(uk)
mod_t <- lm(desestM ~ tt); a_r <- unname(coef(mod_t)[1]); b_r <- unname(coef(mod_t)[2])
anio_p <- 1985                                                   # <- año completo a predecir
t_a <- (anio_p - ini[1]) * k + (1:k) - ini[2] + 1                # t de cada estacion de ese año
pred_a <- (a_r + b_r * t_a) * estM
names(pred_a) <- if (exists("nombres_est") && length(nombres_est) == k) nombres_est else paste0("E", 1:k)
pred_a; sum(pred_a)                                              # prediccion de cada estacion y total anual

###&Con medias moviles (alternativa)----
#@con-medias-moviles @medias @moviles @medias-moviles-de-orden-k @prediccion-medias @medias-prediccion @prediccion-moviles @moviles-prediccion @serie-medias @medias-serie @serie-moviles @moviles-serie @temporal-medias @medias-temporal @temporal-moviles @moviles-temporal
#ERRORES POSIBLES: la media movil NO llega al final de la serie; solo vale como aproximacion burda (la clase usa la recta)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
mm_futura <- stats::filter(uk, rep(1, 3) / 3, sides = 1)         # media movil de orden 3 con datos pasados
tail(mm_futura, 1)                                               # ultimo valor = prediccion naive del siguiente periodo

###&Intervalo de confianza (aproximado)----
#@intervalo-de-confianza @intervalo @confianza @prediccion-intervalo @intervalo-prediccion @prediccion-confianza @confianza-prediccion @serie-intervalo @intervalo-serie @serie-confianza @confianza-serie @temporal-intervalo @intervalo-temporal @temporal-confianza @confianza-temporal
#ERRORES POSIBLES: es un extra (la clase no lo pide); se basa en la recta de la desestacionalizada y el error tipico residual
#(requisitos: ejecuta antes la prediccion con datos de la serie (mod_t, t_p, E_p))
nuevo <- data.frame(tt = t_p)
ip <- predict(mod_t, nuevo, interval = "prediction", level = 0.95)    # intervalo para la tendencia
ip * E_p                                                              # intervalo para X (multiplicado por el indice)

##&Autocorrelacion (detectar ciclos)----
#@autocorrelacion @funcion-de-autocorrelacion @coeficiente-de-autocorrelacion @coeficiente-autocorrelacion @autocorrelacion-de-orden-k @autocorrelacion-de-periodo-k @periodicidad @ciclos @tiene-ciclo @lag
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Funcion autoCorrel (un periodo k): CASO A datos sueltos / CASO B con la serie | Tabla X_t y X_t+k (diapositivas): CASO A / CASO B | Tabla de todos los periodos: CASO A / CASO B | Con acf() (OJO: otro estimador) | A mano (formula): CASO A / CASO B | Criterio e interpretacion

###&TEORIA AUTOCORRELACION----
#@teoria-autocorrelacion @autocorrelacion-teoria @autocorrelacion-autocorrelacion
#Autocorrelacion de orden k = correlacion entre la serie y ella misma desplazada k periodos:  r_k = cor(X_1..X_(n-k), X_(k+1)..X_n).
#Si r_k es CERCANO A 1 (en valor absoluto) hay ciclo de longitud k. Se prueba con k = frecuencia (4 trimestral, 12 mensual...) y sus multiplos.
#Las diapositivas tienen 2 funciones: una devuelve sqrt(r^2) = |r| y la otra r^2: mira cual te piden (r, |r| o r^2) y da el que corresponda.

###&Funcion autoCorrel (un periodo k) - CASO A: datos sueltos----
#@funcion-autocorrel-caso-a-datos-sueltos @funcion-autocorrel-caso @funcion-autocorrel @autocorrel-caso @autocorrel @autocorrelacion-funcion @funcion-autocorrelacion @autocorrelacion-autocorrel @autocorrel-autocorrelacion
#ERRORES POSIBLES: k menor que el numero de datos (al menos 3 pares); la serie no debe ser constante (cor da NA)
#(requisitos: ninguno: escribe los datos en x_ac)
x_ac <- c(1.2, 1.4, 2.0, 1.23, 1.37, 2.07, 1.25, 1.47, 2.09)   # <- CAMBIA: los datos que te dan
autoCorrel <- function(x, k) { x <- as.numeric(x); n <- length(x); cor(x[1:(n - k)], x[(k + 1):n]) }
k_per <- 4                                                       # <- periodo que te piden
r_k <- autoCorrel(x_ac, k_per); r_k                                # r
r_k^2                                                            # r^2 (coeficiente de determinacion)
abs(r_k)                                                         # |r| = sqrt(r^2)
trunc4(c(r = r_k, r2 = r_k^2, abs = abs(r_k)))

###&Funcion autoCorrel (un periodo k) - CASO B: con la serie del CASO T1-T4----
#@autocorrel-caso-b @serie-desplazada @serie-con-ciclo @correlacion-con-la-serie-desplazada @tiene-la-serie-un-ciclo @hay-un-ciclo-en-la-serie @ciclo-en-la-serie-temporal @correlacion-entre-la-serie-y-la-serie-desplazada @serie-desplazada-k-periodos
#ERRORES POSIBLES: k menor que el numero de datos (al menos 3 pares); la serie no debe ser constante (cor da NA)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_ac <- as.numeric(uk)                  # usa la serie ya creada: no hay que escribir nada
autoCorrel <- function(x, k) { x <- as.numeric(x); n <- length(x); cor(x[1:(n - k)], x[(k + 1):n]) }
k_per <- 4                                                       # <- periodo que te piden
r_k <- autoCorrel(x_ac, k_per); r_k                                # r
r_k^2                                                            # r^2 (coeficiente de determinacion)
abs(r_k)                                                         # |r| = sqrt(r^2)
trunc4(c(r = r_k, r2 = r_k^2, abs = abs(r_k)))

###&Tabla X_t y X_t+k (como en las diapositivas) - CASO A: datos sueltos----
#@tabla-x-t-y-x-t-k-caso-a-datos-sueltos @tabla-x-t @x-t-k @t-k-caso @tabla-x @x-t @t-k @k-caso @t-y-x @tabla-periodo @xt-xt-k @autocorrelacion-x @x-autocorrelacion @autocorrelacion-t @t-autocorrelacion @tabla-xt-xtk @retardo @desplazada
#ERRORES POSIBLES: k menor que el numero de datos; la correlacion se hace SOLO con las columnas donde hay dato en las dos filas (use = "complete.obs"); no uses cor() sin ese argumento (daria NA)
#(requisitos: ninguno: escribe los datos en x_ac)
x_ac <- c(1.2, 1.4, 2.0, 1.23, 1.37, 2.07, 1.25, 1.47, 2.09)   # <- CAMBIA: los datos que te dan
k_per <- 3                                                      # <- periodo que te piden
n <- length(x_ac)
Xt  <- c(x_ac, rep(NA, k_per))                                  # X_t   : los datos y luego NA
Xtk <- c(rep(NA, k_per), x_ac)                                  # X_t+k : NA al principio y luego los datos
tabla_per <- rbind(t = 1:(n + k_per), Xt = Xt, Xtk = Xtk); rownames(tabla_per)[3] <- paste0("Xt+", k_per)
tabla_per                                                       # la tabla de las diapositivas
r_k <- cor(Xt, Xtk, use = "complete.obs"); r_k                  # r (igual que autoCorrel)
r_k^2; abs(r_k)                                                 # r^2 y |r|
trunc4(r_k)                                                     # truncado a 4 decimales (Moodle); las diapositivas redondean (0.9937)

###&Tabla X_t y X_t+k (como en las diapositivas) - CASO B: con la serie del CASO T1-T4----
#@k-caso-b
#ERRORES POSIBLES: k menor que el numero de datos; la correlacion se hace SOLO con las columnas donde hay dato en las dos filas (use = "complete.obs"); no uses cor() sin ese argumento (daria NA)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_ac <- as.numeric(uk)                  # usa la serie ya creada: no hay que escribir nada
k_per <- 3                                                      # <- periodo que te piden
n <- length(x_ac)
Xt  <- c(x_ac, rep(NA, k_per))                                  # X_t   : los datos y luego NA
Xtk <- c(rep(NA, k_per), x_ac)                                  # X_t+k : NA al principio y luego los datos
tabla_per <- rbind(t = 1:(n + k_per), Xt = Xt, Xtk = Xtk); rownames(tabla_per)[3] <- paste0("Xt+", k_per)
tabla_per                                                       # la tabla de las diapositivas
r_k <- cor(Xt, Xtk, use = "complete.obs"); r_k                  # r (igual que autoCorrel)
r_k^2; abs(r_k)                                                 # r^2 y |r|
trunc4(r_k)                                                     # truncado a 4 decimales (Moodle); las diapositivas redondean (0.9937)

###&Tabla de todos los periodos - CASO A: datos sueltos----
#@tabla-de-todos-los-periodos-caso-a-datos-sueltos @tabla-de-todos-los-periodos @periodos-caso @tabla-de-todos @todos-los-periodos @todos @todos-los-calculos @todos-los-apartados @todos-los-componentes @autocorrelacion-tabla @tabla-autocorrelacion @autocorrelacion-todos @todos-autocorrelacion @autocorrelacion-periodos @periodos-autocorrelacion @retardos
#ERRORES POSIBLES: un periodo mayor que n/2 tiene pocos pares y no es fiable
#(requisitos: ninguno: escribe los datos en x_ac)
x_ac <- c(1.2, 1.4, 2.0, 1.23, 1.37, 2.07, 1.25, 1.47, 2.09)   # <- CAMBIA: los datos que te dan
autoCorrel <- function(x, k) { x <- as.numeric(x); n <- length(x); cor(x[1:(n - k)], x[(k + 1):n]) }
kmax <- floor(length(x_ac) / 2)                                    # periodo maximo razonable
tabla_ac <- data.frame(k = 1:kmax, r = sapply(1:kmax, function(k) autoCorrel(x_ac, k)))
tabla_ac$r2 <- tabla_ac$r^2
tabla_ac
tabla_ac$k[which.max(abs(tabla_ac$r))]                           # periodo con mayor autocorrelacion (longitud del ciclo)
plot(tabla_ac$k, tabla_ac$r, type = "h", xlab = "periodo k", ylab = "r", main = "Autocorrelacion por periodo"); abline(h = 0)

###&Tabla de todos los periodos - CASO B: con la serie del CASO T1-T4----
#@periodos-caso-b @tabla-de-la-serie @analisis-de-la-serie @analisis-completo-de-la-serie @apartados-a-b-c-d-e
#ERRORES POSIBLES: un periodo mayor que n/2 tiene pocos pares y no es fiable
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_ac <- as.numeric(uk)                  # usa la serie ya creada: no hay que escribir nada
autoCorrel <- function(x, k) { x <- as.numeric(x); n <- length(x); cor(x[1:(n - k)], x[(k + 1):n]) }
kmax <- floor(length(x_ac) / 2)                                    # periodo maximo razonable
tabla_ac <- data.frame(k = 1:kmax, r = sapply(1:kmax, function(k) autoCorrel(x_ac, k)))
tabla_ac$r2 <- tabla_ac$r^2
tabla_ac
tabla_ac$k[which.max(abs(tabla_ac$r))]                           # periodo con mayor autocorrelacion (longitud del ciclo)
plot(tabla_ac$k, tabla_ac$r, type = "h", xlab = "periodo k", ylab = "r", main = "Autocorrelacion por periodo"); abline(h = 0)

###&Con acf() (OJO: otro estimador)----
#@acf @con-acf @autocorrelacion-con-acf @con-acf-autocorrelacion @autocorrelacion-acf @acf-autocorrelacion
#ERRORES POSIBLES: acf() NO da el mismo valor que cor(): divide por n y centra con la media global; para el examen usa autoCorrel
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4)
acf(uk, lag.max = frequency(uk) * 2, plot = FALSE)               # estimador distinto (solo orientativo)
acf(uk, lag.max = frequency(uk) * 2)                             # grafico: picos fuera de las bandas = ciclo

###&A mano (formula) - CASO A: datos sueltos----
#@a-mano-caso-a-datos-sueltos @datos-sueltos @caso-a-datos @mano-caso @a-mano @autocorrelacion-caso @caso-autocorrelacion @autocorrelacion-mano @mano-autocorrelacion @autocorrelacion-datos @datos-autocorrelacion
#ERRORES POSIBLES: k menor que n; usar medias de cada tramo (formula de la correlacion de Pearson)
#(requisitos: ninguno: escribe los datos en x_ac)
x_ac <- c(1.2, 1.4, 2.0, 1.23, 1.37, 2.07, 1.25, 1.47, 2.09)   # <- CAMBIA: los datos que te dan
x <- x_ac; n <- length(x); k_per <- 4
a <- x[1:(n - k_per)]; b <- x[(k_per + 1):n]
sum((a - mean(a)) * (b - mean(b))) / sqrt(sum((a - mean(a))^2) * sum((b - mean(b))^2))

###&A mano (formula) - CASO B: con la serie del CASO T1-T4----
#@a-mano-caso-b-con-la-serie-del-caso-t1-t4 @caso-t1-t4 @mano-caso-b @caso-b @caso-t1 @t1-t4 @serie-del-caso @con-la-serie-uk @correlacion-serie @autocorrelacion-b @b-autocorrelacion
#ERRORES POSIBLES: k menor que n; usar medias de cada tramo (formula de la correlacion de Pearson)
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4: crean uk)
x_ac <- as.numeric(uk)                  # usa la serie ya creada: no hay que escribir nada
x <- x_ac; n <- length(x); k_per <- 4
a <- x[1:(n - k_per)]; b <- x[(k_per + 1):n]
sum((a - mean(a)) * (b - mean(b))) / sqrt(sum((a - mean(a))^2) * sum((b - mean(b))^2))

###&Criterio e interpretacion----
#@criterio-e-interpretacion @criterio-e @e-interpretacion @criterio @autocorrelacion-criterio @criterio-autocorrelacion @autocorrelacion-e @e-autocorrelacion @autocorrelacion-interpretacion @interpretacion-autocorrelacion
#ERRORES POSIBLES: ninguno (texto)
#(requisitos: nada)
#r_k cercano a 1 (p. ej. > 0.9) -> SI hay ciclo (patron que se repite cada k periodos). r_k cercano a 0 -> no hay ciclo de longitud k.
#Respuesta tipo: "La autocorrelacion de orden k es r = ... (r^2 = ...), proxima a 1, luego la serie presenta un ciclo de longitud k".

##&Numeros indice simples----
#@numeros-indice-simples @numeros-indice @indice-simples @numeros @simples @identidad @inversion @ciclica
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Indice simple (periodo a respecto a b) | Serie de indices con otra base (cambio de base) | Propiedades (identidad, inversion, ciclica) | Indice compuesto por encadenamiento (a/c = a/b * b/c) | Variaciones porcentuales | Indices de varios productos (Laspeyres y Paasche)

###&TEORIA NUMEROS INDICE----
#@teoria-numeros-indice @teoria-numeros @teoria-indice @teoria-simples @numeros-teoria @indice-teoria @numeros-numeros @simples-teoria @simples-numeros @numeros-simples
#Indice simple del periodo a respecto a la base b:  I_a/b = X_a / X_b  (x100 en %).  I_b/b = 1.
#Inversion: I_a/b = 1 / I_b/a   ;   Ciclica: I_a/b * I_b/c = I_a/c   ;   Cambio de base: I_t/c = I_t/b / I_c/b.
#Variacion porcentual entre a y b:  (I_a/b - 1) * 100.  IPC: I_t/0 = precio_t / precio_0.

###&Indice simple (periodo a respecto a b)----
#@variacion-relativa @indice-simple @periodo-base @porcentaje-de-variacion @variacion-porcentual @tasa-de-variacion @porcentaje-de-cambio @incremento-porcentual @aumento-porcentual @variacion-respecto-al-periodo-base @crecimiento-porcentual @tanto-por-ciento-de-variacion @cuanto-ha-aumentado @cuanto-ha-subido @cuanto-ha-bajado @ratio @cociente @x-a-entre-x-b @i-a-b @indice-de-un-periodo-respecto-a-otro @calcula-el-porcentaje-de-variacion @tomando-como-periodo-base @tomando-1970-como-base @x1980-entre-x1970 @indica-un-aumento-del @aumento-del-20-por-ciento @variacion-en-porcentaje @comparar-dos-periodos @cuanto-ha-cambiado @simple-indice @indice @indice-indice @simple @numero-indice @indice-de-precios @calcular-el-indice @indice-en-porcentaje @indice-numeros @simples-indice @numeros-simple @simple-numeros @simples-simple @simple-simples @indice-en-tanto-por-uno @indice-multiplicado-por-100 @tasa-de-crecimiento @porcentaje-de-aumento @porcentaje-de-disminucion @indica-una-disminucion-del @evolucion-en-porcentaje
#ERRORES POSIBLES: la base va en el denominador (X_a / X_b); si el dato viene en % dividelo entre 100
#(requisitos: nada: se rellenan los numeros)
X_a <- 150; X_b <- 120                                           # <- valor en el periodo a y en la base b
I_ab <- X_a / X_b; I_ab; 100 * I_ab                              # en tanto por uno y en %
(I_ab - 1) * 100                                                 # variacion porcentual respecto a la base

###&Serie de indices con otra base (cambio de base)----
#@anio-base @ano-base @cambio-de-base @indice-base-100 @base-100 @base-igual-a-100 @pasar-a-base @nueva-base @otra-base @i-t-sobre-b @serie-de-indices-con-otra-base @serie-de-indices @indices-con-otra @base @otra @indices-simples @numeros-serie @serie-numeros @numeros-otra @otra-numeros @indice-serie @serie-indice @indice-otra @otra-indice @simples-serie @serie-simples @simples-otra @otra-simples
#ERRORES POSIBLES: la serie en la nueva base debe valer 1 (100) en el año base; se divide TODA la serie entre el valor del nuevo año base
#(requisitos: nada: se rellenan los numeros)
anios_i <- 1990:1995                                             # <- años
I_vieja <- c(100, 105, 112, 120, 131, 140)                       # <- indices en la base antigua (en %)
nueva_base <- 1992                                               # <- año de la nueva base
I_nueva <- 100 * I_vieja / I_vieja[anios_i == nueva_base]        # I_t/nueva = I_t/vieja / I_nueva/vieja
names(I_nueva) <- anios_i; I_nueva
trunc4(I_nueva)

###&Propiedades (identidad, inversion, ciclica)----
#@propiedades @comprobar-propiedades @numeros-propiedades @propiedades-numeros @indice-propiedades @propiedades-indice @simples-propiedades @propiedades-simples @propiedades-de-los-numeros-indice @numeros-indice-simples-propiedades @propiedades-numeros-indice-simples @reversibilidad @ciclica-modificada @transitividad @cadena @cumple @propiedad-de-inversion @propiedad-ciclica @propiedad-circular @propiedad-de-identidad @i-a-c-igual-a-i-a-b-por-i-b-c @i-b-a-igual-a-1-entre-i-a-b @mismo-producto-distinta-base
#ERRORES POSIBLES: ninguno (comprobaciones)
#(requisitos: ejecuta antes el indice simple de arriba (X_a, X_b))
X_c <- 100                                                       # <- tercer periodo c
I_ab <- X_a / X_b; I_ba <- X_b / X_a; I_bc <- X_b / X_c; I_ac <- X_a / X_c
c(identidad = X_a / X_a, inversion = I_ab * I_ba, ciclica = I_ab * I_bc - I_ac)    # 1, 1 y 0
c(inversa = 1 / I_ab, I_ba)                                      # I_b/a = 1 / I_a/b

###&Indice compuesto por encadenamiento (a/c = a/b * b/c)----
#@indice-compuesto-por-encadenamiento @indice-compuesto @compuesto-por-encadenamiento @compuesto-indice @indice-encadenamiento @encadenamiento-indice @encadenamiento @compuesto @indice-encadenado @indice-ponderado @indice-de-valor @indice-agregado @indice-de-cantidades @numeros-compuesto @compuesto-numeros @numeros-encadenamiento @encadenamiento-numeros @simples-compuesto @compuesto-simples @simples-encadenamiento @encadenamiento-simples @indice-de-a-respecto-a-c @indice-de-precios-ponderado @indice-de-precios-de-laspeyres @indice-de-precios-de-paasche @indice-de-2006-respecto-a-1969 @laspeyres @paasche @cesta @cantidades-y-precios @canasta @ponderado-con-cantidades @precios-y-cantidades-base @p0-q0-p1-q1 @sum-p1-q0-entre-sum-p0-q0 @cesta-de-la-compra
#ERRORES POSIBLES: los indices deben tener el mismo producto y compartir el periodo intermedio; si te dan I_c/b y quieres I_b/c: inversion
#(requisitos: nada: se rellenan los numeros)
I_ab <- 10; I_cb <- 0.75                                         # <- I_a/b e I_c/b en tanto por uno (1000% = 10 ; 75% = 0.75)
I_ab / I_cb                                                      # I_a/c = I_a/b / I_c/b
trunc4(I_ab / I_cb)
# generico: I_a/c = I_a/b / I_c/b  (misma base b en ambos)  |  I_a/c = I_a/b * I_b/c (cadena)

###&Variaciones porcentuales----
#@variaciones-porcentuales @variaciones @porcentuales @numeros-variaciones @variaciones-numeros @numeros-porcentuales @porcentuales-numeros @indice-variaciones @variaciones-indice @indice-porcentuales @porcentuales-indice @simples-variaciones @variaciones-simples @simples-porcentuales @porcentuales-simples @variacion-anual @crecimiento-medio @tasa-media @tasa-geometrica @variacion-acumulada @diff @incrementos @incremento @aumento-relativo @tasa-de-variacion-interanual @variacion-de-un-ano-a-otro @variacion-de-un-periodo-al-anterior @crecimiento-de-un-periodo-a-otro @tasa-media-acumulativa @variacion-respecto-al-primer-periodo @tasa-anual @interanual @crecimiento-porcentual-anual @porcentaje-que-ha-crecido @cuanto-crece-cada-ano @evolucion-porcentual
#ERRORES POSIBLES: la variacion de cada periodo es respecto al ANTERIOR (no a la base); el primero no tiene
#(requisitos: nada: se rellenan los numeros)
I_ser <- c(100, 105, 112, 120, 131, 140)                         # <- serie de indices
100 * diff(I_ser) / head(I_ser, -1)                              # tasa de variacion anual en %
100 * (I_ser / I_ser[1] - 1)                                     # variacion acumulada respecto al primer periodo
(I_ser[length(I_ser)] / I_ser[1])^(1 / (length(I_ser) - 1)) - 1  # tasa media geometrica por periodo (tanto por uno)

###&Indices de varios productos (Laspeyres y Paasche)----
#@indices-de-varios-productos @varios-productos @indices-de-varios @varios @productos @indice-de-varios-productos @numeros-indices @indices-numeros @simples-indices @indices-complejos @varios-bienes @numeros-varios @varios-numeros @numeros-productos @productos-numeros @indice-varios @varios-indice @indice-productos @productos-indice @simples-varios @varios-simples @simples-productos @productos-simples
#ERRORES POSIBLES: p0, q0 en el año base y p1, q1 en el año actual; mismo orden de productos; Laspeyres pondera con cantidades base, Paasche con las actuales
#(requisitos: nada: se rellenan los numeros)
p0 <- c(2, 5, 10); q0 <- c(100, 40, 20); p1 <- c(3, 6, 11); q1 <- c(90, 50, 25)    # <- precios y cantidades
Laspeyres <- sum(p1 * q0) / sum(p0 * q0); Paasche <- sum(p1 * q1) / sum(p0 * q1)
c(Laspeyres = Laspeyres, Paasche = Paasche, Fisher = sqrt(Laspeyres * Paasche))
c(valor = sum(p1 * q1) / sum(p0 * q0))                           # indice de valor

##&Deflacion (valor real y nominal)----
#@deflacion @como-elegir-deflacion @que-bloque-de-deflacion-uso @tema-3-deflacion @deflactor @euros-constantes @euros-corrientes @ipc @precios-constantes @indice-de-precios-al-consumo @valor-real-y-nominal @valor-real-o-nominal @valor-real-y-valor-nominal @valor-nominal-y-real
#   FORMAS DE CALCULARLO (justo debajo, en este orden): A) Valor REAL en el ano MAS TEMPRANO (dividir) | B) Valor en el ano MAS TARDIO (multiplicar) | C) Te dan el IPC al reves (invertirlo) | D) Salario nominal sube x% y precios suben y% | E) Serie de varios anos (pasar a euros de un ano) | F) Dos indices encadenados (ano intermedio) | G) Inflacion y poder adquisitivo
#   COMO ELEGIR (LEE ESTO PRIMERO): llama "ano TEMPRANO" al ano base t0 y "ano TARDIO" al ano posterior t. El IPC I_t/t0 casi siempre es > 1 (t tardio respecto a t0 temprano).
#   - Te dan una cantidad del ano TARDIO y te piden su "valor real" en el ano TEMPRANO (en euros/pesetas del ano base)  ->  A) DIVIDIR entre el IPC.   (ej.: IPC 1998 respecto a 1990 = 135%, 1000 pesetas de 1998 -> valor real en 1990)
#   - Te dan una cantidad del ano TEMPRANO y te piden cuanto es en el ano TARDIO ("valor en 1998", "cuanto costaria despues") ->  B) MULTIPLICAR por el IPC.   (ej.: 1000 pesetas de 1990 -> valor en 1998)
#   - El IPC te lo dan al reves (ano temprano respecto al tardio, p.ej. I_1990/2006 = 75%)  ->  C) calcula 1/IPC y despues usa A) o B).
#   - "El salario aumento un x% y el IPC/los precios un y%, cuanto ha aumentado REALMENTE"  ->  D).
#   - Tabla con varios anos e IPC por ano  ->  E).      - Tienes DOS indices (I_1990/1969 e I_2006/1990) y el dato esta en un ano intermedio  ->  F).

###&TEORIA DEFLACION----
#@teoria-deflacion @teoria-deflacion-deflacion @deflacion-teoria-deflacion @deflacion-teoria @deflacion-deflacion
#Valor REAL en el periodo base t0 (ano TEMPRANO) = valor NOMINAL del periodo t (ano TARDIO) / I_t/t0   (con I en tanto por uno: 135% = 1.35).
#Valor NOMINAL en t (ano TARDIO) = valor real en t0 (ano TEMPRANO) * I_t/t0.  Hay que usar el indice del periodo t RESPECTO a la base t0 (si te dan el contrario, inviertelo).

###&A) Valor REAL en el ano MAS TEMPRANO (DIVIDIR entre el IPC): cantidad del ano tardio llevada al ano base----
#@valor-real-en-el-ano-mas-temprano @valor-real-en-el-ano-base @valor-real-del-ano-base @valor-real @ano-tardio @ano-temprano @valor-real-en-el-primer-ano @valor-real-de-una-cantidad-posterior @valor-real-en-1990 @llevar-al-ano-base @a-precios-del-ano-base @euros-del-ano-base @pesetas-del-ano-base @valor-real-de-un-precio-actual @valor-real-a-partir-del-nominal @valor-deflactado @de-nominal-a-real @deflactar @dividir-entre-el-ipc @dividir-por-el-ipc @quitar-la-inflacion @cuanto-costaba-antes @ano-mas-temprano @mas-temprano-cantidad @ano-tardio-llevada @ano-mas @mas-temprano @temprano-cantidad @tardio-llevada @cantidad-del-ano @llevada-al-ano @real @temprano @cantidad @tardio @llevada @precio-real @actualizar-valor @valor-de-un-coche @deflacion-valor @valor-deflacion @deflacion-real @real-deflacion @deflacion-ano @ano-deflacion @euros-de-un-ano-en-euros-de-otro @que-valor-tenian-1000-euros @convertir-a-euros-de @euros-de-1990 @dividir-entre-el-indice @multiplicar-por-el-indice @precio-de-un-coche-en-euros-de-1969 @en-terminos-nominales @ajuste-por-ipc @euros-actuales @euros-de-hoy @1000-euros-de-1998
#ERRORES POSIBLES: indice en tanto por uno (dividir % entre 100: 135% = 1.35); el indice debe ser I_t/t0 = ano TARDIO (el del dato) respecto al ano TEMPRANO (al que lo llevas); si te lo dan al reves usa C)
#(requisitos: nada: se rellenan los numeros)
#del año más actual al más OG
valor_nominal <- 1000                                            # <- cantidad en el ano TARDIO (el ano del dato)
I_t_t0 <- 1.35                                                   # <- IPC del ano tardio respecto al temprano (135% = 1.35)
valor_nominal / I_t_t0                                           # VALOR REAL en el ano temprano (en euros/pesetas del ano base)
trunc4(valor_nominal / I_t_t0)

###&B) Valor en el ano MAS TARDIO (MULTIPLICAR por el IPC): cantidad del ano base llevada al ano posterior----
#@valor-en-el-ano-mas-tardio @valor-real-en-el-ano-mas-tardio @llevar-al-ano-posterior @euros-del-ano-posterior @valor-de-una-cantidad-antigua @valor-real-en-el-ano-1998 @valor-nominal @valor-en-1998 @valor-actualizado @valor-nominal-a-partir-del-real @precio-actualizado @multiplicar-por-el-ipc @cuanto-costaria-despues @cuanto-valdria-despues @de-real-a-nominal @ano-mas-tardio @mas-tardio-cantidad @ano-base-llevada @b-valor @mas-tardio @tardio-cantidad @base-llevada @ano-posterior @posterior @deflacion-b @b-deflacion
#ERRORES POSIBLES: igual que A): indice en tanto por uno y que sea I_t/t0 (ano tardio respecto al temprano); si la pregunta pide "valor real" de una cantidad ANTIGUA en el ano tardio, es esta (multiplicar)
#(requisitos: nada: se rellenan los numeros)
#del año más OG al más actual
valor_real <- 1000                                               # <- cantidad en el ano TEMPRANO (ano base)
I_t_t0 <- 1.35                                                   # <- IPC del ano tardio respecto al temprano (135% = 1.35)
valor_real * I_t_t0                                              # valor en el ano TARDIO (euros/pesetas del ano posterior)
trunc4(valor_real * I_t_t0)

###&C) Te dan el IPC al reves (ano temprano respecto al tardio): invertirlo antes de usar A) o B)----
#@ipc-al-reves @invertir-el-ipc @1-entre-el-ipc @indice-dado-al-reves @ipc-del-ano-temprano-respecto-al-tardio @indice-invertido @i-1990-respecto-a-2006 @inversion-del-indice @c-te-dan @reves-invertirlo-antes @c-te @reves-invertirlo @invertirlo-antes @dan-el-ipc @antes-de-usar @reves @invertirlo @antes @usar @c-ano @deflacion-c @c-deflacion @deflacion-te @te-deflacion @deflacion-dan @dan-deflacion
#ERRORES POSIBLES: I_a/b = 1 / I_b/a; si el enunciado dice I_1990/2006 = 75% el que necesitas (2006 respecto a 1990) es 1/0.75
#(requisitos: nada: se rellenan los numeros)
I_dado <- 0.75                                                   # <- IPC que te dan (75% = 0.75) pero al reves
I_t_t0 <- 1 / I_dado; I_t_t0                                     # IPC bueno: ano tardio respecto al temprano; ahora usa A) (dividir) o B) (multiplicar)

###&D) Salario nominal sube x% y los precios suben y%: cuanto ha cambiado el salario REAL----
#@salario-real @salario-nominal @cuanto-ha-aumentado-realmente-el-salario @el-salario-ha-aumentado-un-50 @salario-aumenta-y-precios-aumentan @precios-se-duplican @el-ipc-se-ha-duplicado @perdida-de-poder-adquisitivo-del-salario @en-terminos-reales @d-salario-nominal @salario-nominal-sube @nominal-sube-x @d-salario @nominal-sube @sube-x @precios-suben @cuanto-ha @ha-cambiado @suben-y-cuanto @cambiado-el-salario @salario @sube @precios @suben @cuanto @cambiado @subida-del-salario-real @salario-real-disminuye @salario-real-aumenta @precio-nominal @a-precios-constantes @precios-corrientes @deflacion-d @d-deflacion @deflacion-salario @salario-deflacion @deflacion-nominal @nominal-deflacion @cuanto-vale-hoy @cuanto-valia-entonces @salario-en-terminos-reales
#ERRORES POSIBLES: el salario real cambia como (1+g_nominal)/(1+inflacion) - 1; precios "se duplican" = inflacion 1.00 (+100%)
#(requisitos: nada: se rellenan los numeros)
g_nom <- 0.50; inflacion <- 1.00                                 # <- salario +50 %, precios +100 % (IPC x2)
sal_real <- (1 + g_nom) / (1 + inflacion) * 100; sal_real        # sobre 100 de salario inicial: 75
(1 + g_nom) / (1 + inflacion) - 1                                # variacion real (-25 %)

###&E) Serie de varios anos con su IPC: pasar toda la serie a euros constantes de un ano----
#@pasar-la-serie-a-euros-constantes @euros-constantes-de-un-ano @varios-anos-con-ipc @serie-de-ipc @deflactar-una-serie @serie-deflactada @valores-reales-de-la-serie @cambiar-la-base-del-ipc @su-ipc-pasar @ipc-pasar-toda @e-serie @varios-anos @su-ipc @ipc-pasar @pasar-toda @serie-de-varios @anos-con-su @toda-la-serie @serie-a-euros @anos @pasar @toda @euros @constantes @deflacion-e @e-deflacion @deflacion-serie @serie-deflacion @deflacion-varios @varios-deflacion
#ERRORES POSIBLES: el IPC debe ser respecto al año al que quieres llevar los valores (la serie IPC vale 1 en ese año)
#(requisitos: nada: se rellenan los numeros)
anios_d <- 2018:2022
nominal <- c(1000, 1050, 1120, 1250, 1400)                       # <- valores nominales (euros corrientes)
IPC <- c(100, 102, 103, 110, 120) / 100                          # <- IPC con base en el primer año (1 = 100)
real <- nominal / IPC; names(real) <- anios_d; real              # valores en euros constantes del primer año
cbind(anio = anios_d, nominal, IPC, real)
IPC_nueva <- IPC / IPC[anios_d == 2022]                          # llevar a euros de 2022: cambiar la base
nominal / IPC_nueva

###&F) Dos indices encadenados (ano intermedio): valor real en el ano mas temprano de una compra en el ano mas tardio----
#@valor-real-en-1969 @dos-ipc @multiplicar-los-indices @ipc-de-dos-periodos @cuanto-le-habria-costado-a-mi-padre @coche-de-24000-euros @encadenar-ipc @indice-intermedio @i-1990-1969-y-i-2006-1990 @coche @encadenamiento-de-ipc @compre-un-coche @f-dos-indices @dos-indices-encadenados @indices-encadenados-valor @encadenados-valor-real @f-dos @dos-indices @indices-encadenados @encadenados-valor @encadenados @compra @multiplicar-indices @dividir-indices @encadenar-indices @composicion-de-indices @deflacion-f @f-deflacion @deflacion-dos @dos-deflacion @deflacion-indices @indices-deflacion
#ERRORES POSIBLES: I_tardio/temprano = I_tardio/medio * I_medio/temprano (los subindices se "simplifican"); si te dan alguno al reves, invierte con C) antes de multiplicar
#(requisitos: nada: se rellenan los numeros)
precio_tardio <- 24000                                           # <- precio en el ano MAS TARDIO (ej.: 24000 euros en 2006)
I_tardio_medio <- 1 / 0.75                                       # <- ej.: I_2006/1990 (si te dan I_1990/2006 = 75% hay que invertirlo)
I_medio_temprano <- 10                                           # <- ej.: I_1990/1969 = 1000% = 10
I_tardio_temprano <- I_tardio_medio * I_medio_temprano; I_tardio_temprano   # I_2006/1969
precio_tardio / I_tardio_temprano                                # VALOR REAL en el ano mas temprano (ej.: euros de 1969): dividir
trunc4(precio_tardio / I_tardio_temprano)

###&G) Inflacion y poder adquisitivo (necesita la serie de E)----
#@poder-adquisitivo @inflacion @inflacion-anual @tasa-de-inflacion @poder-de-compra @capacidad-de-compra @perdida-de-capacidad-adquisitiva @g-inflacion-y-poder-adquisitivo @g-inflacion @inflacion-y-poder @poder @adquisitivo @perdida-de-poder-adquisitivo @ganancia-de-poder-adquisitivo @ajustar-por-inflacion @deflacion-g @g-deflacion @deflacion-inflacion @inflacion-deflacion @deflacion-poder @poder-deflacion
#ERRORES POSIBLES: poder adquisitivo = 1 / IPC (lo que se compra con 1 € respecto a la base)
#(requisitos: ejecuta antes E) (IPC, anios_d))
100 * diff(IPC) / head(IPC, -1)                                  # inflacion anual en %
1 / IPC                                                          # poder adquisitivo del euro

##&TODO de una vez (Tema 3)----
#@todo-de-una-vez-serie @resolver-todo @hace-todo @todo-serie @todo-tema3 @todo-descomposicion @todo-el-tema-3 @estudio-detallado @estudio-completo @ine @epa @paro @resumen-serie
#   FORMAS DE CALCULARLO (justo debajo, en este orden): Multiplicativa (hipotesis = "M") | Aditiva (hipotesis = "A") | Estudio detallado tipo INE (todos los apartados + graficos) | Prediccion de un periodo con el TODO

###&TEORIA TODO TEMA 3----
#@teoria-todo-tema-3 @teoria-todo-tema @teoria-todo-tema-3-todo-de-una-vez @teoria-todo @teoria-vez @todo-tema-3 @todo-de-una-vez-teoria-todo-tema-3 @todo-tema @tema-3 @todo-teoria @tema-todo @tema @vez-teoria @vez-tema @tema-vez
#Cambia solo 'hipotesis' ("M" multiplicativa, "A" aditiva), 'orden_mm' (NA = la frecuencia) y 'pred_anio'/'pred_est'. Deja todos los resultados en variables para copiar lo que pidan:
#  tend (TC) | est_ale | est_sin (indices sin corregir) | est_cor (indices corregidos) | alea | desest | a_r, b_r (recta) | tend_real (T) | ciclo | pred

###&Multiplicativa (hipotesis = "M") y aditiva (hipotesis = "A")----
#@multiplicativa-y-aditiva @todo-multiplicativa @todo-aditiva @vez-multiplicativa @multiplicativa-vez @vez-aditiva @aditiva-vez
#ERRORES POSIBLES: hipotesis debe ser exactamente "M" o "A"; la serie debe tener al menos 2 años completos y frecuencia mayor que 1; las medias moviles dejan NA en los extremos
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4 (CASO T6 no vale: aqui hay que tener los datos))
hipotesis <- "M"                                                 # <- "M" multiplicativa (por defecto) o "A" aditiva
orden_mm <- NA                                                   # <- orden de la media movil (NA = la frecuencia)
pred_anio <- 1985; pred_est <- 2                                 # <- periodo a predecir
tod3 <- function(uk, hipotesis = "M", orden_mm = NA, pred_anio = NA, pred_est = NA) {
  f <- frequency(uk); ini <- start(uk); n <- length(uk); k <- if (is.na(orden_mm)) f else orden_mm
  pesos <- if (k %% 2 == 1) rep(1, k) / k else c(.5, rep(1, k - 1), .5) / k
  tend <- stats::filter(uk, pesos)                                # TC
  est_ale <- if (hipotesis == "M") uk / tend else uk - tend       # E*A  o  E+A
  est_sin <- tapply(as.numeric(est_ale), as.numeric(cycle(est_ale)), mean, na.rm = TRUE)     # indices sin corregir
  est_cor <- if (hipotesis == "M") est_sin / mean(est_sin) else est_sin - mean(est_sin)      # corregidos
  Eserie <- as.numeric(est_cor[as.numeric(cycle(uk))])
  alea <- if (hipotesis == "M") est_ale / Eserie else est_ale - Eserie
  desest <- if (hipotesis == "M") uk / Eserie else uk - Eserie
  tt <- seq_along(uk); mod <- lm(desest ~ tt)
  a_r <- unname(coef(mod)[1]); b_r <- unname(coef(mod)[2])
  tend_real <- ts(predict(mod), start = ini, frequency = f)
  ciclo <- if (hipotesis == "M") tend / tend_real else tend - tend_real
  pred <- NA
  if (!is.na(pred_anio)) { t_p <- (pred_anio - ini[1]) * f + (pred_est - ini[2]) + 1
    pred <- if (hipotesis == "M") (a_r + b_r * t_p) * est_cor[pred_est] else (a_r + b_r * t_p) + est_cor[pred_est] }
  list(tend = tend, est_ale = est_ale, est_sin = est_sin, est_cor = est_cor, alea = alea, desest = desest,
       a_r = a_r, b_r = b_r, tend_real = tend_real, ciclo = ciclo, pred = unname(pred), mod = mod)
}
res3 <- tod3(uk, hipotesis, orden_mm, pred_anio, pred_est)
tabla_est(res3$tend)                                            # tendencia TC
tabla_est(res3$est_ale)                                         # E*A (o E+A)
res3$est_sin; sum(res3$est_sin)                                  # indices sin corregir y su suma
res3$est_cor; sum(res3$est_cor)                                  # indices corregidos y su suma (k o 0)
tabla_est(res3$alea)                                            # componente aleatorio
tabla_est(res3$desest)                                          # serie desestacionalizada
c(a = res3$a_r, b = res3$b_r)                                    # recta  T = a + b*t
tabla_est(res3$tend_real)                                       # tendencia real (puntos de la recta)
tabla_est(res3$ciclo)                                           # componente ciclico
res3$pred                                                        # prediccion del periodo pedido
trunc4(res3$est_cor); trunc4(c(res3$a_r, res3$b_r)); trunc4(res3$pred)

###&Estudio detallado tipo INE (todos los apartados + graficos)----
#@estudio-detallado-tipo-ine @estudio-detallado-tipo @detallado-tipo-ine @detallado-tipo @tipo-ine @estudio @detallado @tipo @estudio-detallado-de-la-serie @estudio-de-la-serie-del-ine @serie-del-ine @datos-del-ine @todo-estudio @estudio-todo @todo-detallado @detallado-todo @todo-tipo @tipo-todo @vez-estudio @estudio-vez @vez-detallado @detallado-vez @vez-tipo @tipo-vez @estudio-de-una-serie-temporal
#ERRORES POSIBLES: la serie debe tener datos completos (sin NA en medio); si el enunciado da los datos en miles/porcentaje, no cambies la unidad; hay que escribir la hipotesis que se justifica
#(requisitos: ejecuta antes el CASO T1, T2, T3 o T4 y el bloque anterior (tod3))
#Estudio completo que suele pedir un enunciado del tipo "estudia la serie (paro EPA, IPC, ventas...)": 1) frecuencia y grafico 2) tendencia 3) indices 4) desestacionalizada 5) recta 6) ciclo 7) prediccion
hip <- "M"                                                       # <- "M" o "A" (si la amplitud de la estacionalidad crece con el nivel -> M)
r <- tod3(uk, hip, NA, NA, NA)
par(mfrow = c(2, 2))
plot(uk, main = "Serie original"); lines(r$tend, col = 2, lwd = 2)
barplot(r$est_cor, main = "Indices estacionales corregidos", names.arg = if (exists("nombres_est") && length(nombres_est) == frequency(uk)) nombres_est else NULL, las = 2); abline(h = if (hip == "M") 1 else 0, col = 2)
plot(r$desest, main = "Desestacionalizada y tendencia real"); lines(r$tend_real, col = 2, lwd = 2)
plot(r$alea, main = "Componente aleatorio"); abline(h = if (hip == "M") 1 else 0, col = 2)
par(mfrow = c(1, 1))
cat("Frecuencia:", frequency(uk), "| inicio:", start(uk), "| fin:", end(uk), "| n =", length(uk), "\n")
cat("Recta de la desestacionalizada: T =", sprintf("%.4f", trunc4(r$a_r)), if (r$b_r < 0) "-" else "+", sprintf("%.4f", abs(trunc4(r$b_r))), "* t   (", if (r$b_r > 0) "tendencia CRECIENTE" else "tendencia DECRECIENTE", ")\n")
cat("Estacion mas alta:", which.max(r$est_cor), "| mas baja:", which.min(r$est_cor), "\n")
# ciclo: autocorrelacion con k = frecuencia y multiplos
sapply(frequency(uk) * 1:2, function(k) cor(head(as.numeric(uk), -k), tail(as.numeric(uk), -k)))

###&Prediccion de un periodo con el TODO----
#@prediccion-de-un-periodo-con-el-todo @prediccion-de-un-periodo @todo-prediccion @prediccion-todo @todo-periodo @periodo-todo @todo-todo @prediccion-de-todo-un-ano @prediccion-estacional @prediccion-multiplicativa @prediccion-aditiva @vez-todo @todo-vez @vez-prediccion @prediccion-vez @vez-periodo @periodo-vez @estimar-el-valor-de-un-periodo @calcular-t-del-periodo @prediccion-con-los-indices-y-la-recta @valor-esperado-en-el-periodo @intervalo-de-confianza-de-la-prediccion
#ERRORES POSIBLES: ninguno nuevo (ver prediccion)
#(requisitos: ejecuta antes el bloque Multiplicativa/aditiva de este apartado (tod3))
tod3(uk, "M", NA, 1985, 3)$pred                                  # prediccion multiplicativa de 1985, estacion 3
tod3(uk, "A", NA, 1985, 3)$pred                                  # prediccion aditiva

#&Tema 1 Teoria ----
#>> =====================================================================================================
#>> TEMA 1 - TEORIA (SOLO TEXTO, NADA SE EJECUTA): definiciones, interpretaciones y preguntas tipicas de razonamiento / verdadero-falso
#>> COMO BUSCAR: Cmd+F con  @palabra  (p.ej. @simetrica, @asimetria, @robusta, @anomalo, @cv, @tipos-de-variable)  o con  /#&  para ver SOLO los titulos.
#>>   Cada titulo ## empieza por un numero (1.1, 1.2 ...). Las formulas "a papel" estan en  #&Tema 1 Formulas  (al final del archivo).
#>>   Las respuestas rapidas de verdadero/falso estan en 1.14 y 1.15.
#>> CONVENIO DEL CURSO: sigma^2 (varianza) divide entre n ; s^2 (CUASIvarianza) divide entre n-1 ; "ECM/MSE" divide entre n (con fi).

##& 1.1 Conceptos basicos: poblacion, individuo, muestra, caracter, modalidades, parametro, estadistico ----
#@teoria-conceptos-basicos @poblacion @poblacion-de-interes @individuo @individuos @unidad-estadistica @muestra @muestreo @caracter @variable-estadistica @modalidad @modalidades @tamano-de-la-poblacion @tamano-de-la-muestra @parametro @estadistico @estadistica-descriptiva @estadistica-inferencial @dato @observacion @definiciones @vocabulario @que-es-una-muestra @que-es-la-poblacion
# POBLACION (de interes): conjunto de TODOS los individuos sobre los que se quiere informacion. Su tamano es N.
# INDIVIDUO (o unidad estadistica): cada elemento de la poblacion (una persona, una pieza, un coche, un dia...).
# MUESTRA: subconjunto de la poblacion que realmente se observa (tamano n). Se usa cuando no se puede medir a toda la poblacion.
# CARACTER (variable estadistica): la propiedad que se observa en cada individuo (altura, color de ojos, numero de hijos...).
# MODALIDADES: las distintas situaciones posibles del caracter. Cada individuo pertenece a UNA y SOLO UNA modalidad.
# DATO / OBSERVACION: el valor del caracter en un individuo concreto.
# PARAMETRO: numero que describe a la POBLACION (mu, sigma^2, sigma). ESTADISTICO: numero calculado con la MUESTRA (x barra, s^2, s_n^2).
# ESTADISTICA DESCRIPTIVA: resume y describe los datos que tenemos (tablas, graficos, medidas). INFERENCIAL: extrapola de la muestra a la poblacion.
# La media muestral x barra estima a mu. El mejor estimador de la varianza poblacional es la CUASIvarianza s^2 (divide entre n-1), no la varianza muestral s_n^2.
# Si te piden "identifica poblacion, individuos y caracter": poblacion = todos los individuos de interes; individuo = cada unidad; caracter = lo que se mide; muestra = los que se han medido.

##& 1.2 Tipos de variable y que se puede calcular con cada una ----
#@teoria-tipos-de-variable @tipos-de-variable @tipo-de-variable @tipo-de-caracter @cualitativo @cualitativa @cuantitativo @cuantitativa @nominal @ordinal @discreto @discreta @continuo @continua @atributo @escala-de-medida @cualitativo-nominal @cualitativo-ordinal @cuantitativo-discreto @cuantitativo-continuo @es-cualitativa-o-cuantitativa @que-se-puede-calcular @identificar-el-tipo
# CUALITATIVO (modalidades NO numericas):
#     - NOMINAL: sin orden natural (color, nacionalidad, sexo).            -> frecuencias, MODA, barras/sectores. NO hay media ni mediana.
#     - ORDINAL: con orden natural (nota: suspenso<aprobado<notable; satisfaccion). -> ademas MEDIANA y cuantiles (hay orden). NO hay media.
# CUANTITATIVO (valores numericos, tiene sentido sumar y hacer medias):
#     - DISCRETO: toma valores aislados, normalmente contados (numero de hijos, numero de piezas defectuosas). Tabla por valores xi. Graficos: barras.
#     - CONTINUO: puede tomar cualquier valor de un intervalo (altura, peso, tiempo, temperatura). Tabla por INTERVALOS. Grafico: histograma.
# Una variable discreta con MUCHOS valores distintos se agrupa en intervalos como si fuera continua.
# Resumen de que se calcula:  nominal: moda | ordinal: moda, mediana, cuantiles | cuantitativa: moda, mediana, cuantiles, media, varianza, momentos, asimetria, curtosis, cv.
# Trampa tipica: codigos numericos (1=hombre, 2=mujer; codigo postal) son CUALITATIVOS aunque sean numeros: no tiene sentido hacer su media.

##& 1.3 Frecuencias: absoluta, relativa, acumuladas y sus propiedades ----
#@teoria-frecuencias @frecuencias @frecuencia-absoluta @frecuencia-relativa @frecuencia-absoluta-acumulada @frecuencia-relativa-acumulada @ni @fi @acumuladas @acumulada @porcentaje @proporcion @tabla-de-frecuencias @distribucion-de-frecuencias @propiedades-de-las-frecuencias @suma-de-frecuencias @frecuencias-con-n-desconocido
# ni  (absoluta)  = numero de individuos con la modalidad xi.          Suma de todos los ni = n  (tamano de la muestra).
# fi  (relativa)  = ni/n  (tanto por uno).                              0 <= fi <= 1 ;  suma de todos los fi = 1 ;  porcentaje = 100*fi.
# Ni  (abs. acumulada) = n1+...+ni  = nº de individuos con valor <= xi.   No decrece ; el ultimo Nk = n.
# Fi  (rel. acumulada) = f1+...+fi  = Ni/n.                               No decrece ; el ultimo Fk = 1.
# fi y Fi se pueden leer como probabilidades empiricas: Fi = proporcion de datos <= xi.
# Si te dan fi y NO te dan n: todo lo que dependa de proporciones (media, varianza, cuantiles, moda, asimetria, curtosis) se puede calcular; lo que dependa del conteo (ni, N, suma de xi) NO.
# Si te dan fi en % divide entre 100 antes de operar; los fi deben sumar 1.
# La frecuencia acumulada solo tiene sentido si las modalidades estan ORDENADAS (cuantitativa u ordinal), nunca en nominal.

##& 1.4 Intervalos: amplitud, marca de clase, densidad y altura del histograma ----
#@teoria-intervalos @intervalos @agrupar-en-intervalos @amplitud @amplitud-del-intervalo @marca-de-clase @limites @limite-inferior @limite-superior @extremos @intervalos-semiabiertos @intervalo-abierto @intervalos-de-distinta-amplitud @densidad @altura-del-histograma @altura @hi @numero-de-intervalos @regla-de-sturges @intervalos-abiertos-extremos
# Intervalo i-esimo: (L(i-1), L(i)]  semiabierto por la izquierda -> cada dato cae en UN solo intervalo.
# AMPLITUD ai = L(i) - L(i-1).   MARCA DE CLASE xi = (L(i-1) + L(i))/2  (se usa como valor representativo del intervalo: la media de datos agrupados es APROXIMADA).
# Intervalos extremos abiertos (p.ej. "mas de 60"): se consideran de la misma amplitud que los intervalos adyacentes.
# DENSIDAD / ALTURA del histograma: hi = ni/ai  (o fi/ai).  Las AREAS de las barras (hi*ai = ni) son proporcionales a las frecuencias, NO las alturas.
#     Si todos los intervalos tienen la MISMA amplitud, la altura es proporcional a ni y se puede dibujar directamente ni.
#     Si las amplitudes son DISTINTAS hay que usar hi = ni/ai; si no, el histograma engana.
# Numero de intervalos: no hay regla unica; se suele tomar entre 5 y 15 (orientacion: raiz de n, o regla de Sturges 1+log2(n)). Muchos -> ruido; pocos -> se pierde forma.
# Al agrupar se PIERDE informacion: media, varianza, cuantiles... son aproximaciones (se supone reparto uniforme dentro del intervalo y se usa la marca de clase).

##& 1.5 Representaciones graficas: cual usar y que muestra cada una ----
#@teoria-graficos @graficos @representaciones-graficas @diagrama-de-barras @diagrama-de-sectores @sectores @angulo-del-sector @histograma @poligono-de-frecuencias @ojiva @diagrama-acumulativo @funcion-de-distribucion-empirica @diagrama-de-caja @boxplot @caja-y-bigotes @que-grafico-usar @grafico-segun-tipo @tallo-y-hojas @forma-de-la-distribucion
# DIAGRAMA DE BARRAS: variable cualitativa o cuantitativa DISCRETA. Una barra por modalidad; la altura es la frecuencia.
# DIAGRAMA DE SECTORES: cualitativa (reparto del total). Angulo del sector i = 360 * fi.
# HISTOGRAMA: variable CONTINUA (o discreta agrupada). Barras pegadas; area proporcional a la frecuencia; altura hi = ni/ai.
# POLIGONO DE FRECUENCIAS: une los puntos medios (marcas de clase) de los techos del histograma.
# OJIVA / DIAGRAMA ACUMULATIVO: grafica de las frecuencias acumuladas (Ni o Fi); creciente de 0 a n (o a 1). Sirve para leer cuantiles y "% por debajo de x".
# DIAGRAMA DE CAJA (boxplot): cuantitativa. Caja de Q1 a Q3 con la mediana dentro, bigotes hasta el ultimo dato no atipico; puntos aislados = atipicos. Muestra posicion, dispersion, simetria y anomalos.
# Que se lee en un histograma: forma (simetrica / asimetrica a derecha o izquierda), numero de modas (unimodal, bimodal), dispersion y posibles huecos o datos aislados.
# Una cola larga a la DERECHA = asimetria positiva ; a la IZQUIERDA = negativa.

##& 1.6 Medidas de posicion central: media, mediana, moda (cuando usar cada una) ----
#@teoria-media-mediana-moda @medidas-de-posicion @medidas-de-posicion-central @tendencia-central @media-aritmetica @media-teoria @propiedades-de-la-media @media-ponderada @pesos @media-cuadratica @mediana-teoria @propiedades-de-la-mediana @moda-teoria @propiedades-de-la-moda @bimodal @multimodal @unimodal @cual-usar @cuando-usar-la-media @cuando-usar-la-mediana @cuando-usar-la-moda @media-de-intervalos
# MEDIA aritmetica mu: centro de gravedad de los datos. Usa TODOS los datos. Solo cuantitativas. Muy SENSIBLE a datos anomalos (poco robusta).
#     Propiedades: (1) la suma de las desviaciones respecto a la media es 0:  suma (xi - mu) ni = 0.
#                  (2) minimiza la suma de cuadrados: suma (xi - c)^2 ni es minima en c = mu.
#                  (3) lineal: media(aX + b) = a*media(X) + b.   (4) la media esta entre el minimo y el maximo.
#                  (5) con datos agrupados se calcula con las marcas de clase (aproximacion).
# MEDIA PONDERADA: suma(wi*xi)/suma(wi) con pesos wi (importancia de cada dato, p.ej. creditos de cada asignatura). Si los pesos son las frecuencias es la media normal.
# MEDIA CUADRATICA: raiz( suma(xi^2 ni)/n ).  Siempre media cuadratica >= |media|  porque  varianza = media de cuadrados - media^2 >= 0.
# MEDIANA Me: valor central con los datos ordenados (cuantil 0.5): deja el 50% por debajo y el 50% por encima. Cuantitativa u ordinal.
#     Es ROBUSTA (no le afectan los anomalos). Minimiza la suma de desviaciones en valor absoluto. Con n par, es la media de los dos centrales.
# MODA Mo: valor (o intervalo) con MAYOR frecuencia. Unica medida valida en cualitativa nominal. Puede no ser unica (bimodal, multimodal) o no existir (todas las frecuencias iguales).
#     En intervalos: intervalo modal = el de mayor ALTURA hi = ni/ai (no el de mayor ni si las amplitudes son distintas).
# CUANDO USAR: media -> datos cuantitativos sin anomalos y distribucion mas o menos simetrica; mediana -> distribucion asimetrica o con anomalos (sueldos, precios de viviendas); moda -> cualitativos, o para el valor mas tipico.
# Distribuciones asimetricas: media, mediana y moda NO coinciden; la media es la que mas se desplaza hacia la cola.

##& 1.7 Cuantiles: cuartiles, deciles, percentiles ----
#@teoria-cuantiles @cuantiles @cuantil @cuartiles @deciles @percentiles @cuartil @decil @percentil @q1 @q2 @q3 @p25 @p50 @p75 @d5 @posicion-relativa @por-debajo @por-encima @que-porcentaje-esta-por-debajo @cuantil-c @mediana-es-el-cuantil-05
# CUANTIL c (0<c<1): valor X(c) que deja una proporcion c de los datos POR DEBAJO y 1-c POR ENCIMA. Generaliza la mediana.
#     CUARTILES: Q1 = X(0.25), Q2 = X(0.50) = Mediana, Q3 = X(0.75)  -> dividen los datos en 4 partes iguales (25% cada una).
#     DECILES: D1..D9 (10 partes).   PERCENTILES: P1..P99 (100 partes).
#     Equivalencias: Q2 = Me = P50 = D5 ;  Q1 = P25 ;  Q3 = P75 ;  D1 = P10.
# "Un dato esta en el percentil 95" -> el 95% de los datos son menores o iguales y solo el 5% lo supera.
# Leer cuantiles en la ojiva: se entra por la frecuencia acumulada (c) y se lee x.
# Los cuantiles son ROBUSTOS (dependen de posiciones, no de los valores extremos).

##& 1.8 Medidas de dispersion: rango, IQR, desviacion media, varianza, desviacion tipica, cuasivarianza, CV ----
#@teoria-dispersion @dispersion @medidas-de-dispersion @variabilidad @rango @recorrido @rango-intercuartilico @iqr @ri @desviacion-media @varianza-teoria @desviacion-tipica @desviacion-estandar @cuasivarianza-teoria @varianza-poblacional @varianza-muestral-teoria @coeficiente-de-variacion @cv @cv-teoria @comparar-dispersiones @unidades-de-la-dispersion @propiedades-de-la-varianza @que-mide-la-dispersion
# Las medidas de dispersion miden cuanto se alejan los datos de su centro (o entre si). Una dispersion pequena -> la media representa bien a los datos.
# RANGO R = maximo - minimo.  (sensible a anomalos).   RANGO INTERCUARTILICO RI (IQR) = Q3 - Q1  (robusto; contiene el 50% central de los datos).
# VARIANZA sigma^2 = media de (xi - mu)^2 = (media de xi^2) - mu^2.   Siempre >= 0 ;  =0  si y solo si todos los datos son iguales.   Unidades: las de X AL CUADRADO.
# DESVIACION TIPICA sigma = raiz(varianza).  Mismas unidades que X.
# CUASIVARIANZA s^2 = suma (xi - x barra)^2 ni /(n-1) = n/(n-1) * s_n^2.   Es el estimador de la varianza POBLACIONAL cuando solo tienes una MUESTRA. Siempre es algo mayor que s_n^2.
#     En R:  var(x) y sd(x) son CUASI (n-1) ;  la varianza "del curso" (divide entre n) hay que calcularla con la funcion propia (varp / sdp).
# DESVIACION MEDIA DM = media de |xi - mu|  (respecto a la media)  o respecto a la mediana (DM_Me).  La DM respecto a la MEDIANA es la mas pequena de todas las DM (la mediana minimiza suma|xi-c|).
# COEFICIENTE DE VARIACION DE PEARSON  CV = sigma/|mu|  (se da en %).  ADIMENSIONAL -> sirve para COMPARAR la dispersion de variables con DISTINTAS UNIDADES o distinta media.
#     No esta definido si mu = 0 y no es fiable si mu esta cerca de 0.  CV bajo = datos homogeneos (media muy representativa); CV alto = muy dispersos.
# Para comparar dos variables con las mismas unidades y medias parecidas basta comparar sigma; si no, usar CV.
# Efecto de transformaciones: ver 1.13.

##& 1.9 Datos atipicos (anomalos): reglas del diagrama de caja, robustez e interpretacion ----
#@teoria-anomalos @atipicos @anomalos @valores-atipicos @valores-anomalos @outliers @outlier @dato-anomalo @dato-atipico @anomalo-leve @anomalo-fuerte @atipico-leve @atipico-extremo @limites-de-anomalos @1-5-iqr @3-iqr @bigotes @robustez @robusta @estadistica-robusta @medida-robusta @interpretar-anomalos @que-hacer-con-un-anomalo @como-afecta-un-anomalo @media-no-representativa
# Un VALOR ATIPICO (anomalo) es un dato que se aleja mucho del resto. Causas: error al recoger el dato, situaciones excepcionales (fraude), acontecimientos excepcionales (Black Friday).
# REGLA (diagrama de caja), con RI = Q3 - Q1:
#     ATIPICO LEVE:   x < Q1 - 1.5 RI   o   x > Q3 + 1.5 RI.
#     ATIPICO FUERTE (extremo): x < Q1 - 3 RI   o   x > Q3 + 3 RI.
# Una medida es ROBUSTA si apenas cambia en presencia de anomalos.
#     ROBUSTAS: mediana, cuartiles/cuantiles, rango intercuartilico, moda.
#     NO ROBUSTAS: media, varianza, desviacion tipica, rango, cv, asimetria, curtosis.
# Ejemplo del curso: con un dato 49 la media es 13.82 (no representativa); si era un error y en realidad era 4.9, la media pasa a 5.
# INTERPRETACION: si hay un anomalo FUERTE  -> la media y la desviacion tipica estan "tiradas" hacia el anomalo y no representan al grueso de los datos: usar mediana y RI,
#     revisar si es un error (corregir/quitar) o un dato real excepcional (analizar aparte). Un anomalo a la derecha sube la media por encima de la mediana (asimetria positiva aparente) y viceversa.
# Quitar un anomalo: baja la varianza (mucho si es fuerte), acerca media y mediana, reduce el CV; la mediana y los cuartiles casi no cambian.
# Un anomalo leve se revisa pero no necesariamente se descarta; un fuerte casi siempre merece explicacion.

##& 1.10 Tipificacion y comparacion de valores de distintas variables ----
#@teoria-tipificacion @tipificacion @tipificar @variable-tipificada @puntuacion-tipica @z @valor-z @estandarizar @estandarizacion @z-score @comparar-valores @comparar-resultados @posicion-en-la-distribucion @en-que-asignatura-va-mejor @tipificada-teoria
# TIPIFICAR: z = (x - mu)/sigma.  Dice a cuantas desviaciones tipicas esta x de la media.  z>0 por encima de la media, z<0 por debajo.
# Variable tipificada Z: media 0, varianza 1, desviacion 1, sin unidades.  (Sirve para quitar efecto de escala y origen.)
# Comparar un resultado en dos variables distintas (examen A y examen B): se comparan sus z, NO los valores brutos. El mayor z esta relativamente mejor.
# La tipificacion es una transformacion afin con a = 1/sigma > 0: NO cambia g1 ni g2 (la forma) ni el orden.
# Valores con |z| > 2 son poco habituales; |z| > 3 muy raros (en distribuciones con forma de campana).

##& 1.11 Momentos: respecto al origen y centrales ----
#@teoria-momentos @momentos @momentos-respecto-al-origen @momentos-centrales @a1 @a2 @a3 @a4 @m1 @m2 @m3 @m4 @mu2 @mu3 @mu4 @momento-de-orden-k @que-son-los-momentos @relacion-momentos-varianza
# Momento de orden k RESPECTO AL ORIGEN:  a_k = media de xi^k.      a1 = media.
# Momento CENTRAL de orden k:  m_k = media de (xi - mu)^k.            m1 = 0 siempre ;  m2 = varianza ;  m3 -> asimetria ;  m4 -> curtosis.
# Relacion util:  varianza = m2 = a2 - a1^2.
# Los momentos centrales de orden IMPAR miden asimetria (se compensan si la distribucion es simetrica -> m3 = 0 en simetricas). Los de orden PAR (2, 4) siempre >= 0.

##& 1.12 Forma: simetria, asimetria (Pearson, Fisher) y curtosis ----
#@teoria-forma @forma @medidas-de-forma @simetria @simetrica @distribucion-simetrica @si-es-simetrica @media-igual-a-mediana @media-mediana-moda @asimetria @asimetria-positiva @asimetria-negativa @asimetria-a-la-derecha @asimetria-a-la-izquierda @sesgo @coeficiente-de-asimetria @pearson-asimetria @fisher-asimetria @g1-teoria @ap @curtosis-teoria @apuntamiento @leptocurtica-teoria @platicurtica-teoria @mesocurtica-teoria @g2-teoria @comparacion-con-la-normal @interpretar-asimetria
# SIMETRICA: la distribucion es "igual" a ambos lados de su centro. Entonces:
#     media = mediana  (y = moda si es unimodal) ;  AP = 0 ;  g1 = 0 ;  Q2 - Q1 = Q3 - Q2 (cuartiles equidistantes de la mediana) ;  el momento central impar m3 = 0 ;
#     los datos equidistantes de la mediana tienen la misma frecuencia.
#     CUIDADO: el reciproco es FALSO: g1 = 0 (o media = mediana) NO garantiza simetria (solo indica que no hay asimetria "neta").
# ASIMETRICA A LA DERECHA (positiva, cola larga a la derecha):   media > mediana > moda ;  AP > 0 ;  g1 > 0 ;  Q3 - Q2 > Q2 - Q1.
# ASIMETRICA A LA IZQUIERDA (negativa, cola larga a la izquierda): media < mediana < moda ;  AP < 0 ;  g1 < 0 ;  Q3 - Q2 < Q2 - Q1.
#     (la media es siempre la que mas se desplaza hacia la cola; la moda esta en el pico).
# COEFICIENTE DE ASIMETRIA DE PEARSON  AP = (mu - Mo)/sigma.      COEFICIENTE DE FISHER  g1 = m3/sigma^3.
#     Normal -> g1 = 0.  Ambos son adimensionales: se pueden comparar entre variables distintas.
# CURTOSIS (apuntamiento): compara lo afilada o aplastada que es la distribucion con la NORMAL de igual media y varianza.
#     g2 = m4/sigma^4 - 3  (el -3 hace que la normal tenga g2 = 0; sin el -3 la normal tendria 3).
#     g2 < 0 -> PLATICURTICA (mas aplastada que la normal, colas ligeras, datos repartidos) ;
#     g2 = 0 -> MESOCURTICA (como la normal) ;
#     g2 > 0 -> LEPTOCURTICA (mas apuntada, pico alto y colas pesadas).
# Los apuntes escriben g2 = mu4/sigma^4 pero comparan con "normal = 0": la formula que da 0 en la normal es mu4/sigma^4 - 3 (es la que usa el codigo de este archivo).
# Con anomalos: asimetria y curtosis se disparan (no robustas).
# Si dos variables tienen la misma forma de campana (simetricas, unimodales): media = mediana = moda de cada una; se comparan dispersion (sigma o CV) y curtosis (g2).

##& 1.13 Transformaciones afines Y = aX + b: que cambia y que no ----
#@teoria-transformaciones @transformaciones @transformacion-afin @transformacion-lineal @cambio-de-origen @cambio-de-escala @cambio-de-unidades @y-igual-a-x-mas-b @y-igual-a-ax @que-cambia-al-transformar @efecto-de-la-transformacion @propiedades-afines @ax-mas-b @centrar @escalar @que-no-cambia @unidades-distintas
# Y = aX + b   (b = cambio de ORIGEN / traslacion ; a = cambio de ESCALA / unidades).
#     media(Y) = a*mu + b     mediana(Y) = a*Me + b     moda(Y) = a*Mo + b     cuantiles: Y(c) = a*X(c) + b   (si a>0; si a<0 se invierte el orden: Q1 de Y viene de Q3 de X).
#     varianza(Y) = a^2 * varianza(X)      desviacion(Y) = |a| * sigma(X)      rango y RI se multiplican por |a|.
#     El origen b NO afecta a ninguna medida de DISPERSION (varianza, sigma, rango, RI, DM).
#     CV(Y) = |a| sigma / |a mu + b|: solo es igual al de X si b = 0 (el CV SI depende del origen, NO de la escala pura).
#     g1(Y) = g1(X) si a>0 ; g1(Y) = -g1(X) si a<0 (se invierte la cola).     g2(Y) = g2(X) siempre (la curtosis no cambia).
#     Variable tipificada = caso a = 1/sigma, b = -mu/sigma.
# Actualizar medidas al AGREGAR datos o juntar grupos: media global = suma(ni * media_i)/suma(ni) (media ponderada por tamanos);
#     varianza global = media de las varianzas (ponderada) + varianza de las medias (ponderada) = intra-grupos + inter-grupos. No se puede promediar sigma sin mas.
# Si a todos los datos se les suma una constante c: media + c, mediana + c, varianza igual. Si se multiplican por k: media*k, varianza*k^2.

##& 1.14 Respuestas rapidas de verdadero/falso y razonamiento (Tema 1) ----
#@teoria-vf-tema-1 @verdadero-o-falso @verdadero-falso @razonamiento @preguntas-de-teoria @preguntas-teoricas @razona @justifica @es-cierto-que @siempre @nunca @afirmaciones-tipicas @respuestas-rapidas @teoria-rapida @que-pasa-si
# Media = mediana = moda  <->  tipico de distribucion simetrica y unimodal (la implicacion inversa solo vale si ademas sabes que es simetrica).
# La varianza NUNCA es negativa. = 0 solo si todos los datos son iguales.
# La desviacion tipica tiene las unidades de la variable; el CV NO tiene unidades.
# La suma de las desviaciones respecto a la media es 0 ; respecto a otro valor c no (y la suma de cuadrados es minima en la media).
# La media es sensible a anomalos; la mediana NO. Si hay un anomalo grande, media y mediana se separan.
# media > mediana  sugiere asimetria positiva (cola derecha) ; media < mediana  sugiere asimetria negativa. (Es una pista, no una prueba.)
# Q1, Q2, Q3 dividen en 4 partes; entre Q1 y Q3 esta el 50% central ; P50 = mediana = Q2 ; el 25% esta por encima de Q3.
# Si todos los valores son distintos y n impar, la mediana es un dato de la muestra; con n par puede no serlo (media de los dos centrales).
# El rango depende solo de dos datos (min y max) -> no resume la variabilidad del interior.
# La cuasivarianza s^2 > varianza s_n^2 (siempre, si n finito); se acercan cuando n es grande.
# Multiplicar todos los datos por 2: media x2, sigma x2, varianza x4, CV igual, g1 y g2 iguales. Sumar 5: media +5, sigma igual, CV cambia.
# Cambiar de unidades (cm -> m) cambia media y sigma pero NO el CV, ni g1, ni g2.
# Cuantitativa continua -> histograma ; discreta -> barras ; cualitativa -> barras o sectores ; el diagrama de caja detecta atipicos.
# Histograma con intervalos de distinta amplitud: la altura es ni/ai (si se dibuja ni, el grafico engana).
# La frecuencia relativa de un intervalo es el AREA bajo el histograma (si se normaliza con hi = fi/ai).
# Con datos agrupados en intervalos media, varianza, mediana... son APROXIMADAS (marca de clase / interpolacion).
# En cualitativas nominales solo se puede dar la moda (y frecuencias); en ordinales tambien mediana y cuantiles.
# Platicurtica = g2<0 = achatada ; leptocurtica = g2>0 = apuntada con colas pesadas ; mesocurtica = g2 = 0.
# Si dos variables tienen igual media y distinta sigma: la de mayor sigma esta mas dispersa. Si tienen distinta media: compara el CV.

##& 1.15 Como responder una pregunta de razonamiento con los datos numericos dados ----
#@teoria-como-razonar-tema-1 @como-razonar @plantilla-de-respuesta @interpretar-resultados @interpretacion @interpretar @comentar-los-resultados @concluir @que-significa-el-resultado @comentario-de-resultados @dar-una-conclusion @estructura-de-la-respuesta
# 1) Dato conocido: media, mediana, moda -> compara las tres:  media > mediana > moda = cola derecha ; media < mediana < moda = cola izquierda ; las tres iguales = simetrica.
# 2) Dispersion: "la media representa bien si el CV es pequeno (por ejemplo < 15-25 %), mal si es grande". Menciona unidades al hablar de sigma.
# 3) Forma: g1 positivo/negativo/0 ; g2 positivo/negativo/0 (leptocurtica/platicurtica/mesocurtica). Di SIEMPRE "comparado con la normal".
# 4) Anomalos: calcula limites Q1-1.5RI, Q3+1.5RI (leves) y con 3RI (fuertes); di cuales hay, cuantos y su efecto en media y sigma.
# 5) Comparar dos variables: misma unidad -> sigma; distinta unidad o media muy distinta -> CV; valores individuales -> tipificadas z.
# 6) Pon el numero con sus unidades y una frase (p.ej. "la media es 5.2 horas, es decir, en promedio ...").
# 7) Si la pregunta es "justifica": enuncia la propiedad (p.ej. "la mediana es robusta") y aplicala al caso concreto.

#&Tema 2 Teoria ----
#>> =====================================================================================================
#>> TEMA 2 - TEORIA (SOLO TEXTO, NADA SE EJECUTA): distribuciones bidimensionales, dependencia, correlacion, regresion, modelos
#>> COMO BUSCAR: Cmd+F con  @palabra  (p.ej. @independientes, @incorreladas, @r, @r2, @extrapolar, @rectas-de-regresion) o con  /#&  para ver SOLO los titulos.
#>>   Los titulos ## empiezan por 2.1, 2.2 ...  Las formulas estan en  #&Tema 2 Formulas.  Respuestas rapidas V/F: 2.12 y 2.13.
#>> CONVENIO: s_n^2 / sigma^2 = varianza dividiendo entre n ; las rectas y el MSE del curso usan SIEMPRE varianza y covarianza dividiendo entre n.

##& 2.1 Variable bidimensional, tablas y nube de puntos ----
#@teoria-bidimensional @bidimensional @variable-bidimensional @distribucion-bidimensional @distribucion-conjunta @par-x-y @pares @nube-de-puntos @diagrama-de-dispersion @scatter @tabla-de-doble-entrada @tabla-de-contingencia @tabla-bidimensional @frecuencia-conjunta @nij @fij @tabla-simple-de-pares @representacion-bidimensional
# VARIABLE BIDIMENSIONAL (X,Y): se observan DOS caracteres en cada individuo. Cada individuo da un par (xi, yi).
# TABLA SIMPLE: lista de pares con su frecuencia ni.   TABLA DE DOBLE ENTRADA: filas = valores de X, columnas = valores de Y, celda = nij (frecuencia conjunta) ; fij = nij/N.
# NUBE DE PUNTOS (diagrama de dispersion): cada par es un punto; la frecuencia del par se puede indicar con el tamano del punto. Sirve para VER el tipo de relacion (lineal, curva, ninguna) ANTES de calcular.
# Interpretar la nube: puntos agrupados alrededor de una recta creciente -> relacion lineal directa ; decreciente -> inversa ; forma de curva -> modelo no lineal ; sin patron -> sin relacion.
# Tablas con intervalos: se usan marcas de clase en X y/o Y.

##& 2.2 Distribuciones marginales y condicionadas ----
#@teoria-marginales-condicionadas @marginales @distribucion-marginal @marginal-de-x @marginal-de-y @frecuencias-marginales @ni-punto @n-punto-j @condicionadas @distribucion-condicionada @condicionada @x-dado-y @y-dado-x @x-barra-condicionada @media-condicionada @varianza-condicionada @clase-de-x @sumar-filas @sumar-columnas
# MARGINAL: distribucion de UNA variable ignorando la otra. Se obtiene SUMANDO la tabla conjunta:  ni. = suma de la fila i (marginal de X) ;  n.j = suma de la columna j (marginal de Y) ;  N = suma ni. = suma n.j.
#     Con la marginal se calculan media, varianza, etc. de X (o de Y) con las formulas del Tema 1.
# CONDICIONADA X/yj: distribucion de X considerando SOLO los individuos con Y = yj (una COLUMNA de la tabla, reescalada):  f(i|j) = nij / n.j = fij / f.j.
#     Y/xi: solo los individuos con X = xi (una FILA):  f(j|i) = nij / ni. = fij / fi.
#     Cada condicionada es una distribucion unidimensional normal: suma 1, tiene su media (media condicionada), su varianza, etc.
# La media condicionada de Y en cada valor de X es lo que intenta aproximar la recta de regresion Y/X.

##& 2.3 Momentos mixtos y covarianza ----
#@teoria-momentos-mixtos-covarianza @momentos-mixtos @momentos-ordinarios @momentos-centrales-bidimensionales @a-r-s @m-r-s @m11 @m20 @m02 @covarianza @covarianza-teoria @cov @sxy @sigma-xy @interpretar-la-covarianza @signo-de-la-covarianza @incorreladas @incorrelacion @propiedades-de-la-covarianza
# Momentos ORDINARIOS (respecto al origen) a_rs = media de x^r y^s :  a10 = media de X ;  a01 = media de Y ;  a11 = media de x*y.
# Momentos CENTRALES m_rs = media de (x - x barra)^r (y - y barra)^s :  m20 = varianza de X ;  m02 = varianza de Y ;  m11 = COVARIANZA.
# COVARIANZA Cov(X,Y) = m11 = media de (xi-x barra)(yi-y barra) = media(x y) - x barra * y barra.
#     Signo: Cov > 0 -> relacion DIRECTA (si X sube, Y tiende a subir) ;  Cov < 0 -> INVERSA ;  Cov = 0 -> X e Y INCORRELADAS (no hay relacion LINEAL).
#     La covarianza tiene unidades (unidades de X por unidades de Y): su tamano no sirve para comparar -> se usa r.
# PROPIEDADES:  Cov(X,Y) = Cov(Y,X) ;  Cov(X,X) = Var(X) ;  Cov(aX+b, cY+d) = a c Cov(X,Y) ;  Cov(aX+bY, Z) = a Cov(X,Z) + b Cov(Y,Z) ;
#               Var(X+Y) = Var(X) + Var(Y) + 2 Cov(X,Y) ;  Var(X-Y) = Var(X) + Var(Y) - 2 Cov(X,Y).

##& 2.4 Independencia, incorrelacion y dependencia (funcional / estadistica) ----
#@teoria-independencia-dependencia @independencia @independientes @son-independientes @x-e-y-independientes @dependencia @dependencia-funcional @dependencia-estadistica @dependencia-total @independencia-y-correlacion @independientes-implica-incorreladas @incorreladas-no-implica-independientes @fij-igual-fi-por-fj @criterio-de-independencia @que-es-independencia @relacion-entre-variables @variables-relacionadas
# RELACION ENTRE DOS VARIABLES: tres casos
#   INDEPENDENCIA: una variable no da NINGUNA informacion sobre la otra.
#   DEPENDENCIA FUNCIONAL: el valor de una determina totalmente el de la otra. Y depende funcionalmente de X si para cada x hay un unico y (en la tabla: en cada FILA de X una unica casilla no nula). X depende funcionalmente de Y si en cada COLUMNA hay una unica casilla no nula.
#   DEPENDENCIA ESTADISTICA: caso intermedio: una variable da informacion sobre la otra, pero no la determina (estatura y peso).
# INDEPENDIENTES  <->  todas las condicionadas coinciden con la marginal  <->  fij = fi. * f.j  para TODAS las casillas (equivalente: nij = ni. n.j / N).
#     Basta UNA casilla donde no se cumpla fij = fi. f.j para que sean DEPENDIENTES. Si X es independiente de Y, Y es independiente de X.
# TEOREMAS:  independientes  =>  incorreladas (Cov = 0, r = 0)  y  Var(X+Y) = Var(X-Y) = Var(X) + Var(Y).
#     El RECIPROCO es FALSO: incorreladas NO implica independientes (puede haber relacion NO lineal con Cov = 0; el curso lo muestra con una tabla concreta).
#     Cov distinta de 0  =>  dependientes (no independientes).
# Si hay dependencia funcional puede NO ser lineal: r puede ser menor que 1 aunque Y = f(X) exacta (f no lineal).
# Tabla con una fila/columna de ceros o frecuencias proporcionales: revisar fij = fi. f.j para decidir.

##& 2.5 Modelizacion: variables dependientes e independientes, determinista y probabilistica ----
#@teoria-modelizacion @modelizacion @modelo @modelo-determinista @modelo-probabilistico @modelo-estadistico @variable-dependiente @variable-independiente @variable-explicada @variable-explicativa @variable-de-respuesta @variable-predictora @regresora @prediccion-modelo @que-es-un-modelo @aprendizaje @origen-de-los-modelos
# MODELIZAR: describir con una funcion matematica como una variable (la que queremos predecir) depende de otra u otras.
# VARIABLE DEPENDIENTE (explicada, de respuesta): la que se predice (Y).   VARIABLES INDEPENDIENTES (explicativas, predictoras, regresoras): las que se usan para predecir (X).
# Modelo DETERMINISTICO: relacion exacta (formula fisica).   Modelo PROBABILISTICO/ESTADISTICO: la relacion tiene un componente aleatorio; la mayoria en ciencias sociales y sanitarias.
# REGRESION: obtener la funcion (curva de regresion) que mejor se ajusta a la nube de puntos y sirve para PREDECIR Y a partir de X.
# CORRELACION: mide la fuerza de la relacion entre variables (para lineal, el coeficiente r).
# Hay que elegir el TIPO de modelo (lineal, parabolico, exponencial...) mirando la nube de puntos; el ajuste por minimos cuadrados da los parametros.

##& 2.6 Ajuste por minimos cuadrados: residuos, MSE, R2, varianza explicada ----
#@teoria-minimos-cuadrados @minimos-cuadrados @metodo-de-minimos-cuadrados @residuos @residuo @error @vector-de-residuos @mse @error-cuadratico-medio @ecm @r2-teoria @coeficiente-de-determinacion @bondad-del-ajuste @varianza-explicada @fraccion-de-variabilidad-explicada @r2-negativo @ajuste-perfecto @ajuste-bueno @cuando-un-modelo-es-bueno @mejor-modelo
# Curva de REGRESION: la funcion y = f(x) que mejor se ajusta a la nube. Ajuste por MINIMOS CUADRADOS: se eligen los parametros que MINIMIZAN el error cuadratico medio.
# RESIDUO  ei = yi - f(xi)  (dato menos prediccion).   MSE (error cuadratico medio) = media de ei^2 ponderada por las frecuencias = suma ei^2 fi.
#     MSE = 0 -> la curva pasa por todos los puntos (ajuste perfecto; posible dependencia funcional) ;  MSE pequeno -> buen ajuste ; MSE grande -> ajuste malo.
#     El MSE depende de las unidades de Y -> para comparar modelos de la MISMA Y se pueden comparar MSE; para saber si es "bueno" en general se usa R2.
# COEFICIENTE DE DETERMINACION  R2 = 1 - MSE / Var(Y).   Mide la fraccion de la variabilidad de Y que explica el modelo.
#     R2 = 1 ajuste perfecto ; R2 cerca de 1 (en torno a 0.8 o mas se considera aceptable) buen modelo ; R2 = 0 el modelo no explica nada (equivale a la recta horizontal Y = media).
#     R2 PUEDE SER NEGATIVO en modelos no lineales sin termino independiente: ajusta PEOR que la recta horizontal y = media. En la recta de regresion R2 = r^2 >= 0 siempre.
#     R2 <= 1 siempre.
# VARIANZA EXPLICADA  Vex = R2 * Var(Y).   Var(Y) = MSE + Vex  (varianza total = no explicada + explicada).  (En general Vex puede no ser positiva si R2<0.)
# Para comparar DOS MODELOS sobre los mismos datos: elegir el de MENOR MSE / MAYOR R2 (siempre calculados sobre la variable Y original, no sobre la linealizada).

##& 2.7 Rectas de regresion Y/X y X/Y: significado y propiedades ----
#@teoria-rectas-de-regresion @recta-de-regresion @rectas-de-regresion @recta-y-sobre-x @recta-x-sobre-y @regresion-y-sobre-x @regresion-x-sobre-y @ry-x @rx-y @centro-de-gravedad @punto-medio @pendiente-de-la-recta @b-y-b-prima @propiedades-de-la-recta @rectas-paralelas @rectas-perpendiculares @cual-recta-usar @predecir-y-a-partir-de-x @predecir-x-a-partir-de-y @propiedades-del-modelo-lineal @suma-de-residuos-cero
# RECTA Y SOBRE X (RY/X): Y = y barra + [Cov/Var(X)] (X - x barra).   Predice Y a partir de X (minimiza los errores VERTICALES). Pendiente b = Cov/Var(X).
# RECTA X SOBRE Y (RX/Y): X = x barra + [Cov/Var(Y)] (Y - y barra).   Predice X a partir de Y (minimiza los errores HORIZONTALES). Su coeficiente es b' = Cov/Var(Y) (X = x barra + b' (Y - y barra)) ; dibujada en el plano con Y en vertical su PENDIENTE es 1/b' = Var(Y)/Cov.
# Cual usar: la que tenga como VARIABLE A PREDECIR la que te piden (para estimar Y dado X -> RY/X; para estimar X dado Y -> RX/Y). NO se despeja una de otra: despejar x en RY/X NO da RX/Y (salvo r = +-1).
# PROPIEDADES:
#   - Ambas rectas pasan por el CENTRO DE GRAVEDAD G = (x barra, y barra). Por tanto, dos rectas PARALELAS no pueden ser rectas de regresion, y el punto donde se cortan es G.
#   - Las pendientes de ambas rectas tienen el mismo signo que la covarianza (Cov>0 -> crecientes ; Cov<0 -> decrecientes).
#   - Si Cov = 0 (incorreladas): Y = y barra (horizontal) y X = x barra (vertical) -> perpendiculares, r = 0.
#   - Si r = +-1 las dos rectas COINCIDEN (ajuste perfecto lineal).
#   - Cuanto mas se acerca |r| a 1, mas cerca estan las dos rectas ; cuanto mas cerca de 0, mas se abren (perpendiculares).
#   - Modelo lineal: la suma de residuos es 0 (media de ei = 0), suma ei*xi = 0, la media de las predicciones = y barra, Var(Y_estimada) = b^2 Var(X).
#   - Descomposicion:  Var(Y) = MSE + Var(Y_est) = MSE + b^2 Var(X)  ->  MSE = Var(Y) (1 - r^2).

##& 2.8 Coeficiente de correlacion lineal r: propiedades e interpretacion ----
#@teoria-correlacion @correlacion @coeficiente-de-correlacion @coeficiente-de-correlacion-lineal @correlacion-lineal @r @r-de-pearson @pearson @correlacion-directa @correlacion-inversa @correlacion-perfecta @propiedades-de-r @interpretar-r @r-cuadrado @r2-igual-b-por-b-prima @fuerte-o-debil @correlacion-no-es-causalidad @r-adimensional @que-mide-r @cuando-es-buena-la-recta
# r = Cov(X,Y) / (sigma_X sigma_Y).   Es ADIMENSIONAL (no depende de las unidades) y -1 <= r <= 1.
# INTERPRETACION:  0 < r <= 1 correlacion lineal DIRECTA ;  -1 <= r < 0 INVERSA ;  r = 0 sin relacion LINEAL (incorreladas) ;  |r| = 1 correlacion lineal PERFECTA (todos los puntos en una recta).
#     Cuanto mas cerca de +-1, mejor el ajuste lineal. (Orientativo: |r| > 0.8 fuerte, 0.5-0.8 moderada, < 0.3 debil; el criterio del curso es R2 = r^2 en torno a 0.8 o mas -> aceptable.)
#     r mide SOLO relacion LINEAL: r = 0 no significa que no haya relacion (puede ser cuadratica).  Correlacion NO implica causalidad.
# PROPIEDADES:  r^2 = b * b'  (r es la media geometrica de b y b', con el signo de la covarianza) ;  b = r sigma_Y / sigma_X ;  b' = r sigma_X / sigma_Y ;
#     MSE = Var(Y) (1 - r^2) ;  R2 = r^2 en la recta ;  1 - r^2 = parte NO explicada por la recta.
#     r no cambia al hacer transformaciones afines con a y c del mismo signo (cambia de signo si a y c tienen signos opuestos) ; no depende de las unidades.
#     r es el mismo para RY/X y RX/Y (es simetrico en X e Y).
# Comparacion de las dos rectas: RY/X es "mejor" que RX/Y si MSE(Y/X) <= MSE(X/Y)  <->  Var(Y) <= Var(X).  Como b*b' = r^2 <= 1, siempre |b| <= 1/|b'|: en el plano la recta Y/X es la MENOS inclinada y la X/Y la MAS inclinada (se juntan en G).

##& 2.9 Fiabilidad de una prediccion: interpolar, extrapolar y validez ----
#@teoria-prediccion-regresion @fiabilidad @fiabilidad-de-la-prediccion @es-fiable-la-prediccion @interpolar @interpolacion @extrapolar @extrapolacion @dentro-del-rango @fuera-del-rango @prediccion-fiable @validez-de-la-recta @cuando-fiarse @prediccion-con-la-recta @estimar @estimacion @sustituir-en-la-recta
# PREDECIR: sustituir el valor de X en la recta (o modelo). Se predice la media esperada de Y para ese X, no el valor exacto.
# La prediccion es FIABLE si: (1) |r| (R2) es alto, (2) el valor de X esta DENTRO del rango de los datos observados (INTERPOLACION), (3) el modelo elegido es adecuado a la nube de puntos.
# EXTRAPOLAR (X fuera del rango observado) es arriesgado: la relacion puede cambiar fuera de ese rango; con R2 bajo, la prediccion no es fiable aunque X este dentro.
# Si pides X a partir de Y usa RX/Y, NO despejes de RY/X.
# Un coeficiente b (pendiente) se interpreta: "por cada unidad que aumenta X, Y aumenta (disminuye si b<0) en media b unidades". El termino a es el valor de Y cuando X = 0 (solo tiene sentido si X = 0 es posible).

##& 2.10 Tipos de ajuste y linealizacion (parabolico, exponencial, potencial, hiperbolico, y = a b^x) ----
#@teoria-tipos-de-ajuste @tipos-de-ajuste @ajuste-lineal-teoria @ajuste-parabolico @ajuste-exponencial @ajuste-potencial @ajuste-hiperbolico @ajuste-a-b-x @linealizacion @linealizar @cambio-de-variable @transformar-para-linealizar @logaritmos @ln @que-modelo-elegir @que-ajuste-es-mejor @modelo-no-lineal @curva-de-regresion @eleccion-del-modelo
# TIPOS (el curso):  LINEAL y = a + b x ;  PARABOLICO y = a x^2 + b x + c ;  HIPERBOLICO y = 1/(a + b x) ;  EXPONENCIAL y = a e^(b x) ;  POTENCIAL y = a x^b ;  tambien y = a b^x.
# LINEALIZACION (convertir en una recta con un cambio de variable, ajustar con minimos cuadrados y deshacer el cambio):
#     Exponencial  y = a e^(bx)  ->  ln y = ln a + b x       (Y = ln y, A = ln a ;  a = e^A ;  datos (x, ln y)).
#     Potencial    y = a x^b     ->  ln y = ln a + b ln x    (datos (ln x, ln y)).
#     y = a b^x    ->  ln y = ln a + x ln b                  (datos (x, ln y) ; a = e^A ; b = e^B).
#     Hiperbolico  y = 1/(a + b x)  ->  1/y = a + b x        (datos (x, 1/y)).
#     Parabolico y = a x^2 + b x + c: NO se linealiza con un cambio de variable simple; se resuelve con el sistema de ecuaciones normales (regresion multiple con columnas 1, x, x^2).
# AVISO: al linealizar, el R2 o MSE de la recta (en la variable transformada) NO es el del modelo original. Para comparar modelos hay que calcular MSE y R2 con los y ORIGINALES: residuos yi - f(xi) con f ya deshecha.
# ELEGIR EL MEJOR MODELO: el de MENOR MSE / MAYOR R2 (con los y originales), ademas de que tenga sentido con la nube de puntos. Valores y<=0 impiden usar ln y.

##& 2.11 Regresion lineal multiple (forma matricial) ----
#@teoria-regresion-multiple @regresion-multiple @regresion-lineal-multiple @varias-variables-predictoras @y-igual-a0-mas-a1-x1 @ajuste-de-un-plano @plano-de-regresion @forma-matricial @matriz-de-diseno @ecuaciones-normales-multiples @beta-igual @predictor @que-es-regresion-multiple
# Modelo: y = a0 + a1 x1 + ... + ak xk  (varias variables predictoras).  Tambien se ajusta minimizando la suma de residuos al cuadrado.
# MATRICIAL:  X = matriz de diseno (primera columna de unos, luego una columna por variable) ;  Y = vector de respuestas ;  coeficientes  a = (X^T X)^(-1) X^T Y  (ecuaciones normales X^T X a = X^T Y).
# MSE = media de los residuos al cuadrado ;  R2 = 1 - MSE / Var(Y) (igual que antes).
# Ajustar un PLANO (dos variables X1, X2) es el caso k = 2.
# Con un solo predictor se recupera la recta simple (a = y barra - b x barra ; b = Cov/Var(X)).

##& 2.12 Respuestas rapidas de verdadero/falso (Tema 2): covarianza, r, independencia ----
#@teoria-vf-tema-2 @vf-tema-2 @verdadero-o-falso-bidimensional @razonamiento-tema-2 @razona-tema-2 @justifica-tema-2 @preguntas-teoricas-tema-2 @afirmaciones-tema-2
# Independientes => incorreladas (Cov = 0).  Incorreladas NO => independientes.
# Cov(X,Y) = 0  <=>  r = 0 <=> no hay relacion LINEAL (pero puede haber otra).
# |r| = 1  <=>  todos los puntos en una recta (las dos rectas coinciden) ; MSE = 0.
# r y la covarianza tienen siempre el MISMO signo ; las pendientes de RY/X y RX/Y tienen el signo de la covarianza.
# r no tiene unidades y no cambia si cambias de unidades (a, c > 0). Cov SI cambia con las unidades.
# -1 <= r <= 1 ; 0 <= r^2 <= 1 ; R2 = r^2 en la recta, R2 <= 1 siempre.
# Dos rectas de regresion se cortan siempre en (x barra, y barra). Dos rectas paralelas NO pueden ser las dos rectas de regresion (salvo ser la misma recta).
# Para predecir X de Y usa RX/Y (no despejes). Despejar solo da lo mismo si r^2 = 1.
# Si r = 0 las rectas son Y = y barra y X = x barra.
# Var(X+Y) = Var(X) + Var(Y) + 2 Cov ; si independientes (o incorreladas) = suma de varianzas.
# Fiabilidad de predecir: alta con R2 alto y X dentro del rango; extrapolar no es fiable.
# R2 puede ser negativo (modelos no lineales sin ordenada) ; R2 = 0 equivale a predecir siempre la media.
# El mejor modelo es el de menor MSE (mayor R2) calculado con los y originales.
# Marginal = suma de filas o columnas ; condicionada = una fila o columna dividida por su total.
# Si hay dependencia funcional de Y en X, en cada FILA hay una unica casilla no nula (un solo y por cada x).
# Con una tabla bidimensional, para ver independencia compara fij con fi. * f.j en TODAS las casillas (basta una distinta para que sean dependientes).
# La correlacion no prueba causalidad.

##& 2.13 Como razonar una pregunta de interpretacion (Tema 2) ----
#@teoria-como-razonar-tema-2 @plantilla-tema-2 @interpretar-resultados-bidimensionales @interpretar-la-recta @que-significa-b @que-significa-r @comentar-la-regresion @concluir-la-regresion @estructura-de-respuesta-tema-2
# 1) Mira el signo de r (o Cov): directa/inversa. 2) Mira |r| o R2: "R2 = 0.87 -> el modelo explica el 87 % de la variabilidad de Y".
# 3) Pendiente b: "por cada unidad mas de X, Y aumenta/disminuye b unidades (en media)".  4) Ordenada a: valor para X = 0 (si tiene sentido).
# 5) Prediccion: sustituye ; di si es interpolacion o extrapolacion ; si R2 es bajo, advierte que no es fiable.
# 6) Comparar modelos: mayor R2 / menor MSE con los y originales. 7) Independencia: "como fij = fi. f.j en todas las casillas, X e Y son independientes" (o "como en la casilla (i,j) no se cumple ..., son dependientes").
# 8) Dos rectas dadas (ejercicio tipico): decide cual es Y/X y cual X/Y probando la asignacion en la que b*b' <= 1 (con la otra saldria r^2 > 1, imposible; escribe cada recta como Y = a + b X  y  X = a' + b' Y); G = corte de las dos rectas -> (x barra, y barra); b*b' = r^2 (debe ser <= 1) ; signo de r = signo de las pendientes.

#&Tema 3 Teoria ----
#>> =====================================================================================================
#>> TEMA 3 - TEORIA (SOLO TEXTO, NADA SE EJECUTA): series temporales, componentes, medias moviles, estacionalidad, tendencia, prediccion, autocorrelacion, numeros indice, deflacion
#>> COMO BUSCAR: Cmd+F con  @palabra  (p.ej. @componentes, @hipotesis-multiplicativa, @media-movil, @indices-estacionales, @desestacionalizar, @deflactar) o con  /#&  para ver SOLO los titulos.
#>>   Los titulos ## empiezan por 3.1, 3.2 ...  Las formulas estan en  #&Tema 3 Formulas.  Respuestas rapidas V/F: 3.14 y 3.15.
#>> VOCABULARIO: X = valor observado ; T = tendencia ; E = estacional ; C = ciclico ; A = aleatorio ; TC = ciclo-tendencia (lo que sale de las medias moviles) ; E*A = X/TC ; k = frecuencia (4 trimestres, 12 meses).

##& 3.1 Que es una serie temporal ----
#@teoria-serie-temporal @serie-temporal @series-temporales @que-es-una-serie-temporal @observaciones-en-el-tiempo @intervalos-regulares @variable-tiempo @t-tiempo @analisis-de-series-temporales @prediccion-de-series @diagrama-de-dispersion-temporal @grafico-de-la-serie @frecuencia-de-la-serie @ts @start-y-frequency
# SERIE TEMPORAL: conjunto de observaciones de un fenomeno cuantitativo X tomadas en INTERVALOS REGULARES de tiempo. Se ve como una variable bidimensional (t, X): t = tiempo (independiente), X = fenomeno (dependiente).
# Representacion: diagrama de dispersion / grafico de lineas de X_t frente a t.
# ANALISIS: extrae informacion de la serie (componentes). PREDICCION: estimar valores futuros a partir de los historicos.
# FRECUENCIA k de la serie: numero de observaciones por ciclo estacional (trimestral k = 4, mensual k = 12, semanal 7...). En R:  ts(datos, start = c(anio, periodo), frequency = k).

##& 3.2 Componentes: tendencia, estacional, ciclico, aleatorio ----
#@teoria-componentes @componentes @componentes-de-una-serie @tendencia-teoria @tendencia-secular @componente-estacional @estacionalidad-teoria @componente-ciclico @ciclo @componente-aleatorio @aleatoriedad @ruido @t-e-c-a @que-es-la-tendencia @que-es-el-componente-estacional @que-es-el-ciclo @variaciones-accidentales @estacional-secundario
# TENDENCIA (T, secular): direccion dominante de la serie a largo plazo (creciente, decreciente, estable).
# ESTACIONAL (E): variaciones PERIODICAS y regulares de periodo fijo (semana, mes, trimestre, ano): p.ej. ventas altas en navidad, efecto enero. Se repite cada k periodos.
# CICLICO (C, estacional secundario): fluctuaciones alrededor de la tendencia a INTERVALOS IRREGULARES y de varios anos (ciclos economicos: expansion/recesion). No tienen duracion fija.
# ALEATORIO (A): variaciones imprevisibles, accidentales (ruido). Si A es realmente aleatorio, sus valores se parecen a una distribucion normal de media 1 (multiplicativa) o 0 (aditiva).
# Con medias moviles se separa a la vez T y C (no se pueden separar facilmente: hacen falta muchisimas observaciones) -> "ciclo-tendencia" TC.

##& 3.3 Hipotesis: multiplicativa, aditiva y mixta ----
#@teoria-hipotesis @hipotesis @hipotesis-multiplicativa @hipotesis-aditiva @hipotesis-mixta @modelo-multiplicativo @modelo-aditivo @modelo-mixto @x-igual-t-por-e-por-c-por-a @x-igual-t-mas-e-mas-c-mas-a @cual-hipotesis-usar @multiplicativa-o-aditiva @proporcional-o-fijo @cuando-multiplicativo @cuando-aditivo
# MULTIPLICATIVA:  X = T * E * C * A.  La mas habitual (se empieza por ella). Supone que los cambios estacionales son PROPORCIONALES a la tendencia (la amplitud de las oscilaciones crece cuando la serie crece).
#     Los indices estacionales se dan en tanto por uno / %  (alrededor de 1 o 100%). Desestacionalizar: DIVIDIR  X / E.
# ADITIVA:  X = T + E + C + A.  Los cambios estacionales son CANTIDADES FIJAS (la amplitud de las oscilaciones se mantiene aunque la serie suba o baje).
#     Los indices estacionales son diferencias (alrededor de 0 y en unidades de X). Desestacionalizar: RESTAR  X - E.
# MIXTA:  X = T * E * C + A  (como la multiplicativa pero el aleatorio se suma).
# COMO DECIDIR mirando el grafico: oscilaciones que se AGRANDAN con el nivel -> multiplicativa ; oscilaciones de tamano CONSTANTE -> aditiva. Si no lo dicen, usar la multiplicativa.

##& 3.4 Medias moviles: definicion, orden impar y par, centradas ----
#@teoria-medias-moviles @medias-moviles @media-movil @orden-de-la-media-movil @media-movil-centrada @orden-impar @orden-par @media-movil-de-orden-k @suavizado @suavizar @perdida-de-datos @valores-extremos-perdidos @media-movil-no-centrada @que-orden-usar @orden-igual-a-frecuencia @stats-filter @filter
# MEDIA MOVIL de orden k: sucesion de medias de k valores CONSECUTIVOS: Y1 = (X1+...+Xk)/k, Y2 = (X2+...+X(k+1))/k, ...
# Es una serie MAS SUAVE que la original. Si k coincide con el periodo de una fluctuacion sistematica, esa fluctuacion SE ELIMINA.
# ORDEN IMPAR (3, 5, ...): se puede CENTRAR (el resultado se asigna al dato central): orden 3 -> la primera media va a t = 2 ; orden 5 -> a t = 3. Se pierden (k-1)/2 datos al principio y al final.
#     (No centrada, la media se asigna al primer dato: orientada al futuro, util para predecir; centrada: sirve para estudiar la tendencia sin desfase).
# ORDEN PAR (4, 12...): no hay dato central -> hay que CENTRAR con una segunda media de orden 2 (promedio de dos medias consecutivas), que equivale a ponderar los EXTREMOS con 0.5:
#     z = (0.5 x1 + x2 + x3 + x4 + 0.5 x5)/4.  Se pierden k/2 datos al principio y k/2 al final.  En R: stats::filter(x, c(0.5,1,1,1,0.5)/4).
# ORDEN: si conoces el periodo de la estacionalidad, usa ESE valor (trimestral k = 4, mensual k = 12): asi se elimina la estacionalidad. Mayor orden = mas suavizado pero se pierden mas datos en los extremos.
# VENTAJA: no se supone ninguna forma para la tendencia.   DESVENTAJA: se pierden valores en los extremos (no se puede predecir con ellas) y es un metodo descriptivo.

##& 3.5 Ciclo-tendencia (TC) con medias moviles ----
#@teoria-ciclo-tendencia @ciclo-tendencia @tc @t-por-c @factor-ciclo-tendencia @trend-cycle @tendencia-con-medias-moviles @tendencia-por-medias-moviles @como-se-calcula-tc @quitar-estacionalidad-y-aleatorio @e-por-a @x-entre-tc
# TC (ciclo-tendencia) = media movil CENTRADA de orden k (k = frecuencia). Elimina la estacionalidad y el aleatorio (los promedia).
# Pasos (trimestral): 1) orden 4  2) medias moviles de 4 terminos  3) centrarlas (media de dos consecutivas / extremos 0.5)  -> TC.  Se pierden 2 datos al principio y 2 al final.
# DESPUES:  E*A = X / TC  (multiplicativa)  o  E+A = X - TC  (aditiva)  ->  se promedia por estaciones para obtener los indices estacionales.
# La tendencia se puede calcular por MEDIAS MOVILES (suavizado) o por MINIMOS CUADRADOS (recta, ver 3.9).

##& 3.6 Indices de variacion estacional: sin corregir y corregidos (normalizados) ----
#@teoria-indices-estacionales @indices-estacionales @indice-de-variacion-estacional @variacion-estacional @indices-sin-corregir @indices-corregidos @indices-normalizados @indices-ajustados @normalizar @normalizacion @sumar-k @suman-400 @suman-12 @media-de-los-indices-1 @interpretar-indices-estacionales @mas-alta-que-la-media-anual @componente-estacional-e @estacion-mas-alta @estacion-mas-baja
# INDICE ESTACIONAL de cada estacion = MEDIA de los valores E*A de esa estacion (al promediar se elimina el aleatorio). En % = x100.
# Deben sumar k (multiplicativa: media 1 = 100%; trimestral suman 4 = 400%). Si NO suman k se llaman SIN CORREGIR y se NORMALIZAN: I' = I * k / suma(I) = I / media(I)  ->  corregidos / normalizados / ajustados.
# ADITIVA: indice = media de (X - TC) por estacion ; corregido = indice - media(indices) -> suman 0.
# INTERPRETACION (multiplicativa): indice 109.16% -> esa estacion esta un 9.16% POR ENCIMA de la media anual ; 88.27% -> un 11.73% POR DEBAJO (100 - 88.27).
#     (aditiva): +12.3 -> 12.3 unidades por encima de la tendencia ; -8 -> 8 unidades por debajo.
# La estacion con mayor indice es la de mayor actividad (pico) ; la de menor indice, el valle.
# Un indice > 100% indica estacion alta ; < 100% estacion baja ; = 100% sin efecto estacional.

##& 3.7 Componente aleatorio ----
#@teoria-aleatorio @componente-aleatorio-teoria @aleatorio @a-igual-x-entre-tc-e @residuo-aleatorio @factores-accidentales @interpretar-el-aleatorio @aleatorio-multiplicativo @aleatorio-aditivo @que-es-a @datos-anomalos-en-series
# Multiplicativa:  A = (E*A) / E = X / (T*C*E)  (se divide cada valor E*A por su indice estacional CORREGIDO). Debe oscilar alrededor de 1.
# Aditiva:  A = (E+A) - E  (alrededor de 0).
# Interpretacion: A = 0.9844 (otono 1983) -> ese trimestre los factores accidentales hicieron que X bajase un 1.56% (100 - 98.44) respecto a lo esperado por tendencia y estacion.
# Si los A son realmente aleatorios, deberian parecerse a una distribucion normal de media 1 (o 0) sin patron.

##& 3.8 Desestacionalizacion ----
#@teoria-desestacionalizacion @desestacionalizacion @desestacionalizar @serie-desestacionalizada @quitar-la-estacionalidad @x-entre-e @x-menos-e @eliminar-la-estacion @datos-desestacionalizados @valor-desestacionalizado @para-que-sirve-desestacionalizar
# DESESTACIONALIZAR: quitar el efecto de la estacion para ver la evolucion "de fondo" de la serie. Multiplicativa: X / E (con E corregido) = T*C*A. Aditiva: X - E.
# Se usa para comparar periodos de distinta estacion, estudiar la evolucion real a corto plazo y calcular la TENDENCIA REAL (recta sobre la serie desestacionalizada).
# Ejemplo: primavera 1980: 178.2 / 1.0916 = 163.25.  La serie resultante es X/E = T*C*A (incluye todavia ciclo y aleatorio).

##& 3.9 Tendencia real: recta de regresion sobre la serie desestacionalizada ----
#@teoria-tendencia-real @tendencia-real-teoria @recta-de-tendencia @recta-de-regresion-desestacionalizada @tendencia-verdadera @tendencia-corregida @minimos-cuadrados-serie @a-mas-b-t @t-igual-1-n @numerar-los-periodos @pendiente-de-la-tendencia-teoria @crecimiento-por-periodo @tendencia-lineal-teoria
# TENDENCIA REAL (verdadera o corregida): se ajusta por MINIMOS CUADRADOS una recta Y = a + b t a la serie DESESTACIONALIZADA (X/E o X-E), con t = 1, 2, ..., n (se numera cada periodo: 1 = primera estacion del primer ano).
#     b = pendiente = cambio medio de la tendencia POR PERIODO (por trimestre/mes); a = valor de la tendencia en t = 0 (ordenada).
#     T(t) = a + b t  da la tendencia en cada periodo (ej.: X = 1.30027 t + 169.2985 ; t = 1 -> 170.599).
# Es mejor que la de medias moviles para PREDECIR (no pierde los extremos y se puede extrapolar).
# Si b > 0 la tendencia crece ; b < 0 decrece ; la recta es la de la regresion Y/X (Tema 2) con X = t.

##& 3.10 Prediccion con la serie temporal ----
#@teoria-prediccion-series @prediccion @predecir @prediccion-de-un-valor-futuro @valor-futuro @x-pred @pred @tendencia-por-estacion @t-por-e @predecir-un-trimestre @como-predecir @t-igual-anio-menos-inicio
# Una vez descompuesta la serie: PREDICCION = TENDENCIA (recta por minimos cuadrados) x FACTOR ESTACIONAL (multiplicativa)  o  TENDENCIA + efecto estacional (aditiva). (El ciclico y el aleatorio se ignoran: no son predecibles.)
# Pasos: 1) calcula t del periodo pedido:  t = (anio - anio_inicio)*k + (estacion - estacion_inicio) + 1 ;  2) T(t) = a + b t ;  3) indice estacional CORREGIDO de esa estacion ;  4) multiplica (o suma).
# Recomendado obtener la tendencia con MINIMOS CUADRADOS. Predecir lejos en el futuro es poco fiable (extrapolacion).
# Si el indice viene en % dividelo entre 100 antes de multiplicar.

##& 3.11 Autocorrelacion y deteccion de ciclos ----
#@teoria-autocorrelacion @autocorrelacion @autocorrel @detectar-ciclos @hay-un-ciclo @periodo-del-ciclo @serie-desplazada @desfase @lag @coeficiente-de-correlacion-de-la-serie-consigo-misma @r-cercano-a-1 @ciclo-de-periodo-k
# AUTOCORRELACION de orden k: correlacion lineal entre la serie X y la MISMA serie desplazada k periodos (pares (X_t, X_(t+k))).  Si r = cercano a 1 (en valor absoluto) -> hay un CICLO de periodo k.
# Se prueba k = frecuencia (4 trimestral, 12 mensual) y sus multiplos. El metodo es laborioso pero sencillo.
# Ejemplo del curso: X = {1.2,1.4,2.0,1.23,1.37,2.07,1.25,1.47,2.09}, k = 3 -> r = 0.9937 ~ 1 -> hay ciclo de periodo 3.  Ventas de coches (uk) con k = 4 -> r^2 = 0.9678 (ciclo de 4 trimestres).
# Aviso: las dos funciones de las diapositivas devuelven sqrt(r^2) = |r| o r^2: mira cual te piden.

##& 3.12 Numeros indice simples: definicion, propiedades, variaciones y cambio de base ----
#@teoria-numeros-indice @numeros-indice @indice-simple @indice-elemental @indice-de-un-periodo @periodo-base @base @tomando-como-base @variacion-porcentual-teoria @cambio-de-base-teoria @propiedades-de-los-indices @identidad @inversion @ciclica @ciclica-modificada @encadenamiento @indices-con-otra-base @que-es-un-indice @base-100
# INDICE ELEMENTAL o SIMPLE: porcentaje de variacion de una variable respecto a un periodo BASE:  I_a/b = X_a / X_b  (en % se multiplica por 100).  Destaca los cambios de X con el tiempo.
# Interpretacion: I = 1.2033 (120.33%) -> aumento del 20.33% respecto a la base. I < 1 -> disminucion (I = 0.8 -> bajada del 20%).
# PROPIEDADES: IDENTIDAD X_a/a = 1 ; INVERSION X_a/b = 1 / X_b/a ; CICLICA X_a/b * X_b/c * X_c/a = 1 ; CICLICA MODIFICADA (encadenamiento) X_a/b * X_b/c * X_c/d = X_a/d.
# CAMBIO DE BASE: I_t/c = I_t/b / I_c/b (dividir toda la serie entre el valor del nuevo periodo base) ; en la serie con base b, el periodo base vale 100.
# VARIACION PORCENTUAL entre dos periodos: (I_a/b - 1) * 100 %.
# El IPC es un indice de este tipo (precios de una cesta estandar respecto a un ano base).
# EXTRA (no esta en las diapositivas, si en el codigo): indices COMPUESTOS de varios productos: LASPEYRES (pondera con las cantidades del ano BASE) y PAASCHE (con las cantidades del ano ACTUAL).

##& 3.13 Deflacion: valor nominal y valor real (IPC) ----
#@teoria-deflacion @deflacion-teoria @deflactar-teoria @valor-nominal-teoria @valor-real-teoria @valor-corriente @valor-constante @valor-aparente @euros-corrientes-y-constantes @poder-adquisitivo-teoria @inflacion-teoria @perdida-de-poder-adquisitivo @ipc-teoria @coste-de-la-vida @salario-real-teoria @cuanto-ha-cambiado-realmente
# VALOR NOMINAL (aparente, corriente): la cifra monetaria tal cual (sin ajustar por inflacion).  VALOR REAL (constante): la cifra corregida de la depreciacion monetaria (en unidades monetarias de un ano base).
# DEFLACION: convertir valores nominales en reales: valor real en t0 = valor nominal en t / I_t/t0  (con I en TANTO POR UNO: 135% = 1.35). I_t/t0 = IPC del periodo t RESPECTO al periodo base t0.
# Reglas: lleva una cantidad del ano TARDIO al ano TEMPRANO (base) -> DIVIDE entre el IPC ; del ano TEMPRANO al TARDIO -> MULTIPLICA por el IPC.  Si te dan el IPC al reves (I_t0/t) -> invertirlo (1/I).
# Ejemplo (salario): +50% nominal y el IPC se duplica (I = 2) -> valor real = 150/2 = 75 -> el salario BAJO un 25% en terminos reales aunque subiera un 50% nominalmente.
# Si el salario sube s% y los precios suben p%:  salario real = (1 + s)/(1 + p) - 1.  Si el IPC sube mas que el salario, se pierde poder adquisitivo.
# Con DOS indices encadenados (I_1990/1969 e I_2006/1990) se usa la propiedad ciclica: I_2006/1969 = I_2006/1990 * I_1990/1969.

##& 3.14 Respuestas rapidas de verdadero/falso (Tema 3) ----
#@teoria-vf-tema-3 @vf-tema-3 @verdadero-o-falso-series @razonamiento-tema-3 @razona-tema-3 @justifica-tema-3 @preguntas-teoricas-tema-3 @afirmaciones-tema-3
# Las medias moviles de orden k = frecuencia eliminan la estacionalidad (y suavizan el aleatorio) ; quedan T y C. Se pierden datos en los extremos.
# Media movil de orden PAR: hay que centrarla (media de dos consecutivas = extremos con peso 0.5). De orden impar se centra directamente.
# Los indices estacionales multiplicativos corregidos suman k (media = 1 = 100%); los aditivos suman 0.
# Indice estacional 109% -> estacion un 9% por encima de la media anual ; 88% -> un 12% por debajo.
# Multiplicativa -> desestacionalizar DIVIDE ; aditiva -> RESTA.
# X/TC = E*A (multiplicativa) ; X - TC = E + A (aditiva). Tras promediar por estaciones desaparece A.
# El componente aleatorio, si lo es, tiene media 1 (mult.) o 0 (adit.) y sin patron.
# La tendencia real sale de la recta de minimos cuadrados sobre la serie desestacionalizada, t = 1..n ; la pendiente b es el cambio por periodo.
# Predecir con la recta es mas fiable que con medias moviles (que pierden los extremos) ; extrapolar lejos es riesgoso.
# Autocorrelacion cercana a 1 -> ciclo de ese periodo ; cercana a 0 -> no hay ciclo de ese periodo.
# Cada ciclo (C) es irregular (duracion variable) ; la estacionalidad (E) es regular (periodo fijo).
# Indice simple: I_a/b = X_a/X_b ; I_b/b = 1 ; I_a/b = 1/I_b/a ; encadenamiento I_a/c = I_a/b * I_b/c.
# El IPC = indice de precios al consumo = I_t/t0 ; una subida del IPC reduce el poder adquisitivo si el sueldo no sube igual.
# Valor real < valor nominal cuando los precios suben (inflacion) y el valor se lleva a un ano anterior.
# Un aumento del 50% nominal con precios que se duplican es una PERDIDA del 25% real.
# No se puede deflactar con un indice cuya base no coincide con el ano pedido: cambia primero la base (divide por el indice del ano que quieras como base).

##& 3.15 Como razonar una pregunta de interpretacion (Tema 3) ----
#@teoria-como-razonar-tema-3 @plantilla-tema-3 @interpretar-resultados-series @interpretar-el-indice-estacional @interpretar-la-tendencia @comentar-la-serie @concluir-series @estructura-de-respuesta-tema-3 @elegir-modelo-aditivo-o-multiplicativo @que-estacion-es-mejor
# 1) Describe la serie: tendencia (creciente/decreciente), si hay estacionalidad de periodo k, si las oscilaciones crecen (multiplicativa) o son constantes (aditiva).
# 2) Indices estacionales: nombra la estacion mas alta y la mas baja y su desviacion respecto a la media anual (109% -> +9%).
# 3) Tendencia real: da la pendiente b con unidades (unidades por periodo) y el signo.
# 4) Prediccion: indica t, T(t) y el indice usado ; advierte que es extrapolacion.
# 5) Autocorrelacion: "r = 0.97 ~ 1 -> la serie se repite con periodo k".
# 6) Numeros indice / deflacion: di respecto a que base esta el indice, si es subida o bajada (I-1)*100 %, y si el valor esta en terminos nominales o reales.

#&Tema 1 Formulas ----
#>> =====================================================================================================
#>> TEMA 1 - FORMULAS A PAPEL (SOLO TEXTO, NADA SE EJECUTA): todas las formulas para hacer a mano / con calculadora
#>> COMO BUSCAR: Cmd+F con  @formula-...  (p.ej. @formula-media, @formula-varianza) o con el nombre normal (@media, @cuantil, @cv)  o  /#&  para ver SOLO los titulos.
#>> NOTACION: n = tamano ; xi = valor o marca de clase ; ni, fi, Ni, Fi ; mu = media ; sigma^2 = varianza (divide entre n) ; s^2 = cuasivarianza (divide entre n-1) ; sum = sumatorio sobre i.
#>> Interpretacion y preguntas de razonamiento: en  #&Tema 1 Teoria.
#>> CALCULADORA: modo estadistico con frecuencias (x y FREQ) da  media, sigma (poblacional, "xσn") y s (muestral "xσn-1").  Redondea al final, no antes.

##& F1.1 Frecuencias y tablas ----
#@formula-frecuencias @formula-fi @formula-ni @formula-n @formula-ni-acumulada @formula-fi-acumulada @fi-igual-ni-entre-n @ni-igual-fi-por-n @recuperar-ni @porcentaje-formula @suma-de-fi-igual-1 @angulo-formula
# fi = ni / n          ni = fi * n          n = suma ni          suma fi = 1          porcentaje = 100 fi
# Ni = n1 + ... + ni      Fi = f1 + ... + fi = Ni / n      Nk = n      Fk = 1
# Diagrama de sectores:  angulo_i = 360 * fi
# Frecuencia de un rango de valores:  (numero de datos entre a y b) = N(b) - N(a)  ;  proporcion = F(b) - F(a)

##& F1.2 Intervalos: amplitud, marca de clase, altura ----
#@formula-intervalos @formula-amplitud @formula-marca-de-clase @formula-altura @formula-densidad @formula-histograma @ai-formula @xi-marca @hi-formula @area-del-histograma @numero-de-intervalos-formula
# Intervalo (L(i-1), L(i)]      amplitud  ai = L(i) - L(i-1)      marca de clase  xi = (L(i-1) + L(i)) / 2
# altura del histograma  hi = ni / ai  (o fi / ai)            area de la barra = hi * ai = ni (o fi)
# Numero de intervalos orientativo:  k ~ raiz(n)   o   Sturges  k = 1 + log2(n)      amplitud ~ (max - min) / k

##& F1.3 Media (simple, con frecuencias, ponderada, cuadratica) ----
#@formula-media @media-formula @mu @x-barra @formula-media-con-frecuencias @formula-media-ponderada @formula-media-cuadratica @media-aritmetica-formula @media-de-datos-agrupados @media-con-fi
# media  mu = (x1 + ... + xn)/n = (1/n) suma xi * ni = suma xi * fi          (datos agrupados: xi = marca de clase)
# media ponderada  = suma (wi * xi) / suma wi
# media cuadratica = raiz( suma xi^2 * ni / n ) = raiz(a2)
# propiedades:  suma (xi - mu) ni = 0      suma (xi - c)^2 ni minima en c = mu      media(aX + b) = a mu + b
# media global de k grupos:  mu = suma(n_j * mu_j) / suma(n_j)

##& F1.4 Mediana, cuartiles, deciles, percentiles (cuantil c) ----
#@formula-cuantiles @formula-mediana @formula-cuantil @formula-cuartil @formula-percentil @formula-decil @cuantil-c-formula @posicion-del-cuantil @interpolacion-cuantil @formula-mediana-intervalos @formula-cuantil-intervalos @c-por-n @cn-igual-e-mas-d
# Cuantil c (0<c<1):  X(c).   Mediana = X(0.5) ; Q1 = X(0.25) ; Q3 = X(0.75) ; Dk = X(k/10) ; Pk = X(k/100).
# CASO DISCRETO:  calcula c*N = E + D (E parte entera, D parte decimal).
#       Si D distinto de 0  ->  X(c) = valor que ocupa la posicion E + 1  (ordenados / con Ni acumuladas: primer valor con Ni > c*N).
#       Si D = 0            ->  X(c) = (valor de la posicion E + valor de la posicion E+1) / 2.
# CASO CONTINUO (intervalos):  busca el primer intervalo con  N(i-1) <= c*N < Ni  y aplica
#       X(c) = L(i-1) + (c*N - N(i-1)) / (ni / ai)        (L(i-1) = limite inferior ; ai = amplitud ; ni = frecuencia absoluta del intervalo ; N(i-1) = acumulada anterior)
#       (con frecuencias relativas:  X(c) = L(i-1) + (c - F(i-1)) / (fi / ai))
# Atajo para mediana con n impar: dato central de posicion (n+1)/2 ; n par: media de las posiciones n/2 y n/2 + 1.

##& F1.5 Moda ----
#@formula-moda @moda-formula @intervalo-modal-formula @mayor-altura @moda-discreta-formula
# Discreta o cualitativa: moda = valor con mayor ni (puede haber varias o ninguna).
# Intervalos: intervalo modal = el de mayor  hi = ni / ai  (altura mas grande del histograma).  Si todas las amplitudes son iguales, el de mayor ni.

##& F1.6 Rango, rango intercuartilico y desviacion media ----
#@formula-rango @formula-iqr @formula-ri @formula-desviacion-media @rango-formula @dm-formula @rango-intercuartilico-formula
# Rango  R = max - min          Rango intercuartilico  RI = Q3 - Q1
# Desviacion media respecto a la media:  DM = (1/n) suma |xi - mu| ni          respecto a la mediana:  DM(Me) = (1/n) suma |xi - Me| ni

##& F1.7 Varianza, desviacion tipica, cuasivarianza ----
#@formula-varianza @formula-desviacion-tipica @formula-cuasivarianza @varianza-formula @sigma2 @sigma-formula @s2 @s-cuadrado-formula @varianza-con-frecuencias @formula-varianza-corta @varianza-igual-a-a2-menos-mu2 @cuasivarianza-formula
# varianza        sigma^2 = s_n^2 = (1/n) suma (xi - mu)^2 ni = (1/n) suma xi^2 ni - mu^2  = (suma xi^2 fi) - mu^2
# desviacion tipica  sigma = raiz(sigma^2)
# cuasivarianza   s^2 = suma (xi - mu)^2 ni / (n - 1) = n/(n-1) * sigma^2        s = raiz(s^2)        sigma^2 = (n-1)/n * s^2
# Propiedades:  varianza(aX + b) = a^2 varianza(X)      desviacion(aX + b) = |a| desviacion(X)      varianza >= 0
# Con fi y sin n:  sigma^2 = suma xi^2 fi - (suma xi fi)^2 (solo la varianza "poblacional", que depende solo de fi).
# Varianza global de k grupos:  sigma^2 = (1/n) suma n_j sigma_j^2  +  (1/n) suma n_j (mu_j - mu)^2      (intra + inter)

##& F1.8 Coeficiente de variacion y tipificacion ----
#@formula-cv @formula-coeficiente-de-variacion @cv-formula @formula-tipificar @formula-z @z-formula @tipificacion-formula @valor-tipificado @cv-en-porcentaje @xi-menos-mu-entre-sigma @despejar-x-de-z
# CV = sigma / |mu|   (x 100 para %)          CV de Pearson.  No definido si mu = 0.
# Tipificar:  z = (x - mu) / sigma          Despejar:  x = mu + z * sigma
# Variable tipificada Z:  media 0, varianza 1.

##& F1.9 Atipicos: limites del diagrama de caja ----
#@formula-atipicos @formula-anomalos @limites-leves-formula @limites-fuertes-formula @formula-1-5-iqr @formula-3-iqr @limites-de-atipicos @bigotes-formula @limite-inferior-atipico @limite-superior-atipico
# Leves:   inferior  Q1 - 1.5 (Q3 - Q1)      superior  Q3 + 1.5 (Q3 - Q1)
# Fuertes: inferior  Q1 - 3 (Q3 - Q1)        superior  Q3 + 3 (Q3 - Q1)
# Dato atipico leve si cae fuera de los limites leves ; fuerte si cae fuera de los fuertes.

##& F1.10 Momentos ----
#@formula-momentos @momento-formula @a-k-formula @m-k-formula @momento-respecto-al-origen-formula @momento-central-formula @relacion-momentos @mu3-formula @mu4-formula @a2-menos-a1-cuadrado
# Respecto al origen:  a_k = (1/n) suma xi^k ni        a1 = mu
# Centrales:           m_k = (1/n) suma (xi - mu)^k ni    m1 = 0   m2 = sigma^2 = a2 - a1^2
#                      m3 = a3 - 3 a1 a2 + 2 a1^3
#                      m4 = a4 - 4 a1 a3 + 6 a1^2 a2 - 3 a1^4

##& F1.11 Asimetria y curtosis ----
#@formula-asimetria @formula-curtosis @formula-pearson-asimetria @formula-fisher @g1-formula @g2-formula @ap-formula @asimetria-de-pearson-formula @asimetria-de-fisher-formula @curtosis-formula @formula-forma
# Asimetria de Pearson:  AP = (mu - Mo) / sigma            (>0 derecha ; 0 simetrica ; <0 izquierda)
# Asimetria de Fisher:   g1 = m3 / sigma^3                 (>0 derecha ; 0 simetrica ; <0 izquierda)
# Curtosis de Fisher:    g2 = m4 / sigma^4 - 3             (>0 leptocurtica ; 0 mesocurtica ; <0 platicurtica)

##& F1.12 Transformaciones afines Y = aX + b ----
#@formula-transformaciones @formula-afin @y-igual-a-ax-mas-b-formula @transformacion-formula @formula-cambio-de-escala @formula-cambio-de-origen @despejar-a-y-b @sistema-para-hallar-a-y-b @a-y-b-a-partir-de-medias
# media(Y) = a mu + b      mediana(Y) = a Me + b      moda(Y) = a Mo + b      Y(c) = a X(c) + b  (a>0)
# varianza(Y) = a^2 sigma^2      sigma(Y) = |a| sigma      RI(Y) = |a| RI      R(Y) = |a| R      DM(Y) = |a| DM
# g1(Y) = signo(a) g1(X)      g2(Y) = g2(X)      CV(Y) = |a| sigma / |a mu + b|
# Hallar a y b a partir de dos datos (media y sigma de X y de Y):   |a| = sigma_Y / sigma_X     b = mu_Y - a mu_X.

##& F1.13 Datos con simetria dada: sistemas que salen en los ejercicios ----
#@formula-simetria @formula-simetrica @media-igual-mediana-formula @sistema-de-simetria @ejercicio-de-simetria-y-moda @datos-simetricos-ecuaciones @sumatoria-de-x4-formula @recuperar-sigma2-de-suma @sigma2-desde-sumas
# Si es simetrica y unimodal:  mu = Me = Mo.   Si te dan Me o Mo, ya tienes mu.
# Si te dan  suma xi^k fi  o  suma xi^k ni  / N :  a_k = suma xi^k ni / N ;  sigma^2 = a2 - mu^2 ;  m4 = a4 - 4 a1 a3 + 6 a1^2 a2 - 3 a1^4 ;  g2 = m4/sigma^4 - 3.
# Comparar dos variables:  dispersion -> sigma o CV ;  curtosis -> g2.

#&Tema 2 Formulas ----
#>> =====================================================================================================
#>> TEMA 2 - FORMULAS A PAPEL (SOLO TEXTO, NADA SE EJECUTA): bidimensionales, covarianza, r, rectas, MSE, R2, ajustes y linealizacion
#>> COMO BUSCAR: Cmd+F con  @formula-...  (p.ej. @formula-covarianza, @formula-recta, @formula-r) o con el nombre normal  o  /#&  para ver SOLO los titulos.
#>> NOTACION: N = numero total de datos ; x barra, y barra = medias ; Var(X) = sigma_X^2 (divide entre N) ; Cov = covarianza (divide entre N) ; sum = sumatorio con frecuencias (nij o ni).
#>> Interpretacion y preguntas de razonamiento: en  #&Tema 2 Teoria.

##& F2.1 Tablas, marginales y condicionadas ----
#@formula-marginales @formula-condicionadas @formula-frecuencias-conjuntas @formula-nij @formula-fij @marginal-formula @condicionada-formula @n-punto @ni-punto-formula @fij-formula @frecuencia-condicionada
# fij = nij / N          N = suma nij (en toda la tabla)
# Marginal de X (filas):     ni. = suma_j nij        fi. = ni. / N
# Marginal de Y (columnas):  n.j = suma_i nij        f.j = n.j / N
# Condicionada de X dado Y = yj:   f(i|j) = nij / n.j = fij / f.j      (columna j dividida por su total)
# Condicionada de Y dado X = xi:   f(j|i) = nij / ni. = fij / fi.      (fila i dividida por su total)
# Media condicionada de Y dado X = xi:  y barra(xi) = (1/ni.) suma_j yj nij

##& F2.2 Medias, varianzas y momentos mixtos ----
#@formula-medias-bidimensional @formula-momentos-mixtos @formula-a11 @formula-m11 @formula-m20 @formula-m02 @formula-varianzas-marginales @x-barra-formula @y-barra-formula @a-rs-formula @m-rs-formula @media-de-x-y
# x barra = (1/N) suma xi ni.  = (1/N) suma_i suma_j xi nij          y barra = (1/N) suma yj n.j
# Var(X) = m20 = (1/N) suma xi^2 ni. - x barra^2          Var(Y) = m02 = (1/N) suma yj^2 n.j - y barra^2
# Momento ordinario  a_rs = (1/N) suma_i suma_j xi^r yj^s nij       (a10 = x barra, a01 = y barra, a11 = media de x*y)
# Momento central    m_rs = (1/N) suma_i suma_j (xi - x barra)^r (yj - y barra)^s nij      (m11 = Cov)
# Tabla simple (pares xi, yi con frecuencia ni):  suma sobre los pares con su ni; si todas ni = 1,  N = numero de pares.

##& F2.3 Covarianza y correlacion lineal ----
#@formula-covarianza @covarianza-formula @formula-cov @formula-correlacion @formula-r @r-formula @formula-coeficiente-de-correlacion @cov-corta @cov-igual-a11-menos @formula-r-cuadrado @r-a-partir-de-b-y-b-prima @formula-propiedades-cov
# Cov(X,Y) = (1/N) suma (xi - x barra)(yi - y barra) ni = (1/N) suma xi yi ni - x barra * y barra = a11 - a10 a01
# r = Cov(X,Y) / (sigma_X sigma_Y)                       -1 <= r <= 1
# Propiedades:  Cov(aX+b, cY+d) = a c Cov(X,Y) ;  Cov(X,X) = Var(X) ;  Var(X+Y) = Var(X) + Var(Y) + 2Cov ;  Var(X-Y) = Var(X) + Var(Y) - 2Cov
# Independencia:  fij = fi. * f.j  para todas las casillas   (equivale a nij = ni. n.j / N)
# Si independientes:  Cov = 0 ,  r = 0 ,  Var(X+Y) = Var(X-Y) = Var(X) + Var(Y).

##& F2.4 Rectas de regresion Y/X y X/Y ----
#@formula-recta @formula-rectas-de-regresion @recta-formula @formula-y-sobre-x @formula-x-sobre-y @ry-x-formula @rx-y-formula @formula-pendiente @formula-ordenada @a-igual-y-barra-menos-b-x-barra @b-igual-cov-entre-var @formula-regresion-lineal @recta-de-regresion-formula
# RECTA Y SOBRE X:   Y = y barra + [Cov / Var(X)] (X - x barra)          b = Cov / Var(X)          a = y barra - b x barra          Y = a + b X
# RECTA X SOBRE Y:   X = x barra + [Cov / Var(Y)] (Y - y barra)          b' = Cov / Var(Y)         a' = x barra - b' y barra        X = a' + b' Y
# Pendiente de la X/Y dibujada con Y en vertical:  1 / b' = Var(Y) / Cov.
# Ambas pasan por G = (x barra, y barra).
# Relaciones:  b = r sigma_Y / sigma_X ;  b' = r sigma_X / sigma_Y ;  r^2 = b b' ;  signo de r = signo de Cov = signo de b = signo de b'.
# Dos rectas dadas Y = a + b X  y  X = a' + b' Y :  r^2 = b b' (debe ser <= 1) ;  G = punto de corte (resolver el sistema) ;  r = signo(b) raiz(b b').
# Si te dan x barra y la recta Y/X:  y barra = a + b x barra.

##& F2.5 Ecuaciones normales de la recta (a mano con sumas) ----
#@formula-ecuaciones-normales @ecuaciones-normales-formula @sistema-normal @suma-y-igual-n-a-mas-b-suma-x @suma-xy-igual @minimos-cuadrados-a-mano-formula @resolver-el-sistema @sumas-necesarias @recta-con-sumas
# Ajuste Y = a + b X por minimos cuadrados (con ni):
#     suma yi ni      =  a * N  +  b * suma xi ni
#     suma xi yi ni   =  a * suma xi ni  +  b * suma xi^2 ni
# (dos ecuaciones, dos incognitas a y b).  Equivale a:  b = Cov/Var(X) ,  a = y barra - b x barra.
# Sumas que hay que preparar:  N , suma x , suma y , suma x^2 , suma xy  (y suma y^2 si quieres Var(Y), r o R2).

##& F2.6 Error cuadratico medio, R2, varianza explicada ----
#@formula-mse @formula-ecm @mse-formula @formula-r2 @r2-formula @formula-coeficiente-de-determinacion @formula-varianza-explicada @formula-residuos @residuo-formula @formula-bondad @mse-lineal @mse-igual-var-y-por-1-menos-r2
# Residuo  ei = yi - f(xi)          MSE = suma ei^2 fi = (1/N) suma ei^2 ni
# R2 = 1 - MSE / Var(Y)                 Varianza explicada  Vex = R2 Var(Y)          Var(Y) = MSE + Vex
# Caso recta:  MSE = Var(Y) - b^2 Var(X) = Var(Y) (1 - r^2) ;  R2 = r^2 ;  Var(Y_est) = b^2 Var(X)
# Comparar rectas:  MSE(Y/X) = Var(Y)(1 - r^2) ;  MSE(X/Y) = Var(X)(1 - r^2) ;  Y/X "mejor" que X/Y  <->  Var(Y) <= Var(X).
# Propiedades del modelo lineal:  suma ei = 0 ;  suma ei xi = 0 ;  media de Y_est = y barra.

##& F2.7 Linealizacion de modelos no lineales ----
#@formula-linealizacion @formula-exponencial @formula-potencial @formula-hiperbolico @formula-y-igual-a-b-x @exponencial-formula @potencial-formula @hiperbolico-formula @deshacer-el-cambio @a-igual-e-a-mayuscula @formula-ln
# EXPONENCIAL  y = a e^(bx):   Y = ln y ;  Y = A + b x  con  A = ln a   ->  a = e^A   (recta sobre los datos (x, ln y)).
# POTENCIAL    y = a x^b:      Y = ln y ,  X = ln x ;  Y = A + b X  con A = ln a  ->  a = e^A   (datos (ln x, ln y)).
# y = a b^x:                   Y = ln y ;  Y = A + B x  con A = ln a , B = ln b  ->  a = e^A , b = e^B.
# HIPERBOLICO  y = 1/(a + b x):  Y = 1/y ;  Y = a + b x   (datos (x, 1/y)); a y b salen directamente.
# DESPUES de deshacer el cambio, calcula  MSE = media de (yi - f(xi))^2  y  R2 = 1 - MSE/Var(y)  con los y ORIGINALES para comparar modelos.

##& F2.8 Ajuste parabolico y regresion multiple (matricial) ----
#@formula-parabolico @formula-parabola @formula-regresion-multiple @formula-matricial @formula-plano @parabolico-formula @ecuaciones-normales-parabola @beta-hat @a-igual-xtx-inversa-xty @matriz-x @sistema-3x3
# PARABOLICO  y = a x^2 + b x + c  (ecuaciones normales, 3 incognitas):
#     suma y      = a suma x^2 + b suma x   + c N
#     suma x y    = a suma x^3 + b suma x^2 + c suma x
#     suma x^2 y  = a suma x^4 + b suma x^3 + c suma x^2
# MULTIPLE  y = a0 + a1 x1 + ... + ak xk :  X = [1, x1, ..., xk] (columna de unos + una columna por variable) ;  Y = vector de respuestas ;
#     coeficientes  a = (X^T X)^(-1) X^T Y   (equivale a  X^T X a = X^T Y).   Predicciones  Y_est = X a ;  residuos  e = Y - Y_est ;  MSE = mean(e^2) ;  R2 = 1 - MSE/Var(Y).
# En R:  solve(t(X) %*% X) %*% t(X) %*% Y    o   lm(y ~ x1 + x2).

#&Tema 3 Formulas ----
#>> =====================================================================================================
#>> TEMA 3 - FORMULAS A PAPEL (SOLO TEXTO, NADA SE EJECUTA): medias moviles, indices estacionales, desestacionalizacion, tendencia real, prediccion, autocorrelacion, numeros indice, deflacion
#>> COMO BUSCAR: Cmd+F con  @formula-...  (p.ej. @formula-media-movil, @formula-indice-estacional, @formula-prediccion) o con el nombre normal  o  /#&  para ver SOLO los titulos.
#>> NOTACION: X = serie ; k = frecuencia (4 trimestral, 12 mensual) ; TC = ciclo-tendencia ; E = indice estacional corregido ; t = 1..n ; I_a/b = indice del periodo a respecto a la base b.
#>> Interpretacion y preguntas de razonamiento: en  #&Tema 3 Teoria.

##& F3.1 Hipotesis y descomposicion ----
#@formula-hipotesis @formula-multiplicativa @formula-aditiva @formula-mixta @modelo-formula @x-igual-t-e-c-a-formula @descomposicion-formula @ea-formula @x-entre-tc-formula @x-menos-tc-formula @formula-descomposicion
# Multiplicativa:  X = T * E * C * A        Aditiva:  X = T + E + C + A        Mixta:  X = T * E * C + A
# Multiplicativa:  TC (medias moviles) ;  E*A = X / TC ;  E = media por estacion de (E*A) normalizada ;  A = (E*A) / E ;  X/E = T*C*A.
# Aditiva:         TC (medias moviles) ;  E+A = X - TC ;  E = media por estacion de (E+A) menos su media ;  A = (E+A) - E ;  X - E = T+C+A.

##& F3.2 Medias moviles (impar, par, centradas) ----
#@formula-medias-moviles @formula-media-movil @media-movil-formula @media-movil-impar-formula @media-movil-par-formula @formula-orden-3 @formula-orden-4 @formula-orden-5 @formula-orden-12 @pesos-0-5 @centrar-formula @filter-formula
# Orden k:  Y_j = (X_j + X_(j+1) + ... + X_(j+k-1)) / k.
# Orden IMPAR (centrada):  orden 3:  Y_t = (X_(t-1) + X_t + X_(t+1)) / 3  (asignada a t) ;  orden 5:  Y_t = (X_(t-2) + ... + X_(t+2))/5.
# Orden PAR (centrada con extremos de peso 0.5):
#     orden 4:   Z_t = (0.5 X_(t-2) + X_(t-1) + X_t + X_(t+1) + 0.5 X_(t+2)) / 4   (la primera se asigna al 3er dato)
#     orden 12:  Z_t = (0.5 X_(t-6) + X_(t-5) + ... + X_(t+5) + 0.5 X_(t+6)) / 12   (la primera se asigna al 7o dato)
# Datos perdidos:  impar k -> (k-1)/2 al principio y al final ;  par k -> k/2 al principio y al final.
# R:  stats::filter(x, rep(1,3)/3)   orden 3 ;   stats::filter(x, c(0.5,1,1,1,0.5)/4)   orden 4.

##& F3.3 Indices estacionales: sin corregir y corregidos ----
#@formula-indices-estacionales @formula-indice-estacional @indice-sin-corregir-formula @indice-corregido-formula @formula-normalizar @normalizar-formula @formula-i-prima @i-prima-igual-k-entre-suma @formula-ea-por-estacion @formula-indice-aditivo
# SIN CORREGIR (multiplicativa):  I_j = media de los valores E*A (= X/TC) de la estacion j   (en % x100).
# CORREGIDO (normalizado):  I'_j = I_j * k / (I_1 + ... + I_k) = I_j / media(I)        (suman k ; media = 1 = 100%).   Ej.: 400/399.53 * 109.03 = 109.16 %.
# ADITIVA:  I_j = media de (X - TC) en la estacion j ;  I'_j = I_j - media(I)   (suman 0).
# Aleatorio:  A = (X/TC) / E   (mult.)  o  (X - TC) - E  (adit.).

##& F3.4 Desestacionalizacion ----
#@formula-desestacionalizacion @formula-desestacionalizada @x-entre-e-formula @x-menos-e-formula @desestacionalizada-formula @formula-x-e @valor-desestacionalizado-formula
# Multiplicativa:  X_desest = X / E  (con E corregido, en tanto por uno ; si viene en % = X / (E/100) = X*100/E).   Ej.: 178.2 / 1.0916 = 163.25.
# Aditiva:         X_desest = X - E.

##& F3.5 Tendencia real por minimos cuadrados ----
#@formula-tendencia-real @tendencia-real-formula @formula-recta-de-tendencia @formula-recta-desestacionalizada @formula-b-tendencia @formula-a-tendencia @formula-t-de-t @t-igual-a-mas-b-t-formula @ecuaciones-normales-tendencia @cov-t-y-entre-var-t @tendencia-real-a-mano-formula
# Y = a + b t  sobre los valores desestacionalizados Y_t, con t = 1..n (n datos).
#     b = Cov(t, Y) / Var(t) ;   a = media(Y) - b * media(t) ;   media(t) = (n+1)/2 ;   Var(t) = (n^2 - 1)/12.
#     Cov(t, Y) = (1/n) suma t*Y_t - media(t)*media(Y).
# Ecuaciones normales:   suma Y = n a + b suma t ;   suma t Y = a suma t + b suma t^2.   (suma t = n(n+1)/2 ; suma t^2 = n(n+1)(2n+1)/6)
# Tendencia en cada periodo:  T(t) = a + b t.
# Numeracion de t:  t = (anio - anio_inicio)*k + (estacion - estacion_inicio) + 1.

##& F3.6 Prediccion ----
#@formula-prediccion @prediccion-formula @formula-x-pred @x-pred-igual-t-por-e @x-pred-igual-t-mas-e @formula-valor-futuro @calculo-de-t-formula @t-del-periodo
# Multiplicativa:  X_pred(t) = T(t) * E_j  = (a + b t) * E_j      (E_j = indice corregido de la estacion j, en tanto por uno)
# Aditiva:         X_pred(t) = T(t) + E_j  = (a + b t) + E_j
# t = (anio - anio_inicio)*k + (estacion - estacion_inicio) + 1.   Ejemplo trimestral desde el 1er trimestre de 1980: 1985, trimestre 3 -> t = 5*4 + 3 = 23.

##& F3.7 Autocorrelacion ----
#@formula-autocorrelacion @autocorrelacion-formula @r-k-formula @formula-r-k @correlacion-con-la-serie-desplazada @cor-x-1-x-2 @head-menos-n @tail-menos-n
# r_k = r( (X_1..X_(n-k)) , (X_(k+1)..X_n) )  = Cov / (sigma_1 sigma_2)  (correlacion lineal de pares (X_t, X_(t+k)) ;  n - k pares).
# En R:  cor(head(x, -k), tail(x, -k))  o  sqrt(summary(lm(head(x,-k) ~ tail(x,-k)))$r.squared) (valor absoluto).   |r_k| cerca de 1 -> ciclo de periodo k.

##& F3.8 Numeros indice simples, propiedades, cambio de base y variacion ----
#@formula-numeros-indice @formula-indice-simple @indice-simple-formula @formula-propiedades-de-indices @formula-cambio-de-base @cambio-de-base-formula @formula-variacion-porcentual @variacion-porcentual-formula @formula-inversion @formula-ciclica @formula-encadenamiento @formula-identidad @tanto-por-ciento-formula @base-100-formula
# I_a/b = X_a / X_b   (en % x100).   Ej.: 148/123 = 1.2033 -> +20.33% respecto a la base.
# Identidad:  I_a/a = 1.   Inversion:  I_a/b = 1 / I_b/a.   Ciclica:  I_a/b * I_b/c * I_c/a = 1.   Encadenamiento:  I_a/b * I_b/c * I_c/d = I_a/d.
# Cambio de base:  I_t/c = I_t/b / I_c/b  (divide cada indice entre el del nuevo periodo base ; el nuevo base vale 100 o 1).
# Variacion porcentual del periodo a respecto a b:  (I_a/b - 1) * 100 %.   Entre dos periodos consecutivos:  (X_t - X_(t-1)) / X_(t-1) * 100.
# Indices COMPUESTOS (extra, no esta en las diapositivas):  Laspeyres  L = suma p1 q0 / suma p0 q0 ;  Paasche  P = suma p1 q1 / suma p0 q1  (0 = ano base, 1 = ano actual).

##& F3.9 Deflacion: valor real y nominal ----
#@formula-deflacion @deflacion-formula @formula-valor-real @valor-real-formula @formula-valor-nominal @valor-nominal-formula @formula-salario-real @salario-real-formula @formula-ipc @dividir-entre-el-ipc-formula @multiplicar-por-el-ipc-formula @ipc-al-reves-formula @formula-poder-adquisitivo @formula-indices-encadenados
# Valor REAL en t0 (ano base, TEMPRANO) = valor NOMINAL en t (TARDIO) / I_t/t0        (I en tanto por uno: 135% = 1.35).
# Valor NOMINAL en t = valor real en t0 * I_t/t0.
# IPC al reves:  si te dan I_t0/t, usa  I_t/t0 = 1 / I_t0/t.
# Salario:  aumento nominal s (en tanto por uno) y precios p :  salario real = (1 + s)/(1 + p)  -> variacion real = (1+s)/(1+p) - 1.   Ej.: s = 0.5 , I = 2 -> 1.5/2 = 0.75 -> -25%.
# Dos indices encadenados:  I_t/t0 = I_t/t1 * I_t1/t0.   Ej. del coche (2006 -> 1969): I_1990/2006 = 75% -> I_2006/1990 = 1/0.75 ; I_2006/1969 = I_2006/1990 * I_1990/1969 = 10/0.75 ;  valor real 1969 = 24000/(10/0.75) = 1800 (suponiendo que el "1906" del enunciado es 2006).
# Poder adquisitivo relativo = 1 / I_t/t0.
