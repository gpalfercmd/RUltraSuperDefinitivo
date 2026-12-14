# TEMA 4   /   PROBABILIDAD                                      Índice ----
# Ctrl+F → busca el número entre corchetes. También puedes usar el índice de RStudio.

# SI EL ENUNCIADO DICE…                                VE A…
# «Lista los resultados», «¿cuántas caras?»           01   Espacio muestral
# «Casos equiprobables», «favorables entre posibles»  02   Laplace
# «Ambos», «alguno», «solo uno», «ninguno»            03   Unión e intersección
# «¿Son independientes?»                              04   Independencia
# «Sabiendo que…», «entre los que…»                   05   Condicionada
# «Primero… y después…», «sin devolver»               06   Árbol y producto
# «Varias máquinas, ¿saldrá defectuosa?»              07   Probabilidad total
# «Ha salido defectuosa, ¿de qué máquina viene?»      08   Bayes
# «Positivo», «síntoma», «sensibilidad»               09   Diagnóstico
# «Elegir un grupo», «ordenar», «sin reemplazo»       10   Combinatoria
# «Exactamente k», «menos de k» con p fija            11   Binomial
# «Alguna vez», «¿cuántos intentos hacen falta?»      12   Repeticiones
# «Simplifica», «demuestra», «tres conjuntos»         13   Leyes y propiedades
# Distribución binomial                               14   Binomial
# Extracciones sin reemplazamiento                    15   Hipergeométrica
# «Media», «varianza», «desviación típica»            16   Fórmulas con parámetros


# [01] Espacio muestral · ¿Qué puede salir? ----
# expand.grid crea una fila por resultado y una columna por dado o moneda.

# NÚMEROS   entero_inicial:entero_final incluye ambos extremos.
dados <- expand.grid(1:6, 1:6, 1:6)
dados                            # ver el espacio muestral
nrow(dados)                      # número de resultados
sumas <- rowSums(dados)          # suma de los dados en cada fila
sum(sumas == 9)                  # cuántas filas suman 9
mean(sumas == 9)                 # qué proporción suma 9

# TEXTO   c("texto1", "texto2", ...) recoge las opciones de cada columna.
opciones <- c("C", "X")
monedas <- expand.grid(opciones, opciones, opciones, opciones)
caras <- rowSums(monedas == "C") # cuenta las C de cada fila

monedas[caras == 2, ]            # muestra las tiradas con exactamente 2 caras
sum(caras == 2)                  # cuenta las tiradas con exactamente 2 caras
mean(caras == 2)                 # proporción de tiradas con exactamente 2 caras

sum(caras == 3)                  # casos con exactamente 3 caras
mean(monedas[[2]] == "C")        # proporción con cara en la segunda moneda
prop.table(table(caras))         # proporción con 0, 1, 2, 3 y 4 caras


# [02] Regla de Laplace · ¿Todos los resultados son igual de probables? ----
# P(A) = casos favorables / casos posibles.
# Con dados, (1,2) y (2,1) cuentan por separado.

sum(sumas == 9) / nrow(dados)   # con los dados de 01, igual que mean(sumas == 9)

# Una bola especial entre N, sin devolver. Su posición es uniforme.
# P(ganar por turnos) = posiciones que te tocan dentro del plazo / N
seq(from = 2, to = 12, by = 3)  # si eres el segundo de tres: 2, 5, 8, 11

# Si un dado está trucado, suma las probabilidades de las caras favorables.
pesos <- c(2, 1, 1, 1, 1, 1)   # el 1 tiene el doble de peso
prob <- pesos / sum(pesos)
sum(prob[c(1, 3, 5)])           # P(impar)


# [03] Unión e intersección · ¿Qué condiciones se cumplen a la vez? ----
# A y B guardan TRUE o FALSE por fila. PA y PB guardan un número cada una.
# Ejemplo con un dado justo. Cambia las dos condiciones por las tuyas.

dado <- 1:6
A <- dado %% 2 == 0             # par: resto al dividir entre 2 igual a 0
B <- dado >= 4                  # 4 o más
PA <- mean(A)
PB <- mean(B)

# CON FILAS EQUIPROBABLES        SI TE DAN PROBABILIDADES
PAB <- mean(A & B)              # ambos          P(A ∩ B) = PA + PB − P(unión)
mean(A | B)                     # alguno         PA + PB − PAB
mean(!A)                        # no A           1 − PA
mean(!A & !B)                   # ninguno        1 − P(unión)
mean(A & !B)                    # solo A         PA − PAB
mean(!A & B)                    # solo B         PB − PAB
mean(xor(A, B))                 # solo uno       PA + PB − 2·PAB

dado[A & B]                     # ver los resultados comunes
intersect(c(2, 4, 6), c(4, 5, 6)) # resultados comunes de dos listas


# [04] Independencia · ¿Saber B cambia la probabilidad de A? ----
# Independientes si P(A ∩ B) = P(A) × P(B).
# Si P(B)>0, equivale a P(A|B)=P(A).
# Usa las condiciones A y B de 03. Calcula el cruce antes de comparar.

Pinterseccion <- mean(A & B)
producto <- mean(A) * mean(B)
c(Pinterseccion, producto)      # mira los dos valores antes de redondear
isTRUE(all.equal(Pinterseccion, producto)) # compara con tolerancia numérica

# Para tres sucesos comprueba AB, AC y BC. Además, P(ABC) = PA × PB × PC.
# Si son independientes, también lo son al complementar uno o los dos.
# Incompatibles → ningún caso común. Si ambos tienen P positiva, son dependientes.


# [05] Condicionada · Ya sabes que B ha ocurrido ----
# P(A | B) = P(A ∩ B) / P(B), con P(B)>0.
# En una tabla: casilla / total de la fila o columna que te fijan.
# Los siguientes comandos usan los datos del apartado 03.

mean(A[B])                      # de las filas con B, proporción que cumple A
PAB / PB                        # mismo cálculo con probabilidades
PAB / PA                        # al revés, P(B | A), si PA > 0


# [06] Árbol y regla del producto · ¿Qué pasa en varias etapas? ----
# Un camino → multiplica sus ramas. Varios caminos excluyentes → suma.
# P(A ∩ B) = P(A) × P(B | A).

Paprobar_1 <- 0.7
Paprobar_2con1 <- 0.9           # si apruebo el primero
Paprobar_2sin1 <- 0.8           # si suspendo el primero

ambos <- Paprobar_1 * Paprobar_2con1
ninguno <- (1 - Paprobar_1) * (1 - Paprobar_2sin1)
solo_1 <- Paprobar_1 * (1 - Paprobar_2con1)
solo_2 <- (1 - Paprobar_1) * Paprobar_2sin1
solo_1 + solo_2                 # exactamente uno
1 - ninguno                     # al menos uno

# Sin devolución, actualiza la urna.
10/14                           # segunda blanca DADA la primera negra
(5/15) * (10/14)                # primera negra Y segunda blanca


# [07] Probabilidad total · Conoces los orígenes y buscas el resultado ----
# P(D) = suma de todos los caminos que terminan en D.
# Cada camino = P(origen) × P(D | origen).
# Los orígenes cubren todo y no se solapan.

peso <- c(A = 0.6, B = 0.4)    # qué parte fabrica cada máquina
tasa <- c(A = 0.02, B = 0.05)  # qué parte sale defectuosa en cada una
caminos <- peso * tasa          # empareja los datos en el mismo orden
sum(caminos)                    # P(defectuosa)

# Si cambias una bola de urna, actualiza los recuentos según el color que pasa.
# Si falta una tasa: (total − suma de caminos conocidos) / su peso.


# [08] Bayes · Conoces el resultado y buscas de dónde viene ----
# P(A | D) = camino A → D / suma de probabilidades que llegan a D
#          = P(A) × P(D | A) / P(D), con P(D) > 0

caminos <- c(A = 0.6, B = 0.4) * c(0.02, 0.05)
caminos["A"] / sum(caminos)     # P(A | defectuosa)
caminos / sum(caminos)          # posterior de cada origen
names(caminos)[caminos == max(caminos)]  # origen más probable o empate

# Lote de una máquina, piezas independientes dado el origen.
p <- c(A = 0.02, B = 0.05)
m <- 4                          # piezas del lote
tasa <- 1 - (1 - p)^m           # alguna mala
# Para ninguna usa (1 - p)^m. Para todas usa p^m.
caminos <- c(A = 0.6, B = 0.4) * tasa
caminos["B"] / sum(caminos)     # P(B | alguna mala)


# [09] Pruebas diagnósticas · ¿Qué significa el resultado del test? ----
# P(enfermo | +) = positivos enfermos / todos los positivos.

prev <- 0.10                    # prevalencia: P(enfermo)
se <- 0.95                      # sensibilidad: P(+ | enfermo)
sp <- 0.90                      # especificidad: P(− | sano)

positivo <- prev * se + (1 - prev) * (1 - sp)

prev * se / positivo                  # P(enfermo | +)
prev * (1 - se) / (1 - positivo)     # P(enfermo | −)
(1 - prev) * sp / (1 - positivo)     # P(sano | −)


# [10] Combinatoria · ¿Importa el orden? ----
n <- 6                          # objetos disponibles
k <- 2                          # cuántos eliges

choose(n, k)                    # grupo sin orden ni repetición
factorial(n) / factorial(n-k)   # importa el orden, sin repetir
n^k                             # importa el orden, puedes repetir
factorial(n)                    # ordenar todos los objetos distintos
factorial(3) / factorial(2)     # ordenar 1,4,4: el 4 se repite dos veces

# Sin devolución: elegir malas y buenas y dividir entre los grupos posibles.
choose(3, 1) * choose(17, 3) / choose(20, 4)
dhyper(1, 3, 17, 4)             # malas pedidas, malas, buenas, total extraído


# [11] Binomial · ¿Cuántos éxitos hay en n intentos independientes? ----
# p constante. P(X = k) = choose(n,k) × p^k × (1−p)^(n−k).

n <- 25                         # intentos
k <- 2                          # éxitos que pide el enunciado
p <- 0.03                       # probabilidad por intento

dbinom(k, n, p)                              # exactamente k
pbinom(k, n, p)                              # como máximo k
pbinom(k - 1, n, p)                          # menos de k
pbinom(k - 1, n, p, lower.tail = FALSE)      # al menos k
pbinom(k, n, p, lower.tail = FALSE)          # más de k


# [12] Repeticiones · ¿Al menos uno? ¿Cuántos intentos? ----
# P(alguno) = 1 − P(ninguno).
# Para intentos independientes con p constante.

p <- 0.03                       # éxito = encontrar un defecto
q <- 1 - p                      # fallo = sale bueno
n <- 10                         # intentos
k <- 5                          # posición del primer éxito

q^n                             # ninguno
1 - q^n                         # al menos uno
p^n                             # todos
q^(k - 1) * p                   # primero en el intento k

# MÍNIMO DE INTENTOS: 1 − q^n ≥ objetivo.
objetivo <- 0.95
x <- log(1 - objetivo) / log(q)

ceiling(x)                      # alcanzar el objetivo (≥)
floor(x) + 1                    # superar el objetivo (>), incluso si x es entero

# Si 0 < q < 1, q^n → 0.
# Algún éxito a lo largo de infinitos intentos tiene probabilidad 1.
# Serie geométrica: 1 + q + q² + … = 1 / (1−q) si |q| < 1.


# [13] Leyes y propiedades · Simplificar o demostrar ----
# E = seguro, ∅ = imposible, Aᶜ = no A.
# Con n resultados hay 2^n sucesos.
# Kolmogórov: P(A) ≥ 0, P(E) = 1.
# Para sucesos disjuntos se suman probabilidades.
# Si A ⊆ B, P(A) ≤ P(B).
# Siempre 0 ≤ P(A) ≤ 1 y P(∅) = 0.

# De Morgan:
# (A ∪ B)ᶜ = Aᶜ ∩ Bᶜ
# (A ∩ B)ᶜ = Aᶜ ∪ Bᶜ

# Repetición:
# A ∪ A = A
# A ∩ A = A

# Complemento:
# A ∪ Aᶜ = E
# A ∩ Aᶜ = ∅
# (Aᶜ)ᶜ = A

# Identidades:
# A ∪ ∅ = A
# A ∩ E = A
# A ∪ E = E
# A ∩ ∅ = ∅

# Absorción:
# A ∪ (A ∩ B) = A
# A ∩ (A ∪ B) = A

# Distributiva:
# A ∩ (B ∪ C) = (A ∩ B) ∪ (A ∩ C)

# Tres conjuntos:
# P(A ∪ B ∪ C) = PA + PB + PC − PAB − PAC − PBC + PABC
# Si piden cuántos quedan fuera, resta la unión al total de personas.

#[14] Distribuciones----
# Distribución binomial ----
dbinom(4, 10, 0.5)                       # P(X = 4) = 0.2050781
pbinom(2, 10, 0.5, lower.tail = TRUE)    # P(X <= 2), cola izquierda
pbinom(2, 10, 0.5, lower.tail = FALSE)   # P(X > 2), cola derecha


# Hipergeométrica ----
# Ejercicio: almacén con 18 componentes, 5 defectuosos.
# Se extraen 5 SIN reemplazamiento.
# X = número de defectuosos en la muestra.
#
# dhyper(k, K, N-K, n) → P(X = k)
# k   = defectuosos que te piden en la muestra
# K   = defectuosos que hay en total en el almacén
# N-K = buenos que hay en total en el almacén
# n   = tamaño de la muestra que se extrae

# a) Exactamente 2 defectuosos
dhyper(2, 5, 13, 5)

# b) Ningún defectuoso
dhyper(0, 5, 13, 5)

# c) Al menos un defectuoso
phyper(0, 5, 13, 5, lower.tail = FALSE)

# d) P(X = 2 | X >= 1)
dhyper(2, 5, 13, 5) / phyper(0, 5, 13, 5, lower.tail = FALSE)

# Geométrica ----
# Elisa: 3 de cada 75 bombillas son defectuosas → p = 0.04
# X = nº de bombilla en la que sale la primera defectuosa

p <- 3/75                          # 0.04
k <- 6

# P(X = 6): la primera defectuosa es la 6.ª
dgeom(k - 1, p)                    # 0.0326

# P(X <= 6): la primera defectuosa aparece como mucho en la 6.ª
pgeom(k - 1, p)                          # 0.2172   (= 1 - 0.96^6)
# P(X > 10): hay que revisar más de 10 bombillas
pgeom(10 - 1, p, lower.tail = FALSE)     # 0.6648   (= 0.96^10)

# Poisson ----
# Ejemplo: un call center recibe de media 3 llamadas por minuto.
# X = nº de llamadas en 1 minuto  →  X ~ Poisson(λ = 3)
#
# dpois(x, lambda)  → P(X = x)    probabilidad de EXACTAMENTE x sucesos
# ppois(x, lambda)  → P(X <= x)   probabilidad acumulada ("x o menos")
#   x      = nº de sucesos que me piden (0, 1, 2...)
#   lambda = nº medio de sucesos EN EL INTERVALO que me piden (hay que ajustarlo)

dpois(2, 3)                       # P(X = 2)  = 0.2240
#     ↑  ↑
#     |  └ lambda = 3 llamadas de media por minuto
#     └─── x = 2 llamadas exactamente

ppois(2, 3)                       # P(X <= 2) = 0.4232
#     ↑  ↑
#     |  └ lambda = 3 (el mismo)
#     └─── x = 2: suma P(0) + P(1) + P(2), es decir "como máximo 2 llamadas"

ppois(2, 3, lower.tail = FALSE)   # P(X > 2)  = 0.5768
# lower.tail = FALSE da la cola contraria: P(X > 2) = P(X >= 3) = 1 - ppois(2, 3)
# (ojo: es "MÁS de 2", no "al menos 2")

#Aproximaciones----
# n > 30 y np < 5            =>  B(n,p) ≈ P(np)
# n > 30 y nq < 5            =>  B(n,q) ≈ P(nq)
# n > 30 y np >= 5 y nq >= 5 =>  B(n,p) ≈ N(np, raiz(npq))


# [15] Media, varianza y desviación típica · con fórmulas ----
# Escribe las fórmulas con los PARÁMETROS (p, q, n, lambda...) y no con números sueltos.
# Así solo cambias los datos de arriba y todo se actualiza.
# desviación típica = raíz de la varianza  →  sqrt(varianza)

# RESUMEN                  media           varianza            desv. típica
# Bernoulli(p)             p               p·q                 sqrt(p·q)
# Binomial B(n,p)          n·p             n·p·q               sqrt(n·p·q)
# Geométrica(p)            1/p             q/p^2               sqrt(q)/p
# Poisson(lambda)          lambda          lambda              sqrt(lambda)
# Uniforme U(a,b)          (a+b)/2         (k^2 - 1)/12        sqrt((k^2 - 1)/12)
# Hipergeométrica          n·K/N           n·(K/N)·(1-K/N)·(N-n)/(N-1)
# En todas: q = 1 - p, k = nº de valores = b - a + 1 (enteros consecutivos).

# ---- Bernoulli ---------------------------------------------------
p <- 0.03
q <- 1 - p
mu     <- p                       # media            = 0.03
sigma2 <- p * q                   # varianza         = 0.0291
sigma  <- sqrt(p * q)             # desviación típica = 0.1706

# ---- Binomial B(n, p) --------------------------------------------
n <- 10
p <- 0.5
q <- 1 - p
mu     <- n * p                   # media            = 5
sigma2 <- n * p * q               # varianza         = 2.5
sigma  <- sqrt(n * p * q)         # desviación típica = 1.5811

# ---- Geométrica (p) ----------------------------------------------
p <- 0.04
q <- 1 - p
mu     <- 1 / p                   # media            = 25      (en vez de 1/0.04)
sigma2 <- q / p^2                 # varianza         = 600
sigma  <- sqrt(q) / p             # desviación típica = 24.4949

# ---- Poisson (lambda) --------------------------------------------
lambda <- 3
mu     <- lambda                  # media            = 3
sigma2 <- lambda                  # varianza         = 3  (igual que la media)
sigma  <- sqrt(lambda)            # desviación típica = 1.7321

# ---- Uniforme discreta U(a, b), valores enteros consecutivos ------
a <- 1
b <- 6
k <- b - a + 1                    # nº de valores = 6
mu     <- (a + b) / 2             # media            = 3.5
sigma2 <- (k^2 - 1) / 12          # varianza         = 2.9167
sigma  <- sqrt((k^2 - 1) / 12)    # desviación típica = 1.7078

# ---- Hipergeométrica (N total, K especiales, n extraídos) --------
N <- 18
K <- 5
n <- 5
mu     <- n * K / N                              # media     = 1.3889
sigma2 <- n * (K/N) * (1 - K/N) * (N - n)/(N - 1)  # varianza  = 0.7671
sigma  <- sqrt(sigma2)                           # desv. típica = 0.8758

# ---- Fórmula general: cualquier variable discreta con su tabla ---
x <- c(0, 1, 2)                   # valores
f <- c(0.25, 0.5, 0.25)           # sus probabilidades f(x)
mu     <- sum(x * f)              # media: Σ x·f(x)                 = 1
sigma2 <- sum(x^2 * f) - mu^2     # varianza: Σ x²·f(x) − μ²        = 0.5
sigma  <- sqrt(sigma2)            # desviación típica               = 0.7071

# ---- Transformación lineal Y = aX + b ----------------------------
# E(aX + b) = a·E(X) + b        Var(aX + b) = a^2 · Var(X)
a <- 2; b <- 3
a * mu + b                        # media de Y     = 5
a^2 * sigma2                      # varianza de Y  = 2
abs(a) * sigma                    # desv. típica de Y (el valor absoluto de a)