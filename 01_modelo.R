# Proyecto final Mineria de Datos 1 - Flujo CRISP-DM
# Segmentacion de hogares segun condiciones de vida (EH 2025, INE)
library(cluster)
load("data/eh25.RData")
num <- function(x) as.numeric(unclass(x))   # quita etiquetas

# ---- 1. Preparacion de datos ----
jefes <- eh25p[num(eh25p$s01a_05) == 1, ]   # una fila por hogar: jefe/a
jefes <- data.frame(folio = jefes$folio, estudio = num(jefes$aestudio),
                    ypc = num(jefes$yhogpc), pobre = num(jefes$p0))
v <- eh25v
base <- data.frame(
  folio = v$folio,
  depto = factor(num(v$depto), 1:9, c("Chuquisaca","La Paz","Cochabamba","Oruro",
           "Potosí","Tarija","Santa Cruz","Beni","Pando")),
  area = factor(num(v$area), 1:2, c("Urbana","Rural")),
  factor = num(v$factor),
  pared = as.numeric(num(v$s06a_03) == 1),        # ladrillo / hormigon
  revoque = as.numeric(num(v$s06a_04) == 1),
  agua = as.numeric(num(v$s06a_07) == 1),         # caneria dentro de la vivienda
  # NA en s06a_10 = no tiene bano (salto de cuestionario), se codifica 0
  alcantarillado = as.numeric(num(v$s06a_10) %in% 1),
  basura = as.numeric(num(v$s06a_13) %in% c(5, 6)),
  gas = as.numeric(!num(v$s06a_15) %in% c(1, 2)),  # no usa lena ni guano
  internet = as.numeric(num(v$s06a_19) == 1),
  hacinamiento = num(v$totper) / num(v$s06a_16))   # personas por cuarto
base <- merge(base, jefes, by = "folio")

vars <- c("pared","revoque","agua","alcantarillado","basura","gas",
          "internet","hacinamiento","estudio")
n_inicial <- nrow(base)
base <- base[complete.cases(base[, vars]), ]
Z <- scale(base[, vars])     # estandarizacion (z-score)

# ---- 2. Modelado ----
set.seed(123)
s <- sample(nrow(Z), 3000)   # muestra para silueta, Ward y Hopkins
D <- dist(Z[s, ])

eleccion <- do.call(rbind, lapply(2:7, function(k) {
  m <- kmeans(Z, k, nstart = 25, iter.max = 100, algorithm = "Lloyd")
  data.frame(k = k, wss = m$tot.withinss, r2 = m$betweenss / m$totss,
             silueta = mean(silhouette(m$cluster[s], D)[, 3]))
}))

set.seed(123)
km <- kmeans(Z, 3, nstart = 25, iter.max = 100, algorithm = "Lloyd")
# Ordenar grupos de menor a mayor acceso a servicios
orden <- order(rowSums(km$centers[, 1:7]))
nombres <- c("Precario", "Intermedio", "Consolidado")
base$grupo <- factor(match(km$cluster, orden), 1:3, nombres)

# ---- 3. Evaluacion ----
# Hopkins (cercano a 1 = hay tendencia a agruparse)
hopkins <- function(X, m = 300) {
  U <- apply(X, 2, function(x) runif(m, min(x), max(x)))
  i <- sample(nrow(X), m)
  cerca <- function(p, M) sqrt(min(colSums((t(M) - p)^2)))
  u <- sapply(1:m, function(j) cerca(U[j, ], X))
  w <- sapply(i, function(j) cerca(X[j, ], X[-j, ]))
  sum(u^ncol(X)) / (sum(u^ncol(X)) + sum(w^ncol(X)))
}
set.seed(123)
H <- hopkins(Z)

# Comparacion con jerarquico (Ward) usando el indice de Rand ajustado
rand_ajustado <- function(a, b) {
  t <- table(a, b); c2 <- function(x) sum(choose(x, 2))
  esp <- c2(rowSums(t)) * c2(colSums(t)) / choose(sum(t), 2)
  (c2(t) - esp) / ((c2(rowSums(t)) + c2(colSums(t))) / 2 - esp)
}
ward <- cutree(hclust(D, method = "ward.D2"), 3)
ari <- rand_ajustado(ward, km$cluster[s])

pca <- prcomp(Z)
var_pca <- summary(pca)$importance[2, 1:2]

# Perfil de cada grupo (ponderado con el factor de expansion)
wm <- function(x, w) weighted.mean(x, w, na.rm = TRUE)
perfil <- do.call(rbind, lapply(split(base, base$grupo), function(g) {
  data.frame(grupo = g$grupo[1],
             hogares_pct = 100 * sum(g$factor) / sum(base$factor),
             t(sapply(g[, c(vars, "ypc", "pobre")], wm, w = g$factor)),
             rural = wm(g$area == "Rural", g$factor))
}))
