library(data.table); library(Matrix); library(rsparse)
ech <- fread("data/echantillon.csv")
coupure <- readRDS("data/coupure.rds")
fin_valid <- quantile(ech[timestamp > coupure, timestamp], 0.5, names = FALSE)
train <- ech[timestamp <= coupure]
valid <- ech[timestamp > coupure & timestamp <= fin_valid]
vus <- split(train$movieId, train$userId)
aimes <- valid[rating >= 4]
aimes <- split(aimes$movieId, aimes$userId)
u <- intersect(names(aimes), names(vus))

pos <- train[rating >= 4]
pos <- pos[movieId %in% pos[, .N, by = movieId][N >= 20, movieId]]
users <- unique(pos$userId)
films <- unique(pos$movieId)
X <- sparseMatrix(i = match(pos$userId, users), j = match(pos$movieId, films), x = 1)
nb <- colSums(X)
l <- match(u, as.character(users))
connus <- u[!is.na(l)]
l <- l[!is.na(l)]

mv <- fread("ml-32m/movies.csv")
genres <- strsplit(mv$genres[match(films, mv$movieId)], "|", fixed = TRUE)
noms <- setdiff(unique(unlist(genres)), "(no genres listed)")
B <- t(sapply(genres, function(x) as.numeric(noms %in% x)))
norme <- function(M) { n <- sqrt(rowSums(M^2)); n[n == 0] <- 1; M / n }
Gd <- norme(B)

t_vois <- system.time({
  S <- as.matrix(crossprod(X))
  n <- sqrt(diag(S)); S <- S / outer(n, n); diag(S) <- 0
  Sk <- apply(S, 2, function(s) { s[rank(-s, ties.method = "first") > 20] <- 0; s })
  Mv <- as.matrix(X[l, ] %*% Matrix(Sk, sparse = TRUE))
})[["elapsed"]]
rm(S, Sk); gc()

t_fact <- system.time({
  set.seed(2026)
  m <- WRMF$new(rank = 16, lambda = 1, feedback = "implicit")
  U <- m$fit_transform(X * 2, n_iter = 10)
  Mf <- as.matrix(U %*% m$components)[l, ]
})[["elapsed"]]

debut <- proc.time()[["elapsed"]]
G <- sweep(B, 2, log(nrow(B) / pmax(colSums(B), 1)), "*")
ng <- sqrt(rowSums(G^2)); ng[ng == 0] <- 1
G <- G / ng
profil <- as.matrix(X[l, ] %*% G)
np <- sqrt(rowSums(profil^2)); np[np == 0] <- 1
C <- (profil / np) %*% t(G)
cf <- t(apply(Mf, 1, function(s) (s - min(s)) / (max(s) - min(s))))
Mh <- 0.8 * cf + 0.2 * C
t_hyb <- t_fact + proc.time()[["elapsed"]] - debut

t_graphe <- system.time({
  Puf <- Diagonal(x = 1 / rowSums(X)) %*% X
  Pfu <- Diagonal(x = 1 / nb) %*% t(X)
  R0 <- as.matrix(Puf[l, ])
  R <- R0
  for (it in 1:10) {
    Y <- as.matrix(R %*% Pfu)
    R <- 0.05 * as.matrix(Y %*% Puf) + 0.95 * R0
  }
  Mg <- sweep(R, 2, nb^0.6, "/")
})[["elapsed"]]

listes <- function(M) lapply(u, function(i) {
  k <- match(i, connus)
  score <- if (!is.null(M) && !is.na(k)) M[k, ] else numeric(length(films))
  ordre <- order(-score, -nb)
  head(ordre[!films[ordre] %in% vus[[i]]], 10)
})

modeles <- list(popularite = NULL, voisins = Mv, factorisation = Mf,
                hybride = Mh, graphe = Mg)
temps <- c(0, t_vois, t_fact, t_hyb, t_graphe)
recos <- lapply(modeles, listes)

bilan <- data.frame(modele = names(modeles),
                    ndcg = sapply(recos, function(L) mean(mapply(function(r, i) {
                      bon <- films[r] %in% aimes[[i]]
                      sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(min(length(aimes[[i]]), 10))))
                    }, L, u))),
                    couverture = sapply(recos, function(L) length(unique(unlist(L))) / length(films)),
                    diversite = sapply(recos, function(L) mean(sapply(L, function(r) {
                      s <- tcrossprod(Gd[r, ]); 1 - mean(s[upper.tri(s)])
                    }))),
                    popularite = sapply(recos, function(L) mean(nb[unlist(L)])),
                    secondes = temps)
bilan
write.csv(bilan, "journal_diversite.csv", row.names = FALSE)
saveRDS(list(u = u, films = films, recos = recos), "data/recos.rds")