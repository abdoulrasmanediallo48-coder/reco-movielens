library(data.table); library(Matrix); library(rsparse)
ech <- fread("data/echantillon.csv")
coupure <- readRDS("data/coupure.rds")
fin_valid <- quantile(ech[timestamp > coupure, timestamp], 0.5, names = FALSE)
train <- ech[timestamp <= fin_valid]
test <- ech[timestamp > fin_valid]
vus <- split(train$movieId, train$userId)
ok <- test[rating >= 4]
aimes <- split(ok$movieId, ok$userId)
u <- intersect(names(aimes), names(vus))

pos <- train[rating >= 4]
pos <- pos[movieId %in% pos[, .N, by = movieId][N >= 20, movieId]]
users <- unique(pos$userId); films <- unique(pos$movieId)
X <- sparseMatrix(i = match(pos$userId, users), j = match(pos$movieId, films), x = 1)
nb <- colSums(X)
l <- match(u, as.character(users))
connus <- u[!is.na(l)]; l <- l[!is.na(l)]

mv <- fread("ml-32m/movies.csv")
genres <- strsplit(mv$genres[match(films, mv$movieId)], "|", fixed = TRUE)
noms <- setdiff(unique(unlist(genres)), "(no genres listed)")
B <- t(sapply(genres, function(g) as.numeric(noms %in% g)))
norme <- function(M) { n <- sqrt(rowSums(M^2)); n[n == 0] <- 1; M / n }

G <- norme(t(t(B) * log(nrow(B) / pmax(colSums(B), 1))))

S <- as.matrix(crossprod(X))
n <- sqrt(diag(S)); S <- S / outer(n, n); diag(S) <- 0
Sk <- apply(S, 2, function(s) { s[rank(-s, ties.method = "first") > 20] <- 0; s })
Mv <- as.matrix(X[l, ] %*% Matrix(Sk, sparse = TRUE))
rm(S); gc()

set.seed(2026)
m <- WRMF$new(rank = 16, lambda = 1, feedback = "implicit")
U <- m$fit_transform(X * 2, n_iter = 10)
Mf <- as.matrix(U %*% m$components)[l, ]

cf <- t(apply(Mf, 1, function(s) (s - min(s)) / (max(s) - min(s))))
profil <- norme(as.matrix(tcrossprod(X[l, ], t(G))))
Mh <- 0.8 * cf + 0.2 * tcrossprod(profil, G)

Puf <- Diagonal(x = 1 / rowSums(X)) %*% X
Pfu <- Diagonal(x = 1 / nb) %*% t(X)
R0 <- as.matrix(Puf[l, ]); R <- R0
for (it in 1:10) {
  Y <- as.matrix(R %*% Pfu)
  Z <- as.matrix(Y %*% Puf)
  R <- Z / 20 + R0 - R0 / 20
}
Mg <- sweep(R, 2, nb^0.6, "/")

evaluer <- function(M) t(sapply(u, function(i) {
  k <- match(i, connus)
  score <- if (!is.null(M) && !is.na(k)) M[k, ] else numeric(length(films))
  classes <- films[order(-score, -nb)]
  bon <- head(classes[!classes %in% vus[[i]]], 10) %in% aimes[[i]]
  c(recall = sum(bon) / length(aimes[[i]]),
    ndcg = sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(min(length(aimes[[i]]), 10)))))
}))
res <- lapply(list(popularite = NULL, voisins = Mv, factorisation = Mf,
                   hybride = Mh, graphe = Mg), evaluer)

set.seed(2026)
ic <- function(x) {
  b <- replicate(1000, colMeans(x[sample(nrow(x), replace = TRUE), ]))
  data.frame(mesure = colnames(x), valeur = colMeans(x),
             bas = apply(b, 1, quantile, 0.025), haut = apply(b, 1, quantile, 0.975))
}
paires <- list("voisins - popularite" = res$voisins - res$popularite,
               "factorisation - voisins" = res$factorisation - res$voisins,
               "hybride - factorisation" = res$hybride - res$factorisation,
               "graphe - factorisation" = res$graphe - res$factorisation)
bilan <- rbindlist(lapply(c(res, paires), ic), idcol = "modele")
cat("utilisateurs evalues :", length(u), "\n")
print(as.data.frame(bilan), digits = 3, row.names = FALSE)
fwrite(bilan, "journal_test.csv")
saveRDS(res, "data/res_test.rds")