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

mv <- fread("ml-32m/movies.csv")
genres <- strsplit(mv$genres[match(films, mv$movieId)], "|", fixed = TRUE)
noms <- setdiff(unique(unlist(genres)), "(no genres listed)")
G <- t(sapply(genres, function(x) as.numeric(noms %in% x)))
G <- sweep(G, 2, log(nrow(G) / pmax(colSums(G), 1)), "*")
ng <- sqrt(rowSums(G^2)); ng[ng == 0] <- 1
G <- G / ng

set.seed(2026)
m <- WRMF$new(rank = 16, lambda = 1, feedback = "implicit")
U <- m$fit_transform(X * 2, n_iter = 10)
P <- as.matrix(U %*% m$components)
profil <- as.matrix(X %*% G)
np <- sqrt(rowSums(profil^2)); np[np == 0] <- 1
C <- (profil / np) %*% t(G)

evaluer <- function(w) {
  t(sapply(u, function(i) {
    l <- match(i, as.character(users))
    score <- numeric(length(films))
    if (!is.na(l)) {
      cf <- (P[l, ] - min(P[l, ])) / (max(P[l, ]) - min(P[l, ]))
      score <- (1 - w) * cf + w * C[l, ]
    }
    classes <- films[order(-score, -nb)]
    reco <- head(classes[!classes %in% vus[[i]]], 10)
    bon <- reco %in% aimes[[i]]
    ideal <- min(length(aimes[[i]]), 10)
    c(recall = sum(bon) / length(aimes[[i]]),
      ndcg = sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(ideal))))
  }))
}

poids <- c(0, 0.05, 0.1, 0.2, 0.3)
res <- lapply(poids, evaluer)
journal <- data.frame(poids = poids, t(sapply(res, colMeans)))
journal
write.csv(journal, "journal_hybride.csv", row.names = FALSE)
saveRDS(res[[which.max(journal$ndcg)]], "data/res_hybride.rds")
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

mv <- fread("ml-32m/movies.csv")
genres <- strsplit(mv$genres[match(films, mv$movieId)], "|", fixed = TRUE)
noms <- setdiff(unique(unlist(genres)), "(no genres listed)")
G <- t(sapply(genres, function(x) as.numeric(noms %in% x)))
G <- sweep(G, 2, log(nrow(G) / pmax(colSums(G), 1)), "*")
ng <- sqrt(rowSums(G^2)); ng[ng == 0] <- 1
G <- G / ng

set.seed(2026)
m <- WRMF$new(rank = 16, lambda = 1, feedback = "implicit")
U <- m$fit_transform(X * 2, n_iter = 10)
P <- as.matrix(U %*% m$components)
profil <- as.matrix(X %*% G)
np <- sqrt(rowSums(profil^2)); np[np == 0] <- 1
C <- (profil / np) %*% t(G)

evaluer <- function(w) {
  t(sapply(u, function(i) {
    l <- match(i, as.character(users))
    score <- numeric(length(films))
    if (!is.na(l)) {
      cf <- (P[l, ] - min(P[l, ])) / (max(P[l, ]) - min(P[l, ]))
      score <- (1 - w) * cf + w * C[l, ]
    }
    classes <- films[order(-score, -nb)]
    reco <- head(classes[!classes %in% vus[[i]]], 10)
    bon <- reco %in% aimes[[i]]
    ideal <- min(length(aimes[[i]]), 10)
    c(recall = sum(bon) / length(aimes[[i]]),
      ndcg = sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(ideal))))
  }))
}

poids <- c(0, 0.05, 0.1, 0.2, 0.3)
res <- lapply(poids, evaluer)
journal <- data.frame(poids = poids, t(sapply(res, colMeans)))
journal
write.csv(journal, "journal_hybride.csv", row.names = FALSE)
saveRDS(res[[which.max(journal$ndcg)]], "data/res_hybride.rds")
f <- readRDS("data/res_factorisation.rds")
h <- readRDS("data/res_hybride.rds")
d <- h - f
colMeans(d)
set.seed(2026)
boot <- replicate(1000, colMeans(d[sample(nrow(d), replace = TRUE), ]))
apply(boot, 1, quantile, c(0.025, 0.975))