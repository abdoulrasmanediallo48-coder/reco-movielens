library(data.table); library(Matrix)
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

Puf <- Diagonal(x = 1 / rowSums(X)) %*% X
Pfu <- Diagonal(x = 1 / nb) %*% t(X)
l <- match(u, as.character(users))
connus <- u[!is.na(l)]
R0 <- as.matrix(Puf[l[!is.na(l)], ])

marche <- function(a) {
  R <- R0
  for (it in 1:10) {
    Y <- as.matrix(R %*% Pfu)
    R <- (1 - a) * as.matrix(Y %*% Puf) + a * R0
  }
  R
}

evaluer <- function(R, beta) {
  t(sapply(u, function(i) {
    k <- match(i, connus)
    score <- if (!is.na(k)) R[k, ] / nb^beta else numeric(length(films))
    classes <- films[order(-score, -nb)]
    reco <- head(classes[!classes %in% vus[[i]]], 10)
    bon <- reco %in% aimes[[i]]
    ideal <- min(length(aimes[[i]]), 10)
    c(recall = sum(bon) / length(aimes[[i]]),
      ndcg = sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(ideal))))
  }))
}

journal <- data.frame()
meilleur <- 0
for (a in c(0.2, 0.5, 0.8)) {
  R <- marche(a)
  for (beta in c(0, 0.2, 0.4)) {
    r <- evaluer(R, beta)
    ligne <- data.frame(retour = a, beta = beta, t(colMeans(r)))
    print(ligne)
    journal <- rbind(journal, ligne)
    if (ligne$ndcg > meilleur) {
      meilleur <- ligne$ndcg
      saveRDS(r, "data/res_graphe.rds")
    }
  }
}
write.csv(journal, "journal_graphe.csv", row.names = FALSE)
journal[order(-journal$ndcg), ]
for (a in c(0.8, 0.9, 0.95)) {
  R <- marche(a)
  for (beta in c(0.4, 0.6, 0.8)) {
    if (a == 0.8 && beta == 0.4) next
    r <- evaluer(R, beta)
    ligne <- data.frame(retour = a, beta = beta, t(colMeans(r)))
    journal <- rbind(journal, ligne)
    if (ligne$ndcg > meilleur) {
      meilleur <- ligne$ndcg
      saveRDS(r, "data/res_graphe.rds")
    }
  }
}
write.csv(journal, "journal_graphe.csv", row.names = FALSE)
head(journal[order(-journal$ndcg), ])