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
X <- sparseMatrix(i = match(pos$userId, users), j = match(pos$movieId, films),
                  x = 1, dimnames = list(users, films))
S <- as.matrix(crossprod(X))
n <- sqrt(diag(S))
S <- S / outer(n, n)
diag(S) <- 0
nb <- colSums(X)

evaluer <- function(k) {
  Sk <- apply(S, 2, function(s) { s[rank(-s, ties.method = "first") > k] <- 0; s })
  P <- as.matrix(X[intersect(u, rownames(X)), ] %*% Matrix(Sk, sparse = TRUE))
  t(sapply(u, function(i) {
    score <- if (i %in% rownames(P)) P[i, ] else numeric(length(films))
    classes <- films[order(-score, -nb)]
    reco <- head(classes[!classes %in% vus[[i]]], 10)
    bon <- reco %in% aimes[[i]]
    ideal <- min(length(aimes[[i]]), 10)
    c(recall = sum(bon) / length(aimes[[i]]),
      ndcg = sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(ideal))))
  }))
}

resultats <- list()
for (k in c(20, 50, 100)) {
  resultats[[as.character(k)]] <- evaluer(k)
  print(k)
  print(colMeans(resultats[[as.character(k)]]))
}
saveRDS(resultats, "data/res_voisins.rds")