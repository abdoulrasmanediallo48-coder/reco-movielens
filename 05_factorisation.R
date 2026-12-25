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

evaluer <- function(rang, lambda, alpha) {
  set.seed(2026)
  m <- WRMF$new(rank = rang, lambda = lambda, feedback = "implicit")
  U <- m$fit_transform(X * (1 + alpha), n_iter = 10)
  P <- U %*% m$components
  t(sapply(u, function(i) {
    l <- match(i, as.character(users))
    score <- if (!is.na(l)) P[l, ] else numeric(length(films))
    classes <- films[order(-score, -nb)]
    reco <- head(classes[!classes %in% vus[[i]]], 10)
    bon <- reco %in% aimes[[i]]
    ideal <- min(length(aimes[[i]]), 10)
    c(recall = sum(bon) / length(aimes[[i]]),
      ndcg = sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(ideal))))
  }))
}

g <- expand.grid(rang = c(16, 32, 64), lambda = c(0.1, 1, 10), alpha = c(1, 5, 10, 20))
set.seed(1)
essais <- g[sample(nrow(g), 8), ]
essais$recall <- NA; essais$ndcg <- NA
meilleur <- 0
for (j in 1:8) {
  r <- evaluer(essais$rang[j], essais$lambda[j], essais$alpha[j])
  essais$recall[j] <- mean(r[, "recall"])
  essais$ndcg[j] <- mean(r[, "ndcg"])
  if (essais$ndcg[j] > meilleur) {
    meilleur <- essais$ndcg[j]
    saveRDS(r, "data/res_factorisation.rds")
  }
  print(essais[j, ])
}
write.csv(essais, "journal_factorisation.csv", row.names = FALSE)
essais[order(-essais$ndcg), ]