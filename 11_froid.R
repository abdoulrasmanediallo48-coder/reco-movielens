library(data.table); library(Matrix)
ech <- fread("data/echantillon.csv")
coupure <- readRDS("data/coupure.rds")
fin_valid <- quantile(ech[timestamp > coupure, timestamp], 0.5, names = FALSE)
train <- ech[timestamp <= coupure]
valid <- ech[timestamp > coupure & timestamp <= fin_valid]
vus <- split(train$movieId, train$userId)
ok <- valid[rating >= 4]
aimes <- split(ok$movieId, ok$userId)
u <- intersect(names(aimes), names(vus))

pos <- train[rating >= 4]
pos <- pos[movieId %in% pos[, .N, by = movieId][N >= 20, movieId]]
films <- unique(pos$movieId)
appr <- pos[!userId %in% as.integer(u)]
users <- unique(appr$userId)
X <- sparseMatrix(i = match(appr$userId, users), j = match(appr$movieId, films),
                  x = 1, dims = c(length(users), length(films)))
nb <- colSums(X)
S <- as.matrix(crossprod(X))
n <- sqrt(diag(S)); n[n == 0] <- 1
S <- S / outer(n, n); diag(S) <- 0
Sk <- apply(S, 2, function(s) { s[rank(-s, ties.method = "first") > 20] <- 0; s })
setorder(pos, timestamp)
hist <- split(pos$movieId, pos$userId)

for (k in c(0, 1, 3, 5, 10)) {
  x <- sapply(u, function(i) {
    j <- match(tail(hist[[i]], k), films)
    score <- colSums(Sk[j, , drop = FALSE])
    ordre <- films[order(-score, -nb)]
    bon <- head(ordre[!ordre %in% vus[[i]]], 10) %in% aimes[[i]]
    sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(min(length(aimes[[i]]), 10))))
  })
  cat("films connus:", k, " ndcg:", round(mean(x), 3), "\n")
  write.table(data.frame(films_connus = k, ndcg = mean(x)), "journal_froid.csv",
              sep = ",", row.names = FALSE, col.names = k == 0, append = k > 0)}

nouveaux <- setdiff(valid$movieId, train$movieId)
mv <- fread("ml-32m/movies.csv")
tous <- c(films, nouveaux)
genres <- strsplit(mv$genres[match(tous, mv$movieId)], "|", fixed = TRUE)
noms <- setdiff(unique(unlist(genres)), "(no genres listed)")
B <- t(sapply(genres, function(g) as.numeric(noms %in% g)))
G <- sweep(B, 2, log(nrow(B) / pmax(colSums(B), 1)), "*")
ng <- sqrt(rowSums(G^2)); ng[ng == 0] <- 1
G <- G / ng
Gn <- G[-seq_along(films), ]

set.seed(2026)
res <- lapply(u, function(i) {
  cible <- intersect(aimes[[i]], nouveaux)
  j <- match(hist[[i]], films)
  if (!length(cible) || !length(j)) return(NULL)
  score <- as.vector(Gn %*% colSums(G[j, , drop = FALSE]))
  reco <- nouveaux[head(order(-score, runif(length(score))), 10)]
  sum(reco %in% cible) / length(cible)
})
r <- unlist(res)
c(nouveaux_films = length(nouveaux), utilisateurs = length(r),
  recall = mean(r), hasard = 10 / length(nouveaux))
write.csv(data.frame(nouveaux_films = length(nouveaux), utilisateurs = length(r),
                     recall = mean(r), hasard = 10 / length(nouveaux)),
          "journal_froid_films.csv", row.names = FALSE)