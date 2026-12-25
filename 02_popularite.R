library(data.table)
ech <- fread("data/echantillon.csv")
coupure <- readRDS("data/coupure.rds")
fin_valid <- quantile(ech[timestamp > coupure, timestamp], 0.5, names = FALSE)

train <- ech[timestamp <= coupure]
valid <- ech[timestamp > coupure & timestamp <= fin_valid]

pop <- train[rating >= 4, .N, by = movieId][order(-N, movieId), movieId]
vus <- split(train$movieId, train$userId)
aimes <- valid[rating >= 4]
aimes <- split(aimes$movieId, aimes$userId)
u <- intersect(names(aimes), names(vus))

res <- t(sapply(u, function(i) {
  reco <- head(pop[!pop %in% vus[[i]]], 10)
  bon <- reco %in% aimes[[i]]
  ideal <- min(length(aimes[[i]]), 10)
  c(recall = sum(bon) / length(aimes[[i]]),
    ndcg = sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(ideal))))
}))

length(u)
colMeans(res)
set.seed(2026)
boot <- replicate(1000, colMeans(res[sample(nrow(res), replace = TRUE), ]))
apply(boot, 1, quantile, c(0.025, 0.975))
saveRDS(res, "data/res_popularite.rds")



