library(data.table)
ech <- fread("data/echantillon.csv")
coupure <- readRDS("data/coupure.rds")
fin_valid <- quantile(ech[timestamp > coupure, timestamp], 0.5, names = FALSE)
train <- ech[timestamp <= coupure]
valid <- ech[timestamp > coupure & timestamp <= fin_valid]
R <- readRDS("data/recos.rds")
ok <- valid[rating >= 4]
aimes <- split(ok$movieId, ok$userId)
id <- as.integer(R$u)

nd <- sapply(R$recos, function(L) mapply(function(r, i) {
  bon <- R$films[r] %in% aimes[[i]]
  sum(bon / log2(2:11)) / sum(1 / log2(1 + seq_len(min(length(aimes[[i]]), 10))))
}, L, R$u))

hist <- train[, .N, by = userId]
nh <- hist$N[match(id, hist$userId)]
activite <- cut(rank(nh, ties.method = "first"), 3,
                labels = c("peu actif", "moyen", "tres actif"))
deb <- ok[, .(t = min(timestamp)), by = userId]
td <- deb$t[match(id, deb$userId)]
periode <- ifelse(td <= median(td), "debut validation", "fin validation")

tapply(nh, activite, range)

set.seed(2026)
analyser <- function(groupe) {
  rbindlist(lapply(colnames(nd), function(m) {
    rbindlist(lapply(unique(as.character(groupe)), function(g) {
      x <- nd[groupe == g, m]
      b <- replicate(1000, mean(sample(x, replace = TRUE)))
      data.table(modele = m, groupe = g, n = length(x), ndcg = mean(x),
                 bas = quantile(b, 0.025), haut = quantile(b, 0.975),
                 echec_total = mean(x == 0))
    }))
  }))
}

erreurs <- rbind(analyser(activite), analyser(periode))
print(erreurs, nrows = 100)
fwrite(erreurs, "journal_erreurs.csv")