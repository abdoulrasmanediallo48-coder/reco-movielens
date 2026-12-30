# Prépare le petit fichier utilisé par l'application (app/modele.rds)
library(data.table); library(Matrix)

ech <- fread("data/echantillon.csv")
pos <- ech[rating >= 4]
pos <- pos[movieId %in% pos[, .N, by = movieId][N >= 20, movieId]]
users <- unique(pos$userId); films <- unique(pos$movieId)
X <- sparseMatrix(i = match(pos$userId, users), j = match(pos$movieId, films), x = 1)

S <- as.matrix(crossprod(X))
n <- sqrt(diag(S)); S <- S / outer(n, n); diag(S) <- 0
Sk <- apply(S, 2, function(s) { s[rank(-s, ties.method = "first") > 20] <- 0; s })
rm(S); gc()

mv <- fread("ml-32m/movies.csv")
info <- mv[match(films, mv$movieId)]
genres <- strsplit(info$genres, "|", fixed = TRUE)
noms <- setdiff(unique(unlist(genres)), "(no genres listed)")
G <- t(sapply(genres, function(g) as.numeric(noms %in% g)))
norme <- sqrt(rowSums(G^2)); norme[norme == 0] <- 1
G <- G / norme

dir.create("app", showWarnings = FALSE)
saveRDS(list(titres = info$title, nb = colSums(X), G = G,
             Sk = Matrix(Sk, sparse = TRUE)), "app/modele.rds")
file.copy(c("journal_test.csv", "journal_diversite.csv"), "app", overwrite = TRUE)
cat("Films :", length(films), "\n")
