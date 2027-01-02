library(data.table); library(Matrix); library(rsparse); library(xgboost)
ech <- fread("data/echantillon.csv")
coupure <- readRDS("data/coupure.rds")
fin_valid <- quantile(ech[timestamp > coupure, timestamp], 0.5, names = FALSE)
train <- ech[timestamp <= coupure]
valid <- ech[timestamp > coupure & timestamp <= fin_valid]
vus <- split(train$movieId, train$userId)
ok <- valid[rating >= 4]
u <- intersect(as.character(unique(ok$userId)), names(vus))

pos <- train[rating >= 4]
pos <- pos[movieId %in% pos[, .N, by = movieId][N >= 20, movieId]]
users <- unique(pos$userId); films <- unique(pos$movieId)
X <- sparseMatrix(i = match(pos$userId, users), j = match(pos$movieId, films), x = 1)
nb <- colSums(X)
l <- match(u, as.character(users))
connus <- u[!is.na(l)]; l <- l[!is.na(l)]

mv <- fread("ml-32m/movies.csv")
info <- mv[match(films, mv$movieId)]
titres <- trimws(info$title)
annee <- suppressWarnings(as.numeric(substr(titres, nchar(titres) - 4, nchar(titres) - 1)))
genres <- strsplit(info$genres, "|", fixed = TRUE)
noms <- setdiff(unique(unlist(genres)), "(no genres listed)")
B <- t(sapply(genres, function(g) as.numeric(noms %in% g)))
norme <- function(M) { n <- sqrt(rowSums(M^2)); n[n == 0] <- 1; M / n }
G <- norme(t(t(B) * log(nrow(B) / pmax(colSums(B), 1))))
profil <- norme(as.matrix(tcrossprod(X[l, ], t(G))))
gen <- tcrossprod(profil, G)

S <- as.matrix(crossprod(X))
n <- sqrt(diag(S)); S <- S / outer(n, n); diag(S) <- 0
Sk <- apply(S, 2, function(s) { s[rank(-s, ties.method = "first") > 20] <- 0; s })
rm(S); gc()
mm <- function(M) t(apply(M, 1, function(s) (s - min(s)) / max(max(s) - min(s), 1e-12)))
vois <- mm(as.matrix(X[l, ] %*% Matrix(Sk, sparse = TRUE)))

set.seed(2026)
m <- WRMF$new(rank = 16, lambda = 1, feedback = "implicit")
U <- m$fit_transform(X * 2, n_iter = 10)
cf <- mm(as.matrix(U %*% m$components)[l, ])

don <- rbindlist(lapply(seq_along(connus), function(k) {
  libres <- which(!films %in% vus[[connus[k]]])
  j <- unique(c(head(libres[order(-cf[k, libres])], 20), sample(libres, 50)))
  data.table(k = k, film = j, score = cf[k, j], popularite = log(nb[j]),
             voisins = vois[k, j], genres = gen[k, j], annee = annee[j])
}))
vars <- c("popularite", "voisins", "genres", "annee")
Z <- as.matrix(don[, ..vars])
app <- don$k %in% sample(length(connus), round(0.8 * length(connus)))
mod <- xgb.train(params = list(objective = "reg:squarederror", max_depth = 4, eta = 0.1),
                 data = xgb.DMatrix(Z[app, ], label = don$score[app]), nrounds = 150)

y <- don$score[!app]
p <- predict(mod, xgb.DMatrix(Z[!app, ]))
r2 <- 1 - sum((y - p)^2) / sum((y - mean(y))^2)
sh <- predict(mod, xgb.DMatrix(Z[!app, ]), predcontrib = TRUE)
imp <- setNames(colMeans(abs(sh[, 1:4])), vars)
write.csv(data.frame(variable = vars, importance = imp), "journal_importance.csv", row.names = FALSE)
write.csv(data.frame(r2 = r2), "journal_r2.csv", row.names = FALSE)

sous <- Z[sample(nrow(Z), 3000), ]
tracer <- function() {
  par(mfrow = c(1, 3))
  for (v in c("voisins", "popularite", "genres")) {
    grille <- quantile(Z[, v], seq(0.05, 0.95, length.out = 15))
    moy <- sapply(grille, function(g) { s <- sous; s[, v] <- g; mean(predict(mod, xgb.DMatrix(s))) })
    plot(grille, moy, type = "l", xlab = v, ylab = "score moyen")
  }
}
png("pdp.png", width = 1200, height = 450, res = 120); tracer(); dev.off()

top <- don[k == 1 & !film %in% which(X[l[1], ] > 0)][which.max(score)]
h <- which(X[l[1], ] > 0)
proches <- h[order(-Sk[h, top$film])][1:3]
cat("Film recommande :", info$title[top$film], "\n")
cat("Proche de :", info$title[proches], sep = "\n")
print(predict(mod, xgb.DMatrix(as.matrix(top[, ..vars])), predcontrib = TRUE))
print(sort(imp, decreasing = TRUE))
cat("R2 sur utilisateurs non vus :", r2, "\n")
