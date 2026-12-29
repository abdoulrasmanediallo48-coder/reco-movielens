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
       