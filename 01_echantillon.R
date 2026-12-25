library(data.table)
r <- fread("ml-32m/ratings.csv")
coupure <- quantile(r$timestamp, 0.70, type = 1, names = FALSE)

avant <- r[timestamp <= coupure, .(n = .N, dernier = max(timestamp)), by = userId]
actifs <- avant[n >= 20 & dernier > coupure - 365 * 24 * 3600, userId]
length(actifs)

set.seed(2026)
choisis <- sample(actifs, min(5000, length(actifs)))
ech <- r[userId %in% choisis]
rm(r, avant); gc()

fwrite(ech, "data/echantillon.csv")
saveRDS(coupure, "data/coupure.rds")
dim(ech)
uniqueN(ech[timestamp > coupure, userId])