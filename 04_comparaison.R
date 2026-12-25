a <- readRDS("data/res_popularite.rds")
b <- readRDS("data/res_voisins.rds")[["20"]]
all(rownames(a) == rownames(b))
d <- b - a
colMeans(d)

set.seed(2026)
boot_d <- replicate(1000, colMeans(d[sample(nrow(d), replace = TRUE), ]))
apply(boot_d, 1, quantile, c(0.025, 0.975))

boot_b <- replicate(1000, colMeans(b[sample(nrow(b), replace = TRUE), ]))
apply(boot_b, 1, quantile, c(0.025, 0.975))
