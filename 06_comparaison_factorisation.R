b <- readRDS("data/res_voisins.rds")[["20"]]
f <- readRDS("data/res_factorisation.rds")
all(rownames(b) == rownames(f))
d <- f - b
colMeans(d)

set.seed(2026)
boot_d <- replicate(1000, colMeans(d[sample(nrow(d), replace = TRUE), ]))
apply(boot_d, 1, quantile, c(0.025, 0.975))

boot_f <- replicate(1000, colMeans(f[sample(nrow(f), replace = TRUE), ]))
apply(boot_f, 1, quantile, c(0.025, 0.975))