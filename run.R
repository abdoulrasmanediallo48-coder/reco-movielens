options(timeout = 3600)
dir.create("data", showWarnings = FALSE)
if (!file.exists("ml-32m/ratings.csv")) {
  download.file("https://files.grouplens.org/datasets/movielens/ml-32m.zip",
                "ml-32m.zip", mode = "wb")
  unzip("ml-32m.zip")
}
scripts <- sort(list.files(pattern = "^(0[1-9]|1[0-9])_.+[.]R$"))
for (f in scripts) {
  cat("\n=====", f, "\n")
  source(f, local = new.env())
  gc()
}
cat("\nTerminé.\n")