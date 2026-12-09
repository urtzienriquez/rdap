for (i in 1:200) {
  cat("R", i, "\n")
  system(paste("echo C", i))
}
cat("last\n")
