f <- function() stop("boom")
for (i in 1:2) {
  r <- try(f(), silent = TRUE)
}
cat("end\n")
