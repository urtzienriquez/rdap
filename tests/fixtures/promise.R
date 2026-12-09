g <- function() {
  cat("g runs\n")
  42
}
f <- function(x) {
  cat("before print\n")
  print(x)
}
f(g())
