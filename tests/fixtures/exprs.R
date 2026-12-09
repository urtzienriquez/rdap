source(exprs = parse("sub.R", keep.source = TRUE))
source(exprs = expression(z <- 10, z + 1), print.eval = TRUE)
local({
  source(exprs = quote(w <- 5), local = TRUE)
  cat("local w:", w, "\n")
})
cat("sub_y:", sub_y, "exists w:", exists("w"), "\n")
