e <- new.env()
shallow <- function() evalq({
  a <- 1
}, e)
deep <- function() inner()
inner <- function() evalq({
  b <- 1
  b <- 2
}, e)
shallow()
deep()
mk <- function() environment()
print(attributes(mk()))
