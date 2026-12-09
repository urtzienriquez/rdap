writeLines(paste0("a", strrep("é", 6000)), f <- tempfile())
invisible(system(paste("cat", f)))
cat("end\n")
