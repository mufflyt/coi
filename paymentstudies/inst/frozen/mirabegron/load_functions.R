# Loads the functions copied from earlier projects, then the ones in R/.
function_files <- list.files(c("existing", "R"), pattern = "[.]R$", full.names = TRUE)
invisible(lapply(function_files, source))
