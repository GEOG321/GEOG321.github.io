# Run this after you change source/app.R. It updates app.json, the copy of the
# app that the website uses. Open this file in RStudio and click "Source".
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
here <- if (length(script)) dirname(script) else
  tryCatch(dirname(sys.frame(1)$ofile), error = function(e) ".")
code <- paste(readLines(file.path(here, "source", "app.R"), encoding = "UTF-8"), collapse = "\n")
app  <- list(list(name = "app.R", content = paste0(code, "\n"), type = "text"))
writeLines(jsonlite::toJSON(app, auto_unbox = TRUE), file.path(here, "app.json"), useBytes = TRUE)
message("app.json is up to date. Now render the website as usual.")
