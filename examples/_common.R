library(WRite)

example_template <- function(name) {
  file.path("examples", "templates", name)
}

save_example_result <- function(doc, name) {
  path <- file.path(tempdir(), name)
  doc_save(doc, path)
  message("Saved Word document: ", path)
  invisible(path)
}
