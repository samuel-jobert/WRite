source("examples/_common.R")

# Path input leaves the source untouched; output saves the converted copy.
output <- file.path(tempdir(), "write-textboxes-path-output.docx")
doc_convert_textboxes(example_template("textboxes.docx"), output = output)
print(doc_text(doc_read(output)))

# Object input is modified in place; pages = NULL does not require Microsoft Word.
doc <- doc_read(example_template("textboxes.docx"))
# Empty boxes can be removed before the supported boxes are converted.
doc_convert_textboxes(doc, remove_empty_textboxes = TRUE)
print(attr(doc, "textboxes"))
print(doc_text(doc))
save_example_result(doc, "write-textboxes-converted.docx")

# To restrict conversion by rendered page, pass e.g. pages = c(1L, 2L).
# This option requires Microsoft Word and PowerShell on Windows:
# doc_convert_textboxes(doc_read(example_template("textboxes.docx")), pages = 1L)
