source("examples/_common.R")

doc <- doc_read(example_template("example.docx"))
bkm_replace_text(doc, "my_bookmark", "Saved under a new name")

# doc_save() creates missing parent folders. Saving again to this path overwrites it.
result <- file.path(tempdir(), "write-doc-save", "result.docx")
doc_save(doc, result)
bkm_replace_text(doc, "my_bookmark", "Second version")
doc_save(doc, result)
print(doc_text(doc_read(result)))
