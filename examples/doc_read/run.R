source("examples/_common.R")

# Read a copy of the shared document; doc_read() never edits the source file.
doc <- doc_read(example_template("example.docx"))
print(doc)
print(doc_text(doc))
