source("examples/_common.R")

doc <- doc_read(example_template("example.docx"))
# Empty paragraphs are omitted by default.
print(doc_text(doc))
# Set keep_empty = TRUE to retain them in the returned vector.
print(doc_text(doc, keep_empty = TRUE))
