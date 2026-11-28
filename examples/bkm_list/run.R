source("examples/_common.R")

# The table includes bookmark names, IDs, parts, and their current text.
doc <- doc_read(example_template("example.docx"))
print(bkm_list(doc))

# Bookmarks can also be found in more complex documents and document parts.
print(bkm_list(doc_read(example_template("complex.docx"))))
