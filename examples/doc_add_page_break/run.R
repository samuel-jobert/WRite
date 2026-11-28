source("examples/_common.R")

doc <- doc_new()
doc_add_paragraph(doc, "First page")
# This appends the page break at the end of the document.
doc_add_page_break(doc)
doc_add_paragraph(doc, "Second page")
# doc_text() represents a page break as "\f".
print(doc_text(doc))
