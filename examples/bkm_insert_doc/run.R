source("examples/_common.R")

target <- doc_read(example_template("example.docx"))
source_doc <- doc_read(example_template("to_insert.docx"))
# The source can be prepared first; insertion leaves it unchanged.
doc_replace_text(source_doc, "First paragraph.", "Edited appendix paragraph.")
bkm_insert_doc(target, "empty_bookmark", source_doc, keep_bookmark = FALSE)
print(doc_text(target))
print(doc_text(source_doc))
save_example_result(target, "write-inserted-document.docx")

# A WRite object supports the same position choices as a .docx path.
around <- doc_read(example_template("example.docx"))
bkm_insert_doc(around, "my_bookmark", source_doc, position = "after")
print(bkm_text(around, "my_bookmark"))

# after_paragraph inserts after the whole paragraph rather than inside the
# bookmark; the source object remains available for reuse.
after_paragraph <- doc_read(example_template("example.docx"))
bkm_insert_doc(after_paragraph, "my_bookmark", source_doc, position = "after",
               after_paragraph = TRUE)
print(doc_text(after_paragraph))
