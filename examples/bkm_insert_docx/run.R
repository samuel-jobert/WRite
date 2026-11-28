source("examples/_common.R")

# The default position is "replace": inserted content replaces the bookmark range.
doc <- doc_read(example_template("example.docx"))
bkm_insert_docx(doc, "empty_bookmark", example_template("to_insert.docx"))
print(bkm_text(doc, "empty_bookmark"))
save_example_result(doc, "write-inserted-docx.docx")

# "before" and "after" insert around existing content inside the bookmark.
before <- doc_read(example_template("example.docx"))
bkm_insert_docx(before, "my_bookmark", example_template("to_insert.docx"),
                position = "before")
print(bkm_text(before, "my_bookmark"))
after <- doc_read(example_template("example.docx"))
bkm_insert_docx(after, "my_bookmark", example_template("to_insert.docx"),
                position = "after", keep_bookmark = FALSE)
print(doc_text(after))

# after_paragraph = TRUE inserts after the whole paragraph and leaves its
# bookmark range alone; it can only be used with position = "after".
after_paragraph <- doc_read(example_template("example.docx"))
bkm_insert_docx(after_paragraph, "my_bookmark", example_template("to_insert.docx"),
                position = "after", after_paragraph = TRUE)
print(bkm_text(after_paragraph, "my_bookmark"))
print(doc_text(after_paragraph))
