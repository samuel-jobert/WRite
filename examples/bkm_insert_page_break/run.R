source("examples/_common.R")

# replace puts a break in place of the bookmark content and keeps the bookmark.
replace <- doc_read(example_template("example.docx"))
bkm_insert_page_break(replace, "empty_bookmark")
print(bkm_text(replace, "empty_bookmark"))

# before / after preserve existing bookmark text and add the break around it.
before <- doc_read(example_template("example.docx"))
bkm_insert_page_break(before, "my_bookmark", position = "before")
print(bkm_text(before, "my_bookmark"))
after <- doc_read(example_template("example.docx"))
bkm_insert_page_break(after, "my_bookmark", position = "after",
                      keep_bookmark = FALSE)
print(doc_text(after))
print(bkm_list(after))
