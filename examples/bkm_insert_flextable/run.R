source("examples/_common.R")

if (!requireNamespace("flextable", quietly = TRUE) ||
    !requireNamespace("officer", quietly = TRUE)) {
  stop("Install the optional packages 'flextable' and 'officer' to run this example.")
}

ft <- flextable::flextable(head(iris, 3))
ft <- flextable::theme_vanilla(ft)

# The default "replace" position replaces the bookmark content and keeps the
# bookmark around the inserted table.
doc <- doc_read(example_template("example.docx"))
bkm_insert_flextable(doc, "empty_bookmark", ft)
print(doc_text(doc))
print(bkm_list(doc))
save_example_result(doc, "write-inserted-flextable.docx")

# "before" and "after" preserve the empty bookmark. after_paragraph inserts
# after its whole paragraph, not at the marker within that paragraph.
before <- doc_read(example_template("example.docx"))
bkm_insert_flextable(before, "empty_bookmark", ft, position = "before")
print(bkm_text(before, "empty_bookmark"))
save_example_result(before, "write-flextable-before.docx")

after <- doc_read(example_template("example.docx"))
bkm_insert_flextable(after, "empty_bookmark", ft, position = "after",
                     after_paragraph = TRUE)
print(bkm_text(after, "empty_bookmark"))
save_example_result(after, "write-flextable-after-paragraph.docx")

# keep_bookmark = FALSE removes the bookmark when the table replaces it.
without_bookmark <- doc_read(example_template("example.docx"))
bkm_insert_flextable(without_bookmark, "empty_bookmark", ft,
                     keep_bookmark = FALSE)
print(bkm_list(without_bookmark))
