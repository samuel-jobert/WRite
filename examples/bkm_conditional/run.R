source("examples/_common.R")

# FALSE removes the bookmarked block and its markers.
remove <- doc_read(example_template("example.docx"))
bkm_conditional(remove, "my_bookmark", condition = FALSE)
print(doc_text(remove))

# TRUE keeps the block; keep_bookmark = FALSE strips only its markers.
keep_without_markers <- doc_read(example_template("example.docx"))
bkm_conditional(keep_without_markers, "my_bookmark", condition = TRUE,
                keep_bookmark = FALSE)
print(doc_text(keep_without_markers))
print(bkm_list(keep_without_markers))

# A computed condition lets application data choose the document variant.
amount <- 0
conditional <- doc_read(example_template("example.docx"))
bkm_conditional(conditional, "amount_2025", amount > 0)
print(doc_text(conditional))
