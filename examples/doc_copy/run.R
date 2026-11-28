source("examples/_common.R")

original <- doc_read(example_template("example.docx"))
# Modifiers work in place, so copy first when the original must remain unchanged.
copy <- doc_copy(original)
bkm_replace_text(copy, "my_bookmark", "Changed in the copy")

print(c(original = bkm_text(original, "my_bookmark"),
        copy = bkm_text(copy, "my_bookmark")))
