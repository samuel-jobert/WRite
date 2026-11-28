source("examples/_common.R")

# The paragraph bookmark is the template; each data row creates one paragraph.
doc <- doc_read(example_template("repeat.docx"))
people <- data.frame(name = c("Ana", "Bob", "Chloe"))
bkm_repeat(doc, "my_bookmark", people)
print(bkm_text(doc, "my_bookmark"))
print(doc_text(doc))

# keep_bookmark = FALSE removes the repeated-range bookmark from the result.
without_bookmark <- doc_read(example_template("repeat.docx"))
bkm_repeat(without_bookmark, "my_bookmark", people, keep_bookmark = FALSE)
print(bkm_list(without_bookmark))

# The delimiters are configurable; change the template tag to match them.
custom_tags <- doc_read(example_template("repeat.docx"))
bkm_replace_text(custom_tags, "my_bookmark", "[name]")
bkm_repeat(custom_tags, "my_bookmark", data.frame(name = c("Lyon", "Paris")),
           tags = c("[", "]"))
print(bkm_text(custom_tags, "my_bookmark"))

# A zero-row data.frame removes the template instead of making a copy.
empty <- doc_read(example_template("repeat.docx"))
bkm_repeat(empty, "my_bookmark", data.frame(name = character()))
print(doc_text(empty))
print(bkm_list(empty))

# A bookmark inside a table repeats whole table rows, not just cell text.
table_doc <- doc_read(example_template("table.docx"))
products <- data.frame(product = c("Apples", "Pears"),
                       price = c("2.50", "3.10"))
bkm_repeat(table_doc, "product_rows", products, keep_bookmark = FALSE)
print(doc_text(table_doc))
print(bkm_list(table_doc))
