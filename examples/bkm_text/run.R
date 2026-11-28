source("examples/_common.R")

doc <- doc_read(example_template("example.docx"))
# A named bookmark can contain text or be empty.
print(bkm_text(doc, "my_bookmark"))
print(bkm_text(doc, "empty_bookmark"))

# Paragraphs in a multi-paragraph bookmark are separated with "\r".
bkm_insert_docx(doc, "empty_bookmark", example_template("to_insert.docx"))
print(bkm_text(doc, "empty_bookmark"))
