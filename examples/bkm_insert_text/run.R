source("examples/_common.R")

# position = "replace" replaces bookmark content; formatting arguments can
# specify the inserted run's appearance.
doc <- doc_read(example_template("example.docx"))
bkm_insert_text(
  doc, "my_bookmark", "Inserted in bold",
  bold = TRUE, size = 14, font = "Arial"
)
print(bkm_text(doc, "my_bookmark"))

# before and after add text around the existing content inside the bookmark.
around <- doc_read(example_template("example.docx"))
bkm_insert_text(around, "amount_2025", "about ", position = "before", italic = TRUE)
bkm_insert_text(around, "amount_2025", " (estimate)", position = "after",
                underline = "double")
print(bkm_text(around, "amount_2025"))

# style and html provide alternatives to individual formatting arguments.
rich <- doc_new()
doc_add_style(rich, "Accent", type = "character", bold = TRUE, color = "C00000")
doc_add_paragraph(rich, "Text: ", bookmark = "text")
bkm_insert_text(rich, "text", "<b>important</b> and styled",
                position = "after", html = TRUE, style = "Accent",
                keep_bookmark = FALSE)
print(doc_text(rich))
print(bkm_list(rich))

# Keep pagination-related paragraph properties when inserting multi-line text.
layout <- doc_new()
doc_add_paragraph(layout, "Previous paragraph")
doc_add_paragraph(layout, "", bookmark = "continuation")
bkm_insert_text(layout, "continuation", "First line\rSecond paragraph",
                keep_with_previous = TRUE, keep_lines_together = TRUE)
print(doc_text(layout))
