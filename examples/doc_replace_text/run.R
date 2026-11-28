source("examples/_common.R")

# Literal, case-sensitive replacement is the default.
doc <- doc_read(example_template("example.docx"))
doc_replace_text(doc, "{{amount_2024}}", "1,250")
print(attr(doc, "replacements"))
print(doc_text(doc))

# Multiple search strings and replacements are applied in corresponding order.
doc_many <- doc_read(example_template("example.docx"))
doc_replace_text(
  doc_many,
  c("{{amount_2024}}", "{{amount_2025}}"),
  c("1,250", "1,500")
)
print(doc_text(doc_many))

# regex = TRUE enables capture groups; ignore_case = TRUE ignores capitalization.
doc_regex <- doc_read(example_template("example.docx"))
doc_replace_text(doc_regex, "in (\\d{4})", "in the year \\1", regex = TRUE)
doc_replace_text(doc_regex, "sTART", "Beginning", ignore_case = TRUE)
print(doc_text(doc_regex))

# html = TRUE interprets supported tags and adds their formatting to the text.
doc_html <- doc_new()
doc_add_paragraph(doc_html, "Hello {{name}}; balance {{amount}}.")
doc_replace_text(
  doc_html, c("{{name}}", "{{amount}}"),
  c("<b>Ana</b>", "<i>12</i> euros"), html = TRUE
)
print(doc_text(doc_html))
