source("examples/_common.R")

# Default behavior fills both matching bookmarks and {{column}} tags.
doc <- doc_read(example_template("example.docx"))
doc_fill(doc, list(
  amount_2024 = "1,250",
  amount_2025 = "1,500"
))
print(doc_text(doc))
print(attr(doc, "fill_report"))

# Custom delimiters and a one-row data.frame are also supported.
custom <- doc_new()
doc_add_paragraph(custom, "City: [city] ([postal_code])")
doc_fill(custom, data.frame(city = "Lyon", postal_code = "69000"),
         tags = c("[", "]"))
print(doc_text(custom))

# Disable bookmark filling to replace tags only; the bookmark remains present.
tags_only <- doc_read(example_template("example.docx"))
doc_fill(tags_only, list(amount_2025 = "2,000"), bookmarks = FALSE)
print(bkm_list(tags_only))
print(doc_text(tags_only))

# tags = NULL fills bookmark names only. warn = FALSE suppresses warnings for
# values that match neither a bookmark nor a tag.
bookmarks_only <- doc_read(example_template("example.docx"))
doc_fill(bookmarks_only, list(amount_2025 = "2,100"), tags = NULL)
doc_fill(bookmarks_only, list(not_in_template = "ignored"), warn = FALSE)
print(attr(bookmarks_only, "fill_report"))

# NA becomes an empty string.
missing_value <- doc_new()
doc_add_paragraph(missing_value, "Reference: {{reference}}")
doc_fill(missing_value, list(reference = NA_character_))
print(doc_text(missing_value))
