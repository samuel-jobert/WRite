source("examples/_common.R")

if (!requireNamespace("flextable", quietly = TRUE) ||
    !requireNamespace("officer", quietly = TRUE)) {
  stop("Install the optional packages 'flextable' and 'officer' to run this example.")
}

# Use a small table so the result remains readable.
ft <- flextable::flextable(head(mtcars[, 1:4], 3))
ft <- flextable::theme_vanilla(ft)

# The search is literal and case-sensitive; every matching occurrence is replaced.
doc <- doc_new()
doc_add_paragraph(doc, "Sales by model: [SALES_TABLE]")
doc_add_paragraph(doc, "Appendix table: [SALES_TABLE]")
doc_replace_text_with_flextable(doc, "[SALES_TABLE]", ft)
print(attr(doc, "replacements"))
print(doc_text(doc))
save_example_result(doc, "write-text-replaced-by-table.docx")
