source("examples/_common.R")

doc <- doc_new()

# Paragraph style, formatting, and a bookmark around a paragraph.
doc_add_paragraph(doc, "A short report", style = "Heading1", keep_with_previous = TRUE)
doc_add_paragraph(doc, "Prepared for the board.", bookmark = "audience",
                  bold = TRUE, keep_lines_together = TRUE)
print(bkm_text(doc, "audience"))

# html = TRUE interprets supported tags; \n is a line break and \r starts a paragraph.
doc_add_paragraph(doc, "A <b>bold</b> line<br>with a line break.", html = TRUE)
doc_add_paragraph(doc, "Left\tRight\nNext line")

# at_text inserts before/after a matching paragraph or replaces the matched text.
doc_add_paragraph(doc, "Inserted before the title", at_text = "A short report",
                  where = "before")
doc_add_paragraph(doc, "Appendix note", at_text = "Prepared for the board.",
                  where = "after")
doc_add_paragraph(doc, "Report title", at_text = "A short report", where = "replace")
print(doc_text(doc))

# occurrence = "all" inserts once for each matching paragraph; bookmarks cannot
# be combined with this mode.
doc_add_paragraph(doc, "First item")
doc_add_paragraph(doc, "Second item")
doc_add_paragraph(doc, "Repeated note", at_text = "item", where = "after",
                  occurrence = "all")
print(doc_text(doc))
