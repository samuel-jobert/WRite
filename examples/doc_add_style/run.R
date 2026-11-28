source("examples/_common.R")

doc <- doc_new()
# A paragraph style controls paragraph layout and text appearance. Based-on
# styles inherit properties; overwrite = TRUE allows updating a same-named style.
doc_add_style(doc, "Report title", font = "Arial", size = 18, bold = TRUE,
              color = "#1F4E79", align = "center", spacing_after = 12,
              spacing_before = 6, line_spacing = 1.15, indent_first_line = 0.5,
              keep_with_next = TRUE, based_on = "Heading1", overwrite = TRUE)
doc_add_paragraph(doc, "Quarterly report", style = "Report title")

# A character style only affects the text; a bullet style formats whole paragraphs.
doc_add_style(doc, "Emphasis", type = "character", italic = TRUE,
              underline = "double", strike = FALSE, color = "C00000")
doc_add_style(doc, "Report bullets", bullet = "disc", bullet_indent = 1.27,
              bullet_spacing = 0.5, size = 10)
doc_add_paragraph(doc, "Key finding: ", bookmark = "finding")
bkm_insert_text(doc, "finding", "sales increased", position = "after", style = "Emphasis")
doc_add_paragraph(doc, "Growth\rRetention", style = "Report bullets")

# Paragraph indentation, spacing, and keep_lines_together apply to every
# paragraph using this style.
doc_add_style(doc, "Report body", align = "justify", indent_left = 0.5,
              indent_right = 0.5, spacing_after = 8, keep_lines_together = TRUE)
doc_add_paragraph(doc, "A longer paragraph uses the body style.", style = "Report body")
print(doc_text(doc))
