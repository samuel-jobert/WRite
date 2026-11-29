source("examples/_common.R")

if (!requireNamespace("jinjar", quietly = TRUE)) {
  stop("Install the optional 'jinjar' package to run this example.",
       call. = FALSE)
}

people <- data.frame(
  name = c("Ana", "Bob", "Chloe"),
  role = c("Writer", "Editor", "Reviewer")
)

# Paragraph blocks keep only the chosen branch and repeat one paragraph per
# person. Expressions can use data-frame fields and the loop index.
paragraph_doc <- doc_new()
doc_add_paragraph(paragraph_doc, "{% if include_intro %}")
doc_add_paragraph(paragraph_doc, "People on the project:")
doc_add_paragraph(paragraph_doc, "{% endif %}")
doc_add_paragraph(paragraph_doc, "{% for person in people %}")
doc_add_paragraph(paragraph_doc, "{{ loop.index }}. {{ person.name }} - {{ person.role }}")
doc_add_paragraph(paragraph_doc, "{% endfor %}")
doc_render_jinja(paragraph_doc, list(include_intro = TRUE, people = people))
print(doc_text(paragraph_doc))
save_example_result(paragraph_doc, "jinja-paragraphs.docx")

# This template has row-level `if` and `for` blocks. Each directive occupies
# its own table row; `doc_render_jinja()` removes those marker rows.
table_doc <- doc_read(example_template("jinja_table.docx"))
bkm_insert_image(table_doc, "entry", example_template("logo.png"),
                 width = 0.5, position = "after")
doc_render_jinja(table_doc, list(include_note = FALSE, people = people))
print(doc_text(table_doc))
print(bkm_list(table_doc)[, c("name", "text")])
save_example_result(table_doc, "jinja-table-rows.docx")

# A separate render with TRUE retains the optional note row.
with_note <- doc_read(example_template("jinja_table.docx"))
doc_render_jinja(with_note, list(include_note = TRUE, people = people))
print(doc_text(with_note))
