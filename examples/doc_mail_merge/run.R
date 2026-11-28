source("examples/_common.R")

clients <- data.frame(
  amount_2024 = c("1,250", "2,300"),
  amount_2025 = c("1,500", "2,750")
)

# A path template is accepted. {column} and {.row} build unique output names.
# process() receives each filled document and that row's values; here the
# first row omits the middle paragraph.
results <- doc_mail_merge(
  example_template("example.docx"),
  clients,
  dir = file.path(tempdir(), "write-mail-merge-path"),
  file_name = "statement_{amount_2024}_{.row}.docx",
  process = function(doc, row) {
    bkm_conditional(doc, "my_bookmark", row$amount_2024 != "1,250")
  }
)
print(results)
print(doc_text(doc_read(results[1])))
print(doc_text(doc_read(results[2])))

# A write_doc object is also accepted. bookmarks = FALSE fills tags without
# replacing bookmark contents directly; tags inside bookmarks are still tags.
template_doc <- doc_read(example_template("example.docx"))
tag_results <- doc_mail_merge(
  template_doc, clients,
  dir = file.path(tempdir(), "write-mail-merge-tags-only"),
  file_name = "tags_{.row}.docx",
  bookmarks = FALSE
)
print(doc_text(doc_read(tag_results[1])))

# tags selects the delimiters used by doc_fill(); a WRite object can be a
# template, too. Here all fields use square-bracket tags.
custom_template <- doc_new()
doc_add_paragraph(custom_template, "Dear [name],")
doc_add_paragraph(custom_template, "Your balance is [balance] euros.")
custom_results <- doc_mail_merge(
  custom_template,
  data.frame(name = c("Smith", "Martin"), balance = c("1,500", "2,300")),
  dir = file.path(tempdir(), "write-mail-merge-custom-tags"),
  file_name = "letter_{name}.docx",
  tags = c("[", "]")
)
print(doc_text(doc_read(custom_results[2])))
