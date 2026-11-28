source("examples/_common.R")

# Choose individual repairs when only some cleanup is wanted.
doc <- doc_read(example_template("example.docx"))
doc_clean(doc, bookmark_ids = TRUE, merge_runs = FALSE)
print(attr(doc, "cleaning"))

# all = TRUE enables spelling, comments, and revisions in addition to the
# default repairs. An explicit FALSE opts out of that cleanup step.
doc_all <- doc_read(example_template("complex.docx"))
doc_clean(doc_all, all = TRUE, comments = FALSE)
print(attr(doc_all, "cleaning"))

# Empty text boxes are preserved by default. Remove those without text or
# bookmarks explicitly, or enable this step with all = TRUE.
doc_boxes <- doc_read(example_template("textboxes.docx"))
doc_clean(doc_boxes, remove_empty_textboxes = TRUE)
print(attr(doc_boxes, "cleaning")[["textboxes_removed"]])
