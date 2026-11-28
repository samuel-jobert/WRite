source("examples/_common.R")

template <- doc_read(example_template("example.docx"))

# Delete only the markers; the bookmarked text remains.
markers_only <- doc_copy(template)
bkm_delete(markers_only, "my_bookmark", delete_content = FALSE, delete_bookmark = TRUE)
print(doc_text(markers_only))
print(bkm_list(markers_only))

# Delete the bookmarked text but keep an empty bookmark and its paragraph.
content_only <- doc_copy(template)
bkm_delete(content_only, "amount_2025", delete_paragraph = FALSE)
print(doc_text(content_only))
print(bkm_text(content_only, "amount_2025"))

# Defaults remove the entire paragraph containing the bookmark.
whole_paragraph <- doc_copy(template)
bkm_delete(whole_paragraph, "my_bookmark")
print(doc_text(whole_paragraph))

# whole_document removes all bookmark markers, not document text.
no_bookmarks <- doc_copy(template)
bkm_delete(no_bookmarks, whole_document = TRUE)
print(doc_text(no_bookmarks))
print(bkm_list(no_bookmarks))

# delete_row removes the complete table row containing the bookmark.
table_doc <- doc_read(example_template("table.docx"))
bkm_delete(table_doc, "delete_row", delete_row = TRUE)
print(doc_text(table_doc))

# to_name deletes the blocks between two bookmarks; include_bounds also deletes
# the paragraphs containing the boundary bookmarks.
between <- doc_copy(template)
bkm_delete(between, "my_bookmark", to_name = "amount_2025")
print(doc_text(between))
including_bounds <- doc_copy(template)
bkm_delete(including_bounds, "my_bookmark", to_name = "amount_2025",
           include_bounds = TRUE)
print(doc_text(including_bounds))

# all_occurrences processes duplicate bookmark names; without it, only the
# first bookmark with that name is processed.
duplicates <- doc_read(example_template("duplicate_bookmarks.docx"))
bkm_delete(duplicates, "entry", delete_content = FALSE,
           delete_bookmark = TRUE, all_occurrences = TRUE)
print(bkm_list(duplicates))
