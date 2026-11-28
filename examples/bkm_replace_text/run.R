source("examples/_common.R")

# Replace one bookmark; the bookmark and its formatting are kept by default.
doc <- doc_read(example_template("example.docx"))
bkm_replace_text(doc, "my_bookmark", "Updated bookmark text")
print(bkm_text(doc, "my_bookmark"))

# A vector of names accepts one replacement per name. keep_bookmark = FALSE
# removes the bookmark markers after inserting the replacement.
multi <- doc_read(example_template("example.docx"))
bkm_replace_text(multi, c("amount_2025", "my_bookmark"),
                 c("2,000", "New middle"), keep_bookmark = FALSE)
print(doc_text(multi))
print(bkm_list(multi))

# New lines/tabs are interpreted; html = TRUE applies markup formatting.
rich <- doc_new()
doc_add_paragraph(rich, "0", bold = TRUE, bookmark = "amount")
bkm_replace_text(rich, "amount", "Line 1\nLine 2\t<b>bold</b>", html = TRUE)
print(doc_text(rich))

# style can impose a document character style instead of relying only on the
# previous run's formatting.
styled <- doc_new()
doc_add_style(styled, "Red emphasis", type = "character", bold = TRUE,
              color = "C00000")
doc_add_paragraph(styled, "old", bookmark = "value")
bkm_replace_text(styled, "value", "new", style = "Red emphasis")
print(doc_text(styled))

# all_occurrences updates every bookmark with the same name.
duplicates <- doc_read(example_template("duplicate_bookmarks.docx"))
bkm_replace_text(duplicates, "entry", "Replaced", all_occurrences = TRUE)
print(doc_text(duplicates))
