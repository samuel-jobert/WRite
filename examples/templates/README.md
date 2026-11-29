# Shared templates

These Word files are inputs to the scripts under `examples/`. The same
template can be reused by several examples.

| File | Used for |
|---|---|
| `example.docx` | General bookmark, fill, text replacement and document-operation examples; copied from `inst/extdata/example.docx`. |
| `to_insert.docx` | Examples that insert another Word document; copied from `inst/extdata/to_insert.docx`. |
| `complex.docx` | Available for examples involving richer Word content; copied from `inst/extdata/complex.docx`. |
| `repeat.docx` | `bkm_repeat()`: based on `example.docx`, with `{{name}}` inside the `my_bookmark` template. |
| `textboxes.docx` | `doc_convert_textboxes()`: based on `example.docx`, with a simple floating text box added. |
| `table.docx` | `bkm_repeat()` and `bkm_delete()`: contains a product-row template and a separately bookmarked row to delete. |
| `jinja_table.docx` | `doc_render_jinja()`: shows row-level `if` and `for` blocks, with a bookmark in the repeated people row. |
| `duplicate_bookmarks.docx` | `bkm_delete()` and `bkm_replace_text()`: contains two bookmarks named `entry`. |
| `logo.png` | `bkm_insert_image()` input; copied from the package logo. |
