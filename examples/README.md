# Reproducible examples

Run the scripts from the root of the WRite repository, with the package
installed. For example:

```sh
Rscript examples/bkm_repeat/run.R
```

The scripts source [`_common.R`](./_common.R), which loads WRite and provides
paths to the shared Word templates. Generated documents are written to R's
temporary directory. The examples requiring flextable tables also need the
optional `flextable` and `officer` packages; the Jinja example requires
optional `jinjar`. Each script includes comments explaining the options shown
and uses separate document copies when comparing alternative behaviors.

## Documents

| Function | Script |
|---|---|
| `doc_read()` | [doc_read](./doc_read/run.R) |
| `doc_new()` | [doc_new](./doc_new/run.R) |
| `doc_add_paragraph()` | [doc_add_paragraph](./doc_add_paragraph/run.R) |
| `doc_add_page_break()` | [doc_add_page_break](./doc_add_page_break/run.R) |
| `doc_copy()` | [doc_copy](./doc_copy/run.R) |
| `doc_text()` | [doc_text](./doc_text/run.R) |
| `write_example()` | [write_example](./write_example/run.R) |
| `doc_save()` | [doc_save](./doc_save/run.R) |
| `doc_add_style()` | [doc_add_style](./doc_add_style/run.R) |
| `doc_clean()` | [doc_clean](./doc_clean/run.R) |
| `doc_convert_textboxes()` | [doc_convert_textboxes](./doc_convert_textboxes/run.R) |
| `doc_replace_text()` | [doc_replace_text](./doc_replace_text/run.R) |
| `doc_replace_text_with_flextable()` | [doc_replace_text_with_flextable](./doc_replace_text_with_flextable/run.R) |
| `doc_fill()` | [doc_fill](./doc_fill/run.R) |
| `doc_mail_merge()` | [doc_mail_merge](./doc_mail_merge/run.R) |
| `doc_render_jinja()` | [doc_render_jinja](./doc_render_jinja/run.R) |

## Bookmarks

| Function | Script |
|---|---|
| `bkm_list()` | [bkm_list](./bkm_list/run.R) |
| `bkm_text()` | [bkm_text](./bkm_text/run.R) |
| `bkm_delete()` | [bkm_delete](./bkm_delete/run.R) |
| `bkm_replace_text()` | [bkm_replace_text](./bkm_replace_text/run.R) |
| `bkm_insert_text()` | [bkm_insert_text](./bkm_insert_text/run.R) |
| `bkm_insert_page_break()` | [bkm_insert_page_break](./bkm_insert_page_break/run.R) |
| `bkm_insert_docx()` | [bkm_insert_docx](./bkm_insert_docx/run.R) |
| `bkm_insert_doc()` | [bkm_insert_doc](./bkm_insert_doc/run.R) |
| `bkm_insert_image()` | [bkm_insert_image](./bkm_insert_image/run.R) |
| `bkm_insert_flextable()` | [bkm_insert_flextable](./bkm_insert_flextable/run.R) |
| `bkm_conditional()` | [bkm_conditional](./bkm_conditional/run.R) |
| `bkm_repeat()` | [bkm_repeat](./bkm_repeat/run.R) |

## Pipe

| Export | Script |
|---|---|
| `%>%` | [pipe](./pipe/run.R) |
