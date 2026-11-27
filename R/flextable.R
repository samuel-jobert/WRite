#' Insert a flextable table
#'
#' `bkm_insert_flextable()` inserts a [flextable][flextable::flextable] table
#' on a bookmark; `doc_replace_text_with_flextable()` puts it in place of each
#' occurrence of a text (the paragraph is split around the table, and removed
#' if it contained only that text).
#'
#' The table is first produced in a temporary document by
#' `flextable::body_add_flextable()`, then inserted like a Word document (see
#' [bkm_insert_docx()]): formatting, images and links of the table are kept.
#' Tables without content requiring officer finalization are imported directly
#' from XML, without saving and reopening an intermediate `.docx` archive.
#' The **flextable** and **officer** packages must be installed.
#'
#' @param doc WRite document object.
#' @param name Bookmark name.
#' @param ft A `flextable` object.
#' @param position `"replace"` (replaces the content of the bookmark),
#'   `"before"` (at the start of the bookmark) or `"after"` (at the end of the
#'   bookmark).
#' @param keep_bookmark Keep the bookmark around the table?
#' @param after_paragraph With `position = "after"`, insert after the whole
#'   paragraph containing the end marker, leaving the bookmark unchanged.
#' @return `doc`, invisibly.
#' @section Illustration:
#' ```
#' Before (bookmark): [table: ]
#' After            : [table: | mpg | cyl | disp |
#'                            | 21  | 6   | 160  | ...]
#'
#' Before (text)    : Here are the results [TABLE] comment.
#' After            : Here are the results
#'                    | mpg | cyl | disp |
#'                    |  comment.
#' ```
#' @examples
#' if (requireNamespace("flextable", quietly = TRUE)) {
#'   ft <- flextable::flextable(head(mtcars[, 1:4], 3))
#'   ft <- flextable::theme_vanilla(ft)
#'
#'   # On a bookmark (empty paragraph replaced by the table)
#'   doc <- doc_read(write_example("example"))
#'   bkm_insert_flextable(doc, "empty_bookmark", ft)
#'   bkm_text(doc, "empty_bookmark")
#'
#'   # In place of a text: the paragraph is split around the table
#'   doc_replace_text_with_flextable(doc, "{{amount_2024}}", ft)
#'   doc_text(doc)[3:4]
#'
#'   # Template containing a tag alone in its paragraph
#'   doc2 <- doc_new() |>
#'     doc_add_paragraph("Results:") |>
#'     doc_add_paragraph("[TABLE]") |>
#'     doc_add_paragraph("End")
#'   doc_replace_text_with_flextable(doc2, "[TABLE]", ft)
#'   doc_save(doc2, tempfile(fileext = ".docx"))
#' }
#' @export
bkm_insert_flextable <- function(doc, name, ft, position = c("replace", "before", "after"),
                                 keep_bookmark = TRUE, after_paragraph = FALSE) {
  .check_doc(doc)
  position <- match.arg(position)
  .check_flag(after_paragraph, "after_paragraph")
  if (after_paragraph && position != "after") stop("`after_paragraph` requires position = 'after'.", call. = FALSE)
  source <- .flextable_source(ft)
  .bkm_guard(.insert_source(doc, .bkm_find(doc, name), source, position, keep_bookmark,
                            blocks = .flextable_blocks(source), after_paragraph = after_paragraph), NULL)
  invisible(doc)
}

#' @rdname bkm_insert_flextable
#' @param text Text to replace with the table (literal search, case-sensitive).
#' @export
doc_replace_text_with_flextable <- function(doc, text, ft) {
  .check_doc(doc)
  if (!is.character(text) || length(text) != 1 || !nzchar(text)) stop("`text` must be a non-empty string.", call. = FALSE)
  source <- .flextable_source(ft)
  token <- "\uE000WRite-table\uE000"
  n <- sum(.replace_everywhere(doc, text, token))
  if (n == 0) {
    warning(sprintf("Text '%s' not found in the document. Operation ignored.", text), call. = FALSE)
    return(invisible(doc))
  }
  name <- "_WRite_table_tmp"
  while (.token_to_bookmark(doc, token, name)) {
    .insert_source(doc, .bkm_find(doc, name), source, "replace", keep_bookmark = FALSE,
                   blocks = .flextable_blocks(source))
  }
  attr(doc, "replacements") <- n
  invisible(doc)
}

.flextable_source <- function(ft) {
  for (p in c("flextable", "officer")) {
    if (!requireNamespace(p, quietly = TRUE)) stop(sprintf("Package '%s' is required.", p), call. = FALSE)
  }
  if (!inherits(ft, "flextable")) stop("`ft` must be a flextable object.", call. = FALSE)
  d <- flextable::body_add_flextable(officer::read_docx(), ft)
  xml <- d$doc_obj$get()
  pending <- .find_all(xml, "//w:body//*[@r:* or @id = ''] | //w:body//w:numPr | //w:body//w:drawing | //w:body//w:pict | //w:body//w:footnoteReference | //w:body//w:endnoteReference | //w:body//w:commentReference | //w:body//w:instrText | //w:body//w:fldSimple")
  if (length(pending) == 0) {
    for (attribute in c("pstlname", "tstlname")) {
      nodes <- .find_all(xml, paste0("//*[@w:", attribute, "]"))
      style_names <- .attr(nodes, paste0("w:", attribute))
      ids <- match(style_names, d$styles$style_name)
      if (anyNA(ids)) {
        stop("Some styles can not be found in the document: ",
             paste(unique(style_names[is.na(ids)]), collapse = ", "), call. = FALSE)
      }
      for (index in seq_along(nodes)) {
        .set_attr(nodes[[index]], "w:val", d$styles$style_id[ids[index]])
        .set_attr(nodes[[index]], paste0("w:", attribute), NULL)
      }
    }
    dir <- tempfile("write_")
    dir.create(dir)
    file.copy(list.files(d$package_dir, full.names = TRUE, all.files = TRUE, no.. = TRUE),
              dir, recursive = TRUE)
    source <- .create_doc(dir, NA_character_)
    .xml_set(source, source$main, xml)
    return(source)
  }
  f <- tempfile(fileext = ".docx")
  on.exit(unlink(f))
  print(d, target = f)
  doc_read(f)
}

# Blocks to insert: table and optional caption, without the empty paragraphs of the officer template.
.flextable_blocks <- function(source) {
  blocks <- .find_all(.xml(source, source$main), "/w:document/w:body/*[not(self::w:sectPr)]")
  Filter(function(b) .name(b) != "w:p" || !.is_empty_paragraph(b), blocks)
}
