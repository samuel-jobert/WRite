p_xml <- function(...) paste0("<w:p>", paste0(...), "</w:p>")
r_xml <- function(t, rpr = "") sprintf('<w:r>%s<w:t xml:space="preserve">%s</w:t></w:r>', rpr, t)
s_xml <- function(id, name) sprintf('<w:bookmarkStart w:id="%s" w:name="%s"/>', id, name)
e_xml <- function(id) sprintf('<w:bookmarkEnd w:id="%s"/>', id)

test_that("bkm_delete removes blocks between bookmarks and preserves their paragraphs", {
  first <- p_xml(s_xml(1, "first"), r_xml("Start"), e_xml(1))
  last <- p_xml(s_xml(2, "last"), r_xml("End"), e_xml(2))
  table <- paste0("<w:tbl><w:tr><w:tc>", p_xml(r_xml("Old table")), "</w:tc></w:tr></w:tbl>")
  doc <- doc_from_xml(paste0(first, table, p_xml(r_xml("Old paragraph")), last))
  bkm_delete(doc, "first", to_name = "last")
  expect_equal(doc_text(doc), c("Start", "End"))
  expect_equal(bkm_list(doc)$name, c("first", "last"))
  expect_false(grepl("w:tbl", body_xml(doc), fixed = TRUE))
  expect_equal(doc_text(round_trip(doc)), c("Start", "End"))
  expect_silent(bkm_delete(doc, "first", to_name = "last"))
  bkm_delete(doc, "first", to_name = "last", include_bounds = TRUE)
  expect_equal(nrow(bkm_list(doc)), 0L)
})

test_that("bkm_delete validates interval bounds before changing the document", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "first"), r_xml("Start"), e_xml(1)),
    p_xml(r_xml("Keep")),
    p_xml(s_xml(2, "last"), r_xml("End"), e_xml(2))))
  before <- body_xml(doc)
  expect_warning(bkm_delete(doc, "last", to_name = "first"), "order")
  expect_identical(body_xml(doc), before)
  expect_warning(bkm_delete(doc, "first", to_name = "missing"), "not found")
  expect_identical(body_xml(doc), before)
  expect_error(bkm_delete(doc, "first", to_name = "last", delete_content = FALSE), "mode")
})

test_that("paragraph insertion leaves anchors reusable by interval deletion", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "first"), r_xml("Start"), e_xml(1)),
    p_xml(s_xml(2, "last"), r_xml("End"), e_xml(2))))
  source <- doc_new() |> doc_add_paragraph("Inserted")
  bkm_insert_doc(doc, "first", source, position = "after", after_paragraph = TRUE)
  expect_equal(bkm_text(doc, "first"), "Start")
  expect_equal(doc_text(doc), c("Start", "Inserted", "End"))
  bkm_delete(doc, "first", to_name = "last")
  expect_equal(doc_text(round_trip(doc)), c("Start", "End"))
  expect_error(bkm_insert_doc(doc, "first", source, after_paragraph = TRUE), "position")
})

test_that("interval deletion preserves nested and overlapping bookmark pairs", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(3, "overlap"), r_xml("Before")),
    p_xml(s_xml(1, "first"), r_xml("Start"), e_xml(1)),
    p_xml(e_xml(3), s_xml(4, "inner"), r_xml("Removed"), e_xml(4)),
    p_xml(s_xml(2, "last"), r_xml("End"), e_xml(2))))
  bkm_delete(doc, "first", to_name = "last")
  expect_false(grepl("Removed", body_xml(doc), fixed = TRUE))
  expect_setequal(bkm_list(round_trip(doc))$name, c("first", "last", "overlap", "inner"))
  expect_false(anyNA(bkm_list(doc)$text))
})

test_that("interval deletion supports cells and text boxes without crossing containers", {
  content <- paste0(
    p_xml(s_xml(1, "first"), r_xml("Start"), e_xml(1)),
    p_xml(r_xml("Removed")),
    p_xml(s_xml(2, "last"), r_xml("End"), e_xml(2)))
  for (wrapper in list(c("<w:tbl><w:tr><w:tc>", "</w:tc></w:tr></w:tbl>"),
                       c("<w:p><w:r><w:txbxContent>", "</w:txbxContent></w:r></w:p>"))) {
    doc <- doc_from_xml(paste0(wrapper[1], content, wrapper[2]))
    bkm_delete(doc, "first", to_name = "last")
    expect_false(grepl("Removed", body_xml(doc), fixed = TRUE))
    expect_setequal(bkm_list(round_trip(doc))$name, c("first", "last"))
  }
  doc <- doc_from_xml(paste0(
    "<w:tbl><w:tr><w:tc>", p_xml(s_xml(1, "first"), r_xml("Start"), e_xml(1)),
    "</w:tc><w:tc>", p_xml(s_xml(2, "last"), r_xml("End"), e_xml(2)),
    "</w:tc></w:tr></w:tbl>"))
  before <- body_xml(doc)
  expect_warning(bkm_delete(doc, "first", to_name = "last"), "container")
  expect_identical(body_xml(doc), before)
})

test_that("interval deletion refuses to remove section properties", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "first"), r_xml("Start"), e_xml(1)),
    "<w:p><w:pPr><w:sectPr/></w:pPr></w:p>",
    p_xml(s_xml(2, "last"), r_xml("End"), e_xml(2))))
  before <- body_xml(doc)
  expect_warning(bkm_delete(doc, "first", to_name = "last"), "section")
  expect_identical(body_xml(doc), before)
})

test_that("bkm_delete removes the markers without touching the text", {
  doc <- doc_read(word_path("example.docx")) |> bkm_delete("my_bookmark", delete_content = FALSE, delete_bookmark = TRUE)
  expect_false("my_bookmark" %in% bkm_list(doc)$name)
  expect_match(body_xml(doc), "Middle", fixed = TRUE)
})

test_that("block deletion preserves a relocated marker that was itself a block", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "deleted"), s_xml(2, "preserved"), r_xml("Removed")),
    e_xml(2), e_xml(1)))
  bkm_delete(doc, "deleted")
  expect_equal(bkm_list(doc)$name, "preserved")
  expect_equal(bkm_list(doc)$text, "")
  expect_equal(bkm_list(round_trip(doc))$text, "")
})

test_that("all_occurrences updates and removes duplicate named bookmarks", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "copy"), r_xml("Modern"), e_xml(1)),
    p_xml(s_xml(2, "copy"), r_xml("Fallback"), e_xml(2))))
  expect_silent(bkm_replace_text(doc, "copy", "Updated", all_occurrences = TRUE))
  expect_equal(bkm_list(doc)$text, rep("Updated", 2))
  expect_equal(bkm_list(round_trip(doc))$text, rep("Updated", 2))
  expect_silent(bkm_delete(doc, "copy", all_occurrences = TRUE))
  expect_equal(nrow(bkm_list(doc)), 0L)
})

test_that("grouped all_occurrences scans each part once instead of searching each name", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "a"), r_xml("A"), e_xml(1)),
    p_xml(s_xml(2, "b"), r_xml("B"), e_xml(2)),
    p_xml(s_xml(3, "a"), r_xml("Copy"), e_xml(3))))
  parts <- .content_parts(doc)
  scans <- 0L
  searches <- 0L
  original <- .find_all
  local_mocked_bindings(.find_all = function(node, xpath) {
    if (identical(xpath, "//w:bookmarkStart | //w:bookmarkEnd")) scans <<- scans + 1L
    if (startsWith(xpath, "//w:bookmarkStart[@w:name=")) searches <<- searches + 1L
    original(node, xpath)
  })
  bkm_replace_text(doc, c("a", "b"), c("New A", "New B"), all_occurrences = TRUE)
  expect_equal(scans, length(parts))
  expect_equal(searches, 0L)
  expect_equal(bkm_list(doc)$text, c("New A", "New B", "New A"))
  scans <- 0L
  bkm_delete(doc, c("a", "b"), all_occurrences = TRUE)
  expect_equal(scans, length(parts))
  expect_equal(searches, 0L)
  expect_equal(nrow(bkm_list(doc)), 0L)
})

test_that("grouped all_occurrences preserves sequential results and warning order", {
  make <- function() doc_from_xml(paste0(
    p_xml(s_xml(1, "a"), r_xml("A", "<w:rPr><w:b/></w:rPr>"), e_xml(1),
          r_xml(" and "), s_xml(2, "b"), r_xml("B"), e_xml(2)),
    p_xml(s_xml(3, "outer"), r_xml("X"), s_xml(4, "inner"), r_xml("Y"), e_xml(4), e_xml(3)),
    p_xml(s_xml(5, "copy"), r_xml("Modern"), e_xml(5)),
    p_xml(s_xml(6, "copy"), r_xml("Fallback"), e_xml(6))))
  collect_warnings <- function(expression) {
    warnings <- character()
    withCallingHandlers(expression, warning = function(condition) {
      warnings <<- c(warnings, conditionMessage(condition))
      invokeRestart("muffleWarning")
    })
    warnings
  }
  requested <- c("inner", "outer", "a", "copy", "missing", "b", "a")
  values <- paste0("Text ", seq_along(requested))
  for (keep in c(TRUE, FALSE)) {
    grouped <- make()
    sequential <- make()
    grouped_warnings <- collect_warnings(
      bkm_replace_text(grouped, requested, values, keep_bookmark = keep, all_occurrences = TRUE))
    sequential_warnings <- collect_warnings(for (index in seq_along(requested)) {
      bkm_replace_text(sequential, requested[index], values[index], keep_bookmark = keep, all_occurrences = TRUE)
    })
    expect_identical(body_xml(grouped), body_xml(sequential))
    expect_equal(bkm_list(grouped), bkm_list(sequential))
    expect_equal(grouped_warnings, sequential_warnings)
  }
  for (paragraphs in c(TRUE, FALSE)) {
    grouped <- make()
    sequential <- make()
    grouped_warnings <- collect_warnings(
      bkm_delete(grouped, requested, delete_paragraph = paragraphs, all_occurrences = TRUE))
    sequential_warnings <- collect_warnings(for (name in unique(requested)) {
      bkm_delete(sequential, name, delete_paragraph = paragraphs, all_occurrences = TRUE)
    })
    expect_identical(body_xml(grouped), body_xml(sequential))
    expect_equal(bkm_list(grouped), bkm_list(sequential))
    expect_equal(grouped_warnings, sequential_warnings)
  }
})

test_that("grouped all_occurrences warns for names removed with a preceding table row", {
  doc <- doc_from_xml(paste0(
    "<w:tbl><w:tr><w:tc>", p_xml(s_xml(1, "a"), r_xml("A"), e_xml(1)),
    "</w:tc><w:tc>", p_xml(s_xml(2, "b"), r_xml("B"), e_xml(2)),
    "</w:tc></w:tr><w:tr><w:tc>", p_xml(s_xml(3, "c"), r_xml("C"), e_xml(3)),
    "</w:tc></w:tr></w:tbl>"))
  expect_warning(bkm_delete(doc, c("a", "b", "c"), delete_row = TRUE, all_occurrences = TRUE),
                 "Bookmark 'b' not found")
  expect_equal(nrow(bkm_list(doc)), 0L)
  expect_equal(.count(.xml(doc, doc$main), "count(//w:tbl)"), 0)
})

test_that("grouped all_occurrences rejects a malformed name without partially changing its copies", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "a"), r_xml("Complete copy"), e_xml(1)),
    p_xml(s_xml(2, "b"), r_xml("Valid"), e_xml(2)),
    p_xml(s_xml(3, "a"), r_xml("Missing end"))))
  expect_warning(bkm_replace_text(doc, c("a", "b"), c("Ignored", "Updated"), all_occurrences = TRUE),
                 "end of bookmark 'a'")
  expect_equal(bkm_list(doc)$text[1:2], c("Complete copy", "Updated"))
  expect_warning(bkm_delete(doc, c("a", "b"), all_occurrences = TRUE), "end of bookmark 'a'")
  expect_equal(doc_text(doc), c("Complete copy", "Missing end"))
})

test_that("grouped all_occurrences pairs identifiers separately in body and footer", {
  doc <- doc_read(word_path("example.docx"))
  doc_add_paragraph(doc, "Body A", bookmark = "shared_a")
  doc_add_paragraph(doc, "Body B", bookmark = "shared_b")
  footer <- setdiff(.content_parts(doc, notes = FALSE), doc$main)[1]
  for (name in c("shared_a", "shared_b")) {
    bookmark <- .bkm_find(doc, name)
    paragraph <- .add(xml2::xml_root(.xml(doc, footer)), "w:p")
    .add(paragraph, "w:bookmarkStart", "w:id" = bookmark$id, "w:name" = name)
    xml2::xml_set_text(.add(.add(paragraph, "w:r"), "w:t"), "Footer")
    .add(paragraph, "w:bookmarkEnd", "w:id" = bookmark$id)
  }
  bkm_replace_text(doc, c("shared_a", "shared_b"), c("Updated A", "Updated B"), all_occurrences = TRUE)
  marks <- bkm_list(round_trip(doc))
  expect_equal(marks$text[marks$name == "shared_a"], rep("Updated A", 2))
  expect_equal(marks$text[marks$name == "shared_b"], rep("Updated B", 2))
  bkm_delete(doc, c("shared_a", "shared_b"), all_occurrences = TRUE)
  expect_false(any(c("shared_a", "shared_b") %in% bkm_list(doc)$name))
})

test_that("bkm_delete with content keeps the end of a preceding bookmark", {
  doc <- doc_from_xml(p_xml(s_xml(1, "b"), r_xml("XX"), s_xml(2, "a"), e_xml(1), r_xml("YY"), e_xml(2), r_xml("ZZ")))
  bkm_delete(doc, "a", delete_content = TRUE, delete_bookmark = TRUE, delete_paragraph = FALSE)
  expect_equal(bkm_list(doc)$name, "b")
  expect_equal(bkm_text(doc, "b"), "XX")
  expect_false(grepl("YY", body_xml(doc)))
  expect_match(body_xml(doc), "ZZ", fixed = TRUE)
})

test_that("bkm_delete with content keeps the start of a following bookmark", {
  doc <- doc_from_xml(p_xml(s_xml(1, "a"), r_xml("AA"), s_xml(2, "c"), r_xml("BB"), e_xml(1), r_xml("CC"), e_xml(2)))
  bkm_delete(doc, "a", delete_content = TRUE, delete_bookmark = TRUE, delete_paragraph = FALSE)
  expect_equal(bkm_list(doc)$name, "c")
  expect_equal(bkm_text(doc, "c"), "CC")
})

test_that("bookmarks nested in the deleted content are kept (empty)", {
  doc <- doc_from_xml(p_xml(s_xml(1, "a"), r_xml("A"), s_xml(2, "n"), r_xml("N"), e_xml(2), e_xml(1)))
  bkm_delete(doc, "a", delete_content = TRUE, delete_bookmark = TRUE, delete_paragraph = FALSE)
  expect_equal(bkm_list(doc)$name, "n")
  expect_equal(bkm_text(doc, "n"), "")
})

test_that("bkm_replace_text keeps the formatting of the replaced text", {
  doc <- doc_from_xml(p_xml(s_xml(1, "a"), r_xml("old", "<w:rPr><w:b/></w:rPr>"), e_xml(1)))
  bkm_replace_text(doc, "a", "new")
  expect_equal(bkm_text(doc, "a"), "new")
  expect_match(body_xml(doc), "<w:r><w:rPr[^>]*><w:b/></w:rPr><w:t xml:space=\"preserve\">new</w:t>")
  expect_false(grepl("old", body_xml(doc)))
})

test_that("bkm_replace_text on an empty bookmark reuses the previous formatting", {
  doc <- doc_from_xml(p_xml(r_xml("Before ", "<w:rPr><w:i/></w:rPr>"), s_xml(1, "a"), e_xml(1)))
  bkm_replace_text(doc, "a", "text")
  expect_equal(bkm_text(doc, "a"), "text")
  expect_equal(lengths(regmatches(body_xml(doc), gregexpr("<w:i/>", body_xml(doc)))), 2)
})

test_that("bkm_replace_text with several names", {
  mk <- function() doc_from_xml(paste0(
    p_xml(s_xml(1, "a"), r_xml("A", "<w:rPr><w:b/></w:rPr>"), e_xml(1), r_xml(" and "), s_xml(2, "b"), r_xml("B"), e_xml(2)),
    p_xml(s_xml(3, "out"), r_xml("x "), s_xml(4, "in"), r_xml("y"), e_xml(4), r_xml(" z"), e_xml(3))))
  d <- mk()
  bkm_replace_text(d, c("a", "b"), c("1", "2"))
  expect_equal(doc_text(d)[1], "1 and 2")
  expect_true(grepl("<w:b/>", as.character(.find1(.xml(d, d$main), "//w:r[w:t='1']"))))
  # Same result as successive calls, including nested bookmarks
  d1 <- mk(); bkm_replace_text(d1, c("in", "out", "a"), "X")
  d2 <- mk(); bkm_replace_text(d2, "in", "X"); bkm_replace_text(d2, "out", "X"); bkm_replace_text(d2, "a", "X")
  expect_equal(doc_text(d1), doc_text(d2))
  expect_equal(bkm_list(d1), bkm_list(d2))
  # Missing name: warning, the others are filled
  d <- mk()
  expect_warning(bkm_replace_text(d, c("a", "zzz", "b"), "Q"), "zzz")
  expect_equal(doc_text(d)[1], "Q and Q")
  # Same name twice without keeping the bookmark
  expect_warning(bkm_replace_text(d, c("a", "a"), c("1", "2"), keep_bookmark = FALSE), "no longer exists")
  expect_error(bkm_replace_text(d, c("a", "b"), c("1", "2", "3")), "same length")
  # A single name keeps joining a vector of texts with line breaks
  d <- mk(); bkm_replace_text(d, "a", c("L1", "L2"))
  expect_equal(bkm_text(d, "a"), "L1\nL2")
})

test_that("bkm_replace_text merges a bookmark spanning several paragraphs", {
  doc <- doc_from_xml(paste0(
    p_xml(r_xml("A1"), s_xml(1, "a"), r_xml("A2")), p_xml(r_xml("B")), p_xml(r_xml("C1"), e_xml(1), r_xml("C2"))))
  bkm_replace_text(doc, "a", "N")
  expect_equal(bkm_text(doc, "a"), "N")
  x <- .xml(doc, doc$main)
  expect_equal(.count(x, "count(//w:body/w:p)"), 1)
  expect_equal(xml2::xml_text(.find1(x, "//w:body/w:p")), "A1NC2")
})

test_that("bkm_replace_text handles line breaks and tabs", {
  doc <- doc_read(word_path("example.docx")) |>
    bkm_replace_text("my_bookmark", "line 1\nline 2\tcol")
  expect_equal(bkm_text(doc, "my_bookmark"), "line 1\nline 2\tcol")
  expect_match(body_xml(doc), "<w:br/>", fixed = TRUE)
  expect_match(body_xml(doc), "<w:tab/>", fixed = TRUE)
})

test_that("bkm_insert_text respects the position", {
  base <- p_xml(s_xml(1, "a"), r_xml("Middle"), e_xml(1))
  expect_equal(bkm_text(bkm_insert_text(doc_from_xml(base), "a", "<", position = "before"), "a"), "<Middle")
  expect_equal(bkm_text(bkm_insert_text(doc_from_xml(base), "a", ">", position = "after"), "a"), "Middle>")
  expect_equal(bkm_text(bkm_insert_text(doc_from_xml(base), "a", "R"), "a"), "R")
})

test_that("bkm_insert_text applies the formatting", {
  doc <- doc_read(word_path("example.docx")) |>
    bkm_insert_text("my_bookmark", "Formatted", bold = TRUE, italic = TRUE, underline = "double",
                    size = 14, font = "Arial")
  xml <- body_xml(doc)
  expect_match(xml, paste0('<w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial" w:eastAsia="Arial" w:cs="Arial"/>',
                           '<w:b w:val="1"/><w:bCs w:val="1"/><w:i w:val="1"/><w:iCs w:val="1"/>',
                           '<w:sz w:val="28"/><w:szCs w:val="28"/><w:u w:val="double"/></w:rPr>'), fixed = TRUE)
  expect_equal(bkm_text(doc, "my_bookmark"), "Formatted")
})

test_that("bkm_insert_text applies a character or paragraph style", {
  doc <- doc_read(word_path("example.docx")) |>
    bkm_insert_text("my_bookmark", "Char", style = "Heading1Char") |>
    bkm_insert_text("amount_2025", "Para", style = "Heading2")
  xml <- body_xml(doc)
  expect_match(xml, '<w:rStyle w:val="Heading1Char"/>', fixed = TRUE)
  expect_match(xml, '<w:pPr><w:pStyle w:val="Heading2"/></w:pPr>', fixed = TRUE)
  expect_error(bkm_insert_text(doc, "my_bookmark", "x", style = "UnknownStyle"), "not found")
  expect_error(bkm_insert_text(doc, "my_bookmark", "x", size = -1), "size")
})

test_that("keep_bookmark = FALSE removes the bookmark", {
  doc <- doc_read(word_path("example.docx")) |>
    bkm_insert_text("my_bookmark", "No bookmark", keep_bookmark = FALSE) |>
    bkm_replace_text("amount_2025", "100", keep_bookmark = FALSE)
  expect_equal(bkm_list(doc)$name, "empty_bookmark")
  expect_match(body_xml(doc), "No bookmark", fixed = TRUE)
  expect_match(body_xml(doc), "amount is </w:t></w:r><w:r><w:t xml:space=\"preserve\">100</w:t>", fixed = TRUE)
})

test_that("the cache of the content parts is reset when a relationship is added", {
  doc <- doc_read(word_path("example.docx"))
  parts <- .content_parts(doc)
  expect_identical(doc$content_parts, parts)
  .add_rel(doc, doc$main, .rel_type("footer"), "footer_new.xml")
  expect_null(doc$content_parts)
})

test_that("a footer bookmark can be manipulated", {
  doc <- doc_read(word_path("example.docx"))
  footer <- setdiff(.content_parts(doc, notes = FALSE), doc$main)[1]
  p <- .find1(.xml(doc, footer), "//w:p")
  .add(p, "w:bookmarkStart", "w:id" = 50, "w:name" = "footer")
  .add(p, "w:bookmarkEnd", "w:id" = 50)
  bkm_insert_text(doc, "footer", "Footer text", italic = TRUE)
  d2 <- round_trip(doc)
  s <- bkm_list(d2)
  expect_equal(s$text[s$name == "footer"], "Footer text")
  expect_equal(s$part[s$name == "footer"], footer)
})

test_that("an unknown bookmark raises an error", {
  doc <- doc_read(word_path("example.docx"))
  expect_warning(bkm_delete(doc, "missing"), "not found")
})

cell_xml <- function(text, bk = NULL, vmerge = NULL, extra = "") {
  vm <- if (is.null(vmerge)) "" else if (vmerge == "restart") '<w:vMerge w:val="restart"/>' else "<w:vMerge/>"
  inner <- if (is.null(bk)) r_xml(text) else paste0(s_xml(bk$id, bk$name), r_xml(text), e_xml(bk$id))
  sprintf("<w:tc><w:tcPr><w:tcW w:w=\"1000\" w:type=\"dxa\"/>%s</w:tcPr><w:p>%s</w:p></w:tc>", vm, inner)
}
tbl_xml <- function(...) paste0("<w:tbl><w:tblPr/><w:tblGrid><w:gridCol w:w=\"1000\"/><w:gridCol w:w=\"1000\"/></w:tblGrid>",
                                paste0("<w:tr>", c(...), "</w:tr>", collapse = ""), "</w:tbl><w:p/>")
bk <- function(id, name) list(id = id, name = name)

test_that("bkm_delete: defaults, delete_bookmark, lists and whole_document", {
  doc <- doc_from_xml(paste0(p_xml(s_xml(1, "a"), r_xml("A"), e_xml(1)), p_xml(s_xml(2, "b"), r_xml("B"), e_xml(2))))
  bkm_delete(doc, "a", delete_paragraph = FALSE)
  expect_equal(bkm_text(doc, "a"), "")
  expect_true("a" %in% bkm_list(doc)$name)
  expect_warning(bkm_delete(doc, c("a", "zzz", "b"), delete_bookmark = TRUE, delete_paragraph = FALSE), "zzz")
  expect_equal(nrow(bkm_list(doc)), 0)
  expect_false(any(nzchar(doc_text(doc))))
  doc2 <- doc_from_xml(paste0(p_xml(s_xml(1, "a"), r_xml("A"), e_xml(1))))
  bkm_delete(doc2, whole_document = TRUE)
  expect_equal(nrow(bkm_list(doc2)), 0)
  expect_equal(doc_text(doc2), "A")
})

test_that("bkm_delete deletes the whole paragraph by default", {
  mk <- function() doc_from_xml(paste0(
    p_xml(r_xml("A")), p_xml(r_xml("Before "), s_xml(1, "x"), r_xml("X"), e_xml(1), r_xml(" after")), p_xml(r_xml("B"))))
  d <- mk(); bkm_delete(d, "x")
  expect_equal(doc_text(d), c("A", "B"))
  expect_equal(nrow(bkm_list(d)), 0)
  # delete_bookmark has no effect: the markers go with the paragraph
  d <- mk(); bkm_delete(d, "x", delete_bookmark = FALSE)
  expect_equal(nrow(bkm_list(d)), 0)
  # delete_content = FALSE: nothing deleted
  d <- mk(); bkm_delete(d, "x", delete_content = FALSE)
  expect_equal(doc_text(d), c("A", "Before X after", "B"))
  expect_equal(bkm_list(d)$name, "x")
  # Only the content
  d <- mk(); bkm_delete(d, "x", delete_paragraph = FALSE)
  expect_equal(doc_text(d), c("A", "Before  after", "B"))
  expect_equal(bkm_text(d, "x"), "")
  expect_error(bkm_delete(d, "x", delete_paragraph = NA), "TRUE or FALSE")
})

test_that("bkm_delete: paragraph deletion over several paragraphs preserves other bookmarks", {
  doc <- doc_from_xml(paste0(
    p_xml(s_xml(1, "before"), r_xml("A")),
    p_xml(r_xml("P1 "), s_xml(2, "x"), r_xml("X1"), e_xml(1)),
    p_xml(s_xml(3, "inner"), r_xml("X2"), e_xml(3)),
    p_xml(r_xml("X3"), e_xml(2), s_xml(4, "after"), r_xml(" P3")),
    p_xml(r_xml("B"), e_xml(4))))
  bkm_delete(doc, "x")
  expect_equal(doc_text(doc), c("A", "B"))
  expect_setequal(bkm_list(doc)$name, c("before", "inner", "after"))
  expect_equal(bkm_text(doc, "before"), "A")
  expect_equal(bkm_text(doc, "inner"), "")
  expect_equal(bkm_text(doc, "after"), "B")
  # Bookmark end directly in the body (after the paragraph)
  doc2 <- doc_from_xml(paste0(p_xml(r_xml("A")), p_xml(s_xml(1, "c"), r_xml("C1")), p_xml(r_xml("C2")), e_xml(1), p_xml(r_xml("B"))))
  bkm_delete(doc2, "c")
  expect_equal(doc_text(doc2), c("A", "B"))
  expect_equal(nrow(bkm_list(doc2)), 0)
  # Last paragraph of the body: the document stays valid once saved
  doc3 <- doc_from_xml(p_xml(s_xml(1, "x"), r_xml("X"), e_xml(1)))
  bkm_delete(doc3, "x")
  expect_equal(doc_text(round_trip(doc3), keep_empty = TRUE), "")
  # Case produced by Word: bookmark end at the start of the next paragraph, which is kept
  doc4 <- doc_from_xml(paste0(p_xml(s_xml(1, "c"), r_xml("C")), p_xml(e_xml(1), r_xml("B"))))
  bkm_delete(doc4, "c")
  expect_equal(doc_text(doc4), "B")
  # ... but an end in the middle of the next paragraph deletes it
  doc5 <- doc_from_xml(paste0(p_xml(s_xml(1, "c"), r_xml("C")), p_xml(r_xml("B"), e_xml(1), r_xml("2"))))
  bkm_delete(doc5, "c")
  expect_equal(doc_text(doc5, keep_empty = TRUE), character())
  # Empty bookmark across a paragraph boundary: the paragraphs are merged
  doc6 <- doc_from_xml(paste0(p_xml(r_xml("A"), s_xml(1, "c")), p_xml(e_xml(1), r_xml("B"))))
  bkm_delete(doc6, "c")
  expect_equal(doc_text(doc6), "AB")
  expect_equal(nrow(bkm_list(doc6)), 0)
})

test_that("bkm_delete: paragraph deletion in a table cell and across structures", {
  mk <- function() doc_from_xml(tbl_xml(
    paste0(cell_xml("a1", bk(1, "a")), cell_xml("a2", bk(2, "other"))), paste0(cell_xml("b1"), cell_xml("b2"))))
  d <- mk(); bkm_delete(d, "a")
  expect_equal(.count(.xml(d, d$main), "count(//w:tr)"), 2)
  expect_equal(.count(.xml(d, d$main), "count(//w:tc[1]/w:p)"), 2)   # an empty paragraph is kept in the cell
  expect_equal(bkm_list(d)$name, "other")
  expect_false(grepl("a1", body_xml(d)))
  # Start and end in different cells of a table: the rows are deleted
  d <- doc_from_xml(paste0("<w:tbl><w:tblPr/>",
    "<w:tr><w:tc>", p_xml(r_xml("h")), "</w:tc></w:tr>",
    "<w:tr><w:tc>", p_xml(s_xml(1, "x"), r_xml("1")), "</w:tc></w:tr>",
    "<w:tr><w:tc>", p_xml(r_xml("2"), e_xml(1)), "</w:tc></w:tr>",
    "</w:tbl>", p_xml(r_xml("after"))))
  bkm_delete(d, "x")
  expect_equal(.count(.xml(d, d$main), "count(//w:tr)"), 1)
  expect_equal(doc_text(d), c("h", "after"))
  # Start in a paragraph, end in a table: the paragraph and the table are deleted
  d <- doc_from_xml(paste0(p_xml(r_xml("A")), p_xml(s_xml(1, "x"), r_xml("P")),
    "<w:tbl><w:tblPr/><w:tr><w:tc>", p_xml(r_xml("c"), e_xml(1)), "</w:tc></w:tr></w:tbl>", p_xml(r_xml("B"))))
  bkm_delete(d, "x")
  expect_equal(.count(.xml(d, d$main), "count(//w:tbl)"), 0)
  expect_equal(doc_text(d), c("A", "B"))
})

test_that("bkm_delete: several overlapping bookmarks in one call", {
  mk <- function() doc_from_xml(paste0(
    p_xml(r_xml("A")),
    p_xml(s_xml(1, "a"), r_xml("1")),
    p_xml(s_xml(2, "b"), r_xml("2"), e_xml(1)),
    p_xml(s_xml(3, "c"), r_xml("3"), e_xml(2)),
    p_xml(r_xml("4"), e_xml(3)),
    p_xml(s_xml(4, "keep"), r_xml("B"), e_xml(4))))
  d1 <- mk(); bkm_delete(d1, c("a", "b"))
  d2 <- mk(); bkm_delete(d2, "a"); bkm_delete(d2, "b")
  d3 <- mk(); bkm_delete(d3, c("b", "a"))
  expect_equal(doc_text(d1), c("A", "4", "B"))
  expect_equal(doc_text(d2), doc_text(d1))
  expect_equal(doc_text(d3), doc_text(d1))
  expect_setequal(bkm_list(d1)$name, c("c", "keep"))
  expect_equal(bkm_text(d1, "c"), "4")
  # Nested bookmark: kept (empty) by the first deletion, then deleted
  d4 <- doc_from_xml(paste0(p_xml(r_xml("A")), p_xml(s_xml(1, "out"), r_xml("x"), s_xml(2, "in"), r_xml("y"), e_xml(2), e_xml(1)), p_xml(r_xml("B"))))
  expect_silent(bkm_delete(d4, c("out", "in")))
  expect_equal(doc_text(d4), c("A", "B"))
  expect_equal(nrow(bkm_list(d4)), 0)
  # Bookmark removed with a deleted table row: warning, the others are processed
  d5 <- doc_from_xml(tbl_xml(paste0(cell_xml("a1", bk(1, "a")), cell_xml("a2", bk(2, "b"))), paste0(cell_xml("b1", bk(3, "c")), cell_xml("b2"))))
  expect_warning(bkm_delete(d5, c("a", "b", "c"), delete_row = TRUE), "'b' was deleted with a previous bookmark")
  expect_equal(.count(.xml(d5, d5$main), "count(//w:tr)"), 0)
})

test_that("bkm_delete: table cell content and row", {
  mk <- function() doc_from_xml(tbl_xml(
    paste0(cell_xml("a1", bk(1, "a")), cell_xml("a2", bk(2, "other"))), paste0(cell_xml("b1"), cell_xml("b2"))))
  d <- mk(); bkm_delete(d, "a", delete_paragraph = FALSE)
  expect_equal(.count(.xml(d, d$main), "count(//w:tr)"), 2)
  expect_equal(bkm_text(d, "a"), "")
  d <- mk(); bkm_delete(d, "a", delete_row = TRUE)
  expect_equal(.count(.xml(d, d$main), "count(//w:tr)"), 1)
  expect_equal(bkm_list(d)$name, character())
  expect_warning(bkm_delete(doc_from_xml(p_xml(s_xml(1, "x"), e_xml(1))), "x", delete_row = TRUE), "not in a table")
})

test_that("bkm_delete: row in a group of vertically merged cells keeps the value", {
  mk <- function(name_row) {
    doc_from_xml(tbl_xml(
      paste0(cell_xml("M", vmerge = "restart"), cell_xml("r1", if (name_row == 1) bk(1, "x"))),
      paste0(cell_xml("", vmerge = "continue"), cell_xml("r2", if (name_row == 2) bk(1, "x"))),
      paste0(cell_xml("", vmerge = "continue"), cell_xml("r3", if (name_row == 3) bk(1, "x")))))
  }
  d <- mk(2); bkm_delete(d, "x", delete_row = TRUE)
  rows <- .find_all(.xml(d, d$main), "//w:tr")
  expect_length(rows, 2)
  expect_equal(doc_text(d)[1:3], c("M", "r1", "r3"))
  d <- mk(1); bkm_delete(d, "x", delete_row = TRUE)
  x <- .xml(d, d$main)
  rows <- .find_all(x, "//w:tr")
  expect_length(rows, 2)
  expect_equal(xml2::xml_text(.find_all(rows[[1]], "w:tc")[[1]]), "M")
  expect_equal(.count(rows[[1]], "count(w:tc[1]/w:tcPr/w:vMerge[@w:val='restart'])"), 1)
  expect_equal(.count(rows[[2]], "count(w:tc[1]/w:tcPr/w:vMerge[not(@w:val)])"), 1)
  d <- mk(3); bkm_delete(d, "x", delete_row = TRUE)
  expect_equal(.count(.xml(d, d$main), "count(//w:tr)"), 2)
})

test_that("bkm_delete: bookmark in a merged cell deletes all the merged rows", {
  d <- doc_from_xml(tbl_xml(
    paste0(cell_xml("M", vmerge = "restart"), cell_xml("r1")),
    paste0(cell_xml("", vmerge = "continue", bk = NULL), cell_xml("r2")),
    paste0(cell_xml("N"), cell_xml("r3"))))
  x <- .xml(d, d$main)
  xml2::xml_add_child(.find_all(x, "//w:tr[2]/w:tc[1]/w:p")[[1]],
                      xml2::read_xml(sprintf('<w:bookmarkStart xmlns:w="%s" w:id="9" w:name="m"/>', .ns[["w"]])), .where = 0)
  xml2::xml_add_child(.find_all(x, "//w:tr[2]/w:tc[1]/w:p")[[1]],
                      xml2::read_xml(sprintf('<w:bookmarkEnd xmlns:w="%s" w:id="9"/>', .ns[["w"]])))
  bkm_delete(d, "m", delete_row = TRUE)
  expect_equal(doc_text(d)[1:2], c("N", "r3"))
  expect_equal(.count(.xml(d, d$main), "count(//w:tr)"), 1)
})

test_that("operations on a missing bookmark warn instead of failing", {
  doc <- doc_new() |> doc_add_paragraph("x", bookmark = "bk")
  before <- doc_text(doc)
  expect_warning(bkm_replace_text(doc, "nope", "z"), "Operation ignored")
  expect_warning(bkm_insert_text(doc, "nope", "z"), "Operation ignored")
  expect_warning(bkm_insert_page_break(doc, "nope"), "Operation ignored")
  expect_warning(bkm_conditional(doc, "nope", FALSE), "Operation ignored")
  expect_warning(bkm_repeat(doc, "nope", data.frame(a = 1)), "Operation ignored")
  expect_warning(res <- bkm_text(doc, "nope"), "Operation ignored")
  expect_true(is.na(res))
  expect_equal(doc_text(doc), before)
})
