box_xml <- function(text, x = 0, y = 0, width = 1270000, bookmark = NULL) {
  content <- if (is.null(bookmark)) {
    sprintf('<w:r><w:rPr><w:b/></w:rPr><w:t>%s</w:t></w:r>', text)
  } else {
    sprintf('<w:bookmarkStart w:id="1" w:name="%s"/><w:r><w:rPr><w:b/></w:rPr><w:t>%s</w:t></w:r><w:bookmarkEnd w:id="1"/>', bookmark, text)
  }
  sprintf(paste0(
    '<w:r><mc:AlternateContent xmlns:mc="%s" xmlns:wp="%s" xmlns:a="%s" xmlns:wps="%s">',
    '<mc:Choice Requires="wps"><w:drawing><wp:anchor><wp:positionH relativeFrom="column"><wp:posOffset>%d</wp:posOffset></wp:positionH>',
    '<wp:positionV relativeFrom="paragraph"><wp:posOffset>%d</wp:posOffset></wp:positionV>',
    '<wp:extent cx="%d" cy="500000"/><wp:docPr id="1" name="Box"/>',
    '<a:graphic><a:graphicData><wps:wsp><wps:spPr><a:prstGeom prst="rect"/><a:noFill/><a:ln><a:noFill/></a:ln></wps:spPr>',
    '<wps:txbx><w:txbxContent><w:p>%s</w:p></w:txbxContent></wps:txbx>',
    '</wps:wsp></a:graphicData></a:graphic></wp:anchor></w:drawing></mc:Choice>',
    '<mc:Fallback><w:pict><w:txbxContent><w:p>%s</w:p></w:txbxContent></w:pict></mc:Fallback>',
    '</mc:AlternateContent></w:r>'), .ns[["mc"]], .ns[["wp"]], .ns[["a"]],
    "http://schemas.microsoft.com/office/word/2010/wordprocessingShape",
    x, y, width, content, content)
}

test_that("converts aligned text boxes to normal text without losing formatting or bookmarks", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml("First", bookmark = "first"),
                             box_xml("Second", x = 1905000), "</w:p>",
                             '<w:p><w:r><w:t>After</w:t></w:r></w:p>'))
  doc_convert_textboxes(doc)
  x <- .xml(doc, doc$main)
  expect_equal(attr(doc, "textboxes"), c(converted = 2L, skipped = 0L))
  expect_equal(.count(x, "count(//w:txbxContent)"), 0)
  expect_equal(.count(x, "count(/w:document/w:body/w:tbl/w:tr/w:tc)"), 3)
  expect_equal(.count(x, "count(//w:tbl//w:rPr/w:b)"), 2)
  expect_equal(bkm_text(doc, "first"), "First")
  expect_equal(doc_text(doc), c("First", "Second", "After"))
  reread <- round_trip(doc)
  expect_equal(doc_text(reread), doc_text(doc))
  expect_equal(bkm_text(reread, "first"), "First")
})

test_that("does not discard unsupported or overlapping objects", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml("A"), box_xml("B", x = 635000), "</w:p>",
                             "<w:p>", box_xml("C", y = 63500), "</w:p>",
                             '<w:p><w:r><w:t>Text</w:t></w:r>', box_xml("D"), "</w:p>"))
  before <- body_xml(doc)
  expect_warning(doc_convert_textboxes(doc), "4 text box")
  expect_equal(attr(doc, "textboxes"), c(converted = 0L, skipped = 4L))
  expect_identical(body_xml(doc), before)
})

test_that("supports file input, output and safe validation", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml("Hello"), "</w:p>"))
  input <- tempfile(fileext = ".docx")
  output <- tempfile(fileext = ".docx")
  doc_save(doc, input)
  result <- doc_convert_textboxes(input, output = output)
  expect_s3_class(result, "write_doc")
  expect_equal(doc_text(doc_read(output)), "Hello")
  expect_equal(.count(.xml(doc_read(input), doc$main), "count(//w:txbxContent)"), 2)
  expect_error(doc_convert_textboxes(input, output = input), "overwrite")
  expect_error(doc_convert_textboxes(doc_read(input), output = input), "overwrite")
  expect_error(doc_convert_textboxes(doc, pages = 0), "positive integers")
  expect_error(doc_convert_textboxes(doc, pages = 1.5), "positive integers")
  expect_error(doc_convert_textboxes(doc, output = "x.txt"), ".docx", fixed = TRUE)
})

test_that("selects only boxes on requested anchor pages", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml("One"), "</w:p>",
                             "<w:p>", box_xml("Two"), "</w:p>"))
  local_mocked_bindings(.textbox_word_pages = function(doc, alternatives) c(1L, 2L))
  doc_convert_textboxes(doc, pages = 2)
  expect_equal(attr(doc, "textboxes"), c(converted = 1L, skipped = 0L))
  expect_equal(tail(doc_text(doc), 1), "Two")
  expect_equal(.count(.xml(doc, doc$main), "count(//mc:Choice//w:txbxContent)"), 1)
})

test_that("unknown anchor pages and legacy boxes are reported without modification", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml("Unknown"), "</w:p>",
    '<w:p><w:r><w:pict><w:txbxContent><w:p><w:r><w:t>Legacy</w:t></w:r>',
    '</w:p></w:txbxContent></w:pict></w:r></w:p>'))
  before <- body_xml(doc)
  local_mocked_bindings(.textbox_word_pages = function(doc, alternatives) NA_integer_)
  expect_warning(doc_convert_textboxes(doc, pages = 1), "2 text box")
  expect_identical(body_xml(doc), before)
  expect_equal(attr(doc, "textboxes"), c(converted = 0L, skipped = 2L))
})

test_that("a failed page lookup leaves the document and output untouched", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml("Unknown"), "</w:p>"))
  before <- body_xml(doc)
  output <- tempfile(fileext = ".docx")
  local_mocked_bindings(.textbox_word_pages = function(doc, alternatives) stop("Word failed"))
  expect_error(doc_convert_textboxes(doc, pages = 1, output = output), "Word failed")
  expect_identical(body_xml(doc), before)
  expect_false(file.exists(output))
})

test_that("preserves an anchor with paragraph-level layout or external bookmarks", {
  doc <- doc_from_xml(paste0('<w:p><w:pPr><w:pageBreakBefore/></w:pPr>', box_xml("A"), '</w:p>',
    '<w:p><w:bookmarkStart w:id="7" w:name="outside"/>', box_xml("B"),
    '<w:bookmarkEnd w:id="7"/></w:p>'))
  before <- body_xml(doc)
  expect_warning(doc_convert_textboxes(doc), "2 text box")
  expect_identical(body_xml(doc), before)
})

test_that("removes only text boxes with no text, bookmarks or other content", {
  break_box <- sub("<w:t></w:t>", "<w:br/>", box_xml(""))
  doc <- doc_from_xml(paste0(
    "<w:p>", box_xml(""), box_xml("", bookmark = "empty_bookmark"),
    break_box, box_xml("Keep"), "</w:p>"))

  doc_clean(doc, merge_runs = FALSE, remove_empty_textboxes = TRUE)

  x <- .xml(doc, doc$main)
  expect_equal(.count(x, "count(//mc:AlternateContent)"), 3)
  expect_equal(.count(x, "count(//mc:Choice//w:bookmarkStart)"), 1)
  expect_equal(.count(x, "count(//mc:Choice//w:br)"), 1)
  expect_equal(.count(x, "count(//mc:Choice//w:t[text()='Keep'])"), 1)
  expect_equal(attr(doc, "cleaning")[["textboxes_removed"]], 1)
})

test_that("doc_clean all enables empty text box removal unless explicitly disabled", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml(""), "</w:p>"))
  doc_clean(doc, merge_runs = FALSE)
  expect_equal(.count(.xml(doc, doc$main), "count(//mc:AlternateContent)"), 1)
  expect_equal(attr(doc, "cleaning")[["textboxes_removed"]], 0)

  doc_all <- doc_from_xml(paste0("<w:p>", box_xml(""), "</w:p>"))
  doc_clean(doc_all, all = TRUE, merge_runs = FALSE)
  expect_equal(.count(.xml(doc_all, doc_all$main), "count(//mc:AlternateContent)"), 0)
  expect_equal(attr(doc_all, "cleaning")[["textboxes_removed"]], 1)

  doc_keep <- doc_from_xml(paste0("<w:p>", box_xml(""), "</w:p>"))
  doc_clean(doc_keep, all = TRUE, merge_runs = FALSE, remove_empty_textboxes = FALSE)
  expect_equal(.count(.xml(doc_keep, doc_keep$main), "count(//mc:AlternateContent)"), 1)
})

test_that("doc_convert_textboxes can remove empty boxes before conversion", {
  doc <- doc_from_xml(paste0("<w:p>", box_xml(""), box_xml("Keep"), "</w:p>"))
  doc_convert_textboxes(doc, remove_empty_textboxes = TRUE)
  expect_equal(attr(doc, "textboxes"), c(converted = 1L, skipped = 0L, removed = 1L))
  expect_equal(doc_text(doc), "Keep")
  expect_equal(.count(.xml(doc, doc$main), "count(//w:txbxContent)"), 0)
})

test_that("removes empty legacy text boxes but preserves a bookmark-only box", {
  doc <- doc_from_xml(paste0(
    '<w:p><w:r><w:pict><w:txbxContent><w:p/></w:txbxContent></w:pict></w:r></w:p>',
    '<w:p><w:r><w:pict><w:txbxContent><w:p><w:bookmarkStart w:id="1" w:name="keep"/>',
    '<w:bookmarkEnd w:id="1"/></w:p></w:txbxContent></w:pict></w:r></w:p>'))

  doc_clean(doc, merge_runs = FALSE, remove_empty_textboxes = TRUE)

  x <- .xml(doc, doc$main)
  expect_equal(.count(x, "count(//w:pict)"), 1)
  expect_equal(.count(x, "count(//w:bookmarkStart)"), 1)
  expect_equal(attr(doc, "cleaning")[["textboxes_removed"]], 1)
})
