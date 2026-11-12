make_table <- function() flextable::flextable(head(mtcars[, 1:3], 3))

test_that("simple flextables use XML directly with the same output as officer", {
  skip_if_not_installed("flextable")
  ft <- flextable::set_caption(make_table(), caption = "Table caption")
  source <- .flextable_source(ft)
  expect_true(is.na(source$path))
  expect_length(.find_all(.xml(source, source$main), "//*[@w:pstlname or @w:tstlname]"), 0)
  path <- tempfile(fileext = ".docx")
  on.exit(unlink(path))
  print(flextable::body_add_flextable(officer::read_docx(), ft), target = path)
  expected <- doc_read(path)
  normalize <- function(block) {
    nodes <- .find_all(block, ". | .//*")
    list(names = vapply(nodes, .name, ""),
         attributes = lapply(nodes, function(node) {
           attrs <- xml2::xml_attrs(node, ns = .ns)
           attrs <- attrs[!grepl("^xmlns(:|$)", names(attrs))]
           attrs[order(names(attrs))]
         }),
         text = xml2::xml_text(.find_all(block, ".//w:t")))
  }
  expect_equal(lapply(.flextable_blocks(source), normalize),
               lapply(.flextable_blocks(expected), normalize))
})

test_that("flextables with images and links retain their relationships", {
  skip_if_not_installed("flextable")
  image_path <- file.path(R.home("doc"), "html", "logo.jpg")
  skip_if_not(file.exists(image_path))
  ft <- flextable::flextable(data.frame(link = "WRite", image = ""))
  ft <- flextable::compose(ft, j = "link", value = flextable::as_paragraph(
    flextable::hyperlink_text("WRite", url = "https://example.org/")))
  ft <- flextable::compose(ft, j = "image", value = flextable::as_paragraph(
    flextable::as_image(src = image_path, width = 0.4, height = 0.4)))
  source <- .flextable_source(ft)
  expect_false(is.na(source$path))
  doc <- doc_read(word_path("example.docx"))
  bkm_insert_flextable(doc, "empty_bookmark", ft)
  saved <- round_trip(doc)
  xml <- .xml(saved, saved$main)
  rels <- .rels_df(saved, saved$main)
  link_id <- .attr(.find1(xml, "//w:tbl//w:hyperlink"), "r:id")
  expect_equal(rels$target[rels$id == link_id], "https://example.org/")
  expect_equal(rels$mode[rels$id == link_id], "External")
  image_id <- .attr(.find1(xml, "//w:tbl//a:blip"), "r:embed")
  target <- .absolute_target(saved$main, rels$target[rels$id == image_id])
  expect_true(file.exists(file.path(saved$dir, target)))
  expect_identical(readBin(file.path(saved$dir, target), "raw", file.info(image_path)$size),
                   readBin(image_path, "raw", file.info(image_path)$size))
})

test_that("numbered flextable captions are finalized by officer", {
  skip_if_not_installed("flextable")
  ft <- flextable::set_caption(make_table(), caption = "Results",
    autonum = officer::run_autonum(seq_id = "tab", bkm = "table_results"))
  source <- .flextable_source(ft)
  expect_false(is.na(source$path))
  doc <- doc_read(word_path("example.docx"))
  bkm_insert_flextable(doc, "empty_bookmark", ft)
  saved <- round_trip(doc)
  expect_true("table_results" %in% bkm_list(saved)$name)
  expect_match(body_xml(saved), "SEQ tab", fixed = TRUE)
  expect_match(body_xml(saved), "Results", fixed = TRUE)
})

test_that("bkm_insert_flextable inserts a table on a bookmark", {
  skip_if_not_installed("flextable")
  doc <- doc_read(word_path("example.docx"))
  n_p <- .count(.xml(doc, doc$main), "count(//w:body/w:p)")
  bkm_insert_flextable(doc, "empty_bookmark", make_table())
  d2 <- round_trip(doc)
  x <- .xml(d2, d2$main)
  expect_equal(.count(x, "count(//w:body/w:tbl)"), 1)
  expect_match(bkm_text(d2, "empty_bookmark"), "mpg")
  # the paragraph that contained only the bookmark is replaced by the table
  expect_equal(.count(x, "count(//w:body/w:p)"), n_p - 1)
})

test_that("doc_replace_text_with_flextable replaces a text with a table", {
  skip_if_not_installed("flextable")
  doc <- doc_read(word_path("example.docx")) |>
    doc_replace_text_with_flextable("{{amount_2024}}", make_table())
  x <- .xml(doc, doc$main)
  expect_equal(attr(doc, "replacements"), 1)
  expect_equal(.count(x, "count(//w:body/w:tbl)"), 1)
  tbl <- .find1(x, "//w:body/w:tbl")
  expect_equal(xml2::xml_text(.find1(tbl, "preceding-sibling::w:p[1]")), "The order amount is ")
  expect_equal(xml2::xml_text(.find1(tbl, "following-sibling::w:p[1]")), " euros in 2024.")
  expect_false(any(grepl("WRite", bkm_list(doc)$name)))
  expect_false(grepl("\uE000", body_xml(doc), fixed = TRUE))
})

test_that("a paragraph containing only the text is replaced by the table", {
  skip_if_not_installed("flextable")
  doc <- doc_new() |>
    doc_add_paragraph("Before") |>
    doc_add_paragraph("[TABLE]") |>
    doc_add_paragraph("After [TABLE]")
  doc_replace_text_with_flextable(doc, "[TABLE]", make_table())
  x <- .xml(doc, doc$main)
  names <- vapply(xml2::xml_children(.find1(x, "//w:body")), .name, "")
  expect_equal(names, c("w:p", "w:tbl", "w:p", "w:tbl", "w:sectPr"))
  expect_warning(doc_replace_text_with_flextable(doc, "missing", make_table()), "not found")
})
