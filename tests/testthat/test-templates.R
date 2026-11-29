p_xml <- function(...) paste0("<w:p>", paste0(...), "</w:p>")
r_xml <- function(t, rpr = "") sprintf('<w:r>%s<w:t xml:space="preserve">%s</w:t></w:r>', rpr, t)
s_xml <- function(id, name) sprintf('<w:bookmarkStart w:id="%s" w:name="%s"/>', id, name)
e_xml <- function(id) sprintf('<w:bookmarkEnd w:id="%s"/>', id)
paragraph_texts <- function(doc) xml2::xml_text(.find_all(.xml(doc, doc$main), "/w:document/w:body/w:p"))

# ---- doc_fill ----------------------------------------------------------------

test_that("doc_fill fills bookmarks and tags and reports missing names", {
  doc <- doc_read(word_path("example.docx"))
  expect_warning(
    doc_fill(doc, list(amount_2025 = 2000, amount_2024 = "1 000", unknown = "x")),
    "unknown")
  expect_equal(bkm_text(doc, "amount_2025"), "2000")
  expect_true("The order amount is 1 000 euros in 2024." %in% paragraph_texts(doc))
  r <- attr(doc, "fill_report")
  expect_equal(r$bookmark, c(TRUE, FALSE, FALSE))
  expect_equal(r$tags, c(0L, 1L, 0L))
})

test_that("doc_fill counts the tags of each name in a single pass", {
  doc <- doc_from_xml(paste0(p_xml(r_xml("{{a}} and {{b}}, {{a}} again")), p_xml(r_xml("{{b}}"))))
  doc_fill(doc, list(a = "A", b = "B", c = "C"), warn = FALSE)
  expect_equal(paragraph_texts(doc), c("A and B, A again", "B"))
  expect_equal(attr(doc, "fill_report")$tags, c(2L, 2L, 0L))
})

test_that("doc_fill accepts a one-row data.frame, custom tags and NA", {
  doc <- doc_from_xml(p_xml(r_xml("Name: [name], city: [city]")))
  doc_fill(doc, data.frame(name = "Smith", city = NA), tags = c("[", "]"))
  expect_equal(paragraph_texts(doc), "Name: Smith, city: ")
  expect_error(doc_fill(doc, list("unnamed")), "named")
  expect_error(doc_fill(doc, list(a = 1:2)), "length 1")
  expect_error(doc_fill(doc, list(a = 1), tags = "{{"), "two")
})

# ---- doc_render_jinja -------------------------------------------------------

test_that("doc_render_jinja evaluates expressions across runs and preserves formatting", {
  skip_if_not_installed("jinjar")
  doc <- doc_from_xml(p_xml(
    r_xml("Hello "),
    r_xml("{{ na"),
    r_xml("me | upper }} after", "<w:rPr><w:b/></w:rPr>"),
    r_xml(": {{ amount + 1 }}")
  ))
  doc_render_jinja(doc, list(name = "Ana", amount = 2))
  expect_equal(paragraph_texts(doc), "Hello ANA after: 3")
  expect_equal(.count(.xml(doc, doc$main), "count(//w:b)"), 1)
  expect_equal(attr(doc, "jinja_report")$replacements, c(1L, 1L))
})

test_that("doc_render_jinja protects rendered values from a second evaluation", {
  skip_if_not_installed("jinjar")
  doc <- doc_from_xml(p_xml(r_xml("{{ first }} | {{ first }} | {{ second }}")))
  doc_render_jinja(doc, list(first = "{{ second }}", second = "done"))
  expect_equal(paragraph_texts(doc), "{{ second }} | {{ second }} | done")
  expect_equal(attr(doc, "jinja_report")$replacements, c(2L, 1L))
})

test_that("doc_render_jinja supports nested paragraph-level if blocks", {
  skip_if_not_installed("jinjar")
  doc <- doc_from_xml(paste0(
    p_xml(r_xml("Before")),
    p_xml(r_xml("{% if premium %}")),
    p_xml(r_xml("Premium")),
    p_xml(r_xml("{% elif staff %}")),
    p_xml(r_xml("Staff", "<w:rPr><w:b/></w:rPr>")),
    p_xml(r_xml("{% else %}")),
    p_xml(r_xml("{% if active %}")),
    p_xml(r_xml("Active")),
    p_xml(r_xml("{% else %}")),
    p_xml(r_xml("Inactive")),
    p_xml(r_xml("{% endif %}")),
    p_xml(r_xml("{% endif %}")),
    p_xml(r_xml("After"))
  ))
  doc_render_jinja(doc, list(premium = FALSE, staff = TRUE, active = TRUE))
  expect_equal(paragraph_texts(doc), c("Before", "Staff", "After"))
  expect_equal(.count(.xml(doc, doc$main), "count(//w:b)"), 1)

  nested <- doc_from_xml(paste0(
    p_xml(r_xml("{% if premium %}")),
    p_xml(r_xml("Premium")),
    p_xml(r_xml("{% elif staff %}")),
    p_xml(r_xml("Staff")),
    p_xml(r_xml("{% else %}")),
    p_xml(r_xml("{% if active %}")),
    p_xml(r_xml("Active")),
    p_xml(r_xml("{% else %}")),
    p_xml(r_xml("Inactive")),
    p_xml(r_xml("{% endif %}")),
    p_xml(r_xml("{% endif %}"))
  ))
  doc_render_jinja(nested, list(premium = FALSE, staff = FALSE, active = TRUE))
  expect_equal(paragraph_texts(nested), "Active")
})

test_that("doc_render_jinja repeats paragraphs for data-frame rows and supports loop else", {
  skip_if_not_installed("jinjar")
  make_doc <- function() doc_from_xml(paste0(
    p_xml(r_xml("Before")),
    p_xml(r_xml("{% for item in people %}")),
    p_xml(r_xml("{% if item.active %}")),
    p_xml(r_xml("{{ loop.index }}. {{ item.name }}")),
    p_xml(r_xml("{% endif %}")),
    p_xml(r_xml("{% else %}")),
    p_xml(r_xml("No people")),
    p_xml(r_xml("{% endfor %}")),
    p_xml(r_xml("After"))
  ))
  doc <- make_doc()
  doc_render_jinja(doc, list(people = data.frame(
    name = c("Ana", "Bob", "Chloe"), active = c(TRUE, FALSE, TRUE)
  )))
  expect_equal(paragraph_texts(doc), c("Before", "1. Ana", "3. Chloe", "After"))

  empty <- make_doc()
  doc_render_jinja(empty, list(people = data.frame(name = character(), active = logical())))
  expect_equal(paragraph_texts(empty), c("Before", "No people", "After"))
})

test_that("Jinja paragraph blocks can render within a table cell", {
  skip_if_not_installed("jinjar")
  cell <- paste0(
    "<w:tc>",
    p_xml(r_xml("{% if show %}")),
    p_xml(r_xml("Visible")),
    p_xml(r_xml("{% endif %}")),
    "</w:tc>"
  )
  doc <- doc_from_xml(paste0("<w:tbl><w:tr>", cell, "</w:tr></w:tbl>", p_xml()))
  doc_render_jinja(doc, list(show = TRUE))
  paragraphs <- .find_all(.xml(doc, doc$main), "//w:tc//w:p")
  expect_equal(vapply(as.list(paragraphs), xml2::xml_text, ""), "Visible")
})

test_that("Jinja loops accept one-item vectors only when marked as arrays", {
  skip_if_not_installed("jinjar")
  make_doc <- function() doc_from_xml(paste0(
    p_xml(r_xml("{% for item in items %}")),
    p_xml(r_xml("{{ item }}")),
    p_xml(r_xml("{% endfor %}"))
  ))
  expect_error(doc_render_jinja(make_doc(), list(items = "only")), "scalar")
  doc <- make_doc()
  doc_render_jinja(doc, list(items = I("only")))
  expect_equal(paragraph_texts(doc), "only")
})

test_that("doc_render_jinja handles comments and reports malformed or unsupported blocks", {
  skip_if_not_installed("jinjar")
  doc <- doc_from_xml(p_xml(r_xml("A{# private note #} {{ name }}")))
  doc_render_jinja(doc, list(name = "Ana"))
  expect_equal(paragraph_texts(doc), "A Ana")

  doc <- doc_from_xml(p_xml(r_xml("{% if show %}Hello{% endif %}")))
  expect_error(doc_render_jinja(doc, list(show = TRUE)), "own paragraph")
  doc <- doc_from_xml(p_xml(r_xml("Hello {{ name")))
  expect_error(doc_render_jinja(doc, list(name = "Ana")), "Unclosed")
  expect_error(doc_render_jinja(doc, list(name = "Ana", .x = 1)), "reserved")
  doc <- doc_from_xml(paste0(p_xml(r_xml("{% if show %}")), p_xml(r_xml("Hello"))))
  expect_error(doc_render_jinja(doc, list(show = TRUE)), "Unclosed Jinja")
})

test_that("Jinja paragraph loops remap bookmarks and image drawing identifiers", {
  skip_if_not_installed("jinjar")
  drawing <- paste0(
    '<w:r><w:drawing xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ',
    'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ',
    'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">',
    '<wp:inline><wp:docPr id="8" name="Image 8"/>',
    '<a:blip r:embed="rIdImage"/></wp:inline></w:drawing></w:r>'
  )
  doc <- doc_from_xml(paste0(
    p_xml(r_xml("{% for item in items %}")),
    p_xml(s_xml(4, "record"), r_xml("{{ item }}"),
          '<w:hyperlink w:anchor="record"><w:r><w:t>link</w:t></w:r></w:hyperlink>',
          drawing, e_xml(4)),
    p_xml(r_xml("{% endfor %}"))
  ))
  doc_render_jinja(doc, list(items = c("A", "B")))
  xml <- .xml(doc, doc$main)
  expect_equal(paragraph_texts(doc), c("Alink", "Blink"))
  expect_equal(.attr(.find_all(xml, "//w:bookmarkStart"), "w:id"), c("4", "5"))
  expect_equal(.attr(.find_all(xml, "//w:bookmarkStart"), "w:name"), c("record", "record_1"))
  expect_equal(.attr(.find_all(xml, "//wp:docPr"), "id"), c("8", "9"))
  expect_equal(.attr(.find_all(xml, "//a:blip"), "r:embed"), c("rIdImage", "rIdImage"))
  expect_equal(.attr(.find_all(xml, "//w:hyperlink"), "w:anchor"), c("record", "record_1"))
})

test_that("Jinja loops repeat table rows and preserve surrounding rows", {
  skip_if_not_installed("jinjar")
  cell <- function(content) paste0("<w:tc>", content, "</w:tc>")
  row <- function(...) paste0("<w:tr>", paste0(..., collapse = ""), "</w:tr>")
  marker_row <- function(tag) row(cell(p_xml(r_xml(tag))))
  doc <- doc_from_xml(paste0(
    "<w:tbl>",
    row(cell(p_xml(r_xml("Header")))),
    marker_row("{% for person in people %}"),
    row(cell(p_xml(r_xml("{{ person.name }}"))),
        cell(p_xml(s_xml(2, "entry"), r_xml("{{ person.role }}"), e_xml(2)))),
    marker_row("{% endfor %}"),
    row(cell(p_xml(r_xml("Footer")))),
    "</w:tbl>"
  ))
  image <- tempfile(fileext = ".png")
  grDevices::png(image, width = 100, height = 100)
  graphics::par(mar = c(0, 0, 0, 0))
  graphics::plot.new()
  grDevices::dev.off()
  bkm_insert_image(doc, "entry", image, width = 1, position = "after")
  doc_render_jinja(doc, list(people = data.frame(
    name = c("Ana", "Bob"), role = c("writer", "editor")
  )))
  xml <- .xml(doc, doc$main)
  rows <- .find_all(xml, "//w:tbl/w:tr")
  expect_equal(vapply(as.list(rows), function(tr) {
    paste(xml2::xml_text(.find_all(tr, ".//w:p")), collapse = "|")
  }, ""), c("Header", "Ana|writer", "Bob|editor", "Footer"))
  expect_equal(.attr(.find_all(xml, "//w:bookmarkStart"), "w:name"),
               c("entry", "entry_1"))
  rendered <- round_trip(doc)
  rendered_xml <- .xml(rendered, rendered$main)
  drawing_ids <- .attr(.find_all(rendered_xml, "//wp:docPr"), "id")
  expect_equal(length(drawing_ids), 2L)
  expect_equal(anyDuplicated(drawing_ids), 0L)
  image_rels <- .attr(.find_all(rendered_xml, "//a:blip"), "r:embed")
  expect_length(unique(image_rels), 1L)
  rels <- .rels_df(rendered, rendered$main)
  image_path <- .absolute_target(rendered$main, rels$target[rels$id == image_rels[1]])
  expect_true(file.exists(file.path(rendered$dir, image_path)))
})

test_that("Jinja row-level conditions remove or retain whole table rows", {
  skip_if_not_installed("jinjar")
  cell <- function(content) paste0("<w:tc>", content, "</w:tc>")
  row <- function(content) paste0("<w:tr>", cell(p_xml(r_xml(content))), "</w:tr>")
  doc <- doc_from_xml(paste0(
    "<w:tbl>",
    row("Header"),
    row("{% if show %}"),
    row("Visible"),
    row("{% endif %}"),
    row("Footer"),
    "</w:tbl>"
  ))
  doc_render_jinja(doc, list(show = FALSE))
  rows <- .find_all(.xml(doc, doc$main), "//w:tbl/w:tr")
  expect_equal(vapply(as.list(rows), xml2::xml_text, ""), c("Header", "Footer"))
})

test_that("Jinja loops reject unsupported objects before changing the document", {
  skip_if_not_installed("jinjar")
  doc <- doc_from_xml(paste0(
    p_xml(r_xml("{% for item in items %}")),
    p_xml('<w:fldSimple w:instr="PAGE"><w:r><w:t>1</w:t></w:r></w:fldSimple>'),
    p_xml(r_xml("{% endfor %}"))
  ))
  before <- body_xml(doc)
  expect_error(doc_render_jinja(doc, list(items = c("A", "B"))), "unsupported objects")
  expect_identical(body_xml(doc), before)
})

test_that("Jinja row directives must occupy dedicated rows", {
  skip_if_not_installed("jinjar")
  doc <- doc_from_xml(paste0(
    "<w:tbl><w:tr><w:tc>",
    p_xml(r_xml("{% for item in items %}")),
    p_xml(r_xml("Not a marker row")),
    "</w:tc></w:tr></w:tbl>"
  ))
  before <- body_xml(doc)
  expect_error(doc_render_jinja(doc, list(items = c("A", "B"))),
               "dedicated table row|Unclosed Jinja")
  expect_identical(body_xml(doc), before)
})

# ---- bkm_conditional ---------------------------------------------------------

test_that("bkm_conditional removes whole paragraphs without leaving a gap", {
  doc <- doc_new() |>
    doc_add_paragraph("A") |>
    doc_add_paragraph("Clause", bookmark = "clause") |>
    doc_add_paragraph("B")
  bkm_conditional(doc, "clause", FALSE)
  expect_equal(paragraph_texts(doc), c("A", "B"))
  expect_false("clause" %in% bkm_list(doc)$name)
})

test_that("bkm_conditional handles a bookmark over several paragraphs and an end outside a paragraph", {
  doc <- doc_from_xml(paste0(
    p_xml(r_xml("A")), p_xml(s_xml(1, "c"), r_xml("C1")), p_xml(r_xml("C2")), e_xml(1), p_xml(r_xml("B"))))
  bkm_conditional(doc, "c", FALSE)
  expect_equal(paragraph_texts(doc), c("A", "B"))
  # case produced by Word: bookmark end at the start of the next paragraph
  doc2 <- doc_from_xml(paste0(p_xml(s_xml(1, "c"), r_xml("C")), p_xml(e_xml(1), r_xml("B"))))
  bkm_conditional(doc2, "c", FALSE)
  expect_equal(paragraph_texts(doc2), "B")
})

test_that("bkm_conditional removes inline content and preserves other bookmarks", {
  doc <- doc_from_xml(p_xml(r_xml("Before "), s_xml(1, "c"), r_xml("middle"), s_xml(2, "n"),
                            r_xml("x"), e_xml(2), e_xml(1), r_xml(" after")))
  bkm_conditional(doc, "c", FALSE)
  expect_equal(paragraph_texts(doc), "Before  after")
  expect_equal(bkm_list(doc)$name, "n")
})

test_that("bkm_conditional keeps the block if the condition is true", {
  doc <- doc_read(word_path("example.docx")) |> bkm_conditional("my_bookmark", TRUE)
  expect_equal(bkm_text(doc, "my_bookmark"), "Middle")
  bkm_conditional(doc, "my_bookmark", TRUE, keep_bookmark = FALSE)
  expect_false("my_bookmark" %in% bkm_list(doc)$name)
  expect_true("Middle" %in% paragraph_texts(doc))
  expect_error(bkm_conditional(doc, "amount_2025", NA), "TRUE or FALSE")
})

test_that("bkm_conditional on a document produced by Word", {
  doc <- doc_read(word_path("complex.docx"))
  n <- length(paragraph_texts(doc))
  bkm_conditional(doc, "source_bookmark", FALSE)
  expect_equal(length(paragraph_texts(doc)), n - 1)
  expect_false("First item" %in% paragraph_texts(doc))
  expect_true("Second item" %in% paragraph_texts(doc))
})

test_that("bkm_conditional removes table rows, or the whole table", {
  make_table <- function(rows) paste0("<w:tbl>", paste0(rows, collapse = ""), "</w:tbl>", p_xml())
  row <- function(...) paste0("<w:tr>", paste0("<w:tc>", c(...), "</w:tc>", collapse = ""), "</w:tr>")
  doc <- doc_from_xml(make_table(c(row(p_xml(r_xml("Header"))), row(p_xml(s_xml(1, "l"), r_xml("L"), e_xml(1))))))
  bkm_conditional(doc, "l", FALSE)
  x <- .xml(doc, doc$main)
  expect_equal(.count(x, "count(//w:tr)"), 1)
  doc2 <- doc_from_xml(make_table(row(p_xml(s_xml(1, "l"), r_xml("L"), e_xml(1)))))
  bkm_conditional(doc2, "l", FALSE)
  expect_equal(.count(.xml(doc2, doc2$main), "count(//w:tbl)"), 0)
})

# ---- bkm_repeat --------------------------------------------------------------

test_that("bkm_repeat repeats paragraphs", {
  people <- data.frame(name = c("Ana", "Bob", "Cy"), age = c(30, 41, NA))
  base <- paste0(p_xml(r_xml("List:")),
                 p_xml(s_xml(1, "line"), r_xml("- {{name}} ("), r_xml("{{age}}", "<w:rPr><w:b/></w:rPr>"),
                       r_xml(" years)"), e_xml(1)),
                 p_xml(r_xml("End")))
  doc <- doc_from_xml(base)
  bkm_repeat(doc, "line", people)
  expect_equal(paragraph_texts(doc), c("List:", "- Ana (30 years)", "- Bob (41 years)", "- Cy ( years)", "End"))
  expect_equal(bkm_text(doc, "line"), "- Ana (30 years)\r- Bob (41 years)\r- Cy ( years)")
  # the NA age gives an empty text: the corresponding bold run disappears
  expect_equal(.count(.xml(doc, doc$main), "count(//w:b)"), 2)
  doc2 <- doc_from_xml(base)
  bkm_repeat(doc2, "line", people, keep_bookmark = FALSE)
  expect_equal(nrow(bkm_list(doc2)), 0)
  doc3 <- doc_from_xml(base)
  bkm_repeat(doc3, "line", people[0, ])
  expect_equal(paragraph_texts(doc3), c("List:", "End"))
})

test_that("bkm_repeat repeats table rows", {
  data <- data.frame(product = c("Apples", "Pears"), price = c("2.50", "3.10"))
  cell <- function(x) paste0("<w:tc>", x, "</w:tc>")
  doc <- doc_from_xml(paste0(
    "<w:tbl>",
    "<w:tr>", cell(p_xml(r_xml("Product"))), cell(p_xml(r_xml("Price"))), "</w:tr>",
    "<w:tr>", cell(p_xml(s_xml(1, "rows"), r_xml("{{product}}"))), cell(p_xml(r_xml("{{price}} \u20ac"), e_xml(1))), "</w:tr>",
    "<w:tr>", cell(p_xml(r_xml("Total"))), cell(p_xml(r_xml("5.60 \u20ac"))), "</w:tr>",
    "</w:tbl>", p_xml()))
  bkm_repeat(doc, "rows", data)
  x <- .xml(doc, doc$main)
  rows <- vapply(as.list(.find_all(x, "//w:tr")), function(tr) paste(xml2::xml_text(.find_all(tr, ".//w:p")), collapse = "|"), "")
  expect_equal(rows, c("Product|Price", "Apples|2.50 \u20ac", "Pears|3.10 \u20ac", "Total|5.60 \u20ac"))
  expect_equal(bkm_text(doc, "rows"), "Apples\r2.50 \u20ac\rPears\r3.10 \u20ac")
  d2 <- round_trip(doc)
  expect_equal(nrow(bkm_list(d2)), 1)
})

test_that("bkm_repeat checks its arguments", {
  doc <- doc_read(word_path("example.docx"))
  expect_error(bkm_repeat(doc, "my_bookmark", list(a = 1)), "data.frame")
  expect_error(bkm_repeat(doc, "my_bookmark", data.frame(a = 1), tags = NULL), "NULL")
})

# ---- doc_mail_merge ----------------------------------------------------------

test_that("doc_mail_merge produces one document per row", {
  dir <- file.path(tempdir(), "mail_merge")
  unlink(dir, recursive = TRUE)
  data <- data.frame(name = c("Smith", "Jo/nes"), amount_2025 = c("100", "200"),
                     amount_2024 = c("10", "20"), with_bkm = c(TRUE, FALSE))
  template <- doc_read(word_path("example.docx"))
  expect_warning(
    files <- doc_mail_merge(template, data, dir, file_name = "letter_{name}_{.row}.docx",
                            process = function(doc, row) bkm_conditional(doc, "my_bookmark", row$with_bkm)),
    "with_bkm")
  expect_equal(basename(files), c("letter_Smith_1.docx", "letter_Jo_nes_2.docx"))
  expect_true(all(file.exists(files)))
  d1 <- doc_read(files[1])
  d2 <- doc_read(files[2])
  expect_equal(bkm_text(d1, "amount_2025"), "100")
  expect_equal(bkm_text(d2, "amount_2025"), "200")
  expect_true("The order amount is 20 euros in 2024." %in% paragraph_texts(d2))
  expect_true("my_bookmark" %in% bkm_list(d1)$name)
  expect_false("my_bookmark" %in% bkm_list(d2)$name)
  # the template is unchanged
  expect_equal(bkm_text(template, "amount_2025"), "{{amount_2025}}")
  expect_error(doc_mail_merge(template, data, dir, file_name = "same.docx"), "duplicate")
})
