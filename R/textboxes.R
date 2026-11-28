#' Convert simple text boxes to document text
#'
#' Converts supported floating text boxes anchored to an otherwise empty
#' body paragraph into an unbordered, fixed-width table. Multiple boxes
#' sharing an anchor can be converted side by side. Their paragraphs,
#' formatting, bookmarks and relationships are retained. The result is
#' editable document text, not a floating object.
#'
#' This is deliberately conservative, not a general page-layout engine.
#' Only rectangular DrawingML text boxes with explicit horizontal positions
#' relative to the column, zero vertical offset relative to the paragraph,
#' and a shared body-paragraph anchor are supported. Boxes must not overlap.
#' The anchor paragraph must not contain other text, objects, bookmarks, or
#' paragraph-level layout properties. Boxes with fills, outlines, rotated or
#' multi-column text, or cross-boundary bookmarks are also excluded. Boxes in
#' headers, footers, tables, groups, legacy VML, or complex layouts are left
#' untouched. Even for supported boxes, pagination and appearance can change
#' when text is reflowed. Review the saved document in Word.
#'
#' `pages` refers to the rendered page of the anchor, not to page breaks
#' recorded in the XML. Page selection requires Microsoft Word on Windows;
#' the document is opened read-only in a temporary Word instance. With
#' `pages = NULL` Word is not required. Unsupported boxes whose pages cannot
#' be determined are reported regardless of the requested pages.
#'
#' @param doc A `write_doc` object or a path to a `.docx` file. An object
#'   is modified in place; use [doc_copy()] to retain an independent copy.
#' @param pages Optional positive integer vector of page numbers, counted
#'   from the start of the rendered document.
#' @param output Optional output `.docx` path. When supplied, the converted
#'   document is saved there. An existing file is overwritten; the input
#'   file is never overwritten.
#' @param remove_empty_textboxes Remove text boxes containing no text or
#'   bookmarks before conversion? Text boxes containing other content are
#'   preserved.
#' @return The `write_doc`, invisibly. Its `"textboxes"` attribute contains
#'   counts of converted and skipped boxes, and a `removed` count when
#'   `remove_empty_textboxes = TRUE`. Skipped boxes generate a warning.
#' @examples
#' doc <- doc_read(write_example("example"))
#' doc_convert_textboxes(doc, remove_empty_textboxes = TRUE)
#' attr(doc, "textboxes")
#' @export
doc_convert_textboxes <- function(doc, pages = NULL, output = NULL,
                                  remove_empty_textboxes = FALSE) {
  .check_flag(remove_empty_textboxes, "remove_empty_textboxes")
  if (!is.null(pages) && (!is.numeric(pages) || !length(pages) ||
      anyNA(pages) || any(!is.finite(pages)) ||
      any(pages < 1 | pages != floor(pages)) || any(pages > .Machine$integer.max))) {
    stop("pages must be NULL or a non-empty vector of positive integers.", call. = FALSE)
  }
  if (!is.null(output) && (!is.character(output) || length(output) != 1L ||
      is.na(output) || !nzchar(output) || tolower(tools::file_ext(output)) != "docx")) {
    stop("output must be a .docx file path.", call. = FALSE)
  }
  input <- if (is.character(doc) && length(doc) == 1L && !is.na(doc)) doc else NULL
  if (!is.null(input)) doc <- doc_read(input)
  .check_doc(doc)
  source <- if (!is.null(input)) input else doc$path
  if (!is.null(output) && !is.na(source) && file.exists(source) &&
      identical(normalizePath(source, winslash = "/", mustWork = TRUE),
                normalizePath(output, winslash = "/", mustWork = FALSE))) {
    stop("output must not overwrite the input file.", call. = FALSE)
  }

  removed <- if (remove_empty_textboxes) .remove_empty_textboxes(doc) else 0L
  x <- .xml(doc, doc$main)
  alternatives <- .find_all(x, "/w:document/w:body//mc:AlternateContent[mc:Choice//w:txbxContent and not(ancestor::w:txbxContent)]")
  boxes <- lapply(as.list(alternatives), .textbox_inspect)
  other <- .textbox_other_count(doc, alternatives)
  page_map <- if (!is.null(pages) && length(boxes)) .textbox_word_pages(doc, alternatives) else NULL

  if (!is.null(pages) && length(boxes)) {
    selected <- !is.na(page_map) & page_map %in% pages
    unknown <- sum(is.na(page_map))
  } else {
    selected <- rep(TRUE, length(boxes))
    unknown <- 0L
  }
  skipped <- other + unknown
  converted <- 0L
  groups <- split(which(selected), vapply(boxes[selected], function(b) b$group, ""))
  for (indices in groups) {
    group <- boxes[indices]
    if (!.textbox_group_supported(group)) {
      skipped <- skipped + length(group)
      next
    }
    .textbox_convert_group(group)
    converted <- converted + length(group)
  }
  counts <- c(converted = converted, skipped = skipped)
  if (remove_empty_textboxes) counts <- c(counts, removed = removed)
  attr(doc, "textboxes") <- counts
  if (skipped > 0L) {
    warning(skipped, " text box(es) could not be safely converted or assigned to a page; left unchanged.",
            call. = FALSE)
  }
  if (!is.null(output)) doc_save(doc, output)
  invisible(doc)
}

.textbox_content_empty <- function(content) {
  if (length(.find_all(content, ".//w:bookmarkStart | .//w:bookmarkEnd"))) return(FALSE)
  text <- .find_all(content, ".//w:t")
  if (any(vapply(as.list(text), function(node) nzchar(xml2::xml_text(node)), TRUE))) return(FALSE)
  allowed <- c("w:p", "w:pPr", "w:r", "w:rPr", "w:t", "w:proofErr")
  elements <- xml2::xml_find_all(content, ".//*", ns = .ns)
  all(vapply(as.list(elements), function(node) {
    .name(node) %in% allowed ||
      !.is_missing(.find1(node, "ancestor::w:pPr[1] | ancestor::w:rPr[1]"))
  }, TRUE))
}

.textbox_removal_wrapper <- function(content) {
  paths <- c(
    "ancestor::mc:AlternateContent[1]",
    "ancestor::wp:anchor[1]",
    "ancestor::wp:inline[1]",
    "ancestor::*[local-name()='shape' and namespace-uri()='urn:schemas-microsoft-com:vml'][1]",
    "ancestor::w:drawing[1]",
    "ancestor::w:pict[1]"
  )
  for (path in paths) {
    wrapper <- .find1(content, path)
    if (!.is_missing(wrapper)) return(wrapper)
  }
  NULL
}

.textbox_remove_wrapper <- function(wrapper) {
  parent <- xml2::xml_parent(wrapper)
  xml2::xml_remove(wrapper)
  while (!.is_missing(parent)) {
    name <- .name(parent)
    empty <- if (name == "w:r") {
      .count(parent, "count(*[not(self::w:rPr)])") == 0
    } else if (name %in% c("w:drawing", "w:pict")) {
      .count(parent, "count(*[not(local-name()='shapetype')])") == 0
    } else {
      FALSE
    }
    if (!empty) break
    next_parent <- xml2::xml_parent(parent)
    xml2::xml_remove(parent)
    parent <- next_parent
  }
}

.remove_empty_textboxes <- function(doc) {
  removed <- 0L
  for (part in .content_parts(doc)) {
    x <- .xml(doc, part)
    contents <- .find_all(x, "//w:txbxContent[not(ancestor::mc:Fallback) and not(ancestor::w:txbxContent)]")
    for (content in as.list(contents)) {
      if (.is_missing(xml2::xml_parent(content)) || !.textbox_content_empty(content)) next
      wrapper <- .textbox_removal_wrapper(content)
      if (is.null(wrapper)) next
      if (.name(wrapper) == "mc:AlternateContent") {
        alternate_contents <- .find_all(wrapper, ".//w:txbxContent[not(ancestor::mc:Fallback) and not(ancestor::w:txbxContent)]")
        if (!length(alternate_contents) ||
            !all(vapply(as.list(alternate_contents), .textbox_content_empty, TRUE))) next
        removed <- removed + length(alternate_contents)
      } else {
        removed <- removed + 1L
      }
      .textbox_remove_wrapper(wrapper)
    }
  }
  removed
}

.textbox_inspect <- function(alternative) {
  paragraph <- .find1(alternative, "ancestor::w:p[1]")
  choice <- .find1(alternative, "mc:Choice")
  content <- .find_all(choice, ".//w:txbxContent")
  anchor <- .find_all(choice, ".//wp:anchor")
  run <- xml2::xml_parent(alternative)
  ok <- length(content) == 1L && length(anchor) == 1L &&
    .name(run) == "w:r" && !.is_missing(paragraph) &&
    .name(xml2::xml_parent(paragraph)) == "w:body" &&
    .count(run, "count(*[not(self::w:rPr or self::mc:AlternateContent)])") == 0 &&
    .count(run, "count(mc:AlternateContent)") == 1 &&
    .count(alternative, "count(mc:Choice)") == 1 &&
    .count(content[[1]], "count(.//w:txbxContent | .//w:sectPr | .//w:drawing | .//w:pict | .//w:fldChar | .//w:commentRangeStart | .//w:commentRangeEnd)") == 0
  result <- list(ok = ok, group = if (.is_missing(paragraph)) xml2::xml_path(alternative) else xml2::xml_path(paragraph),
                 paragraph = paragraph, run = run, content = if (length(content)) content[[1]] else NULL)
  if (!ok) return(result)
  a <- anchor[[1]]
  h <- .find1(a, "wp:positionH")
  v <- .find1(a, "wp:positionV")
  extent <- .find1(a, "wp:extent")
  x <- suppressWarnings(as.numeric(xml2::xml_text(.find1(h, "wp:posOffset"))))
  y <- suppressWarnings(as.numeric(xml2::xml_text(.find1(v, "wp:posOffset"))))
  width <- suppressWarnings(as.numeric(.attr(extent, "cx")))
  sppr <- .find1(choice, ".//*[local-name()='spPr' and namespace-uri()='http://schemas.microsoft.com/office/word/2010/wordprocessingShape']")
  bodypr <- .find1(choice, ".//*[local-name()='bodyPr' and namespace-uri()='http://schemas.microsoft.com/office/word/2010/wordprocessingShape']")
  rotation <- .attr(.find1(sppr, "a:xfrm"), "rot")
  flip_h <- .attr(.find1(sppr, "a:xfrm"), "flipH")
  flip_v <- .attr(.find1(sppr, "a:xfrm"), "flipV")
  body_rotation <- .attr(bodypr, "rot")
  direction <- .attr(bodypr, "vert")
  columns <- .attr(bodypr, "numCol")
  alignment <- .attr(bodypr, "anchor")
  centered <- .attr(bodypr, "anchorCtr")
  geometry <- .attr(.find1(sppr, "a:prstGeom"), "prst")
  margins <- vapply(c("lIns", "rIns", "tIns", "bIns"), function(n) .attr(bodypr, n), "")
  defaults <- c(91440, 91440, 45720, 45720)
  margins[is.na(margins)] <- as.character(defaults[is.na(margins)])
  margins <- suppressWarnings(as.numeric(margins))
  children <- xml2::xml_children(content[[1]])
  starts <- .find_all(content[[1]], ".//w:bookmarkStart")
  ends <- .find_all(content[[1]], ".//w:bookmarkEnd")
  start_ids <- vapply(as.list(starts), .attr, "", "w:id")
  end_ids <- vapply(as.list(ends), .attr, "", "w:id")
  result$ok <- identical(.attr(h, "relativeFrom"), "column") &&
    identical(.attr(v, "relativeFrom"), "paragraph") &&
    length(x) == 1L && !is.na(x) && is.finite(x) &&
    length(y) == 1L && !is.na(y) && y == 0 &&
    length(width) == 1L && !is.na(width) && is.finite(width) && width > 0 &&
    (is.na(rotation) || identical(rotation, "0")) &&
    (is.na(flip_h) || flip_h %in% c("0", "false")) &&
    (is.na(flip_v) || flip_v %in% c("0", "false")) &&
    (is.na(body_rotation) || identical(body_rotation, "0")) &&
    (is.na(direction) || identical(direction, "horz")) &&
    (is.na(columns) || identical(columns, "1")) &&
    (is.na(alignment) || identical(alignment, "t")) &&
    (is.na(centered) || centered %in% c("0", "false")) &&
    identical(geometry, "rect") &&
    all(is.finite(margins) & margins >= 0) &&
    !anyNA(c(start_ids, end_ids)) && !anyDuplicated(start_ids) &&
    identical(sort(start_ids), sort(end_ids)) &&
    length(children) > 0L && all(vapply(as.list(children), function(n) .name(n) %in% c("w:p", "w:tbl"), TRUE)) &&
    .count(sppr, "count(a:noFill)") == 1 &&
    .count(sppr, "count(a:ln/a:noFill)") == 1
  result$x <- x
  result$width <- width
  result$margins <- margins
  result
}

.textbox_group_supported <- function(group) {
  if (!all(vapply(group, function(b) isTRUE(b$ok), TRUE))) return(FALSE)
  p <- group[[1]]$paragraph
  # Never discard unrelated text, drawings, bookmarks or section properties.
  if (.count(p, "count(*[not(self::w:pPr or self::w:r)])") != 0 ||
      .count(p, "count(w:pPr/*[not(self::w:rPr)])") != 0 ||
      .count(p, "count(w:r)") != length(group)) return(FALSE)
  ord <- order(vapply(group, function(b) b$x, 0))
  starts <- vapply(group[ord], function(b) b$x, 0)
  widths <- vapply(group[ord], function(b) b$width, 0)
  if (length(starts) > 1L && any(starts[-1] < starts[-length(starts)] + widths[-length(widths)])) return(FALSE)
  if (abs(starts[1] / 635) > 31680 ||
      (starts[length(starts)] + widths[length(widths)] - starts[1]) / 635 > 31680) return(FALSE)
  TRUE
}

.textbox_convert_group <- function(group) {
  group <- group[order(vapply(group, function(b) b$x, 0))]
  starts <- vapply(group, function(b) b$x, 0)
  widths <- vapply(group, function(b) b$width, 0)
  # EMUs to twentieths of a point. Separate spacer cells preserve each box's width.
  box_widths <- pmax(1L, as.integer(round(widths / 635)))
  gaps <- if (length(group) > 1L) as.integer(round((starts[-1] - starts[-length(starts)] - widths[-length(widths)]) / 635)) else integer()
  cell_widths <- unlist(lapply(seq_along(group), function(i) c(box_widths[i], if (i <= length(gaps) && gaps[i] > 0L) gaps[i])), use.names = FALSE)
  indent <- as.integer(round(starts[1] / 635))
  table <- xml2::read_xml(sprintf(
    '<w:tbl xmlns:w="%s"><w:tblPr><w:tblW w:w="%d" w:type="dxa"/><w:tblInd w:w="%d" w:type="dxa"/><w:tblBorders><w:top w:val="nil"/><w:left w:val="nil"/><w:bottom w:val="nil"/><w:right w:val="nil"/><w:insideH w:val="nil"/><w:insideV w:val="nil"/></w:tblBorders><w:tblLayout w:type="fixed"/><w:tblCellMar><w:top w:w="0" w:type="dxa"/><w:left w:w="0" w:type="dxa"/><w:bottom w:w="0" w:type="dxa"/><w:right w:w="0" w:type="dxa"/></w:tblCellMar></w:tblPr><w:tblGrid/><w:tr/></w:tbl>',
    .ns[["w"]], sum(cell_widths), indent))
  tbl <- xml2::xml_root(table)
  grid <- .find1(tbl, "w:tblGrid")
  row <- .find1(tbl, "w:tr")
  for (width in cell_widths) .add(grid, "w:gridCol", `w:w` = width)
  for (i in seq_along(group)) {
    cell <- .add(row, "w:tc")
    pr <- .add(cell, "w:tcPr")
    .add(pr, "w:tcW", `w:w` = box_widths[i], `w:type` = "dxa")
    mar <- .add(pr, "w:tcMar")
    for (j in seq_along(group[[i]]$margins)) {
      .add(mar, c("w:left", "w:right", "w:top", "w:bottom")[j],
           `w:w` = as.integer(round(group[[i]]$margins[j] / 635)), `w:type` = "dxa")
    }
    for (node in xml2::xml_children(group[[i]]$content)) xml2::xml_add_child(cell, node)
    if (.name(xml2::xml_children(cell)[[length(xml2::xml_children(cell))]]) != "w:p") .add(cell, "w:p")
    if (i <= length(gaps) && gaps[i] > 0L) {
      spacer <- .add(row, "w:tc")
      spacerpr <- .add(spacer, "w:tcPr")
      .add(spacerpr, "w:tcW", `w:w` = gaps[i], `w:type` = "dxa")
      .add(spacer, "w:p")
    }
  }
  xml2::xml_add_sibling(group[[1]]$paragraph, tbl, .where = "before")
  xml2::xml_remove(group[[1]]$paragraph)
}

.textbox_other_count <- function(doc, alternatives) {
  main <- .xml(doc, doc$main)
  contents <- .find_all(main, "/w:document/w:body//w:txbxContent[not(ancestor::mc:Fallback) and not(ancestor::w:txbxContent)]")
  known <- sum(vapply(as.list(alternatives), function(a) length(.find_all(a, "mc:Choice//w:txbxContent")), 0L))
  n <- max(0L, length(contents) - known)
  for (part in setdiff(.content_parts(doc), doc$main)) {
    n <- n + length(.find_all(.xml(doc, part), "//w:txbxContent[not(ancestor::mc:Fallback) and not(ancestor::w:txbxContent)]"))
  }
  n
}

.textbox_word_pages <- function(doc, alternatives) {
  if (.Platform$OS.type != "windows" || !nzchar(Sys.which("powershell.exe"))) {
    stop("Page selection requires Microsoft Word and PowerShell on Windows.", call. = FALSE)
  }
  temp <- tempfile("write_pages_", fileext = ".docx")
  result <- tempfile("write_pages_", fileext = ".txt")
  on.exit(unlink(c(temp, result)), add = TRUE)
  copy <- doc_copy(doc)
  marked <- .find_all(.xml(copy, copy$main), "/w:document/w:body//mc:AlternateContent[mc:Choice//w:txbxContent and not(ancestor::w:txbxContent)]")
  prefix <- paste0("WRiteTextBox", gsub("[^0-9A-Za-z]", "", basename(temp)), "X")
  ids <- paste0(prefix, seq_along(marked))
  for (i in seq_along(marked)) {
    prop <- .find1(marked[[i]], "mc:Choice//wp:anchor/wp:docPr")
    if (!.is_missing(prop)) xml2::xml_set_attr(prop, "name", ids[i])
  }
  doc_save(copy, temp)
  script <- system.file("tools", "textbox_pages.ps1", package = "WRite", mustWork = TRUE)
  args <- c("-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File",
            shQuote(script), "-Document", shQuote(normalizePath(temp)),
            "-Output", shQuote(normalizePath(result, mustWork = FALSE)), "-Prefix", shQuote(prefix))
  log <- suppressWarnings(system2("powershell.exe", args, stdout = TRUE, stderr = TRUE))
  status <- attr(log, "status")
  if (!is.null(status) && status != 0L || !file.exists(result)) {
    stop("Unable to determine pages with Microsoft Word: ", paste(log, collapse = "\n"), call. = FALSE)
  }
  lines <- readLines(result, warn = FALSE)
  parts <- strsplit(lines, "|", fixed = TRUE)
  if (any(lengths(parts) != 2L)) stop("Invalid page mapping returned by Word.", call. = FALSE)
  keys <- vapply(parts, `[[`, "", 1L)
  if (anyDuplicated(keys)) stop("Ambiguous text box names returned by Word.", call. = FALSE)
  values <- suppressWarnings(as.integer(vapply(parts, `[[`, "", 2L)))
  if (anyNA(values) || any(values < 1L)) stop("Invalid page numbers returned by Word.", call. = FALSE)
  values[match(ids, keys)]
}
