#' Fill a template
#'
#' Fills in one go the bookmarks and/or the tags (`{{name}}` by default) of a
#' document from a named list of values.
#'
#' For each `name = value` element:
#' * if a bookmark `name` exists, its content is replaced by the value
#'   (formatting kept, see [bkm_replace_text()]);
#' * all the `{{name}}` tags of the document are replaced by the value
#'   (see [doc_replace_text()]).
#'
#' A warning lists the names for which neither a bookmark nor a tag was found.
#'
#' @param doc WRite document object.
#' @param values Named list (or one-row `data.frame`) of values. Values are
#'   converted to text with `as.character()`; `NA` becomes `""`. `"\n"`, `"\r"`,
#'   `"\t"` and `"\f"` give a line break, a new paragraph, a tab and a page
#'   break, in the bookmarks as in the tags (see the "Special characters" section).
#' @param tags Opening and closing tag delimiters, or `NULL` to not process
#'   tags.
#' @param bookmarks Also fill the bookmarks with these names?
#' @param warn Emit a warning for the names that are not found?
#' @return `doc`, invisibly. The `"fill_report"` attribute contains a
#'   `data.frame` (`name`, `bookmark`: bookmark filled or not, `tags`: number of
#'   tags replaced).
#' @inheritSection doc_add_paragraph Special characters
#' @section Illustration:
#' ```
#' Template: Dear {{name}},
#'           Amount due: [amount: ...] euros.
#' doc_fill(doc, list(name = "Smith", amount = "1,500"))
#' Result:   Dear Smith,
#'           Amount due: [amount: 1,500] euros.
#' ```
#' @examples
#' doc <- doc_new() |>
#'   doc_add_paragraph("Dear {{name}},") |>
#'   doc_add_paragraph("Amount due: ") |>
#'   doc_add_paragraph("", bookmark = "amount")
#' doc_fill(doc, list(name = "Smith", amount = 1500))
#' doc_text(doc)
#' attr(doc, "fill_report")
#'
#' # On the example document: a bookmark and a tag
#' doc2 <- doc_read(write_example("example"))
#' doc_fill(doc2, list(amount_2025 = "2,000,000", amount_2024 = "1,800,000"))
#' doc_text(doc2)[3:4]
#'
#' # Name not found: warning (can be disabled with warn = FALSE)
#' doc_fill(doc2, list(unknown = "x"), warn = FALSE)
#' attr(doc2, "fill_report")
#'
#' # Custom delimiters and one-row data.frame
#' doc3 <- doc_new() |> doc_add_paragraph("City: [city] ([zip])")
#' doc_fill(doc3, data.frame(city = "Lyon", zip = "69000"), tags = c("[", "]"))
#' doc_text(doc3)
#' @export
doc_fill <- function(doc, values, tags = c("{{", "}}"), bookmarks = TRUE, warn = TRUE) {
  .check_doc(doc)
  report <- .fill(doc, values, tags, bookmarks)
  missing <- report$name[!report$bookmark & report$tags == 0]
  if (isTRUE(warn) && length(missing) > 0) {
    warning(sprintf("Neither bookmark nor tag found for: %s", paste(missing, collapse = ", ")), call. = FALSE)
  }
  attr(doc, "fill_report") <- report
  invisible(doc)
}

#' Render Jinja-style templates
#'
#' Renders inline expressions, comments and paragraph- or row-level blocks with
#' [`jinjar::render()`]. Expressions may span Word runs; replacement keeps the
#' formatting at the start of the expression and preserves formatting outside
#' it. Expressions and directives must each fit within one paragraph.
#' Paragraph-level directives must be the only non-whitespace text in their
#' paragraph; row-level directives must each occupy a dedicated table row.
#'
#' Supported block tags are `if` / `elif` / `else` / `endif` and `for` /
#' `else` / `endfor`. Blocks can contain consecutive paragraphs in the same
#' Word container, including a table cell. A `for` loop accepts one variable
#' and a direct name from `data`; vectors, data frames and lists are supported.
#' Use `I()` for a one-element vector. Repeated paragraphs and rows can contain
#' balanced bookmarks and simple DrawingML images; copied bookmarks receive
#' unique names and identifiers, and copied images receive unique drawing
#' identifiers. Unsupported objects in repeated content cause an error before
#' the document is changed.
#'
#' `jinjar` implements a syntax inspired by Jinja, not a drop-in replacement
#' for Python's Jinja2. Some filters are translated to corresponding `jinjar`
#' functions when available, but not all Jinja filters and features are
#' supported. Macros, includes, inheritance and inline control tags are not
#' supported.
#'
#' @param doc WRite document object.
#' @param data Named list of values, or a one-row `data.frame`, passed to
#'   `jinjar::render()`.
#' @return `doc`, invisibly. The `"jinja_report"` attribute contains a
#'   `data.frame` with the rendered expression and its number of replacements.
#' @examples
#' if (requireNamespace("jinjar", quietly = TRUE)) {
#'   doc <- doc_new() |>
#'     doc_add_paragraph("{% if vip %}") |>
#'     doc_add_paragraph("Hello {{ name | upper }}!") |>
#'     doc_add_paragraph("{% else %}") |>
#'     doc_add_paragraph("Hello {{ name }}.") |>
#'     doc_add_paragraph("{% endif %}")
#'   doc_render_jinja(doc, list(name = "Ana", vip = TRUE))
#'   doc_text(doc)
#'
#'   rows <- data.frame(name = c("Ana", "Bob"))
#'   list_doc <- doc_new() |>
#'     doc_add_paragraph("{% for person in people %}") |>
#'     doc_add_paragraph("- {{ loop.index }}: {{ person.name }}") |>
#'     doc_add_paragraph("{% else %}") |>
#'     doc_add_paragraph("No people") |>
#'     doc_add_paragraph("{% endfor %}")
#'   doc_render_jinja(list_doc, list(people = rows))
#'   doc_text(list_doc)
#' }
#' @export
doc_render_jinja <- function(doc, data) {
  .check_doc(doc)
  if (missing(data)) stop("`data` is required.", call. = FALSE)
  if (!requireNamespace("jinjar", quietly = TRUE)) {
    stop("Package 'jinjar' is required; install it with install.packages('jinjar').",
         call. = FALSE)
  }
  if (is.data.frame(data)) {
    if (nrow(data) != 1) stop("`data` must be a data.frame with a single row.", call. = FALSE)
    data <- lapply(data, function(x) if (is.factor(x)) as.character(x) else x)
  }
  if (!is.list(data) || (length(data) > 0 &&
      (is.null(names(data)) || anyNA(names(data)) || any(!nzchar(names(data))) ||
       anyDuplicated(names(data))))) {
    stop("`data` must be a named list with unique, non-empty names.", call. = FALSE)
  }
  reserved <- intersect(names(data), c(".x", ".config"))
  if (length(reserved) > 0) {
    stop(sprintf("`data` cannot contain the reserved name%s %s.",
                 if (length(reserved) > 1) "s" else "",
                 paste(sprintf("'%s'", reserved), collapse = ", ")),
         call. = FALSE)
  }

  state <- new.env(parent = emptyenv())
  state$token <- 0L
  parts <- .content_parts(doc)
  bookmark_starts <- unlist(lapply(parts, function(part) {
    .find_all(.xml(doc, part), "//w:bookmarkStart")
  }), recursive = FALSE)
  bookmark_ids <- suppressWarnings(as.integer(vapply(bookmark_starts, .attr, "", name = "w:id")))
  state$bookmark_max <- max(c(0L, bookmark_ids), na.rm = TRUE)
  bookmark_names <- vapply(bookmark_starts, .attr, "", name = "w:name")
  state$bookmark_names <- unique(bookmark_names[!is.na(bookmark_names)])
  state$docpr_max <- .docpr_max(doc)
  operations <- list()
  report <- data.frame(expression = character(), replacements = integer(),
                       stringsAsFactors = FALSE)
  for (part in parts) {
    plan <- .jinja_plan_container(doc, xml2::xml_root(.xml(doc, part)), data, state)
    operations <- c(operations, plan$operations)
    report <- rbind(report, plan$report)
  }

  if (nrow(report) > 0) {
    expressions <- unique(report$expression)
    report <- data.frame(
      expression = expressions,
      replacements = vapply(expressions, function(tag) {
        sum(report$replacements[report$expression == tag])
      }, integer(1)),
      stringsAsFactors = FALSE
    )
  }
  for (operation in operations) {
    .jinja_apply_group(doc, operation, state)
  }

  attr(doc, "jinja_report") <- report
  invisible(doc)
}

.jinja_plan_container <- function(doc, parent, data, state) {
  if (.name(parent) == "w:tbl") {
    table_plan <- .jinja_plan_table(parent, data, state)
    if (!is.null(table_plan)) return(table_plan)
  }
  children <- as.list(xml2::xml_children(parent))
  operations <- list()
  report <- data.frame(expression = character(), replacements = integer(),
                       stringsAsFactors = FALSE)
  i <- 1L
  while (i <= length(children)) {
    if (.name(children[[i]]) == "w:p") {
      j <- i
      while (j < length(children) && .name(children[[j + 1L]]) == "w:p") j <- j + 1L
      nodes <- children[i:j]
      parsed <- .jinja_parse_nodes(nodes)
      actions <- .jinja_eval_nodes(parsed$nodes, data)
      prepared <- lapply(actions, function(action) {
        list(node = action$node,
             prepared = .jinja_prepare_paragraph(action$node, action$data, state))
      })
      if (parsed$has_block) {
        for (node in nodes) {
          n_copies <- sum(vapply(prepared, function(action) {
            identical(action$node, node)
          }, logical(1)))
          if (n_copies > 1L && .jinja_unsafe_loop_element(node)) {
            stop("Repeated Jinja content can contain only balanced bookmarks and simple DrawingML images; unsupported objects are not copied.",
                 call. = FALSE)
          }
          if (n_copies > 1L) .jinja_validate_cloneable_bookmarks(list(node))
        }
        .jinja_validate_block_bookmarks(lapply(prepared, `[[`, "node"))
      }
      for (action in prepared) report <- rbind(report, action$prepared$report)
      for (node in nodes) {
        boxes <- .find_all(node, ".//w:txbxContent")
        for (box in as.list(boxes)) {
          nested <- .jinja_plan_container(doc, box, data, state)
          operations <- c(operations, nested$operations)
          report <- rbind(report, nested$report)
        }
      }
      operations[[length(operations) + 1L]] <- list(
        parent = parent, nodes = nodes, actions = prepared,
        structural = parsed$has_block
      )
      i <- j + 1L
    } else {
      nested <- .jinja_plan_container(doc, children[[i]], data, state)
      operations <- c(operations, nested$operations)
      report <- rbind(report, nested$report)
      i <- i + 1L
    }
  }
  list(operations = operations, report = report)
}

.jinja_plan_table <- function(table, data, state) {
  rows <- Filter(function(node) .name(node) == "w:tr",
                 as.list(xml2::xml_children(table)))
  if (length(rows) == 0L) return(NULL)
  row_markers <- lapply(rows, .jinja_row_block_marker, detect_only = TRUE)
  has_row_block <- any(!vapply(row_markers, is.null, logical(1)))
  row_text <- vapply(rows, function(row) {
    paste(vapply(.jinja_direct_row_paragraphs(row), .jinja_paragraph_text, ""),
          collapse = "")
  }, "")
  row_text <- gsub("\\{#.*?#\\}", "", row_text, perl = TRUE)
  has_row_block <- has_row_block ||
    any(grepl("\\{%[-]?[[:space:]]*(for|endfor)\\b", row_text, perl = TRUE))
  if (!has_row_block) return(NULL)

  markers <- lapply(rows, .jinja_row_block_marker)
  parsed <- .jinja_parse_nodes(rows, marker_fn = function(node) {
    markers[[match(TRUE, vapply(rows, identical, logical(1), y = node))]]
  })
  actions <- .jinja_eval_nodes(parsed$nodes, data)
  prepared <- lapply(actions, function(action) {
    list(node = action$node,
         prepared = .jinja_prepare_row(action$node, action$data, state))
  })
  for (row in rows) {
    n_copies <- sum(vapply(prepared, function(action) identical(action$node, row), logical(1)))
    if (n_copies > 1L) {
      if (.jinja_unsafe_loop_element(row)) {
        stop("Repeated Jinja table rows can contain only balanced bookmarks and simple DrawingML images; unsupported objects are not copied.",
             call. = FALSE)
      }
      .jinja_validate_cloneable_bookmarks(list(row))
    }
  }
  .jinja_validate_block_bookmarks(lapply(prepared, `[[`, "node"))
  report <- data.frame(expression = character(), replacements = integer(),
                       stringsAsFactors = FALSE)
  for (action in prepared) report <- rbind(report, action$prepared$report)
  list(
    operations = list(list(parent = table, nodes = rows, actions = prepared,
                           structural = TRUE, level = "row")),
    report = report
  )
}

.jinja_row_block_marker <- function(row, detect_only = FALSE) {
  paragraphs <- .jinja_direct_row_paragraphs(row)
  if (length(paragraphs) == 0L) return(NULL)
  texts <- vapply(paragraphs, .jinja_paragraph_text, "")
  markers <- lapply(paragraphs, .jinja_block_marker)
  directive <- which(!vapply(markers, is.null, logical(1)))
  if (detect_only) {
    if (length(directive) == 1L &&
        !any(nzchar(trimws(texts[-directive]))) &&
        nzchar(trimws(texts[directive]))) {
      return(markers[[directive]])
    }
    return(NULL)
  }
  if (length(directive) == 0L) return(NULL)
  if (length(directive) != 1L ||
      any(nzchar(trimws(texts[-directive]))) ||
      !nzchar(trimws(texts[directive]))) {
    stop("Jinja table-row block directives must each occupy a dedicated table row.",
         call. = FALSE)
  }
  markers[[directive]]
}

.jinja_direct_row_paragraphs <- function(row) {
  paragraphs <- as.list(.find_all(row, ".//w:p"))
  Filter(function(paragraph) {
    identical(.find1(paragraph, "ancestor::w:tr[1]"), row)
  }, paragraphs)
}

.jinja_prepare_row <- function(row, data, state) {
  paragraphs <- as.list(.find_all(row, ".//w:p"))
  prepared <- lapply(paragraphs, function(paragraph) {
    list(node = paragraph,
         prepared = .jinja_prepare_paragraph(paragraph, data, state))
  })
  report <- data.frame(expression = character(), replacements = integer(),
                       stringsAsFactors = FALSE)
  for (paragraph in prepared) report <- rbind(report, paragraph$prepared$report)
  list(paragraphs = prepared, report = report)
}

.jinja_apply_group <- function(doc, operation, state) {
  if (!operation$structural) {
    for (action in operation$actions) {
      .jinja_apply_paragraph(doc, action$node, action$prepared)
    }
    return(invisible())
  }

  ref <- operation$nodes[[length(operation$nodes)]]
  seen <- integer(length(operation$nodes))
  for (action in operation$actions) {
    node <- xml2::xml_add_sibling(ref, action$node, .where = "after", .copy = TRUE)
    ref <- node
    source_index <- which(vapply(operation$nodes, identical, logical(1), y = action$node))[1]
    seen[source_index] <- seen[source_index] + 1L
    if (identical(operation$level, "row")) {
      copied_paragraphs <- as.list(.find_all(node, ".//w:p"))
      for (i in seq_along(action$prepared$paragraphs)) {
        .jinja_apply_paragraph(doc, copied_paragraphs[[i]],
                               action$prepared$paragraphs[[i]]$prepared)
      }
    } else {
      .jinja_apply_paragraph(doc, node, action$prepared)
    }
    if (seen[source_index] > 1L) .jinja_remap_copy_ids(node, state)
    paragraphs <- if (identical(operation$level, "row")) {
      as.list(.find_all(node, ".//w:p"))
    } else {
      c(list(node), as.list(.find_all(node, ".//w:p")))
    }
    for (paragraph in paragraphs) {
      for (attribute in c("w14:paraId", "w14:textId")) {
        xml2::xml_attr(paragraph, attribute, ns = .ns) <- NULL
      }
    }
  }
  for (node in operation$nodes) xml2::xml_remove(node)
  invisible()
}

.jinja_unsafe_loop_element <- function(node) {
  if (.count(node, paste0(
    "count(.//w:pict | .//w:footnoteReference | .//w:endnoteReference | ",
    ".//w:commentReference | .//w:commentRangeStart | .//w:commentRangeEnd | ",
    ".//w:sdt | .//w:fldSimple | .//w:fldChar | .//w:instrText)"
  )) > 0) {
    return(TRUE)
  }
  drawings <- as.list(.find_all(node, ".//w:drawing"))
  any(vapply(drawings, function(drawing) {
    .count(drawing, "count(.//a:blip)") == 0 ||
      .count(drawing, "count(.//wp:docPr)") != 1 ||
      .count(drawing, "count(.//w:txbxContent)") > 0
  }, logical(1)))
}

.jinja_validate_cloneable_bookmarks <- function(nodes) {
  for (node in nodes) {
    starts <- .find_all(node, ".//w:bookmarkStart")
    ends <- .find_all(node, ".//w:bookmarkEnd")
    start_ids <- .attr(starts, "w:id")
    end_ids <- .attr(ends, "w:id")
    if (anyNA(start_ids) || anyNA(end_ids) ||
        any(vapply(unique(c(start_ids, end_ids)), function(id) {
          sum(start_ids == id) != 1L || sum(end_ids == id) != 1L
        }, logical(1)))) {
      stop("A repeated Jinja paragraph or table row must contain complete, balanced bookmarks within that same element.",
           call. = FALSE)
    }
    names <- .attr(starts, "w:name")
    if (anyNA(names) || any(!nzchar(names)) || anyDuplicated(names)) {
      stop("Repeated Jinja content must contain bookmarks with unique, non-empty names.",
           call. = FALSE)
    }
  }
  invisible()
}

.jinja_remap_copy_ids <- function(node, state) {
  starts <- as.list(.find_all(node, ".//w:bookmarkStart"))
  ends <- as.list(.find_all(node, ".//w:bookmarkEnd"))
  id_map <- character()
  name_map <- character()
  for (start in starts) {
    old_id <- .attr(start, "w:id")
    name <- .attr(start, "w:name")
    if (identical(name, "_GoBack")) {
      id_map[old_id] <- "remove"
      xml2::xml_remove(start)
      next
    }
    state$bookmark_max <- state$bookmark_max + 1L
    id_map[old_id] <- as.character(state$bookmark_max)
    .set_attr(start, "w:id", id_map[[old_id]])
    new_name <- .free_bookmark_name(name, state$bookmark_names)
    .set_attr(start, "w:name", new_name)
    state$bookmark_names <- c(state$bookmark_names, new_name)
    name_map[name] <- new_name
  }
  for (end in ends) {
    old_id <- .attr(end, "w:id")
    if (identical(id_map[[old_id]], "remove")) {
      xml2::xml_remove(end)
    } else if (!is.null(id_map[[old_id]])) {
      .set_attr(end, "w:id", id_map[[old_id]])
    }
  }
  .rename_references(list(node), name_map)
  for (drawing in .find_all(node, ".//wp:docPr")) {
    state$docpr_max <- state$docpr_max + 1L
    xml2::xml_set_attr(drawing, "id", as.character(state$docpr_max))
  }
  invisible()
}

.jinja_validate_block_bookmarks <- function(nodes) {
  starts <- unlist(lapply(nodes, function(node) {
    marks <- .find_all(node, ".//w:bookmarkStart")
    vapply(as.list(marks), .attr, "", name = "w:id")
  }), use.names = FALSE)
  ends <- unlist(lapply(nodes, function(node) {
    marks <- .find_all(node, ".//w:bookmarkEnd")
    vapply(as.list(marks), .attr, "", name = "w:id")
  }), use.names = FALSE)
  ids <- union(starts, ends)
  if (any(vapply(ids, function(id) sum(starts == id) != sum(ends == id), logical(1)))) {
    stop("Jinja blocks cannot keep only one end of a bookmark; adjust the block boundaries.",
         call. = FALSE)
  }
  invisible()
}

.jinja_parse_nodes <- function(nodes, i = 1L, stops = character(),
                               marker_fn = .jinja_block_marker) {
  result <- list()
  has_block <- FALSE
  while (i <= length(nodes)) {
    marker <- marker_fn(nodes[[i]])
    if (!is.null(marker) && marker$type == "block") {
      if (marker$name %in% stops) {
        return(list(nodes = result, index = i, stop = marker, has_block = has_block))
      }
      if (marker$name == "if") {
        if (!nzchar(marker$argument)) stop("An `{% if %}` tag needs a condition.", call. = FALSE)
        has_block <- TRUE
        branches <- list()
        condition <- marker$argument
        otherwise <- list()
        repeat {
          branch <- .jinja_parse_nodes(nodes, i + 1L, c("elif", "else", "endif"),
                                       marker_fn)
          branches[[length(branches) + 1L]] <- list(
            condition = condition, nodes = branch$nodes
          )
          boundary <- branch$stop
          if (boundary$name == "elif") {
            if (!nzchar(boundary$argument)) stop("An `{% elif %}` tag needs a condition.", call. = FALSE)
            condition <- boundary$argument
            i <- branch$index
            next
          }
          if (boundary$name == "else") {
            if (nzchar(boundary$argument)) stop("`{% else %}` takes no argument.", call. = FALSE)
            alternative <- .jinja_parse_nodes(nodes, branch$index + 1L, "endif",
                                               marker_fn)
            otherwise <- alternative$nodes
            i <- alternative$index + 1L
            break
          }
          i <- branch$index + 1L
          break
        }
        result[[length(result) + 1L]] <- list(
          type = "if", branches = branches, otherwise = otherwise
        )
        next
      }
      if (marker$name == "for") {
        loop <- regmatches(marker$body, regexec(
          "^for[[:space:]]+([[:alpha:]_][[:alnum:]_]*)[[:space:]]+in[[:space:]]+([[:alpha:]_][[:alnum:]_]*)$",
          marker$body, perl = TRUE
        ))[[1]]
        if (length(loop) != 3L) {
          stop("Jinja `for` blocks currently require one loop variable and a direct context name, for example `{% for item in items %}`.",
               call. = FALSE)
        }
        has_block <- TRUE
        body <- .jinja_parse_nodes(nodes, i + 1L, c("else", "endfor"),
                                   marker_fn)
        otherwise <- list()
        if (body$stop$name == "else") {
          if (nzchar(body$stop$argument)) stop("`{% else %}` takes no argument.", call. = FALSE)
          alternative <- .jinja_parse_nodes(nodes, body$index + 1L, "endfor",
                                             marker_fn)
          otherwise <- alternative$nodes
          i <- alternative$index + 1L
        } else {
          i <- body$index + 1L
        }
        result[[length(result) + 1L]] <- list(
          type = "for", variable = loop[2], source = loop[3],
          nodes = body$nodes, otherwise = otherwise
        )
        next
      }
      if (marker$name %in% c("elif", "else", "endif", "endfor")) {
        stop(sprintf("Unexpected Jinja `{%% %s %%}` tag.", marker$name), call. = FALSE)
      }
      stop(sprintf("Jinja block `{%% %s %%}` is not supported.", marker$name), call. = FALSE)
    }
    if (!is.null(marker) && marker$type == "comment") {
      result[[length(result) + 1L]] <- list(type = "comment")
      has_block <- TRUE
    } else {
      result[[length(result) + 1L]] <- list(type = "paragraph", node = nodes[[i]])
    }
    i <- i + 1L
  }
  if (length(stops) > 0) {
    block <- if ("endif" %in% stops) "if" else "for"
    stop(sprintf("Unclosed Jinja `{%% %s %%}` block.", block), call. = FALSE)
  }
  list(nodes = result, index = i, stop = NULL, has_block = has_block)
}

.jinja_block_marker <- function(p) {
  text <- trimws(.jinja_paragraph_text(p))
  if (grepl("^\\{#.*#\\}$", text, perl = TRUE)) return(list(type = "comment"))
  match <- regmatches(text, regexec("^\\{%-?\\s*(.*?)\\s*-?%\\}$", text, perl = TRUE))[[1]]
  if (length(match) == 0) return(NULL)
  body <- trimws(match[2])
  if (grepl("\\{%|%\\}", body, perl = TRUE)) return(NULL)
  pieces <- strsplit(body, "[[:space:]]+", perl = TRUE)[[1]]
  list(type = "block", name = pieces[1],
       argument = if (length(pieces) > 1L) substring(body, nchar(pieces[1]) + 1L) |> trimws() else "",
       body = body)
}

.jinja_eval_nodes <- function(nodes, data) {
  result <- list()
  for (node in nodes) {
    if (node$type == "comment") next
    if (node$type == "paragraph") {
      result[[length(result) + 1L]] <- list(node = node$node, data = data)
      next
    }
    if (node$type == "if") {
      chosen <- NULL
      for (branch in node$branches) {
        if (.jinja_test(branch$condition, data)) {
          chosen <- branch$nodes
          break
        }
      }
      if (is.null(chosen)) chosen <- node$otherwise
      result <- c(result, .jinja_eval_nodes(chosen, data))
      next
    }
    items <- .jinja_loop_values(data, node$source)
    if (length(items) == 0L) {
      result <- c(result, .jinja_eval_nodes(node$otherwise, data))
      next
    }
    for (i in seq_along(items)) {
      context <- data
      context[[node$variable]] <- items[[i]]
      context$loop <- list(index = i, index0 = i - 1L, first = i == 1L,
                           last = i == length(items), length = length(items))
      result <- c(result, .jinja_eval_nodes(node$nodes, context))
    }
  }
  result
}

.jinja_loop_values <- function(data, source) {
  if (!source %in% names(data)) {
    stop(sprintf("Jinja loop source '%s' was not found in `data`.", source), call. = FALSE)
  }
  value <- data[[source]]
  if (is.null(value)) return(list())
  if (is.data.frame(value)) {
    return(lapply(seq_len(nrow(value)), function(i) {
      lapply(value[i, , drop = FALSE], function(column) {
        item <- column[[1]]
        if (is.factor(item)) as.character(item) else item
      })
    }))
  }
  if (is.factor(value)) value <- as.character(value)
  if (is.atomic(value)) {
    if (length(value) == 1L && !inherits(value, "AsIs")) {
      stop(sprintf("Jinja loop source '%s' is a scalar; use `I()` to pass a one-item vector.", source),
           call. = FALSE)
    }
    return(as.list(unclass(value)))
  }
  if (is.list(value)) {
    if (length(value) > 0L && !is.null(names(value)) && all(nzchar(names(value)))) {
      return(as.list(names(value)))
    }
    return(unname(value))
  }
  stop(sprintf("Jinja loop source '%s' must be a vector, data.frame or list.", source),
       call. = FALSE)
}

.jinja_test <- function(expression, data) {
  expression <- .jinja_engine_expression(expression)
  template <- paste0("{% if ", expression, " %}true{% else %}false{% endif %}")
  identical(.jinjar_render(template, data), "true")
}

.jinja_prepare_paragraph <- function(p, data, state) {
  text <- .jinja_paragraph_text(p)
  comments <- .jinja_comments(text)
  clean_text <- text
  for (comment in comments) clean_text <- gsub(comment, "", clean_text, fixed = TRUE)
  if (grepl("\\{%|\\{#", clean_text, perl = TRUE)) {
    stop("Jinja block tags must be in their own paragraph; unclosed comments are not supported.",
         call. = FALSE)
  }
  expressions <- unique(.jinja_expressions(clean_text))
  rendered <- vapply(expressions, function(tag) {
    .jinjar_render(.jinja_translate_filters(tag), data)
  }, character(1), USE.NAMES = FALSE)
  tokens <- vapply(rendered, function(value) {
    repeat {
      state$token <- state$token + 1L
      token <- paste0("\ue000WRiteJinja", state$token, "\ue001")
      if (!grepl(token, text, fixed = TRUE) &&
          !any(vapply(rendered, function(value) {
            grepl(token, value, fixed = TRUE)
          }, logical(1)))) break
    }
    token
  }, character(1), USE.NAMES = FALSE)
  found <- .jinja_expressions(clean_text)
  counts <- vapply(expressions, function(tag) {
    as.integer(sum(found == tag))
  }, integer(1))
  list(comments = comments, expressions = expressions, tokens = tokens,
       rendered = rendered,
       report = data.frame(expression = expressions, replacements = counts,
                           stringsAsFactors = FALSE))
}

.jinja_apply_paragraph <- function(doc, p, prepared) {
  for (comment in prepared$comments) {
    .replace_in_paragraph(p, comment, NULL, "", FALSE)
  }
  for (i in seq_along(prepared$expressions)) {
    .replace_in_paragraph(p, prepared$expressions[i], NULL, prepared$tokens[i], FALSE)
  }
  store <- new.env()
  store$.html <- FALSE
  for (i in seq_along(prepared$tokens)) {
    .replace_in_paragraph(p, prepared$tokens[i], NULL, prepared$rendered[i], FALSE,
                          store = store)
  }
  .apply_tokens(doc, store)
}

.jinja_comments <- function(text) {
  matches <- gregexpr("\\{#.*?#\\}", text, perl = TRUE)[[1]]
  if (matches[1] < 0) {
    if (grepl("\\{#", text, perl = TRUE)) {
      stop("Unclosed Jinja comment in the Word document.", call. = FALSE)
    }
    return(character())
  }
  unique(regmatches(text, list(matches))[[1]])
}

.jinjar_render <- function(template, data) {
  result <- do.call(jinjar::render, c(list(.x = template), data))
  if (!is.character(result) || length(result) != 1L || is.na(result)) {
    stop("Jinja rendering did not produce one text value.", call. = FALSE)
  }
  result
}

.jinja_engine_expression <- function(expression) {
  tag <- .jinja_translate_filters(paste0("{{ ", expression, " }}"))
  trimws(substr(tag, 3L, nchar(tag) - 2L))
}

.jinja_paragraph_text <- function(p) {
  box_depth <- .count(p, "count(ancestor::w:txbxContent)")
  text_nodes <- .find_all(p, sprintf(".//w:t[count(ancestor::w:txbxContent) = %d]", box_depth))
  paste(xml2::xml_text(text_nodes), collapse = "")
}

.jinja_translate_filters <- function(tag) {
  expression <- trimws(substr(tag, 3L, nchar(tag) - 2L))
  pieces <- .jinja_split_filters(expression)
  if (length(pieces) == 1L) return(tag)

  value <- trimws(pieces[1])
  for (filter in pieces[-1]) {
    filter <- trimws(filter)
    match <- regexec("^([[:alpha:]_][[:alnum:]_]*)(?:[[:space:]]*\\((.*)\\))?$",
                     filter, perl = TRUE)
    parts <- regmatches(filter, match)[[1]]
    if (length(parts) == 0) {
      stop(sprintf("Unsupported Jinja filter expression: %s", filter), call. = FALSE)
    }
    args <- if (length(parts) >= 3L) parts[3] else ""
    value <- paste0(parts[2], "(", value,
                    if (nzchar(args)) paste0(", ", args),
                    ")")
  }
  paste0("{{ ", value, " }}")
}

.jinja_split_filters <- function(expression) {
  chars <- strsplit(expression, "", fixed = TRUE)[[1]]
  pieces <- character()
  start <- 1L
  depth <- 0L
  quote <- ""
  i <- 1L
  while (i <= length(chars)) {
    char <- chars[i]
    if (nzchar(quote)) {
      if (char == "\\") {
        i <- i + 2L
        next
      }
      if (char == quote) quote <- ""
    } else if (char %in% c("'", '"')) {
      quote <- char
    } else if (char %in% c("(", "[", "{")) {
      depth <- depth + 1L
    } else if (char == "|" && depth == 0L) {
      pieces <- c(pieces, paste(chars[start:(i - 1L)], collapse = ""))
      start <- i + 1L
    } else if (char %in% c(")", "]", "}")) {
      depth <- max(0L, depth - 1L)
    }
    i <- i + 1L
  }
  if (start == 1L) return(expression)
  pieces <- c(pieces, paste(chars[start:length(chars)], collapse = ""))
  pieces
}

.jinja_expressions <- function(text) {
  starts <- gregexpr("{{", text, fixed = TRUE)[[1]]
  if (starts[1] < 0) return(character())

  result <- character(length(starts))
  n <- nchar(text)
  for (j in seq_along(starts)) {
    start <- starts[j]
    i <- start + 2L
    depth <- 0L
    quote <- ""
    end <- NA_integer_
    while (i <= n) {
      char <- substr(text, i, i)
      if (nzchar(quote)) {
        if (char == "\\") {
          i <- i + 2L
          next
        }
        if (char == quote) quote <- ""
      } else if (char %in% c("'", '"')) {
        quote <- char
      } else if (char %in% c("(", "[", "{")) {
        depth <- depth + 1L
      } else if (char == "}" && depth == 0L && i < n &&
                 substr(text, i + 1L, i + 1L) == "}") {
        end <- i + 1L
        break
      } else if (char %in% c(")", "]", "}")) {
        depth <- max(0L, depth - 1L)
      }
      i <- i + 1L
    }
    if (is.na(end)) stop("Unclosed Jinja expression in the Word document.", call. = FALSE)
    result[j] <- substr(text, start, end)
  }
  result
}

.check_tags <- function(tags) {
  if (!is.null(tags) && !(is.character(tags) && length(tags) == 2 && all(nzchar(tags)))) {
    stop("`tags` must be NULL or a vector of two strings (opening and closing delimiters).", call. = FALSE)
  }
  invisible(tags)
}

.value_text <- function(v) {
  if (length(v) != 1) stop("Each value must have length 1.", call. = FALSE)
  if (is.na(v)) "" else as.character(v)
}

.fill <- function(doc, values, tags, bookmarks) {
  .check_tags(tags)
  if (is.data.frame(values)) {
    if (nrow(values) != 1) stop("`values` must be a data.frame with a single row.", call. = FALSE)
    values <- lapply(values, function(x) if (is.factor(x)) as.character(x) else x)
  }
  if (!is.list(values) || is.null(names(values)) || any(!nzchar(names(values)))) {
    stop("`values` must be a named list.", call. = FALSE)
  }
  bkm_names <- if (isTRUE(bookmarks)) .bkm_names(doc) else character()
  report <- data.frame(name = names(values), bookmark = FALSE, tags = 0L, stringsAsFactors = FALSE)
  texts <- vapply(values, .value_text, "")
  report$bookmark <- names(values) %in% bkm_names
  if (any(report$bookmark)) {
    bkm_replace_text(doc, names(values)[report$bookmark], unname(texts[report$bookmark]))
  }
  # All the tags in a single pass over the document.
  if (!is.null(tags) && length(values) > 0) {
    report$tags <- .replace_rich(doc, paste0(tags[1], names(values), tags[2]), unname(texts))
  }
  report
}

#' Conditional block
#'
#' Keeps or removes the content of a bookmark depending on a condition. If
#' `condition` is `FALSE`, the bookmark and its content are removed: when the
#' bookmark covers whole paragraphs (or table rows), they are removed
#' completely, without leaving an empty paragraph; when it covers only part
#' of a paragraph, just its content is removed (as [bkm_delete()] with
#' `delete_paragraph = FALSE`). The markers of the other bookmarks are
#' preserved (see [bkm_delete()]).
#'
#' @param doc WRite document object.
#' @param name Name of the bookmark delimiting the block.
#' @param condition `TRUE` to keep the block, `FALSE` to remove it.
#' @param keep_bookmark If the block is kept, keep the bookmark?
#' @return `doc`, invisibly.
#' @section Illustration:
#' ```
#' Template                    condition = FALSE        condition = TRUE
#' Article 1                   Article 1                Article 1
#' [business_clause: Art. 2    Article 3                [business_clause: Art. 2
#'  (businesses)]                                        (businesses)]
#' Article 3                                            Article 3
#' ```
#' @examples
#' template <- doc_new() |>
#'   doc_add_paragraph("Article 1") |>
#'   doc_add_paragraph("Article 2 (businesses)", bookmark = "business_clause") |>
#'   doc_add_paragraph("Article 3")
#'
#' individual <- doc_copy(template) |> bkm_conditional("business_clause", FALSE)
#' doc_text(individual)   # "Article 1" "Article 3": no empty paragraph
#'
#' business <- doc_copy(template) |> bkm_conditional("business_clause", TRUE, keep_bookmark = FALSE)
#' doc_text(business)
#'
#' # Computed condition and inline content (in the middle of a paragraph)
#' doc <- doc_read(write_example("example"))
#' amount <- 0
#' bkm_conditional(doc, "amount_2025", amount > 0)
#' doc_text(doc)[4]
#' @export
bkm_conditional <- function(doc, name, condition, keep_bookmark = TRUE) {
  .check_doc(doc)
  .check_flag(condition, "condition")
  .bkm_guard({
  bkm <- .bkm_find(doc, name)
  if (condition) {
    if (!isTRUE(keep_bookmark)) .remove_markers(bkm)
    return(invisible(doc))
  }
  block <- .bookmark_block(bkm)
  aligned <- !is.null(block) && block$aligned
  if (aligned && .name(block$elements[[1]]) == "w:tr") {
    .delete_blocks(block$elements, bkm)
  } else {
    .delete_one(bkm, delete_bookmark = TRUE, delete_paragraph = aligned)
  }
  }, NULL)
  invisible(doc)
}

#' Repeat a block for each row of a data table
#'
#' The content of the bookmark is used as a template: it is duplicated for each
#' row of `data`, and in each copy the `{{column}}` tags are replaced by the
#' values of the row.
#'
#' * If the bookmark is in a Word table, the template is made of the **table
#'   rows** covered by the bookmark (typical case: a fixed header row, then a
#'   repeated template row).
#' * Otherwise, the template is made of the **whole paragraphs** covered by the
#'   bookmark.
#'
#' With `keep_bookmark = TRUE`, the bookmark surrounds all the copies.
#' Any other bookmarks present in the template are only kept in the first copy.
#' With no data row, the template is removed (and so is the table if it only
#' contained the template rows).
#'
#' @param doc WRite document object.
#' @param name Name of the bookmark delimiting the template.
#' @param data `data.frame`: one copy of the template per row. The special
#'   characters of the values are interpreted (see [doc_add_paragraph()]).
#' @param tags Opening and closing tag delimiters.
#' @param keep_bookmark Keep the bookmark around the copies?
#' @return `doc`, invisibly.
#' @section Illustration:
#' ```
#' Template (table)                      data = data.frame(product =
#' | Product       | Price     |                           c("Apples", "Pears"),
#' [rows: | {{product}} | {{price}} |]                price = c("2.50", "3.10"))
#' | Total         | 5.60      |
#'
#' Result
#' | Product       | Price     |
#' [rows: | Apples | 2.50 |
#'        | Pears  | 3.10 |]
#' | Total         | 5.60      |
#'
#' Template (paragraphs): [members: - {{name}} ({{role}})]
#' Result                : [members: - Ana (president)
#'                                   - Bob (treasurer)]
#' ```
#' @examples
#' # Repeating paragraphs
#' doc <- doc_new() |>
#'   doc_add_paragraph("Board members:") |>
#'   doc_add_paragraph("- {{name}} ({{role}})", bookmark = "members") |>
#'   doc_add_paragraph("End of the list")
#' board <- data.frame(name = c("Ana", "Bob", "Chloe"),
#'                     role = c("president", "treasurer", "secretary"))
#' bkm_repeat(doc, "members", board)
#' doc_text(doc)
#'
#' # No rows: the template disappears
#' doc2 <- doc_new() |>
#'   doc_add_paragraph("- {{name}}", bookmark = "list") |>
#'   doc_add_paragraph("Next")
#' bkm_repeat(doc2, "list", data.frame(name = character()))
#' doc_text(doc2)   # "Next"
#'
#' # Table rows: see the illustration above. In Word, put a bookmark "rows" on
#' # the template row of the table, then:
#' # bkm_repeat(doc, "rows", data.frame(product = ..., price = ...))
#' @export
bkm_repeat <- function(doc, name, data, tags = c("{{", "}}"), keep_bookmark = TRUE) {
  .check_doc(doc)
  if (!is.data.frame(data)) stop("`data` must be a data.frame.", call. = FALSE)
  .check_tags(tags)
  if (is.null(tags)) stop("`tags` cannot be NULL here.", call. = FALSE)
  .merge_runs_once(doc)
  .bkm_guard({
  bkm <- .bkm_find(doc, name)
  block <- .bookmark_block(bkm)
  if (is.null(block)) stop(sprintf("Cannot determine the template block of bookmark '%s'.", name), call. = FALSE)
  template <- block$elements
  n <- nrow(data)
  if (n == 0) {
    .remove_elements(template, bkm$id)
    for (m in list(bkm$start, bkm$end)) {
      if (.attached(m) && !isTRUE(keep_bookmark)) xml2::xml_remove(m)
    }
    return(invisible(doc))
  }
  columns <- names(data)
  store <- new.env()
  store$.html <- FALSE
  ref <- template[[length(template)]]
  for (k in seq_len(n)) {
    copies <- list()
    for (el in template) {
      ref <- xml2::xml_add_sibling(ref, el, .where = "after")
      copies[[length(copies) + 1]] <- ref
    }
    for (cp in copies) {
      for (mk in .find_all(cp, "descendant-or-self::w:bookmarkStart | descendant-or-self::w:bookmarkEnd")) {
        own <- identical(.attr(mk, "w:id"), bkm$id)
        keep <- if (own) {
          isTRUE(keep_bookmark) && ((.name(mk) == "w:bookmarkStart" && k == 1) || (.name(mk) == "w:bookmarkEnd" && k == n))
        } else {
          k == 1
        }
        if (!keep) xml2::xml_remove(mk)
      }
      for (p in .find_all(cp, "descendant-or-self::w:p")) {
        for (col in columns) {
          tag <- paste0(tags[1], col, tags[2])
          .replace_in_paragraph(p, tag, NULL, .value_text(data[[col]][k]), FALSE, store = store)
        }
      }
    }
  }
  for (el in template) xml2::xml_remove(el)
  .apply_tokens(doc, store)
  for (m in list(bkm$start, bkm$end)) {
    if (!isTRUE(keep_bookmark) && .attached(m)) xml2::xml_remove(m)
  }
  }, NULL)
  invisible(doc)
}

# Is the node still attached to a part of the document (and not in a removed subtree)?
.attached <- function(n) {
  .count(n, paste0("count(ancestor::w:document | ancestor::w:hdr | ancestor::w:ftr | ",
                   "ancestor::w:footnotes | ancestor::w:endnotes)")) > 0
}

#' Mail merge
#'
#' Produces one document per row of `data` from a template, filling the
#' bookmarks and tags with [doc_fill()] (one column per name).
#'
#' @param template Path of a `.docx` file or WRite document object (unchanged).
#' @param data `data.frame`: one document per row.
#' @param dir Output folder (created if needed).
#' @param file_name File name template: `{column}` is replaced by the value of
#'   the row and `{.row}` by the row number. Characters not allowed in file
#'   names are replaced by `_`.
#' @param process Optional function `function(doc, row)` applied to each
#'   document after filling (`row`: list of the values of the row), for
#'   additional processing (conditional blocks, images...).
#' @param tags,bookmarks See [doc_fill()].
#' @return The vector of the paths of the files created, invisibly.
#' @examples
#' dir <- file.path(tempdir(), "letters")
#' template <- doc_new() |>
#'   doc_add_paragraph("Hello {{name}},") |>
#'   doc_add_paragraph("Your balance is {{amount}} euros.") |>
#'   doc_add_paragraph("Offer reserved for loyal customers.", bookmark = "offer")
#' customers <- data.frame(name = c("Smith", "Jones"), amount = c("1,500", "2,300"),
#'                         loyal = c(TRUE, FALSE))
#'
#' # Expected warning: the "loyal" column matches no tag
#' # (it is only used by `process`).
#' files <- doc_mail_merge(
#'   template, customers, dir,
#'   file_name = "letter_{.row}_{name}.docx",
#'   process = function(doc, row) bkm_conditional(doc, "offer", row$loyal),
#'   bookmarks = FALSE)   # "offer" is not to be filled
#' basename(files)
#' doc_text(doc_read(files[1]))
#' doc_text(doc_read(files[2]))   # without the offer
#' @export
doc_mail_merge <- function(template, data, dir, file_name = "document_{.row}.docx",
                           process = NULL, tags = c("{{", "}}"), bookmarks = TRUE) {
  if (!is.data.frame(data)) stop("`data` must be a data.frame.", call. = FALSE)
  if (!is.null(process) && !is.function(process)) stop("`process` must be a function.", call. = FALSE)
  if (is.character(template)) template <- doc_read(template)
  .check_doc(template)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  names_out <- vapply(seq_len(nrow(data)), function(i) .file_name(file_name, data[i, , drop = FALSE], i), "")
  if (anyDuplicated(names_out)) stop("The `file_name` template produces duplicate file names.", call. = FALSE)
  paths <- file.path(dir, names_out)
  missing <- NULL
  for (i in seq_len(nrow(data))) {
    row <- lapply(data[i, , drop = FALSE], function(x) if (is.factor(x)) as.character(x) else x)
    doc <- doc_copy(template)
    report <- .fill(doc, row, tags, bookmarks)
    a <- report$name[!report$bookmark & report$tags == 0]
    missing <- if (is.null(missing)) a else intersect(missing, a)
    if (!is.null(process)) process(doc, row)
    doc_save(doc, paths[i])
  }
  if (length(missing) > 0) {
    warning(sprintf("Neither bookmark nor tag found in the template for: %s", paste(missing, collapse = ", ")), call. = FALSE)
  }
  invisible(paths)
}

.file_name <- function(template, row, i) {
  name <- gsub("{.row}", i, template, fixed = TRUE)
  for (col in names(row)) name <- gsub(paste0("{", col, "}"), .value_text(row[[col]][1]), name, fixed = TRUE)
  gsub('[<>:"/\\\\|?*[:cntrl:]]', "_", name)
}

# Block of whole elements (paragraphs, tables or table rows) covered by a bookmark.
# `aligned` tells whether the bookmark starts and ends exactly at the limits of these elements.
.bookmark_block <- function(bkm) {
  s <- bkm$start
  e <- bkm$end
  not_markers <- "[not(self::w:bookmarkStart or self::w:bookmarkEnd or self::w:proofErr)]"
  nothing_before <- function(m) .count(m, sprintf("count(preceding-sibling::*%s[not(self::w:pPr)])", not_markers)) == 0
  nothing_after <- function(m) .count(m, sprintf("count(following-sibling::*%s)", not_markers)) == 0

  tr_s <- .find1(s, "ancestor::w:tr[1]")
  if (!.is_missing(tr_s)) {
    tbl <- xml2::xml_parent(tr_s)
    tr_e <- .find1(e, "ancestor::w:tr[1]")
    if (!.is_missing(tr_e) && identical(xml2::xml_parent(tr_e), tbl)) {
      f <- tr_e
    } else if (.count(tbl, "count(following::*)") > .count(e, "count(following::*)")) {
      f <- .find1(tbl, "w:tr[last()]")
    } else {
      return(NULL)
    }
    return(list(elements = .siblings_between(tr_s, f, tbl), aligned = TRUE))
  }

  p_s <- .paragraph_of(s)
  p_e <- .paragraph_of(e)
  aligned <- TRUE
  if (is.null(p_s)) {
    d <- .find1(s, sprintf("following-sibling::*%s[1]", not_markers))
  } else if (!identical(p_s, p_e) && nothing_after(s)) {
    d <- .find1(p_s, sprintf("following-sibling::*%s[1]", not_markers))
  } else {
    d <- p_s
    aligned <- nothing_before(s)
  }
  if (is.null(p_e)) {
    f <- .find1(e, sprintf("preceding-sibling::*%s[1]", not_markers))
  } else if (!identical(p_s, p_e) && nothing_before(e)) {
    f <- .find1(p_e, sprintf("preceding-sibling::*%s[1]", not_markers))
  } else {
    f <- p_e
    aligned <- aligned && nothing_after(e)
  }
  if (.is_missing(d) || .is_missing(f) || !identical(xml2::xml_parent(d), xml2::xml_parent(f)) || .index(d) > .index(f)) {
    return(NULL)
  }
  list(elements = .siblings_between(d, f, xml2::xml_parent(d)), aligned = aligned)
}

.siblings_between <- function(d, f, parent) {
  children <- xml2::xml_children(parent)
  i <- which(vapply(children, identical, TRUE, d))
  j <- which(vapply(children, identical, TRUE, f))
  as.list(children[i:j])
}

# Removes whole elements while preserving the markers of the other bookmarks
# (ends before the block, starts and inner bookmarks after); removes the table
# if no row is left and guarantees a paragraph in an emptied cell.
.remove_elements <- function(elements, id) {
  parent <- xml2::xml_parent(elements[[1]])
  if (.name(parent) == "w:tbl" && length(elements) == .count(parent, "count(w:tr)")) {
    elements <- list(parent)
    parent <- xml2::xml_parent(parent)
  }
  ends <- list()
  starts <- list()
  for (el in elements) {
    for (m in .find_all(el, "descendant-or-self::w:bookmarkStart | descendant-or-self::w:bookmarkEnd")) {
      if (identical(.attr(m, "w:id"), id)) next
      if (.name(m) == "w:bookmarkEnd") ends[[length(ends) + 1]] <- m else starts[[length(starts) + 1]] <- m
    }
  }
  start_ids <- vapply(starts, .attr, "", name = "w:id")
  inner <- vapply(ends, .attr, "", name = "w:id") %in% start_ids
  outer_ends <- ends[!inner]
  after <- c(starts, ends[inner])
  after <- after[order(vapply(after, .index, 0))]
  first <- elements[[1]]
  last <- elements[[length(elements)]]
  for (m in outer_ends) .move(m, first, "before")
  ref <- last
  for (m in after) {
    .move(m, ref, "after")
    ref <- m
  }
  for (el in elements) {
    if (!.name(el) %in% c("w:bookmarkStart", "w:bookmarkEnd") || identical(.attr(el, "w:id"), id)) {
      xml2::xml_remove(el)
    }
  }
  if (.name(parent) == "w:tc" && .count(parent, "count(w:p)") == 0) .add(parent, "w:p")
  invisible()
}
