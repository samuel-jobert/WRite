source("examples/_common.R")

# %>% passes the document to each next function as its first argument.
# WRite re-exports this operator, so loading magrittr separately is unnecessary.
result <- doc_read(example_template("example.docx")) %>%
  bkm_replace_text("my_bookmark", "Changed through the pipe") %>%
  bkm_text("my_bookmark")
print(result)
