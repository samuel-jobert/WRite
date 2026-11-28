source("examples/_common.R")

# The package ships three reusable documents for its help examples.
for (name in c("example", "to_insert", "complex")) {
  cat(name, "->", write_example(name), "\n")
}

# The default is "example"; an explicit name selects a different document.
path <- write_example("example")
print(path)
print(doc_text(doc_read(path)))
