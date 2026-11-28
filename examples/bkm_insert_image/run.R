source("examples/_common.R")

# Supplying only width preserves the image proportions; replace is the default.
doc <- doc_read(example_template("example.docx"))
bkm_insert_image(
  doc, "empty_bookmark", example_template("logo.png"),
  width = 4, alt_text = "WRite logo"
)
print(bkm_list(doc))
save_example_result(doc, "write-inserted-image.docx")

# Supplying only height also preserves proportions. "after" retains the text.
after <- doc_read(example_template("example.docx"))
bkm_insert_image(after, "my_bookmark", example_template("logo.png"),
                 height = 2, position = "after", alt_text = "Logo after text")
print(bkm_text(after, "my_bookmark"))
save_example_result(after, "write-image-after-text.docx")

# Explicit dimensions impose a fixed size; keep_bookmark = FALSE removes the
# bookmark markers after inserting the image.
fixed_size <- doc_read(example_template("example.docx"))
bkm_insert_image(fixed_size, "empty_bookmark", example_template("logo.png"),
                 width = 4, height = 2, keep_bookmark = FALSE)
print(bkm_list(fixed_size))
save_example_result(fixed_size, "write-image-fixed-size.docx")

# With neither dimension, the image uses its native size (96 dpi).
native_size <- doc_read(example_template("example.docx"))
bkm_insert_image(native_size, "empty_bookmark", example_template("logo.png"))
save_example_result(native_size, "write-image-native-size.docx")
